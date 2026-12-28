;;;; avl-tree.lisp — Persistent (purely functional) AVL tree.
;;;;
;;;; Used as the backing store for Coalton's immutable-map and
;;;; immutable-listmap.  Replaces FSet's wb-map.
;;;;
;;;; Invariants at every node:
;;;;   1. BST: all keys in left < key < all keys in right
;;;;   2. AVL: |height(left) - height(right)| <= 1
;;;;   3. Size: count = entry-count(entries) + count(left) + count(right)
;;;;
;;;; Each node holds the entries tied under KEY<, in insertion order.
;;;; EQUAL distinguishes their keys, including EQ identity for symbols.
;;;; Most nodes hold just one (key . value) pair. Only ties need a
;;;; vector of pairs. Path copies share the entries in either case.

(defpackage #:coalton-impl/algorithm/avl-tree
  (:use #:cl)
  (:export
   #:avl-tree                           ; TYPE
   #:avl-node                           ; STRUCT
   #:avl-node-p                         ; PREDICATE
   #:empty-avl-tree                     ; FUNCTION

   #:avl-lookup                         ; FUNCTION
   #:avl-set                            ; FUNCTION
   #:avl-remove                         ; FUNCTION
   #:avl-count                          ; FUNCTION
   #:avl-foreach                        ; FUNCTION
   #:avl-keys                           ; FUNCTION
   #:avl-values                         ; FUNCTION
   #:avl-to-alist                       ; FUNCTION
   #:avl-image                          ; FUNCTION
   #:avl-difference                     ; FUNCTION
   #:avl-from-alist                     ; FUNCTION

   #:do-avl                             ; MACRO

   #:make-avl-map                       ; MACRO
   ))

(in-package #:coalton-impl/algorithm/avl-tree)


;;;; Key ordering

(defun type-rank (x)
  "Integer ranking for the type of X, used to order values of different types."
  (etypecase x
    (fixnum  0)
    (cons    1)
    (symbol  2)
    (string  3)))

(defun key< (a b)
  "Order keys by type, then by number, lexicographic cons order, symbol
name or string contents. Unlike a symbol's home package, its name is
immutable. Distinct symbols with the same name tie, even inside conses."
  (let ((ra (type-rank a))
        (rb (type-rank b)))
    (cond ((/= ra rb) (< ra rb))
          ((eq a b) nil)
          ((typep a 'fixnum) (< a b))
          ((typep a 'symbol) (string< (symbol-name a) (symbol-name b)))
          ((typep a 'cons)
           (or (key< (car a) (car b))
               (and (not (key< (car b) (car a)))
                    (key< (cdr a) (cdr b)))))
          ((typep a 'string) (string< a b))
          (t nil))))


;;;; Empty tree sentinel and type

(deftype avl-tree ()
  "An AVL tree: either an avl-node or the empty tree sentinel."
  '(or avl-node (member empty-avl-tree)))

(declaim (inline empty-avl-tree))
(defun empty-avl-tree ()
  "Return the empty AVL tree."
  'empty-avl-tree)


;;;; Node structure

(defstruct (avl-node
            (:constructor %make-node (entries left right height count))
            (:copier nil))
  "A persistent AVL node with a single entry or a vector of tied entries."
  (entries #()             :type (or cons simple-vector) :read-only t)
  (left    'empty-avl-tree :type avl-tree                :read-only t)
  (right   'empty-avl-tree :type avl-tree                :read-only t)
  (height  1               :type fixnum                  :read-only t)
  (count   1               :type fixnum                  :read-only t))

#+sbcl (declaim (sb-ext:freeze-type avl-node))

(defmethod make-load-form ((self avl-node) &optional env)
  ;; KEY< uses neither package state nor image-specific hashes or IDs.
  (make-load-form-saving-slots self :environment env))

(declaim (inline entry-count avl-node-key find-entry))

(defun entry-count (entries)
  (if (consp entries) 1 (length entries)))

(defun avl-node-key (node)
  (let ((entries (avl-node-entries node)))
    (car (if (consp entries) entries (svref entries 0)))))

(defun find-entry (node key)
  (let ((entries (avl-node-entries node)))
    (if (consp entries)
        (and (equal key (car entries)) entries)
        (find key entries :key #'car :test #'equal))))

(defun put-entry (entries old new)
  (cond
    ((consp entries) (if old new (vector entries new)))
    (old (substitute new old entries))
    (t (concatenate 'simple-vector entries (vector new)))))

(defun remove-tied-entry (entries old)
  (if (= (length entries) 2)
      (svref entries (if (eq old (svref entries 0)) 1 0))
      (remove old entries)))


;;;; Height and count accessors for nullable nodes

(declaim (inline node-height node-count))

(defun node-height (node)
  (if (avl-node-p node) (avl-node-height node) 0))

(defun node-count (node)
  (if (avl-node-p node) (avl-node-count node) 0))


;;;; Node constructor (computes height and count)

(declaim (inline make-node))
(defun make-node (entries left right)
  (declare (type (or cons simple-vector) entries))
  (%make-node entries left right
              (1+ (max (node-height left) (node-height right)))
              (+ (entry-count entries) (node-count left) (node-count right))))


;;;; Rotations

(defun rotate-right (node)
  "Single right rotation.  Assumes (avl-node-left node) is non-nil."
  (let ((l (avl-node-left node)))
    (make-node (avl-node-entries l)
               (avl-node-left l)
               (make-node (avl-node-entries node)
                          (avl-node-right l)
                          (avl-node-right node)))))

(defun rotate-left (node)
  "Single left rotation.  Assumes (avl-node-right node) is non-nil."
  (let ((r (avl-node-right node)))
    (make-node (avl-node-entries r)
               (make-node (avl-node-entries node)
                          (avl-node-left node)
                          (avl-node-left r))
               (avl-node-right r))))


;;;; Rebalancing

(defun balance (entries left right)
  "Construct a node and rebalance if needed.
Assumes LEFT and RIGHT individually satisfy AVL, and their heights
differ by at most 2 (the situation after a single insert or remove)."
  (let ((hl (node-height left))
        (hr (node-height right)))
    (cond
      ;; Left-heavy
      ((> hl (+ hr 1))
       (if (>= (node-height (avl-node-left left))
               (node-height (avl-node-right left)))
           ;; Left-left: single right rotation
           (rotate-right (make-node entries left right))
           ;; Left-right: double rotation
           (rotate-right (make-node entries
                                    (rotate-left left)
                                    right))))
      ;; Right-heavy
      ((> hr (+ hl 1))
       (if (>= (node-height (avl-node-right right))
               (node-height (avl-node-left right)))
           ;; Right-right: single left rotation
           (rotate-left (make-node entries left right))
           ;; Right-left: double rotation
           (rotate-left (make-node entries
                                   left
                                   (rotate-right right)))))
      ;; Balanced
      (t (make-node entries left right)))))


;;;; Lookup

(defun avl-lookup (tree key)
  "Look up KEY in TREE.  Returns (values value found-p)."
  (declare (type avl-tree tree))
  (if (not (avl-node-p tree))
      (values nil nil)
      (cond ((key< key (avl-node-key tree))
             (avl-lookup (avl-node-left tree) key))
            ((key< (avl-node-key tree) key)
             (avl-lookup (avl-node-right tree) key))
            (t
             (let ((entry (find-entry tree key)))
               (values (cdr entry) (not (null entry))))))))


;;;; Insert / update

(defun avl-set (tree key value)
  "Return a new tree like TREE but with KEY mapped to VALUE.
If KEY is already present, its value is replaced."
  (declare (type avl-tree tree))
  (if (not (avl-node-p tree))
      (make-node (cons key value) (empty-avl-tree) (empty-avl-tree))
      (cond ((key< key (avl-node-key tree))
             (balance (avl-node-entries tree)
                      (avl-set (avl-node-left tree) key value)
                      (avl-node-right tree)))
            ((key< (avl-node-key tree) key)
             (balance (avl-node-entries tree)
                      (avl-node-left tree)
                      (avl-set (avl-node-right tree) key value)))
            (t
             (let ((old (find-entry tree key))
                   (entries (avl-node-entries tree)))
               (when (and old (eq value (cdr old)))
                 (return-from avl-set tree))
               (make-node (put-entry entries old (cons key value))
                          (avl-node-left tree)
                          (avl-node-right tree)))))))


;;;; Remove

(defun node-min-entries (tree)
  "Return all entries at the minimum node in a non-empty tree."
  (if (avl-node-p (avl-node-left tree))
      (node-min-entries (avl-node-left tree))
      (avl-node-entries tree)))

(defun remove-min (tree)
  "Remove the minimum node and all its entries from non-empty TREE."
  (if (avl-node-p (avl-node-left tree))
      (balance (avl-node-entries tree)
               (remove-min (avl-node-left tree))
               (avl-node-right tree))
      (avl-node-right tree)))

(defun avl-remove (tree key)
  "Return a new tree like TREE but without KEY."
  (declare (type avl-tree tree))
  (if (not (avl-node-p tree))
      (empty-avl-tree)
      (cond ((key< key (avl-node-key tree))
             (balance (avl-node-entries tree)
                      (avl-remove (avl-node-left tree) key)
                      (avl-node-right tree)))
            ((key< (avl-node-key tree) key)
             (balance (avl-node-entries tree)
                      (avl-node-left tree)
                      (avl-remove (avl-node-right tree) key)))
            (t
             (let ((old (find-entry tree key))
                   (entries (avl-node-entries tree))
                   (left (avl-node-left tree))
                   (right (avl-node-right tree)))
               (cond ((not old) tree)
                     ((> (entry-count entries) 1)
                      (make-node (remove-tied-entry entries old) left right))
                     ((not (avl-node-p left))  right)
                     ((not (avl-node-p right)) left)
                     (t (balance (node-min-entries right)
                                 left
                                 (remove-min right)))))))))


;;;; Count

(declaim (inline avl-count))
(defun avl-count (tree)
  "Return the number of entries in TREE."
  (declare (type avl-tree tree))
  (node-count tree))


;;;; Iteration

(defun avl-foreach (fn tree)
  "Call (funcall FN key value) for each entry in TREE, in ascending key order."
  (declare (type function fn)
           (type avl-tree tree))
  (when (avl-node-p tree)
    (avl-foreach fn (avl-node-left tree))
    (let ((entries (avl-node-entries tree)))
      (if (consp entries)
          (funcall fn (car entries) (cdr entries))
          (loop :for (key . value) :across entries
                :do (funcall fn key value))))
    (avl-foreach fn (avl-node-right tree)))
  (values))

(defmacro do-avl ((key value tree &optional result) &body body)
  "Iterate over TREE in ascending key order, binding KEY and VALUE.
Supports RETURN-FROM in the body."
  `(block nil
     (avl-foreach (lambda (,key ,value) ,@body) ,tree)
     ,result))


;;;; Collecting

(defun avl-keys (tree)
  "Return a list of all keys in TREE in ascending order."
  (declare (type avl-tree tree))
  (let ((acc nil))
    (avl-foreach (lambda (k v) (declare (ignore v)) (push k acc)) tree)
    (nreverse acc)))

(defun avl-values (tree)
  "Return a list of all values in TREE in ascending key order."
  (declare (type avl-tree tree))
  (let ((acc nil))
    (avl-foreach (lambda (k v) (declare (ignore k)) (push v acc)) tree)
    (nreverse acc)))

(defun avl-to-alist (tree)
  "Return an alist of (KEY . VALUE) pairs in ascending key order."
  (declare (type avl-tree tree))
  (let ((acc nil))
    (avl-foreach (lambda (k v) (push (cons k v) acc)) tree)
    (nreverse acc)))


;;;; Image (map over values)

(defun avl-image (fn tree)
  "Return a new tree with each value replaced by (funcall FN value).
Preserves tree structure (keys and balance unchanged)."
  (declare (type function fn)
           (type avl-tree tree))
  (if (not (avl-node-p tree))
      (empty-avl-tree)
      (flet ((image (entry) (cons (car entry) (funcall fn (cdr entry)))))
        (let ((entries (avl-node-entries tree)))
          (%make-node (if (consp entries)
                          (image entries)
                          (map 'simple-vector #'image entries))
                      (avl-image fn (avl-node-left tree))
                      (avl-image fn (avl-node-right tree))
                      (avl-node-height tree)
                      (avl-node-count tree))))))


;;;; Difference

(defun avl-difference (tree1 tree2)
  "Return a tree containing entries from TREE1 whose keys are absent in TREE2."
  (declare (type avl-tree tree1 tree2))
  (if (or (not (avl-node-p tree1)) (not (avl-node-p tree2)))
      tree1
      (let ((result (empty-avl-tree)))
        (avl-foreach (lambda (k v)
                       (multiple-value-bind (v2 found) (avl-lookup tree2 k)
                         (declare (ignore v2))
                         (unless found
                           (setf result (avl-set result k v)))))
                     tree1)
        result)))


;;;; Construction from alist

(defun avl-from-alist (alist)
  "Build a tree from an alist of (KEY . VALUE) pairs."
  (let ((tree (empty-avl-tree)))
    (dolist (pair alist tree)
      (setf tree (avl-set tree (car pair) (cdr pair))))))


;;;; Convenience macro for literal maps

(defmacro make-avl-map (&rest pairs)
  "Construct an AVL tree from literal (key-expr value-expr) pairs.
Usage: (make-avl-map ('foo val1) ('bar val2))"
  (let ((tree (gensym "TREE")))
    `(let ((,tree (empty-avl-tree)))
       ,@(loop :for (k v) :in pairs
               :collect `(setf ,tree (avl-set ,tree ,k ,v)))
       ,tree)))
