(defpackage #:coalton-impl/codegen/effects
  (:documentation "Infer discardable lexical calls and preserve the residual computations of dead values.")
  (:use #:cl #:coalton-impl/codegen/ast)
  (:import-from #:coalton-impl/codegen/traverse #:action #:traverse #:make-binding-list-actions)
  (:import-from #:coalton-impl/codegen/typecheck-node #:application-invokes-result-p)
  (:import-from #:coalton-impl/codegen/codegen-match #:match-emit-if-p)
  (:local-nicknames (#:tc #:coalton-impl/typechecker) (#:util #:coalton-impl/util))
  (:export #:traverse-with-effects #:clonable-body-p))

(in-package #:coalton-impl/codegen/effects)

(defun host-forms-allow-p (node permission)
  (declare (type node node) (type keyword permission))
  (traverse node (list (action (:before node-lisp n)
                         (unless (getf (node-lisp-options n) permission)
                           (return-from host-forms-allow-p nil))
                         (values))))
  t)

(defun clonable-body-p (node)
  ;; Copying a call site neither executes the callee nor copies its body.
  (host-forms-allow-p node ':clonable))

(defstruct (local-function-summary (:constructor make-summary (function &optional scope)))
  "A binding, its definition environment, and a lazily computed call property.
The scope is private to this traversal, never the global compiler environment."
  (function (util:required 'function) :type node-abstraction :read-only t)
  (scope nil :type list)
  (discardable ':unknown :type (member :unknown t nil)))

(defvar *assigned-locals* nil
  "Bindings written anywhere in this optimizer traversal.")

(defun extend-scope (names scope)
  (nconc (mapcar #'list names) scope))

(defun ready-local-p (name scope)
  (let ((entry (assoc name scope)))
    (and entry
         (not (eq (cdr entry) ':initializing))
         (not (util:dynamic-variable-name-p name)))))

(defun bind-functions (bindings scope recursive-p)
  (let* ((entries (loop :for (var . rhs) :in bindings
                        :collect (cons var (when (and (node-abstraction-p rhs)
                                                      (null (node-abstraction-keyword-params rhs))
                                                      (not (util:dynamic-variable-name-p var))
                                                      (not (member var *assigned-locals*)))
                                             (make-summary rhs)))))
         (inner (append entries scope)))
    (loop :for (nil . summary) :in entries :when summary
          :do (setf (local-function-summary-scope summary) (if recursive-p inner scope)))
    ;; A read in a sibling RHS is also an ordering dependency. Do not elide
    ;; it before codegen has established the order of the binding groups.
    (values inner (when recursive-p
                    (nconc (loop :for (var) :in bindings :collect (cons var ':initializing)) scope)))))

(declaim (ftype (function (node list) (values list &optional)) simplify-for-effect))

(defun discardable-function-p (summary)
  (when (eq ':unknown (local-function-summary-discardable summary))
    ;; Re-entering this definition is not a proof of termination.
    (setf (local-function-summary-discardable summary) nil)
    (let ((fn (local-function-summary-function summary)))
      (setf (local-function-summary-discardable summary)
            (null (simplify-for-effect
                   (node-abstraction-subexpr fn)
                   (extend-scope (node-abstraction-vars fn) (local-function-summary-scope summary)))))))
  (local-function-summary-discardable summary))

(defun discardable-call-p (call scope)
  (when (node-keyword-rands call) (return-from discardable-call-p nil))
  (let* ((rator (when (node-application-p call) (node-application-rator call)))
         (summary (cond ((or (node-direct-application-p call) (node-local-variable-p rator))
                         (cdr (assoc (node-rator-name call) scope)))
                        ((and (node-abstraction-p rator) (null (node-abstraction-keyword-params rator)))
                         (make-summary rator scope))))
         (type (node-rator-type call)))
    (and (local-function-summary-p summary)
         (typep type 'tc:function-ty)
         (not (tc:function-ty-keyword-open-p type))
         (null (tc:function-ty-keyword-input-types type))
         (= (length (node-rands call))
            (length (node-abstraction-vars (local-function-summary-function summary)))
            (length (tc:function-ty-positional-input-types type)))
         (not (application-invokes-result-p call))
         (discardable-function-p summary))))

(defun unchanged-p (effects node)
  (and (consp effects) (eq (first effects) node) (null (rest effects))))

(defun effect-sequence (effects &optional tail)
  (let ((nodes (if tail (append effects (list tail)) effects)))
    (if (cdr nodes)
        (make-node-seq :type (node-type (car (last nodes))) :nodes nodes)
        (first nodes))))

(defun effects-of-list (nodes scope)
  (mapcan (lambda (n) (simplify-for-effect n scope)) nodes))

(defun residual-body (body scope)
  (let ((effects (simplify-for-effect body scope)))
    (if (and (typep body 'node-seq) (equal (node-seq-nodes body) effects))
        body
        (effect-sequence effects))))

(defun void-branch (old effects)
  "Build a Void branch, reusing an already normalized branch at the fixpoint."
  (let* ((original (if (typep old 'node-seq) (node-seq-nodes old) (list old)))
         (end (car (last original)))
         (last-effect (car (last effects)))
         (forms (cond ((and last-effect (null (tc:multiple-value-output-types (node-type last-effect))))
                       effects)
                      ((and (node-values-p end) (null (node-values-nodes end)))
                       (append effects (list end)))
                      (t (append effects (list (zero-values-node)))))))
    (if (equal original forms) old (effect-sequence forms))))

(defun binding-with-body (node body)
  (etypecase node
    (node-bind (make-node-bind :type (node-type body) :name (node-bind-name node)
                               :expr (node-bind-expr node) :body body))
    (node-values-bind (make-node-values-bind :type (node-type body) :vars (node-values-bind-vars node)
                                             :expr (node-values-bind-expr node) :body body))))

(defun simplify-binding (node scope discard-body-p)
  (multiple-value-bind (vars init body)
      (etypecase node
        (node-bind
         (values (list (node-bind-name node)) (node-bind-expr node) (node-bind-body node)))
        (node-values-bind
         (values (node-values-bind-vars node) (node-values-bind-expr node) (node-values-bind-body node))))
    (let* ((tail (cond (discard-body-p
                        (let ((inner (if (node-bind-p node)
                                         (bind-functions (list (cons (first vars) init)) scope nil)
                                         (extend-scope vars scope))))
                          (residual-body body inner)))
                       (t body)))
           (effects (simplify-for-effect init scope)))
      (cond ((and (or discard-body-p (not (unchanged-p effects init))) (or (null tail) (node-free-p tail vars)))
             (effect-sequence effects tail))
            ((eq tail body) node)
            (t (binding-with-body node (or tail (zero-values-node))))))))

(defun residual-binding-groups (bindings changes tail)
  ;; Removing an initializer can remove dependency edges. Use the original
  ;; order, including for the operand effects left behind by a discarded RHS.
  (dolist (scc (reverse (node-binding-sccs bindings)) tail)
    (let ((drop (and (null (cdr scc)) (assoc (car scc) changes))))
      (setf tail (cond (drop (effect-sequence (cdr drop) tail))
                       (t (let ((body (or tail (zero-values-node))))
                            (make-node-let
                             :type (node-type body) :subexpr body
                             :bindings (remove-if-not (lambda (b) (member (car b) scc)) bindings)))))))))

(defun simplify-let (node scope discard-body-p)
  (let* ((bindings (node-let-bindings node))
         (inner (bind-functions bindings scope t))
         (body (node-let-subexpr node))
         (tail (if discard-body-p (residual-body body inner) body))
         (changes nil))
    ;; Unlike the traversal inside an RHS, a replacement here fixes the
    ;; original SCC order explicitly. Its dependencies will already be bound
    ;; when its residual effects run, so use INNER rather than the init scope.
    (loop :for (name . rhs) :in bindings
          :for effects := (simplify-for-effect rhs inner)
          :unless (unchanged-p effects rhs)
            :when (and (or (null tail) (node-free-p tail (list name)))
                       (every (lambda (b) (node-free-p (cdr b) (list name))) bindings))
              :do (push (cons name effects) changes))
    (cond (changes (residual-binding-groups bindings changes tail))
          ((or (eq body tail) (and (null tail) (node-values-p body) (null (node-values-nodes body)))) node)
          (t (let ((rest (or tail (zero-values-node))))
               (make-node-let :type (node-type rest) :bindings bindings :subexpr rest))))))

(defun simplify-for-effect (node scope)
  "Return the evaluations still required when no value of NODE is needed, in order.
NIL proves that the evaluation can be omitted. SCOPE contains only lexical facts."
  (typecase node
    (node-literal nil)
    (node-local-variable
     (unless (ready-local-p (node-variable-value node) scope) (list node)))
    (node-abstraction
     ;; Not invoking a closure is distinct from erasing its definition. Retain
     ;; opaque host forms that may need to run an initializer at load time.
     (let ((pending (loop :for (name . fact) :in scope :when (eq fact ':initializing) :collect name)))
       (unless (and (or (null pending) (node-free-p node pending))
                    (host-forms-allow-p node ':flushable))
         (list node))))
    (node-lisp
     (unless (and (getf (node-lisp-options node) ':flushable)
                  (loop :for (nil . name) :in (node-lisp-vars node)
                        :always (ready-local-p name scope)))
       (list node)))
    ((or node-application node-direct-application)
     (if (discardable-call-p node scope)
         (effects-of-list (node-rands node) scope)
         (list node)))
    (node-values (effects-of-list (node-values-nodes node) scope))
    (node-seq (effects-of-list (node-seq-nodes node) scope))
    (node-locally
     (let* ((body (node-locally-subexpr node)) (new (residual-body body scope)))
       (cond ((null new) nil)
             ((eq new body) (list node))
             (t (list (make-node-locally :type (node-type new) :subexpr new
                                         :type-check (node-locally-type-check node)
                                         :noinline-functions (node-locally-noinline-functions node)))))))
    ((or node-bind node-values-bind)
     (alexandria:when-let ((new (simplify-binding node scope t))) (list new)))
    (node-let (alexandria:when-let ((new (simplify-let node scope t))) (list new)))
    (node-match
     ;; Other matches may invoke user-defined tests or signal on fallthrough.
     (unless (match-emit-if-p node) (return-from simplify-for-effect (list node)))
     (let* ((branches (node-match-branches node))
            (bodies (mapcar #'match-branch-body branches))
            (effects (mapcar (lambda (n) (simplify-for-effect n scope)) bodies)))
       (cond ((every #'null effects) (simplify-for-effect (node-match-expr node) scope))
             ((every #'unchanged-p effects bodies) (list node))
             (t (let ((new (mapcar #'void-branch bodies effects)))
                  (if (every #'eq new bodies)
                      (list node)
                      (list (make-node-match
                             :type (node-type (first new)) :expr (node-match-expr node)
                             :branches (mapcar (lambda (b n)
                                                 (make-match-branch :pattern (match-branch-pattern b)
                                                                    :index-equalities (match-branch-index-equalities b)
                                                                    :body n))
                                               branches new)))))))))
    (t (list node))))

(defun traverse-with-effects (node actions mutated)
  "Run the existing rewrites and simplify discarded positions in the same walk."
  (let ((*assigned-locals* mutated) (changed nil))
    (flet ((prune (n scope)
             (let ((new (typecase n
                          ((or node-bind node-values-bind) (simplify-binding n scope nil))
                          (node-let (simplify-let n scope nil))
                          (node-seq
                           (let* ((nodes (node-seq-nodes n)) (prefix (butlast nodes))
                                  (effects (effects-of-list prefix scope)))
                             (unless (equal prefix effects) (effect-sequence effects (car (last nodes)))))))))
               (when (and new (not (eq new n)))
                 (setf changed t)
                 new))))
      (values (traverse node (append actions (list (action (:after node) #'prune))
                                     (make-binding-list-actions #'extend-scope #'bind-functions)) nil)
              changed))))
