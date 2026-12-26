(defpackage #:coalton/derivers
  (:use #:cl)
  (:nicknames #:coalton-library/derivers)
  (:local-nicknames
   (#:tc #:coalton-impl/typechecker)
   (#:parser #:coalton-impl/parser)
   (#:source #:coalton-impl/source)
   (#:classes #:coalton/classes)
   (#:hash #:coalton/hash)
   (#:show #:coalton/show)))

(in-package #:coalton/derivers)

(defmethod tc:derive-methods ((class (eql 'classes:Eq)) def env)
  "Deriver implementation for class `Eq'."
  (let ((location (source:location def)))
    (list
     (parser:make-instance-method-definition
      :name (parser:make-node-variable
             :location location
             :name 'classes:==)
     :params (list
              (parser:make-pattern-var
               :location location
               :name 'a
               :orig-name 'a)
              (parser:make-pattern-var
               :location location
               :name 'b
               :orig-name 'b))
      :function-syntax-p t
      :body (parser:make-node-body
             :nodes nil
             :last-node (parser:make-node-match
                         :location location
                         :expr (parser:make-node-application
                                :location location
                                :rator (parser:make-node-variable
                                        :location location
                                        :name 'classes:Tuple)
                                :rands (list
                                        (parser:make-node-variable
                                         :location location
                                         :name 'a)
                                        (parser:make-node-variable
                                         :location location
                                         :name 'b)))
                         :branches (append
                                    (mapcar
                                     (lambda (ctor)
                                       (let ((cfields-a
                                               (mapcar (lambda (_)
                                                         (declare (ignore _))
                                                         (gensym "ctor-field"))
                                                       (parser:type-definition-ctor-field-types ctor)))
                                             (cfields-b
                                               (mapcar (lambda (_)
                                                         (declare (ignore _))
                                                         (gensym "ctor-field"))
                                                       (parser:type-definition-ctor-field-types ctor))))
                                         (parser:make-node-match-branch
                                          :location location
                                          :pattern (parser:make-pattern-constructor
                                                    :location location
                                                    :name 'classes:Tuple
                                                    :patterns (list
                                                               (parser:make-pattern-constructor
                                                                :location location
                                                                :name (parser:identifier-src-name (parser:type-definition-ctor-name ctor))
                                                                :patterns (mapcar
                                                                           (lambda (cfield)
                                                                             (parser:make-pattern-var
                                                                              :location location
                                                                              :name cfield
                                                                              :orig-name cfield))
                                                                           cfields-a))
                                                               (parser:make-pattern-constructor
                                                                :location location
                                                                :name (parser:identifier-src-name (parser:type-definition-ctor-name ctor))
                                                                :patterns (mapcar
                                                                           (lambda (cfield)
                                                                             (parser:make-pattern-var
                                                                              :location location
                                                                              :name cfield
                                                                              :orig-name cfield))
                                                                           cfields-b))))
                                          :body (parser:make-node-body
                                                 :nodes nil
                                                 :last-node (parser:make-node-and
                                                             :location location
                                                             :nodes (append
                                                                     (mapcar
                                                                      (lambda (cfield-a cfield-b)
                                                                        (parser:make-node-application
                                                                         :location location
                                                                         :rator (parser:make-node-variable
                                                                                 :location location
                                                                                 :name 'classes:==)
                                                                         :rands (list
                                                                                 (parser:make-node-variable
                                                                                  :location location
                                                                                  :name cfield-a)
                                                                                 (parser:make-node-variable
                                                                                  :location location
                                                                                  :name cfield-b))))
                                                                      cfields-a
                                                                      cfields-b)
                                                                     (list
                                                                      (parser:make-node-variable
                                                                       :location location
                                                                       :name 'coalton:True))))))))
                                     (parser:type-definition-ctors def))
                                    (if (= 1 (length (parser:type-definition-ctors def)))
                                        nil
                                        (list
                                         (parser:make-node-match-branch
                                          :location location
                                          :pattern (parser:make-pattern-wildcard
                                                    :location location)
                                          :body (parser:make-node-body
                                                 :nodes nil
                                                 :last-node (parser:make-node-variable
                                                             :location location
                                                             :name 'coalton:False))))))))
      :location location
      :inline nil))))

(defun derive-ordering-method (def partialp)
  "Compare constructors in declaration order, then fields lexicographically."
  (let ((location (source:location def))
        (method (if partialp 'classes:partial-compare 'classes:<=>)))
    (labels ((var (name)
               (parser:make-node-variable :location location :name name))
             (binding (name)
               (parser:make-pattern-var :location location :name name :orig-name name))
             (call (name &rest vars)
               (parser:make-node-application :location location :rator (var name)
                                             :rands (mapcar #'var vars)))
             (ctor-pattern (name patterns)
               (parser:make-pattern-constructor :location location :name name :patterns patterns))
             (wildcard ()
               (parser:make-pattern-wildcard :location location))
             (body (expr)
               (parser:make-node-body :nodes nil :last-node expr))
             (branch (pattern expr)
               (parser:make-node-match-branch :location location :pattern pattern :body (body expr)))
             (pair-branch (left right expr)
               (branch (ctor-pattern 'classes:Tuple (list left right)) expr))
             (ordered (order)
               (if partialp (call 'classes:Some order) (var order)))
             (equal-pattern ()
               (let ((eq (ctor-pattern 'classes:EQ nil)))
                 (if partialp (ctor-pattern 'classes:Some (list eq)) eq)))
             (compare-fields (left right)
               (if (endp left)
                   (ordered 'classes:EQ)
                   (let ((cmp (call method (first left) (first right))))
                     (if (endp (rest left))
                         cmp
                         (let ((order (gensym "ORDER-")))
                           (parser:make-node-match
                            :location location
                            :expr cmp
                            :branches (list (branch (equal-pattern)
                                                    (compare-fields (rest left) (rest right)))
                                            (branch (binding order) (var order)))))))))
             (comparison-branches ()
               ;; The parser accumulates constructors in reverse declaration order.
               (loop :for (ctor . later) :on (reverse (parser:type-definition-ctors def))
                     :for name := (parser:identifier-src-name (parser:type-definition-ctor-name ctor))
                     :for arity := (length (parser:type-definition-ctor-field-types ctor))
                     :for left := (loop :repeat arity :collect (gensym "LEFT-"))
                     :for right := (loop :repeat arity :collect (gensym "RIGHT-"))
                     :collect (pair-branch (ctor-pattern name (mapcar #'binding left))
                                           (ctor-pattern name (mapcar #'binding right))
                                           (compare-fields left right))
                     ;; Earlier constructors have already matched on either side.
                     ;; If only one side matches this one, it is the lesser value.
                     :when later
                       :append (let ((pattern (ctor-pattern name (loop :repeat arity :collect (wildcard)))))
                                 (list (pair-branch pattern (wildcard) (ordered 'classes:LT))
                                       (pair-branch (wildcard) pattern (ordered 'classes:GT)))))))
      (list
       (parser:make-instance-method-definition
        :location location
        :name (var method)
        :params (list (binding 'a) (binding 'b))
        :function-syntax-p t
        :body (body (parser:make-node-match :location location
                                            :expr (call 'classes:Tuple 'a 'b)
                                            :branches (comparison-branches)))
        :inline nil)))))

(defmethod tc:derive-methods ((class (eql 'classes:PartialOrd)) def env)
  (derive-ordering-method def t))

(defmethod tc:derive-methods ((class (eql 'classes:Ord)) def env)
  (derive-ordering-method def nil))

(defun hash-symbols (symbol &rest symbols)
  (flet ((hash-symbol (sym)
           (hash:lisp-combine-hashes
            (sxhash sym)
            (sxhash (package-name (symbol-package sym)))))) 
    (reduce #'hash:lisp-combine-hashes
            symbols
            :key #'hash-symbol
            :initial-value (hash-symbol symbol))))

(defmethod tc:derive-methods ((class (eql 'classes:Hash)) def env)
  "Deriver implementation for class `Hash'.

The hashes generated are not guaranteed to be stable when the type is
redefined, since constructors are differentiated by their index in the
`define-type'. If you only append constructors, things will stay the
same, but if you insert, they will not.

The generated method will be shaped like this:

```
(define (hash x)
  (match x
    ((Ctor1)
     ,(hash-symbols 'TypeName 'Ctor1))
    ((Ctor2 field1 field2)
     (combine-hashes
      field2
      (combine-hashes
       field1
       ,(hash-symbols 'TypeName 'Ctor2))))))
'''"
  (let ((location (source:location def)))
    (list
     (parser:make-instance-method-definition
     :name (parser:make-node-variable
            :location location
            :name 'classes:hash)
      :params (list (parser:make-pattern-var
                     :location location
                     :name 'x
                     :orig-name 'x))
      :function-syntax-p t
      :body (parser:make-node-body
             :nodes nil
             :last-node (parser:make-node-match
                         :location location
                         :expr (parser:make-node-variable
                                :location location
                                :name 'x)
                         :branches (loop :for index :from 0
                                         :for ctor :in (parser:type-definition-ctors def)
                                         :for cfields := (mapcar (lambda (_)
                                                                   (declare (ignore _))
                                                                   (gensym "ctor-field"))
                                                                 (parser:type-definition-ctor-field-types ctor))
                                         :for patterns := (mapcar (lambda (cfield)
                                                                    (parser:make-pattern-var
                                                                     :location location
                                                                     :name cfield
                                                                     :orig-name cfield))
                                                                  cfields)
                                         :collect (parser:make-node-match-branch
                                                   :location location
                                                   :pattern (parser:make-pattern-constructor
                                                             :location location
                                                             :name (parser:identifier-src-name (parser:type-definition-ctor-name ctor))
                                                             :patterns patterns)
                                                   :body (parser:make-node-body
                                                          :nodes nil
                                                          :last-node (reduce
                                                                      (lambda (acc cfield)
                                                                        (parser:make-node-application
                                                                         :location location
                                                                         :rator (parser:make-node-variable
                                                                                 :location location
                                                                                 :name 'coalton/hash:combine-hashes)
                                                                         :rands (list
                                                                                 (parser:make-node-application
                                                                                  :location location
                                                                                  :rator (parser:make-node-variable
                                                                                          :location location
                                                                                          :name 'classes:hash)
                                                                                  :rands (list
                                                                                          (parser:make-node-variable
                                                                                           :location location
                                                                                           :name cfield)))
                                                                                 acc)))
                                                                      cfields
                                                                      :initial-value (parser:make-node-lisp
                                                                                      :location location
                                                                                      :options '(:clonable t :flushable t)
                                                                                      :output-types (list (parser:make-tycon
                                                                                                           :location location
                                                                                                           :name 'classes:hash))
                                                                                      :vars '()
                                                                                      :var-names '()
                                                                                      :body (list
                                                                                             (hash-symbols
                                                                                              (parser:identifier-src-name 
                                                                                               (parser:type-definition-name def))
                                                                                              (parser:identifier-src-name
                                                                                               (parser:type-definition-ctor-name ctor)))))))))))
      :location location
      :inline nil))))

(defmethod tc:derive-methods ((class (eql 'classes:Default)) def env)
  "Deriver implementation for class `Default'.
Requires field to only have a single constructor."
  (unless (= 1 (length (parser:type-definition-ctors def)))
    (let ((type-name (parser:identifier-src-name (parser:type-definition-name def))))
      (tc:tc-error (format nil "Cannot derive class ~A for type ~A."
                           (symbol-name class)
                           (symbol-name type-name))
                   (source:note (parser:type-definition-derive def)
                                "Class ~A can only be derived for types with a single constructor."
                                class)
                   (source:note def
                                "when deriving class ~A for type ~A."
                                class
                                type-name))))

  (let* ((location (source:location (parser:type-definition-derive def)))
         (ctor (first (parser:type-definition-ctors def)))
         (field-count (length (parser:type-definition-ctor-field-types ctor))))
    (list
     (parser:make-instance-method-definition
      :name (parser:make-node-variable
             :location location
             :name 'classes:default)
      :params nil
      :function-syntax-p t
      :body (parser:make-node-body
             :nodes nil
             :last-node
             (if (zerop field-count)
                 (parser:make-node-variable
                  :location location
                  :name (parser:identifier-src-name (parser:type-definition-ctor-name ctor)))
                 (parser:make-node-application
                  :location location
                  :rator (parser:make-node-variable
                          :location location
                          :name (parser:identifier-src-name (parser:type-definition-ctor-name ctor)))
                  :rands (loop :repeat field-count
                               :collect (parser:make-node-application
                                         :location location
                                         :rator (parser:make-node-variable
                                                 :location location
                                                 :name 'classes:default)
                                         :rands '())))))
      :location location
      :inline nil))))

(defmethod tc:derive-methods ((class (eql 'show:Show)) def env)
  "Deriver implementation for class `Show'."
  (let ((location (source:location def)))
    (list
     (parser:make-instance-method-definition
      :name (parser:make-node-variable
             :location location
             :name 'show:show-to)
      :params (list
               (parser:make-pattern-var
                :location location
                :name 'f
                :orig-name 'f)
               (parser:make-pattern-var
                :location location
                :name 'x
                :orig-name 'x))
      :function-syntax-p t
      :body (parser:make-node-body
             :nodes nil
             :last-node (parser:make-node-match
                         :location location
                         :expr (parser:make-node-variable
                                :location location
                                :name 'x)
                         :branches (loop
                                     :for ctor :in (parser:type-definition-ctors def)
                                     :for cname := (parser:identifier-src-name (parser:type-definition-ctor-name ctor))
                                     :for cname-str := (parser:identifier-src-source-name (parser:type-definition-ctor-name ctor))
                                     :for cfields := (mapcar (lambda (_)
                                                               (declare (ignore _))
                                                               (gensym "ctor-field"))
                                                             (parser:type-definition-ctor-field-types ctor))
                                     :collect
                                     (parser:make-node-match-branch
                                      :location location
                                      :pattern (parser:make-pattern-constructor
                                                :location location
                                                :name cname
                                                :patterns (loop :for cfield :in cfields
                                                                :collect (parser:make-pattern-var
                                                                          :location location
                                                                          :name cfield
                                                                          :orig-name cfield)))
                                      :body (if (zerop (length cfields))
                                                (parser:make-node-body
                                                 :nodes nil
                                                 :last-node (parser:make-node-application
                                                             :location location
                                                             :rator (parser:make-node-variable
                                                                     :location location
                                                                     :name 'f)
                                                             :rands (list
                                                                     (parser:make-node-literal
                                                                      :location location
                                                                      :value (or cname-str
                                                                                 (string cname))))))
                                                 (parser:make-node-body
                                                 :nodes (list*
                                                         (parser:make-node-application
                                                             :location location
                                                             :rator (parser:make-node-variable
                                                                     :location location
                                                                     :name 'f)
                                                             :rands (list
                                                                     (parser:make-node-literal
                                                                      :location location
                                                                      :value "(")))
                                                         ;; print head
                                                         (parser:make-node-application
                                                          :location location
                                                          :rator (parser:make-node-variable
                                                                  :location location
                                                                  :name 'f)
                                                          :rands (list
                                                                  (parser:make-node-literal
                                                                   :location location
                                                                   :value (or cname-str
                                                                              (string cname)))))
                                                         ;; print arguments
                                                         (loop :for cfield :in cfields
                                                               :collect (parser:make-node-application
                                                                         :location location
                                                                         :rator (parser:make-node-variable
                                                                                 :location location
                                                                                 :name 'f)
                                                                         :rands (list
                                                                                 (parser:make-node-literal
                                                                                  :location location
                                                                                  :value " ")))
                                                               :collect (parser:make-node-application
                                                                         :location location
                                                                         :rator (parser:make-node-variable
                                                                                 :location location
                                                                                 :name 'show:show-to)
                                                                         :rands (list
                                                                                 (parser:make-node-variable
                                                                                  :location location
                                                                                  :name 'f)
                                                                                 (parser:make-node-variable
                                                                                  :location location
                                                                                  :name cfield)))))
                                                 :last-node (parser:make-node-application
                                                             :location location
                                                             :rator (parser:make-node-variable
                                                                     :location location
                                                                     :name 'f)
                                                             :rands (list
                                                                     (parser:make-node-literal
                                                                      :location location
                                                                      :value ")")))))))))
      :location location
      :inline nil))))
