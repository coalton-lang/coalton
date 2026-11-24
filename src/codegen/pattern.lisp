(defpackage #:coalton-impl/codegen/pattern
  (:use
   #:cl)
  (:local-nicknames
   (#:pe #:coalton-impl/analysis/pattern-exhaustiveness)
   (#:util #:coalton-impl/util)
   (#:tc #:coalton-impl/typechecker))
  (:export
   #:pattern                            ; STRUCT
   #:pattern-type                       ; ACCESSOR
   #:pattern-test-order                 ; ACCESSOR
   #:pattern-list                       ; TYPE
   #:pattern-var                        ; STRUCT
   #:make-pattern-var                   ; ACCESSOR
   #:pattern-var-name                   ; ACCESSOR
   #:pattern-var-p                      ; FUNCTION
   #:pattern-binding                    ; STRUCT
   #:pattern-binding-var                ; ACCESSOR
   #:pattern-binding-pattern            ; ACCESSOR
   #:make-pattern-binding               ; CONSTRUCTOR
   #:pattern-binding-p                  ; FUNCTION
   #:unwrap-pattern-binding             ; FUNCTION
   #:pattern-literal                    ; STRUCT
   #:make-pattern-literal               ; CONSTRUCTOR
   #:pattern-literal-value              ; ACCESSOR
   #:pattern-literal-test               ; ACCESSOR
   #:pattern-literal-p                  ; FUNCTION
   #:pattern-wildcard                   ; STRUCT
   #:make-pattern-wildcard              ; ACCESSOR
   #:pattern-wildcard-p                 ; FUNCTION
   #:pattern-constructor                ; STRUCT
   #:make-pattern-constructor           ; CONSTRUCTOR
   #:pattern-constructor-name           ; ACCESSOR
   #:pattern-constructor-patterns       ; ACCESSOR
   #:pattern-constructor-openings       ; ACCESSOR
   #:pattern-constructor-p              ; FUNCTION
   #:pattern-variables                  ; FUNCTION
   #:pattern-has-user-test-p            ; FUNCTION
   #:patterns-exhaustive-p              ; FUNCTION
   #:map-pattern                       ; FUNCTION
   ))

(in-package #:coalton-impl/codegen/pattern)

(defstruct (pattern
            (:constructor nil)
            (:copier nil))
  (type (util:required 'type) :type tc:ty :read-only t)
  ;; Source order after moving the witnesses an observable comparison
  ;; needs. Specializing a copy of the pattern must preserve this order.
  (test-order nil :type (or null fixnum) :read-only t))

(defmethod make-load-form ((self pattern) &optional env)
  (make-load-form-saving-slots self :environment env))

(util:define-list-type pattern-list pattern-p)

(defstruct (pattern-var
            (:include pattern)
            (:copier nil))
  (name (util:required 'name) :type symbol :read-only t))

(defstruct (pattern-binding
            (:include pattern)
            (:copier nil))
  (var     (util:required 'var)     :type pattern-var :read-only t)
  (pattern (util:required 'pattern) :type pattern     :read-only t))

(defun unwrap-pattern-binding (pattern)
  "Return the pattern inside any outer `pattern-binding` wrappers."
  (declare (type pattern pattern)
           (values pattern &optional))
  (loop :while (pattern-binding-p pattern)
        :do (setf pattern (pattern-binding-pattern pattern))
        :finally (return pattern)))

(defstruct (pattern-literal
            (:include pattern)
            (:copier nil))
  (value (util:required 'value) :type util:literal-value :read-only t)
  ;; A unary codegen AST function returning Boolean, or NIL for static literals.
  ;; AST nodes are defined after patterns, so this slot cannot name NODE here.
  (test nil :read-only t))

(defstruct (pattern-wildcard
            (:include pattern)
            (:copier nil)))

(defstruct (pattern-constructor
            (:include pattern)
            (:copier nil))
  (name     (util:required 'name)     :type symbol       :read-only t)
  (patterns (util:required 'patterns) :type pattern-list :read-only t)
  (openings nil :type list :read-only t))

(defun pattern-variables (pattern)
  (delete-duplicates (pattern-variables-generic% pattern) :test #'eq))

(defun pattern-has-user-test-p (pat)
  "Does matching PAT potentially call a user-defined comparison?"
  (etypecase pat
    (pattern-literal (pattern-literal-test pat))
    (pattern-constructor (some #'pattern-has-user-test-p (pattern-constructor-patterns pat)))
    (pattern-binding (pattern-has-user-test-p (pattern-binding-pattern pat)))
    ((or pattern-wildcard pattern-var) nil)))

(defgeneric pattern-variables-generic% (pattern)
  (:method ((pattern pattern-var))
    (declare (values util:symbol-list))

    (list (pattern-var-name pattern)))

  (:method ((pattern pattern-literal))
    (declare (values util:symbol-list))

    nil)

  (:method ((pattern pattern-wildcard))
    (declare (values util:symbol-list))

    nil)

  (:method ((pattern pattern-binding))
    (declare (values util:symbol-list))
    
    (append (pattern-variables-generic% (pattern-binding-var pattern))
            (pattern-variables-generic% (pattern-binding-pattern pattern))))

  (:method ((pattern pattern-constructor))
    (declare (values util:symbol-list))

    (mapcan #'pattern-variables-generic% (pattern-constructor-patterns pattern))))

;;;
;;; Methods
;;;

(defun map-pattern (pattern &key (type-function #'identity) (test-function #'identity)
                                 (order-function #'pattern-test-order) (binder-function #'identity)
                                 (name-function #'identity))
  "Copy PATTERN, mapping types, constructor openings, bound names, literal tests and their order."
  (labels ((walk (pat)
             (let ((type (funcall type-function (pattern-type pat))))
               (etypecase pat
                 (pattern-var (make-pattern-var :type type :name (funcall name-function (pattern-var-name pat))))
                 (pattern-wildcard (make-pattern-wildcard :type type))
                 (pattern-literal
                  (make-pattern-literal :type type :value (pattern-literal-value pat)
                                        :test-order (funcall order-function pat)
                                        :test (and (pattern-literal-test pat)
                                                   (funcall test-function (pattern-literal-test pat)))))
                 (pattern-binding
                  (make-pattern-binding :type type :var (walk (pattern-binding-var pat))
                                        :pattern (walk (pattern-binding-pattern pat))))
                 (pattern-constructor
                  (make-pattern-constructor :type type :name (pattern-constructor-name pat)
                                            :test-order (funcall order-function pat)
                                            :openings (loop :for (index . var) :in (pattern-constructor-openings pat)
                                                            :collect (cons index (funcall binder-function var)))
                                            :patterns (mapcar #'walk (pattern-constructor-patterns pat))))))))
    (walk pattern)))

(defmethod tc:apply-substitution (subs (pattern pattern-var))
  (declare (type tc:substitution-list subs)
           (values pattern-var &optional))
  (make-pattern-var
   :type (tc:apply-substitution subs (pattern-type pattern))
   :name (pattern-var-name pattern)))

(defmethod tc:apply-substitution (subs (pattern pattern-literal))
  (declare (type tc:substitution-list subs)
           (values pattern-literal &optional))
  (make-pattern-literal
   :type (tc:apply-substitution subs (pattern-type pattern))
   :value (pattern-literal-value pattern)
   :test-order (pattern-test-order pattern)
   :test (and (pattern-literal-test pattern)
              (tc:apply-substitution subs (pattern-literal-test pattern)))))

(defmethod tc:apply-substitution (subs (pattern pattern-wildcard))
  (declare (type tc:substitution-list subs)
           (values pattern-wildcard &optional))
  (make-pattern-wildcard
   :type (tc:apply-substitution subs (pattern-type pattern))))

(defmethod tc:apply-substitution (subs (pattern pattern-binding))
  (declare (type tc:substitution-list subs)
           (values pattern-binding &optional))
  (make-pattern-binding
   :type (tc:apply-substitution subs (pattern-type pattern))
   :var (tc:apply-substitution subs (pattern-binding-var pattern))
   :pattern (tc:apply-substitution subs (pattern-binding-pattern pattern))))

(defmethod tc:apply-substitution (subs (pattern pattern-constructor))
  (declare (type tc:substitution-list subs)
           (values pattern-constructor &optional))
  (make-pattern-constructor
   :type (tc:apply-substitution subs (pattern-type pattern))
   :name (pattern-constructor-name pattern)
   :openings (pattern-constructor-openings pattern)
   :test-order (pattern-test-order pattern)
   :patterns (tc:apply-substitution subs (pattern-constructor-patterns pattern))))

(defmethod tc:type-variables ((pattern pattern-var))
  (tc:type-variables (pattern-type pattern)))

(defmethod tc:type-variables ((pattern pattern-binding))
  (remove-duplicates (append (tc:type-variables (pattern-binding-var pattern))
                             (tc:type-variables (pattern-binding-pattern pattern)))))

(defmethod tc:type-variables ((pattern pattern-literal))
  (append (tc:type-variables (pattern-type pattern))
          (and (pattern-literal-test pattern)
               (tc:type-variables (pattern-literal-test pattern)))))

(defmethod tc:type-variables ((pattern pattern-wildcard))
  (tc:type-variables (pattern-type pattern)))

(defmethod tc:type-variables ((pattern pattern-constructor))
  (union (mapcar #'cdr (pattern-constructor-openings pattern))
         (alexandria:mappend #'tc:type-variables (cons (pattern-type pattern)
                                                       (pattern-constructor-patterns pattern)))
         :test #'tc:ty=))

(defun codegen-pattern->typechecker-pattern (pattern env)
  "Convert codegen PATTERN into a typechecker pattern."
  (declare (type pattern pattern)
           (type tc:environment env)
           (values tc:pattern &optional))
  (labels ((qualify (type)
             (declare (type tc:ty type)
                      (values tc:qualified-ty &optional))
             (tc:qualify nil type))
           (convert (pattern)
             (declare (type pattern pattern)
                      (values tc:pattern &optional))
             (etypecase pattern
               (pattern-var
                (tc:make-pattern-var
                 :type (qualify (pattern-type pattern))
                 :name (pattern-var-name pattern)
                 ;; Codegen patterns do not preserve original source names.
                 :orig-name (pattern-var-name pattern)))
               (pattern-binding
                (tc:make-pattern-binding
                 :type (qualify (pattern-type pattern))
                 :var (convert (pattern-binding-var pattern))
                 :pattern (convert (pattern-binding-pattern pattern))))
               (pattern-literal
                (tc:make-pattern-literal
                 :type (qualify (pattern-type pattern))
                 :value (pattern-literal-value pattern)))
               (pattern-wildcard
                (tc:make-pattern-wildcard
                 :type (qualify (pattern-type pattern))))
               (pattern-constructor
                (let* ((ctor (tc:lookup-constructor env (pattern-constructor-name pattern)))
                       (arity (tc:constructor-entry-arity ctor))
                       (children (pattern-constructor-patterns pattern))
                       (visible (nthcdr (- (length children) arity) children)))
                  (tc:make-pattern-constructor
                   :type (qualify (pattern-type pattern))
                   :name (pattern-constructor-name pattern)
                   :patterns (mapcar #'convert visible)))))))
    (convert pattern)))

(defun patterns-exhaustive-p (patterns type env)
  "Does the LIST, PATTERNS, cover every case of TYPE?"
  (declare (type pattern-list patterns)
           (type tc:ty type)
           (type tc:environment env)
           (values boolean &optional))
  (pe:exhaustive-patterns-p
   (mapcar #'pe:collapse-binding-patterns
           (mapcar (lambda (p) (codegen-pattern->typechecker-pattern p env)) patterns))
   env
   type))
