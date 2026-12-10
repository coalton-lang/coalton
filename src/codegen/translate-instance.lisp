(defpackage #:coalton-impl/codegen/translate-instance
  (:use
   #:cl
   #:coalton-impl/codegen/ast
   #:coalton-impl/codegen/resolve-instance)
  (:import-from
   #:coalton-impl/codegen/typecheck-node
   #:typecheck-node)
  (:import-from
   #:coalton-impl/codegen/resolve-instance
   #:pred-type
   #:resolve-dict)
  (:import-from
   #:coalton-impl/codegen/translate-expression
   #:bind-hidden-function-arguments
   #:make-keyword-forwarders
   #:keyword-forwarding-properties
   #:prepend-codegen-hidden-input-types
   #:translate-toplevel
   #:physical-callable-type)
  (:local-nicknames
   (#:util #:coalton-impl/util)
   (#:lazy-field #:coalton-impl/runtime/lazy-field)
   (#:tc #:coalton-impl/typechecker))
  (:export
   #:translate-instance                   ; FUNCTION
   ))

(in-package #:coalton-impl/codegen/translate-instance)

(defun declared-value-method-p (method)
  "Whether the class declares METHOD with a type that is not a function.

Its field takes only the method's own dictionaries and returns the value, even
when that value is a function in a particular instance."
  (declare (type tc:ty-class-method method)
           (values boolean &optional))
  (not (tc:function-type-p
        (tc:qualified-ty-type (tc:fresh-inst (tc:ty-class-method-type method))))))

(defun constant-node-p (node env)
  "Whether evaluating NODE only reads global values and constructs data."
  (declare (type node node)
           (type tc:environment env)
           (values boolean &optional))
  (flet ((constructor-p (name)
           (not (null (tc:lookup-constructor env name :no-error t))))
         (constant-p (rand)
           (constant-node-p rand env)))
    (typecase node
      ((or node-literal node-global-variable)
       t)
      (node-application
       (let ((rator (node-application-rator node)))
         (and (node-global-variable-p rator)
              (constructor-p (node-variable-value rator))
              (null (node-application-keyword-rands node))
              (every #'constant-p (node-application-rands node)))))
      (node-direct-application
       (and (constructor-p (node-direct-application-rator node))
            (null (node-direct-application-keyword-rands node))
            (every #'constant-p (node-direct-application-rands node))))
      (t
       nil))))

(defun adapt-field-to-declaration (field method method-type env)
  "Return FIELD, a function of METHOD-TYPE's dictionaries and arguments, in the
form that the class method reads.

A method declared as a value takes its own dictionaries and returns its value,
which in this instance is a function of the remaining arguments."
  (declare (type node field)
           (type tc:ty-class-method method)
           (type tc:qualified-ty method-type)
           (type tc:environment env)
           (values node &optional))
  (let ((dict-types (loop :for pred :in (tc:qualified-ty-predicates method-type)
                          :collect (pred-type pred env)))
        (type (tc:qualified-ty-type method-type)))
    (if (and dict-types
             (tc:function-type-p type)
             (declared-value-method-p method))
        (let ((vars (loop :for nil :in dict-types :collect (gensym "DICT-"))))
          (make-node-abstraction
           :type (tc:make-function-type* dict-types type)
           :vars vars
           :subexpr (bind-hidden-function-arguments
                     field
                     type
                     (loop :for var :in vars
                           :for ty :in dict-types
                           :collect (make-node-local-variable :type ty :value var)))))
        field)))

(defun lazy-field-node (initializer context-vars cache)
  "Return a node for a field computed when used by calling INITIALIZER on the
dictionary and CONTEXT-VARS. Unless CACHE is false, its first value is reused.

INITIALIZER is a separate function, so optimizing the dictionary constructor
cannot move the work back into the constructor."
  (declare (type symbol initializer)
           (type list context-vars)
           (type boolean cache)
           (values node &optional))
  (let ((function (gensym "INITIALIZER-"))
        (self (gensym "SELF-"))
        (context (loop :for nil :in context-vars :collect (gensym "CONTEXT-"))))
    ;; Until a class method reads it, the field holds a lazy field rather
    ;; than a value of the method's type.
    (make-node-lisp
     :type (tc:make-variable)
     :options '(:clonable t :flushable t)
     :vars (cons (cons function initializer) (mapcar #'cons context context-vars))
     :form `((lazy-field:make-lazy-field
              (lambda (,self)
                (funcall ,function ,self ,@context))
              ,@(unless cache '(:cache nil)))))))

(defun method-forwarder (method method-type instance-name dict-type ctx-ty env)
  "Return a function of the context dictionaries, METHOD-TYPE's dictionaries,
and its arguments that applies METHOD through a dictionary built for that
context.

A caller compiled while METHOD was written as a function calls the method's
function directly, so it observes a redefinition through this function."
  (declare (type tc:ty-class-method method)
           (type tc:qualified-ty method-type)
           (type symbol instance-name)
           (type tc:ty dict-type)
           (type tc:ty-list ctx-ty)
           (type tc:environment env)
           (values node &optional))
  (let* ((method-dict-types (loop :for pred :in (tc:qualified-ty-predicates method-type)
                                  :collect (pred-type pred env)))
         (type (tc:qualified-ty-type method-type))
         (arg-types (when (tc:function-type-p type) (tc:function-type-arguments type)))
         (ctx-vars (loop :for nil :in ctx-ty :collect (gensym "CONTEXT-")))
         (dict-vars (loop :for nil :in method-dict-types :collect (gensym "DICT-")))
         (arg-vars (loop :for nil :in arg-types :collect (gensym "ARG-"))))
    (flet ((nodes (vars types)
             (loop :for var :in vars
                   :for ty :in types
                   :collect (make-node-local-variable :type ty :value var)))
           (method-var (type)
             (make-node-global-variable :type type :value (tc:ty-class-method-name method))))
      (multiple-value-bind (keyword-params keyword-rands)
          (if (typep type 'tc:function-ty)
              (make-keyword-forwarders type)
              (values nil nil))
        (let* ((dicts (cons (make-node-application
                             :type dict-type
                             :properties '()
                             :rator (make-node-global-variable
                                     :type (tc:make-function-type* ctx-ty dict-type)
                                     :value instance-name)
                             :rands (nodes ctx-vars ctx-ty))
                            (nodes dict-vars method-dict-types)))
               (dict-types (cons dict-type method-dict-types))
               (body
                 (cond
                   ((not (tc:function-type-p type))
                    (make-node-application
                     :type type
                     :properties '()
                     :rator (method-var (tc:make-function-type* dict-types type))
                     :rands dicts))
                   ;; A method declared as a value returns the function to apply.
                   ((declared-value-method-p method)
                    (make-node-application
                     :type (tc:function-return-type type)
                     :properties (keyword-forwarding-properties keyword-rands)
                     :rator (make-node-application
                             :type type
                             :properties '()
                             :rator (method-var (tc:make-function-type* dict-types type))
                             :rands dicts)
                     :rands (nodes arg-vars arg-types)
                     :keyword-rands keyword-rands))
                   (t
                    (make-node-application
                     :type (tc:function-return-type type)
                     :properties (keyword-forwarding-properties keyword-rands)
                     :rator (method-var (prepend-codegen-hidden-input-types dict-types type))
                     :rands (append dicts (nodes arg-vars arg-types))
                     :keyword-rands keyword-rands)))))
          (make-node-abstraction
           :type (prepend-codegen-hidden-input-types (append ctx-ty method-dict-types) type)
           :vars (append ctx-vars dict-vars arg-vars)
           :keyword-params keyword-params
           :subexpr body))))))
(defun split-method-context (qual-ty context)
  (declare (type tc:qualified-ty qual-ty)
           (type pred-context context)
           (values tc:qualified-ty pred-context &optional))
  (let ((preds (tc:qualified-ty-predicates qual-ty)))
    (unless (<= (length context) (length preds))
      (util:coalton-bug "Cannot strip ~S from qualified type ~S"
                        context
                        qual-ty))
    (loop :for (expected . var) :in context
          :for actual :in preds
          :unless (tc:type-predicate= actual expected)
            :do (util:coalton-bug
                 "Expected instance context predicate ~S at the front of ~S"
                 expected
                 qual-ty)
          ;; The instance supplies the value; the method's typed occurrence
          ;; names the private fields opened while checking its body.
          :collect (cons actual var) :into method-context
          :finally (return (values (tc:qualify (nthcdr (length context) preds) (tc:qualified-ty-type qual-ty))
                                   method-context)))))

(defun translate-instance (instance env)
  (declare (type tc:toplevel-define-instance instance)
           (type tc:environment env))

  (let* ((pred (tc:toplevel-define-instance-pred instance))

         (instance-entry (tc:lookup-class-instance-by-head env pred))
         (instance-name (tc:ty-class-instance-codegen-sym instance-entry))

         (method-codegen-syms
           (tc:ty-class-instance-method-codegen-syms instance-entry))

         (class-name (tc:ty-predicate-class pred))

         (class (tc:lookup-class env class-name))

         ;; Build a context for the instance
         (ctx
           (loop :for pred :in (tc:toplevel-define-instance-context instance)
                 :collect (cons pred (gensym))))

         (ctx-ty
           (loop :for pred :in (tc:toplevel-define-instance-context instance)
                 :collect (pred-type pred env)))

         (ctx-nodes
           (loop :for (pred . ctx-var) :in ctx
                 :for ctx-ty := (pred-type pred env)
                 :collect (make-node-local-variable
                           :type ctx-ty
                           :value ctx-var)))

         (tc:*given-superclass-expansions* (tc:toplevel-define-instance-given-expansions instance))
         (superclass-preds (tc:toplevel-define-instance-superclasses instance))

         (dict-type (pred-type pred env))

         (recomputed-methods (tc:toplevel-define-instance-recomputed-methods instance))

         (method-definitions nil)
         (method-arg-nodes
           (loop :for method :in (tc:ty-class-unqualified-methods class)
                 :for method-name := (tc:ty-class-method-name method)
                 :for binding := (gethash method-name (tc:toplevel-define-instance-methods instance))
                 :for sym :in method-codegen-syms
                 :collect
                 (multiple-value-bind (method-type method-context)
                     (split-method-context (tc:binding-type binding) ctx)
                   (flet ((translate-field (context)
                            (translate-toplevel (tc:attach-explicit-binding-type binding method-type)
                                                env method-name :extra-context context))
                          (adapt (field)
                            (adapt-field-to-declaration field method method-type env)))
                     (cond
                       ((null ctx)
                        (let ((field (translate-field method-context)))
                          (push (cons sym field) method-definitions)
                          (adapt (make-node-global-variable :type (node-type field) :value sym))))

                       ((tc:lookup-method-inline env method-name instance-name :no-error t)
                        (let ((code (translate-toplevel binding env method-name))
                              (field-type (node-type (translate-field method-context))))
                          (push (cons sym code) method-definitions)
                          (adapt (bind-hidden-function-arguments
                                  (make-node-global-variable :type (node-type code) :value sym)
                                  (physical-callable-type field-type)
                                  ctx-nodes))))

                       (t
                        (push (cons sym (method-forwarder method method-type instance-name dict-type ctx-ty env))
                              method-definitions)
                        ;; The initializer reads this instance's methods from the
                        ;; dictionary it initializes.
                        (let* ((self (gensym "SELF-"))
                               (field (adapt (translate-field
                                              (append method-context (list (cons pred self)))))))
                          (if (constant-node-p field env)
                              field
                              (let ((initializer (util:mksym (symbol-package sym) "INITIALIZER/" sym)))
                                (push (cons initializer
                                            (make-node-abstraction
                                             :type (tc:make-function-type* (cons dict-type ctx-ty)
                                                                           (node-type field))
                                             :vars (cons self (mapcar #'cdr ctx))
                                             :subexpr field))
                                      method-definitions)
                                (lazy-field-node initializer (mapcar #'cdr ctx)
                                                 (not (member method-name recomputed-methods :test #'eq))))))))))))

         (method-ty (mapcar #'node-type method-arg-nodes))

         (superclass-ty
           (loop :for pred :in superclass-preds
                 :collect (pred-type pred env)))

         (superclass-dict-nodes
           (loop :for pred :in superclass-preds
                 :collect (resolve-dict pred ctx env)))

         ;; Initial node
         (var-node
           (make-node-global-variable
            :type (tc:merge-function-input-types
                   (append
                    superclass-ty
                    method-ty)
                   (pred-type pred env))
            :value (tc:ty-class-codegen-sym class)))

         ;; If the instance has methods then apply them
         (app-node
           (if (and (endp method-arg-nodes) (endp superclass-preds))
               var-node
               (make-node-application
                :type (pred-type pred env)
                :properties '()
                :rator var-node
                :rands (append superclass-dict-nodes method-arg-nodes))))

         (dict-node
           (if ctx
               (make-node-abstraction
                :type (tc:make-function-type*
                       ctx-ty
                       (node-type app-node))
                :vars (mapcar #'cdr ctx)
                :subexpr app-node)
               app-node))

         (bindings
           (acons instance-name dict-node (nreverse method-definitions))))

    (loop :for (name . node) :in bindings
          :do (handler-case
                  (typecheck-node node env)
                (tc:coalton-internal-type-error (e)
                  (error e))))

    bindings))
