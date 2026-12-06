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
   #:translate-toplevel
   #:physical-callable-type)
  (:local-nicknames
   (#:util #:coalton-impl/util)
   (#:tc #:coalton-impl/typechecker))
  (:export
   #:translate-instance                   ; FUNCTION
   ))

(in-package #:coalton-impl/codegen/translate-instance)

(defun translate-qualified-method-value (qual-sym qual-type visible-type dict-nodes)
  (declare (type symbol qual-sym)
           (type tc:ty qual-type visible-type)
           (type list dict-nodes)
           (values node &optional))
  (let ((rator (make-node-global-variable
                :type qual-type
                :value qual-sym)))
    (if (tc:function-type-p visible-type)
        (bind-hidden-function-arguments
         rator
         (physical-callable-type visible-type)
         dict-nodes)
        (make-node-application
         :type visible-type
         :properties '()
         :rator rator
         :rands dict-nodes
         :keyword-rands nil))))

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

         ;; These will be methods with the dict arguments
         (method-definitions
           (loop :for method :in (tc:ty-class-unqualified-methods class)
                 :for method-name := (tc:ty-class-method-name method)
                 :for binding := (gethash method-name (tc:toplevel-define-instance-methods instance))
                 :for codegen-sym :in method-codegen-syms
                 :collect (cons codegen-sym (translate-toplevel binding env method-name))))

         ;; These will be methods without the dict arguments
         (unqualified-method-definitions
           (loop :for method :in (tc:ty-class-unqualified-methods class)
                 :for method-name := (tc:ty-class-method-name method)
                 :for binding := (gethash method-name (tc:toplevel-define-instance-methods instance))
                 :collect (multiple-value-bind (method-type method-context)
                              (split-method-context (tc:binding-type binding) ctx)
                            (translate-toplevel (tc:attach-explicit-binding-type binding method-type)
                                                env method-name :extra-context method-context))))

         (method-ty (mapcar #'node-type unqualified-method-definitions))

         (superclass-ty
           (loop :for pred :in superclass-preds
                 :collect (pred-type pred env)))

         (superclass-dict-nodes
           (loop :for pred :in superclass-preds
                 :collect (resolve-dict pred ctx env)))

         (method-arg-nodes
           (cond
             ((null ctx)
              (loop :for sym :in method-codegen-syms
                    :for ty :in method-ty
                    :collect (make-node-global-variable
                              :type ty
                              :value sym)))
             (t
              (loop :for qual-sym :in method-codegen-syms
                    :for unqual-type :in method-ty
                    :for qual-method :in (mapcar #'cdr method-definitions)
                    :for qual-type := (node-type qual-method)
                    :collect (translate-qualified-method-value
                              qual-sym
                              qual-type
                              unqual-type
                              ctx-nodes)))))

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
           (if (and (endp unqualified-method-definitions) (endp superclass-preds))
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
           (acons
            (tc:ty-class-instance-codegen-sym instance-entry)
            dict-node
            method-definitions)))

    (loop :for (name . node) :in bindings
          :do (handler-case
                  (typecheck-node node env)
                (tc:coalton-internal-type-error (e)
                  (error e))))

    bindings))
