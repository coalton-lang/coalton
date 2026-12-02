(defpackage #:coalton-impl/codegen/ast-substitutions
  (:use
   #:cl
   #:coalton-impl/codegen/ast)
  (:import-from
   #:coalton-impl/codegen/traverse
   #:action
   #:*traverse*
   #:make-binding-list-actions
   #:traverse)
  (:local-nicknames
   (#:parser #:coalton-impl/parser)
   (#:util #:coalton-impl/util)
   (#:tc #:coalton-impl/typechecker))
  (:export
   #:ast-substitution
   #:make-ast-substitution
   #:ast-substitution-from
   #:ast-substitution-to
   #:ast-substitution-list
   #:apply-ast-substitution))

(in-package #:coalton-impl/codegen/ast-substitutions)

(defstruct ast-substitution
  (from (util:required 'from) :type parser:identifier :read-only t)
  (to   (util:required 'to)   :type node              :read-only t)
  ;; A new name for the same binding, not a value with a new type.
  (renaming-p nil             :type boolean           :read-only t))

(util:define-list-type ast-substitution-list ast-substitution-p)

(defun apply-ast-substitution (subs node &optional rename-bound-variables)
  "Substitute free lexical references in NODE. When copying code into a new
scope, give every copied lexical binder its own identity. Renaming a reference
preserves its use-site type, including instantiations of polymorphic locals."
  (declare (type ast-substitution-list subs)
           (type node node)
           (type boolean rename-bound-variables)
           (values node &optional))
  (labels ((fresh (name)
             (if rename-bound-variables (gensym (symbol-name name)) name))
           (extend (names scope)
             (loop :with keywords := (cdr (assoc :keyword-binders scope))
                   :for name :in names
                   :for new := (if (util:dynamic-variable-name-p name) name (fresh name))
                   :for param := (assoc name keywords)
                   :do (push (cons name new) scope)
                       (when (and param (null (cdr param))) (setf (cdr param) new))
                   :finally (return scope)))
           (bound-name (name scope)
             (or (cdr (assoc name scope)) name))
           (replacement (name scope &optional use-type)
             (unless (assoc name scope)
               (alexandria:when-let ((sub (find name subs :key #'ast-substitution-from)))
                 (let ((to (ast-substitution-to sub)))
                   (if (and use-type
                            (or (ast-substitution-renaming-p sub)
                                (and (node-local-variable-p to) (typep (node-type to) 'tc:forall-ty))))
                       (copy-node to use-type)
                       to)))))
           (reference-name (name scope)
             (let ((to (replacement name scope)))
               (cond
                 ((null to) (bound-name name scope))
                 ((node-local-variable-p to) (node-variable-value to))
                 (t (util:coalton-bug "Expected a lexical name when substituting ~S, not ~S" name to)))))
           (call-props (call scope)
             (let* ((props (node-properties call))
                    (token (getf props :keyword-worker))
                    (new (and token (bound-name token scope))))
               (cond
                 ((eq new token) props)
                 (t (let ((props (copy-list props)))
                      (setf (getf props :keyword-worker) new)
                      props))))))
    (traverse
     node
     (append
      (list
       (action (:after node-local-variable var scope)
         (let* ((name (node-variable-value var))
                (to (replacement name scope (node-type var))))
           (cond
             (to to)
             ((not (eq name (bound-name name scope)))
              (make-node-local-variable :type (node-type var) :value (bound-name name scope))))))
       (action (:after node-setq form scope)
         (make-node-setq :type (node-type form) :name (reference-name (node-setq-name form) scope)
                         :expr (node-setq-expr form)))
       (action (:after node-lisp form scope)
         (let ((bindings nil))
           (let* ((vars
                    (loop :for (lisp-name . name) :in (node-lisp-vars form)
                          :for to := (replacement name scope)
                          :collect (cons lisp-name
                                         (cond
                                           ((null to) (bound-name name scope))
                                           ((node-local-variable-p to) (node-variable-value to))
                                           (t (let ((var (gensym (symbol-name name))))
                                                (push (cons var to) bindings)
                                                var))))))
                  (body (make-node-lisp :type (node-type form) :options (node-lisp-options form)
                                        :vars vars :form (node-lisp-form form))))
             (if bindings (make-node-let :type (node-type form) :bindings bindings :subexpr body) body))))
       (action (:after node-application call scope)
         (let ((props (call-props call scope)))
           (unless (eq props (node-properties call))
             (make-node-application :type (node-type call) :rator (node-application-rator call)
                                    :rands (node-rands call) :keyword-rands (node-keyword-rands call)
                                    :properties props))))
       (action (:after node-direct-application call scope)
         (let ((to (replacement (node-rator-name call) scope (node-rator-type call)))
               (props (call-props call scope)))
           (cond
             (to
              (make-node-application :type (node-type call) :properties props :rator to
                                     :rands (node-rands call) :keyword-rands (node-keyword-rands call)))
             (t
              (make-node-direct-application
               :type (node-type call) :properties props :rator-type (node-rator-type call)
               :rator (bound-name (node-rator-name call) scope) :rands (node-rands call)
               :keyword-rands (node-keyword-rands call))))))
       (action (:after node-locally form scope)
         (make-node-locally
          :type (node-type form) :type-check (node-locally-type-check form)
          :noinline-functions (mapcar (lambda (name) (bound-name name scope)) (node-locally-noinline-functions form))
          :subexpr (node-locally-subexpr form)))
       (action (:traverse node-abstraction fn scope)
         (let* ((params (node-abstraction-keyword-params fn))
                ;; NAME describes a later binding, not a lambda-list variable.
                ;; Record that binder's fresh identity when entering its scope.
                (keywords (loop :for p :in params :for name := (keyword-param-name p)
                                :when name :collect (list name)))
                (scope (extend (append (node-abstraction-vars fn)
                                       (loop :for p :in params
                                             :append (list (keyword-param-var p) (keyword-param-supplied-p-var p))))
                               (acons :keyword-binders keywords scope)))
                (body (funcall *traverse* (node-abstraction-subexpr fn) scope)))
           (make-node-abstraction
            :type (node-type fn)
            :vars (mapcar (lambda (name) (bound-name name scope)) (node-abstraction-vars fn))
            :keyword-params (loop :for p :in params
                                  :collect (make-keyword-param
                                            :keyword (keyword-param-keyword p)
                                            :name (when (keyword-param-name p)
                                                    (or (cdr (assoc (keyword-param-name p) keywords))
                                                        (fresh (keyword-param-name p))))
                                            :var (bound-name (keyword-param-var p) scope)
                                            :supplied-p-var (bound-name (keyword-param-supplied-p-var p) scope)))
            :subexpr body)))
       (action (:traverse node-block block scope)
         (let* ((name (node-block-name block)) (new (fresh name))
                (blocks (acons name new (cdr (assoc :blocks scope)))))
           (make-node-block :name new :type (node-type block)
                            :body (funcall *traverse* (node-block-body block) (acons :blocks blocks scope)))))
       (action (:after node-return-from form scope)
         (make-node-return-from :type (node-type form)
                                :name (bound-name (node-return-from-name form) (cdr (assoc :blocks scope)))
                                :expr (node-return-from-expr form))))
      (make-binding-list-actions #'extend nil #'bound-name))
     nil)))
