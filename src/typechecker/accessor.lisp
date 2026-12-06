(defpackage #:coalton-impl/typechecker/accessor
  (:use
   #:cl
   #:coalton-impl/typechecker/base)
  (:local-nicknames
   (#:source #:coalton-impl/source)
   (#:settings #:coalton-impl/settings)
   (#:tc #:coalton-impl/typechecker/stage-1)
   (#:type-string #:coalton-impl/typechecker/type-string)
   (#:util #:coalton-impl/util))
  (:export
   #:accessor                           ; STRUCT
   #:make-accessor                      ; CONSTRUCTOR
   #:accessor-from                      ; ACCESSOR
   #:accessor-to                        ; ACCESSOR
   #:accessor-field                     ; ACCESSOR
   #:accessor-list                      ; TYPE
   #:base-type                          ; FUNCTION
   #:solve-accessors                    ; FUNCTION
   ))

(in-package #:coalton-impl/typechecker/accessor)

(defstruct (accessor
            (:copier nil))
  (from   (util:required 'from)   :type tc:ty           :read-only t)
  (to     (util:required 'to)     :type tc:ty           :read-only t)
  (field  (util:required 'field)  :type string          :read-only t)
  (location (util:required 'location) :type source:location :read-only t))

(defmethod source:location ((self accessor))
  (accessor-location self))

(util:define-list-type accessor-list accessor-p)

(defun base-type (ty)
  (declare (type tc:ty ty)
           (values tc:ty &optional))
  (cond
    ((tc:tapp-p ty)
     (base-type (tc:tapp-from ty)))

    (t
     ty)))

(defun solve-accessors (accessors env)
  (declare (type accessor-list accessors)
           (type tc:environment env))

  (let ((subs nil)
        (solved-accessors nil))

    (loop :with continue := t
          :while continue

          :for i :from 0

          :do (loop :for accessor :in accessors
                    :do (multiple-value-bind (matchp subs_)
                            (solve-accessor (tc:apply-substitution subs accessor) env)
                          (when matchp
                            (push accessor solved-accessors))
                          (setf subs (tc:compose-substitution-lists subs_ subs))))

          :if solved-accessors
            :do (setf accessors
                      (tc:apply-substitution
                       subs
                       (set-difference accessors solved-accessors :test #'eq)))
          :else
            :do (setf continue nil)

          :do (setf solved-accessors nil))

    (values accessors subs)))

(defun type-object-string (object env)
  (let ((settings:*coalton-print-unicode* nil))
    (type-string:type-to-string object env)))

(defun solve-accessor (accessor env)
  (declare (type accessor accessor)
           (type tc:environment env)
           (values boolean tc:substitution-list))

  (let ((ty (base-type (accessor-from accessor))))

    (when (tc:tyvar-p ty)
      (return-from solve-accessor (values nil nil)))

    (unless (tc:tycon-p ty)
      (tc-error "Invalid accessor"
                (tc-note accessor
                         "struct accessor cannot be applied to a value of type '~A'"
                         (type-object-string (accessor-from accessor) env))))

    (let* ((ty-name (tc:tycon-name ty))

           (type-entry (tc:lookup-type env ty-name))

           ;; Each field lookup instantiates the struct independently. Never
           ;; return substitutions for the environment's parameter variables.
           (fresh-subs
             (loop :for var :in (tc:type-entry-tyvars type-entry)
                   :collect (tc:make-substitution
                             :from var
                             :to (tc:make-variable :kind (tc:kind-of var)))))

           (struct-ty (tc:apply-type-argument-list
                       (tc:type-entry-type type-entry)
                       (tc:apply-substitution fresh-subs
                                              (tc:type-entry-tyvars type-entry))))

           (struct-entry (tc:lookup-struct env ty-name :no-error t)))

      (unless struct-entry
        (tc-error "Invalid accessor"
                  (tc-note accessor
                           "struct accessor cannot be applied to a value of type '~A'"
                           (type-object-string (accessor-from accessor) env))))

      (let ((subs (tc:match struct-ty (accessor-from accessor)))
            (field (tc:get-field struct-entry (accessor-field accessor) :no-error t)))

        (unless field
          (tc-error "Invalid accessor"
                    (tc-note accessor "struct '~S' does not have the field '~A'"
                             ty-name
                             (accessor-field accessor))))

        (let* ((field-type (tc:apply-substitution fresh-subs (tc:struct-field-type field)))
               (polymorphic (tc:forall-ty-p field-type)))
          (when polymorphic
            (when (tc:forall-ty-predicates field-type)
              (tc-error "Invalid accessor"
                        (tc-note accessor
                                 "struct accessor '~A' cannot be used on a field with class constraints '~A'; use pattern matching instead"
                                 (accessor-field accessor)
                                 (type-object-string field-type env))))
            (setf field-type
                  (tc:qualified-ty-type
                   (tc:instantiate-forall-ty field-type :rigid-p nil))))
          (handler-case
              ;; A fresh forall instantiation must match toward the use. When
              ;; rechecking the same field, keep the use's established names.
              (setf subs (if polymorphic
                             (tc:unify subs field-type (accessor-to accessor))
                             (tc:unify subs (accessor-to accessor) field-type)))
            (tc:coalton-internal-type-error ()
              (tc:with-shared-type-names ()
                (tc-error "Accessor type mismatch"
                          (tc-note accessor
                                   "field '~A' has type '~A', but expected '~A'"
                                   (accessor-field accessor)
                                   (type-object-string
                                    (tc:apply-substitution subs field-type)
                                    env)
                                   (type-object-string (accessor-to accessor) env)))))))

        (values t subs)))))

(defmethod tc:apply-substitution (subs (accessor accessor))
  (declare (type tc:substitution-list subs)
           (values accessor))

  (make-accessor
   :from (tc:apply-substitution subs (accessor-from accessor))
   :to (tc:apply-substitution subs (accessor-to accessor))
   :field (accessor-field accessor)
   :location (accessor-location accessor)))

(defmethod tc:type-variables ((accessor accessor))
  (append (tc:type-variables (accessor-from accessor))
          (tc:type-variables (accessor-to accessor))))

(defmethod tc:open-function-origins ((accessor accessor))
  (tc:open-function-origins (list (accessor-from accessor) (accessor-to accessor))))
