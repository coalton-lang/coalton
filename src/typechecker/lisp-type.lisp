(defpackage #:coalton-impl/typechecker/lisp-type
  (:use
   #:cl
   #:coalton-impl/typechecker/types
   #:coalton-impl/typechecker/predicate
   #:coalton-impl/typechecker/scheme
   #:coalton-impl/typechecker/environment)
  (:import-from
   #:coalton-impl/typechecker/base
   #:coalton-internal-type-error)
  (:import-from
   #:coalton-impl/typechecker/substitutions
   #:apply-substitution)
  (:import-from
   #:coalton-impl/typechecker/unify
   #:match)
  (:local-nicknames
   (#:util #:coalton-impl/util))
  (:export
   #:lisp-type))

(in-package #:coalton-impl/typechecker/lisp-type)

(defun lisp-type= (x y)
  (and (subtypep x y)
       (subtypep y x)))

;;; This is a list of Coalton tycon names that (1) have a finite
;;; number of specialized representations, and (2) won't yet exist
;;; when this file is first compiled.

;;; Complex
(defun complex-tycon-p (tycon)
  (if (find-package "COALTON/MATH/COMPLEX")
      (eq tycon (find-symbol "COMPLEX" "COALTON/MATH/COMPLEX"))
      nil))

(defvar *specialized-complex-part-types-considered*
  '(cl:single-float
    cl:double-float))

;;; Simple Arrays
(defun lisparray-tycon-p (tycon)
  (if (find-package "COALTON/LISPARRAY")
      (eq tycon (find-symbol "LISPARRAY" "COALTON/LISPARRAY"))
      nil))


;;;
;;; Lisp types for coalton types
;;;

(defgeneric lisp-type (ty env)
  (:documentation "Returns the corresponding lisp type for the type of the given node.")

  (:method ((ty tyvar) env)
    (declare (ignore env))
    ;; Since lisp does not have the notion of type variables, emit a top type
    't)

  (:method ((ty tycon) env)
    (let*
        ((tcon-name (tycon-name ty))
         (type-entry (lookup-type env tcon-name :no-error t)))

      (cond
        ((eq ty *keyword-frame-type*)
         'list)
        ;; If the type is unknown then assume it exists at runtime
        ((null type-entry)
         tcon-name)

        (t
         (type-entry-runtime-type type-entry)))))

  (:method ((ty function-ty) env)
    (declare (ignore ty env))
    'function)

  (:method ((ty forall-ty) env)
    (if (forall-ty-predicates ty)
        'function
        (lisp-type (forall-ty-body ty) env)))

  (:method ((ty result-ty) env)
    (let ((output-types (result-ty-output-types ty)))
      (cond
        ;; Capturing a zero-output expression in an ordinary value slot
        ;; yields CL's primary-value default of NIL.
        ((null output-types)
         'null)
        ;; Single-output result packs are runtime-compatible with their
        ;; component type when stored in a value slot.
        ((null (rest output-types))
         (lisp-type (first output-types) env))
        (t
         (util:coalton-bug "Unable to produce a single lisp type for multiple-value result ~S"
                           ty)))))

  (:method ((ty tapp) env)
    (cond
      ;; If we are a function, emit a function type
      ((function-type-p ty)
       'function)

      ;; An applied transparent type has the representation of its
      ;; wrapped field, so we can often derive a more specific type.
      ((transparent-application-lisp-type ty env))

      ((typep (tapp-from ty) 'tycon)
       (let ((from (tycon-name (tapp-from ty)))
             (to   (tapp-to ty)))
         (cond
           ;; First we deal with specialized parametric types.
           ;;
           ;; (Complex :t)
           ((complex-tycon-p from)
            (let ((lisp-to (lisp-type to env)))
              (cond
                ((member lisp-to
                         *specialized-complex-part-types-considered*
                         :test #'lisp-type=)
                 `(cl:complex ,lisp-to))
                (t
                 ;; We can use FROM directly since it'll be the name
                 ;; of the Complex tycon, which matches the Lisp type
                 ;; exactly.
                 `(cl:or cl:number ,from)))))

           ;; (LispArray :t)
           ((lisparray-tycon-p from)
            ;; Subtle observation: We don't want to recursively call
            ;; LISP-TYPE on a TYVAR, because that will resolve to
            ;; `cl:t`, which isn't the correct type of
            ;; arbitrarily-typed arrays.
            (cond
              ((or
                ;; (LispArray :t)
                (typep to 'tyvar)
                ;; (LispArray (Complex :t))
                (and (typep to 'tapp)
                     (typep (tapp-from to) 'tycon)
                     (complex-tycon-p (tycon-name (tapp-from to)))
                     (typep (tapp-to to) 'tyvar)))
               `(cl:simple-array cl:* (cl:*)))
              (t
               `(cl:simple-array ,(lisp-type to env) (cl:*)))))

           ;; Otherwise we fall back.
           (t
            (lisp-type (tapp-from ty) env)))))

      ;; Otherwise, emit the applied type
      (t
       ;; Our underlying representation of types does not have any
       ;; parameterization on coalton type parameters so we can just
       ;; recurse down to the base tycon.
       (lisp-type (tapp-from ty) env))))

  (:method ((ty ty) env)
    (declare (ignore env))
    (util:coalton-bug "Unable to produce lisp type for ~S" ty))

  ;; Allow for calling with other types
  (:method ((ty ty-scheme) env)
    (lisp-type (fresh-inst ty) env))
  (:method ((ty qualified-ty) env)
    (if (qualified-ty-predicates ty)
        'function
        (lisp-type (qualified-ty-type ty) env))))


(defvar *transparent-types-being-expanded* nil
  "Names of transparent types whose fields are currently being inspected by
TRANSPARENT-APPLICATION-LISP-TYPE. Used to stop expanding recursive wrappers.")

(defun transparent-application-lisp-type (ty env)
  "If TY is a full application of a transparent type, return the Lisp type
of its wrapped field with TY's arguments substituted. Otherwise return NIL.

For example, given `(repr :transparent) (define-type (Foo :t) (Foo
(LispArray :t)))`, the type `(Foo UFix)` has the Lisp type
`(cl:simple-array cl:fixnum (cl:*))`, which is more specific than the
runtime type recorded for `Foo` itself."
  (let ((head ty)
        (arity 0))
    (loop :while (typep head 'tapp)
          :do (setf head (tapp-from head))
              (incf arity))
    (when (typep head 'tycon)
      (let* ((name (tycon-name head))
             (entry (lookup-type env name :no-error t))
             (ctor-scheme (and entry
                               (type-entry-newtype entry)
                               (= arity (length (type-entry-tyvars entry)))
                               (not (member name *transparent-types-being-expanded*))
                               (lookup-value-type env
                                                  (first (type-entry-constructors entry))
                                                  :no-error t)))
             (ctor-type (and (typep ctor-scheme 'ty-scheme)
                             (qualified-ty-type (fresh-inst ctor-scheme)))))
        (when (and ctor-type (function-type-p ctor-type))
          (let ((subs (handler-case (match (function-type-to ctor-type) ty)
                        (coalton-internal-type-error () ':no-match)))
                (*transparent-types-being-expanded*
                  (cons name *transparent-types-being-expanded*)))
            (unless (eq subs ':no-match)
              (lisp-type (apply-substitution subs (function-type-from ctor-type))
                         env))))))))
