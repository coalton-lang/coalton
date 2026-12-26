(defpackage #:coalton-impl/typechecker/lisp-type
  (:use
   #:cl
   #:coalton-impl/typechecker/types
   #:coalton-impl/typechecker/predicate
   #:coalton-impl/typechecker/scheme
   #:coalton-impl/typechecker/environment)
  (:local-nicknames
   (#:subs #:coalton-impl/typechecker/substitutions)
   (#:unify #:coalton-impl/typechecker/unify)
   (#:util #:coalton-impl/util))
  (:export
   #:lisp-type))

(in-package #:coalton-impl/typechecker/lisp-type)

;; These standard library types do not exist when the compiler is built.
(defun complex-tycon-p (name)
  (and (find-package "COALTON/MATH/COMPLEX")
       (eq name (find-symbol "COMPLEX" "COALTON/MATH/COMPLEX"))))

(defun lisparray-tycon-p (name)
  (and (find-package "COALTON/LISPARRAY")
       (eq name (find-symbol "LISPARRAY" "COALTON/LISPARRAY"))))

(defun application-size (ty)
  (if (tapp-p ty)
      (+ 1 (application-size (tapp-from ty)) (application-size (tapp-to ty)))
      1))

(defun lisp-type (ty env &optional pending-representations)
  "Return a Lisp type containing every representation of TY. The second value
is :NATIVE for an explicit native representation, :UNKNOWN for an unresolved
representation, and NIL for one chosen by Coalton. Transparent types inherit
the representation of their field.

PENDING-REPRESENTATIONS maps names in the SCC being defined to their known
Lisp types, or * if not yet known."
  (labels
      ((representation (ty seen &optional storage-p)
         ;; A value bound of T is not a storage specifier. Use * for unknown
         ;; array storage, and the allocator's RuntimeRepr when it is known.
         (typecase ty
           ((or tyvar tgen) (if storage-p '* t))
           ((or tycon tapp)
            (destructuring-bind (head &rest args) (flatten-type ty)
              (let* ((name (and (tycon-p head) (tycon-name head)))
                     (pending (assoc name pending-representations)))
                (cond
                  ((or (null name) (and pending (eq (cdr pending) '*)))
                   (if storage-p '* t))
                  (pending (values (cdr pending) ':unknown))
                  ((eq head *keyword-frame-type*)
                   'list)
                  ((function-type-p ty)
                   'function)
                  ((and args (complex-tycon-p name))
                   (cond
                     ((ty= (first args) *single-float-type*)
                      '(complex single-float))
                     ((ty= (first args) *double-float-type*)
                      '(complex double-float))
                     (storage-p '*)
                     (t `(or number ,name))))
                  ((and args (lisparray-tycon-p name))
                   (let ((element (representation (first args) seen t)))
                     (if (and storage-p (eq element '*)) '* `(simple-array ,element (*)))))
                  (t
                   (let ((entry (lookup-type env name :no-error t)))
                     (cond
                       ((null entry)
                        ;; Compiler-generated nominal Lisp types.
                        (values name ':unknown))
                       ((type-entry-newtype entry)
                        (if (and (not storage-p)
                                 (= (length args) (length (type-entry-tyvars entry))))
                            (transparent-representation ty entry seen)
                            (values (type-entry-runtime-type entry) ':unknown)))
                       ((typep (type-entry-explicit-repr entry) '(cons (eql :native)))
                        (values (type-entry-runtime-type entry) ':native))
                       (t
                        (type-entry-runtime-type entry)))))))))
           (function-ty 'function)
           (forall-ty
            (if (forall-ty-predicates ty)
                'function
                (representation (forall-ty-body ty) seen storage-p)))
           (result-ty
            (let ((outputs (result-ty-output-types ty)))
              (cond
                ((null outputs) 'null)
                ((null (rest outputs)) (representation (first outputs) seen storage-p))
                (t
                 (util:coalton-bug "Unable to produce a single lisp type for multiple-value result ~S"
                                   ty)))))
           (ty-scheme (representation (fresh-inst ty) seen storage-p))
           (qualified-ty
            (if (qualified-ty-predicates ty)
                'function
                (representation (qualified-ty-type ty) seen storage-p)))
           (t (util:coalton-bug "Unable to produce lisp type for ~S" ty))))

       (transparent-representation (ty entry seen)
         ;; Permit e.g. (Id (Id F64)), but stop direct, mutual and growing
         ;; recursive expansions, even when the indices change at every step.
         (let* ((name (type-entry-name entry))
                (size (application-size ty))
                (previous (assoc name seen)))
           (when (and previous (>= size (cdr previous)))
             (return-from transparent-representation t))
           (let* ((constructor (first (type-entry-constructors entry)))
                  (signature (qualified-ty-type (fresh-inst (lookup-value-type env constructor))))
                  (field (function-type-from signature)))
             (multiple-value-bind (subs possible-p)
                 (unify:try-unify nil (function-return-type signature) ty ':all)
               (representation (if possible-p (subs:apply-substitution subs field) field)
                               (acons name size seen)))))))
    (multiple-value-bind (type origin) (representation ty nil)
      (values type (or origin (and (eq type t) ':unknown))))))
