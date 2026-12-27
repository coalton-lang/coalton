(defpackage #:coalton-impl/typechecker/partial-type-env
  (:use
   #:cl
   #:coalton-impl/typechecker/base)
  (:local-nicknames
   (#:util #:coalton-impl/util)
   (#:parser #:coalton-impl/parser)
   (#:source #:coalton-impl/source)
   (#:tc #:coalton-impl/typechecker/stage-1))
  (:export
   #:partial-type-env                   ; STRUCT
   #:make-partial-type-env              ; CONSTRUCTOR
   #:partial-type-env-env               ; ACCESSOR
   #:partial-type-env-ty-table          ; ACCESSOR
   #:partial-type-env-refinements       ; ACCESSOR
   #:partial-type-env-new-vars-p        ; ACCESSOR
   #:partial-type-env-restrict-vars     ; FUNCTION
   #:partial-type-env-class-table       ; ACCESSOR
   #:partial-type-env-vars-table        ; ACCESSOR
   #:partial-type-env-add-var           ; FUNCTION
   #:partial-type-env-ensure-var        ; FUNCTION
   #:partial-type-env-lookup-var        ; FUNCTION
   #:partial-type-env-add-type          ; FUNCTION
   #:partial-type-env-replace-type      ; FUNCTION
   #:partial-type-env-lookup-type       ; FUNCTION
   #:partial-type-env-add-class         ; FUNCTION
   #:partial-type-env-lookup-class      ; FUNCTION
   ))

(in-package #:coalton-impl/typechecker/partial-type-env)

;;;
;;; Partial Type Environment
;;;

(defstruct (partial-type-env
            (:copier nil))
  (env         (util:required 'env)         :type tc:environment :read-only t)
  (ty-table    (make-hash-table :test #'eq) :type hash-table     :read-only t)
  (refinements nil                         :type tc:substitution-list :read-only t)
  (class-table (make-hash-table :test #'eq) :type hash-table     :read-only t)
  ;; Can a type introduce type variables that are not in TY-TABLE yet?
  ;; This is only used to choose the examples in error messages.
  (new-vars-p  t                           :type boolean))

(defun partial-type-env-restrict-vars (env vars &key new-vars-p)
  "Return a copy of ENV where VARS are the only type variables in scope.

The definitions in a recursive group share one environment, but each of
them can only refer to its own type variables."
  (declare (type partial-type-env env)
           (type util:symbol-list vars)
           (type boolean new-vars-p)
           (values partial-type-env &optional))
  (let ((ty-table (make-hash-table :test #'eq)))
    (maphash (lambda (name ty)
               (when (or (not (tc:tyvar-p ty)) (member name vars :test #'eq))
                 (setf (gethash name ty-table) ty)))
             (partial-type-env-ty-table env))
    (make-partial-type-env
     :env (partial-type-env-env env)
     :ty-table ty-table
     :refinements (partial-type-env-refinements env)
     :class-table (partial-type-env-class-table env)
     :new-vars-p new-vars-p)))

(defun partial-type-env-add-var (env var &optional (source-name var) (allow-result-p nil)
                                                (kind (tc:make-kvariable)))
  "Add a fresh type variable binding for VAR to ENV.

SOURCE-NAME preserves the programmer-written binder name for later
pretty printing and documentation. This function always creates a new
type variable and overwrites any existing binding for VAR."
  (declare (type partial-type-env env)
           (type symbol var)
           (values tc:tyvar))
  (setf (gethash var (partial-type-env-ty-table env))
        (tc:make-variable :kind kind
                          :source-name source-name
                          :allow-result-p allow-result-p)))

(defun partial-type-env-ensure-var (env var &optional (source-name var) (allow-result-p nil))
  "Return the existing type variable for VAR in ENV, or create one.

SOURCE-NAME is only used when a new variable must be created. This is
the helper used while parsing types so repeated occurrences of the same
binder share a single type variable."
  (declare (type partial-type-env env)
           (type symbol var)
           (values tc:tyvar))
  (or (gethash var (partial-type-env-ty-table env))
      (partial-type-env-add-var env var source-name allow-result-p)))

(defun partial-type-env-lookup-var (env var source)
  (declare (type partial-type-env env)
           (type symbol var)
           (values tc:tyvar))
  (let ((ty (gethash var (partial-type-env-ty-table env))))
    (unless ty
      (tc-error "Unknown type variable"
                (tc-note source "Unknown type variable ~S"
                         (or (and (typep source 'parser:tyvar)
                                  (parser:tyvar-source-name source))
                             var))))
    ty))

(defun partial-type-env-add-type (env name type)
  (declare (type partial-type-env env)
           (type symbol name)
           (type tc:ty type)
           (values null))

  (when (gethash name (partial-type-env-ty-table env))
    (util:coalton-bug "Attempt to add already defined type with name ~S." name))

  (setf (gethash name (partial-type-env-ty-table env)) type)
  nil)

(defun partial-type-env-replace-type (env name type)
  (declare (type partial-type-env env)
           (type symbol name)
           (type tc:ty type)
           (values null))

  (unless (gethash name (partial-type-env-ty-table env))
    (util:coalton-bug "Attempt to update undefined type with name ~S." name))

  (setf (gethash name (partial-type-env-ty-table env)) type)
  nil)

(defun partial-type-env-lookup-type (env tycon)
  (declare (type partial-type-env env)
           (type parser:tycon tycon)
           (values tc:ty))

  (let* ((name (parser:tycon-name tycon))

         (partial (gethash name (partial-type-env-ty-table env))))

    (when partial
      (return-from partial-type-env-lookup-type partial))

    (let ((type-entry (tc:lookup-type (partial-type-env-env env) name :no-error t)))

      (unless type-entry
        (tc-error "Unknown type"
                  (tc-note tycon "unknown type ~S" (parser:tycon-name tycon))))

      (tc:type-entry-type type-entry))))

(defun partial-type-env-add-class (env pred)
  (declare (type partial-type-env env)
           (type tc:ty-predicate pred)
           (values null))

  (when (gethash (tc:ty-predicate-class pred) (partial-type-env-class-table env))
    (util:coalton-bug "Attempt to add alredy defined class with name ~S." (tc:ty-predicate-class pred)))

  (setf (gethash (tc:ty-predicate-class pred) (partial-type-env-class-table env)) pred)
  nil)

(defun partial-type-env-lookup-class (env pred)
  (declare (type partial-type-env env)
           (type parser:ty-predicate pred)
           (values tc:ty-predicate))

  (let* ((name (parser:identifier-src-name (parser:ty-predicate-class pred)))

         (partial (gethash name (partial-type-env-class-table env))))

    (when partial
      (return-from partial-type-env-lookup-class partial))

    (let ((class-entry (tc:lookup-class (partial-type-env-env env) name :no-error t)))

      (unless class-entry
        (tc-error "Unknown class"
                  (tc-note pred "unknown class ~S"
                           (parser:identifier-src-name (parser:ty-predicate-class pred)))))

      (tc:ty-class-predicate class-entry))))
