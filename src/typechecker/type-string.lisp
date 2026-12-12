(defpackage #:coalton-impl/typechecker/type-string
  (:use
   #:cl
   #:coalton-impl/typechecker/base
   #:coalton-impl/typechecker/kinds
   #:coalton-impl/typechecker/types
   #:coalton-impl/typechecker/predicate
   #:coalton-impl/typechecker/scheme
   #:coalton-impl/typechecker/environment)
  (:local-nicknames
   (#:util #:coalton-impl/util)
   (#:settings #:coalton-impl/settings))
  (:export
   #:render-type-object
   #:type-to-string
   #:set-preserved-source-names))

(in-package #:coalton-impl/typechecker/type-string)

(defvar *preserved-type-source-names* nil
  "Hash table mapping type symbols to source-cased names after compiler metadata is stripped.")

(defvar *preserved-class-source-names* nil
  "Hash table mapping class symbols to source-cased names after compiler metadata is stripped.")

(defun set-preserved-source-names (type-names class-names)
  "Install compact fallback source-name maps for runtime type printing."
  (setf *preserved-type-source-names* type-names
        *preserved-class-source-names* class-names)
  (values))

(defun %type-name (env symbol)
  (or (and env
           (fboundp 'lookup-type)
           (let ((entry (lookup-type env symbol :no-error t)))
             (and entry
                  (type-entry-source-name entry))))
      (and *preserved-type-source-names*
           (gethash symbol *preserved-type-source-names*))
      (symbol-name symbol)))

(defun %class-name (env symbol)
  (or (and env
           (fboundp 'lookup-class)
           (let ((entry (lookup-class env symbol :no-error t)))
             (and entry
                  (ty-class-source-name entry))))
      (and *preserved-class-source-names*
           (gethash symbol *preserved-class-source-names*))
      (symbol-name symbol)))

(defun %arrow-string ()
  (if settings:*coalton-print-unicode*
      " → "
      " -> "))

(defun %implication-string ()
  (if settings:*coalton-print-unicode*
      " ⇒ "
      " => "))

(defun %forall-string ()
  (if settings:*coalton-print-unicode*
      "∀"
      "forall"))

(defun %write-default-type-name (stream symbol env)
  (cond
    ((eq (symbol-package symbol) (find-package '#:keyword))
     (write-char #\: stream)
     (write-string (symbol-name symbol) stream))
    (t
     (write-string (%type-name env symbol) stream))))

(defun %write-default-class-name (stream symbol env)
  (write-string (%class-name env symbol) stream))

(defun %write-default-tyvar (stream ty)
  (when (tyvar-existential-p ty)
    (write-string "<existential " stream))
  (cond
    (*coalton-pretty-print-tyvars*
     (let ((name (tycon-name (pprint-tvar ty))))
       (cond
         ((eq (symbol-package name) (find-package '#:keyword))
          (write-char #\: stream)
          (write-string (symbol-name name) stream))
         (t
          (write-string (symbol-name name) stream)))))
    (t
     (with-standard-io-syntax
       (write-string "#T" stream)
       (write (tyvar-id ty) :stream stream))))
  (when (tyvar-existential-p ty)
    (write-char #\> stream)))

(defun %write-default-keyword-name (stream keyword)
  (format stream ":~(~A~)" (symbol-name keyword)))

(defun %call-with-existing-or-fresh-tyvar-context (thunk)
  (cond
    ((boundp '*pprint-tyvar-dict*)
     (with-pprint-variable-scope ()
       (funcall thunk)))
    (t
     (with-pprint-variable-context ()
       (funcall thunk)))))

(defun %write-symbolic-type-name (stream symbol env)
  (declare (ignore env))
  (let ((package *package*)
        (escape *print-escape*))
    (with-standard-io-syntax
      (let ((*package* package))
        (write symbol :stream stream :escape escape :readably nil)))))

(defun %write-symbolic-class-name (stream symbol env)
  (declare (ignore env))
  (let ((package *package*)
        (escape *print-escape*))
    (with-standard-io-syntax
      (let ((*package* package))
        (write symbol :stream stream :escape escape :readably nil)))))

(defun %write-symbolic-tyvar (stream ty)
  (cond
    (*coalton-pretty-print-tyvars*
     (pprint-ty stream (pprint-tvar ty)))
    (t
     (with-standard-io-syntax
       (write-string "#T" stream)
       (write (tyvar-id ty) :stream stream)))))

(defun render-type-object (stream object &key
                                          env
                                          (type-name-writer #'%write-default-type-name)
                                          (class-name-writer #'%write-default-class-name)
                                          (tyvar-writer #'%write-default-tyvar)
                                          (keyword-name-writer #'%write-default-keyword-name)
                                          (arrow-string (%arrow-string))
                                          (implication-string (%implication-string))
                                          (forall-string (%forall-string)))
  (labels ((write-parenthesized (thunk)
             (write-char #\( stream)
             (funcall thunk)
             (write-char #\) stream))
           (function-context-parenthesized-p (context)
             (member context '(:input :app-head :app-arg) :test #'eq))
           (result-context-parenthesized-p (context)
             (member context '(:input :app-head :app-arg) :test #'eq))
           (application-context-parenthesized-p (context)
             (eq context ':app-arg))
           (write-output-pack (output-types single-output-context)
             (cond
               ((null output-types)
                (write-string "Void" stream))
               ((null (cdr output-types))
                (write-ty (car output-types) single-output-context))
               (t
               (loop :for output :in output-types
                      :for firstp := t :then nil
                      :do
                         (unless firstp
                           (write-string " * " stream))
                         (write-ty output ':input)))))
           (write-function-ty (ty context)
             (flet ((body ()
                      (let ((inputs (function-ty-positional-input-types ty))
                            (keywords (function-ty-keyword-input-types ty))
                            (keyword-open-p (function-ty-keyword-open-p ty)))
                        (cond
                          ((and (null inputs) (null keywords) (not keyword-open-p))
                           (write-string "Void" stream))
                          (t
                           (loop :for input :in inputs
                                 :for firstp := t :then nil
                                 :do
                                    (unless firstp
                                      (write-string " * " stream))
                                    (write-ty input ':input))
                           (when (or keywords keyword-open-p)
                             (when inputs
                               (write-char #\Space stream))
                             (write-string "&key " stream)
                             (loop :for entry :in keywords
                                   :for firstp := t :then nil
                                   :do
                                      (unless firstp
                                        (write-char #\Space stream))
                                      (write-char #\( stream)
                                      (funcall keyword-name-writer
                                               stream
                                               (keyword-ty-entry-keyword entry))
                                      (write-char #\Space stream)
                                      (write-ty (keyword-ty-entry-type entry) ':input)
                                      (write-char #\) stream))
                             (when keyword-open-p
                               (when keywords
                                 (write-char #\Space stream))
                               (write-string "..." stream)))))
                        (write-string arrow-string stream)
                        (write-output-pack (function-ty-output-types ty) ':output))))
               (cond
                 ((function-context-parenthesized-p context)
                  (write-parenthesized #'body))
                 (t
                  (body)))))
           (write-arrow-ty (ty context)
             (flet ((body ()
                      (write-ty (function-type-from ty) ':input)
                      (write-string arrow-string stream)
                      (write-ty (function-type-to ty) ':output)))
               (cond
                 ((function-context-parenthesized-p context)
                  (write-parenthesized #'body))
                 (t
                  (body)))))
           (write-result-ty (ty context)
             (flet ((body ()
                      (write-output-pack (result-ty-output-types ty) ':output)))
               (cond
                 ((result-context-parenthesized-p context)
                  (write-parenthesized #'body))
                 (t
                  (body)))))
           (write-application-ty (ty context)
             (let* ((tcon ty)
                    (tcon-args (loop :while (tapp-p tcon)
                                     :collect (tapp-to tcon)
                                     :do (setf tcon (tapp-from tcon))))
                    (tuple-arity (and (typep tcon 'tycon)
                                      (util:tuple-symbol-arity (tycon-name tcon)))))
               (cond
                 ((and tuple-arity
                       (= tuple-arity (length tcon-args)))
                  (write-string "#[" stream)
                  (loop :for arg :in (reverse tcon-args)
                        :for firstp := t :then nil
                        :do (unless firstp
                              (write-char #\Space stream))
                            (write-ty arg ':app-arg))
                  (write-char #\] stream))
                 (t
                  (flet ((body ()
                           (cond
                             ((and (typep tcon 'tycon)
                                   (simple-kind-p (tycon-kind tcon))
                                   (<= (length tcon-args)
                                       (kind-arity (tycon-kind tcon))))
                              (write-ty tcon ':app-head)
                              (dolist (arg (reverse tcon-args))
                                (write-char #\Space stream)
                                (write-ty arg ':app-arg)))
                             (t
                              (write-ty (tapp-from ty) ':app-head)
                              (write-char #\Space stream)
                              (write-ty (tapp-to ty) ':app-arg)))))
                    (cond
                      ((application-context-parenthesized-p context)
                       (write-parenthesized #'body))
                      (t
                       (body))))))))
           (write-ty (ty context)
             (declare (type stream stream)
                      (type ty ty))

             (when (and (eq *coalton-type-printing-mode* ':aliases)
                        (ty-alias ty))
               (write-type-object (first (ty-alias ty)))
               (return-from write-ty ty))

             (when (and (eq *coalton-type-printing-mode* ':types-and-aliases)
                        (ty-alias ty))
               (write-char #\[ stream)
               (dolist (alias (ty-alias ty))
                 (write-type-object alias)
                 (write-string " := " stream)))

             (etypecase ty
               (tyvar
                (funcall tyvar-writer stream ty))
               (tycon
                (funcall type-name-writer stream (tycon-name ty) env))
               (result-ty
                (write-result-ty ty context))
               (function-ty
                (write-function-ty ty context))
               (forall-ty
                (write-forall-ty ty context))
               (tapp
                (cond
                  ((function-type-p ty)
                   (write-arrow-ty ty context))
                  (t
                   (write-application-ty ty context))))
               (tgen
                (with-standard-io-syntax
                  (write-string "#GEN" stream)
                  (write (tgen-id ty) :stream stream))))

             (when (and (eq *coalton-type-printing-mode* ':types-and-aliases)
                        (ty-alias ty))
               (write-char #\] stream))

             ty)
           (write-predicate (predicate)
             (funcall class-name-writer stream (ty-predicate-class predicate) env)
             (dolist (type (ty-predicate-types predicate))
               (write-char #\Space stream)
               (write-ty type ':app-arg)))
           (write-qualified-ty (qualified-ty)
             (let ((predicates (qualified-ty-predicates qualified-ty)))
               (cond
                 ((null predicates)
                  (write-ty (qualified-ty-type qualified-ty) ':top))
                 ((null (cdr predicates))
                  (write-predicate (car predicates))
                  (write-string implication-string stream)
                  (write-ty (qualified-ty-type qualified-ty) ':top))
                 (t
                  (loop :for pred :in predicates
                        :for firstp := t :then nil
                        :do
                           (unless firstp
                             (write-char #\Space stream))
                           (write-char #\( stream)
                           (write-predicate pred)
                           (write-char #\) stream))
                  (write-string implication-string stream)
                  (write-ty (qualified-ty-type qualified-ty) ':top)))))
           (write-kind (kind)
             (etypecase kind
               (kstar (write-string "Type" stream))
               (kfun
                (if (kfun-p (kfun-from kind))
                    (write-parenthesized (lambda () (write-kind (kfun-from kind))))
                    (write-kind (kfun-from kind)))
                (write-string arrow-string stream)
                (write-kind (kfun-to kind)))))
           (write-binders-and-qualified-ty (binders qual-ty)
             (cond
               ((null binders)
                (write-qualified-ty qual-ty))
               (t
                (write-string forall-string stream)
                (dolist (type binders)
                  (write-char #\Space stream)
                  (if (or (tyvar-allow-result-p type)
                          (not (kstar-p (kind-of type))))
                      (write-parenthesized
                       (lambda ()
                         (write-ty type ':top)
                         (write-char #\Space stream)
                         (if (tyvar-allow-result-p type)
                             (write-string "Values" stream)
                             (write-parenthesized
                              (lambda () (write-kind (kind-of type)))))))
                      (write-ty type ':top)))
                (write-string ". " stream)
                (write-qualified-ty qual-ty))))
           (write-forall-ty (ty context)
             (flet ((body ()
                      (with-pprint-variable-scope ()
                        (write-binders-and-qualified-ty (forall-ty-binders ty)
                                                        (forall-ty-type ty)))))
               (if (eq context ':top)
                   (body)
                   (write-parenthesized #'body))))
           (write-scheme (scheme)
             (cond
               ((null (ty-scheme-kinds scheme))
                (write-type-object (ty-scheme-type scheme)))
               (t
                (let* ((types (ty-scheme-instantiation-types scheme))
                       (new-type (instantiate types (ty-scheme-type scheme))))
                  (write-binders-and-qualified-ty types new-type)))))
           (write-class-instance (instance)
             (let ((ctx (ty-class-instance-constraints instance))
                   (pred (ty-class-instance-predicate instance)))
               (cond
                 ((null ctx)
                  (write-predicate pred))
                 ((null (cdr ctx))
                  (write-predicate (car ctx))
                  (write-string implication-string stream)
                  (write-predicate pred))
                 (t
                  (loop :for constraint :in ctx
                        :for firstp := t :then nil
                        :do
                           (unless firstp
                             (write-char #\Space stream))
                           (write-char #\( stream)
                           (write-predicate constraint)
                           (write-char #\) stream))
                  (write-string implication-string stream)
                  (write-predicate pred)))))
           (write-type-object (object)
             (typecase object
               (ty-scheme
                (write-scheme object))
               (qualified-ty
                (write-qualified-ty object))
               (ty-predicate
                (write-predicate object))
               (ty
                (write-ty object ':top))
               (ty-class-instance
                (write-class-instance object))
               (t
                (write object :stream stream)))))
    (write-type-object object)))

(defun type-to-string (object &optional env)
  (flet ((render ()
           (with-output-to-string (stream)
             (render-type-object stream object :env env))))
    (if *shared-type-names*
        (with-pprint-variable-scope ()
          (render))
        (with-pprint-variable-context ()
          (render)))))

(defun pprint-type-object (stream object)
  (%call-with-existing-or-fresh-tyvar-context
   (lambda ()
     (render-type-object stream
                         object
                         :type-name-writer #'%write-symbolic-type-name
                         :class-name-writer #'%write-symbolic-class-name
                         :tyvar-writer #'%write-symbolic-tyvar))))

(defun pprint-ty (stream ty)
  (declare (type stream stream)
           (type ty ty)
           (values ty))
  (pprint-type-object stream ty)
  ty)

(defun pprint-predicate (stream predicate)
  (declare (type stream stream)
           (type ty-predicate predicate))
  (pprint-type-object stream predicate)
  nil)

(defun coalton-impl/typechecker/predicate::pprint-qualified-ty (stream qualified-ty)
  (declare (type stream stream)
           (type qualified-ty qualified-ty))
  (pprint-type-object stream qualified-ty)
  nil)

(defun coalton-impl/typechecker/scheme::pprint-scheme (stream scheme)
  (declare (type stream stream)
           (type ty-scheme scheme))
  (pprint-type-object stream scheme)
  nil)

(defmethod print-object ((ty ty) stream)
  (cond
    (*print-readably*
     (call-next-method))
    (t
     (print-unreadable-object (ty stream :type t)
       (%call-with-existing-or-fresh-tyvar-context
        (lambda ()
          (pprint-ty stream ty)))))))

(defmethod print-object ((predicate ty-predicate) stream)
  (cond
    (*print-readably*
     (call-next-method))
    (t
     (pprint-predicate stream predicate))))

(defmethod print-object ((qualified-ty qualified-ty) stream)
  (cond
    (*print-readably*
     (call-next-method))
    (t
     (coalton-impl/typechecker/predicate::pprint-qualified-ty stream qualified-ty))))

(defmethod print-object ((scheme ty-scheme) stream)
  (cond
    (*print-readably*
     (call-next-method))
    (t
     (coalton-impl/typechecker/scheme::pprint-scheme stream scheme))))
