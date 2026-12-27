;;;;
;;;; Type parsing and kind inference. The implementation is a
;;;; simplified version of the HM type inference used by the type
;;;; checker. After kind inference all remaining kind variables are
;;;; substituted with `tc:+kstar+' in the "kind monomorphization" step
;;;; because Coalton does not support polykinds.
;;;;

(defpackage #:coalton-impl/typechecker/parse-type
  (:use
   #:cl
   #:coalton-impl/typechecker/base
   #:coalton-impl/typechecker/partial-type-env)
  (:local-nicknames
   (#:util #:coalton-impl/util)
   (#:parser #:coalton-impl/parser)
   (#:source #:coalton-impl/source)
   (#:settings #:coalton-impl/settings)
   (#:tc #:coalton-impl/typechecker/stage-1)
   (#:type-string #:coalton-impl/typechecker/type-string))
  (:export
   #:apply-type-alias-substitutions     ; FUNCTION
   #:parse-type                         ; FUNCTION
   #:parse-output-slot-type             ; FUNCTION
   #:parse-qualified-type               ; FUNCTION
   #:parse-qualified-type-info          ; FUNCTION
   #:parse-ty-scheme                    ; FUNCTION
   #:infer-type-kinds                   ; FUNCTION
   #:infer-top-qualified-type-kinds     ; FUNCTION
   #:infer-predicate-kinds              ; FUNCTION
   #:seed-qualified-type-variables      ; FUNCTION
   ))

(in-package #:coalton-impl/typechecker/parse-type)

(defun type-object-string (object env)
  (let ((settings:*coalton-print-unicode* nil))
    (type-string:type-to-string object env)))

(defun normalize-keyword-input-types (entries)
  (declare (type list entries)
           (values tc:keyword-ty-entry-list &optional))
  (sort (copy-list entries)
        #'string<
        :key (lambda (entry)
               (symbol-name (tc:keyword-ty-entry-keyword entry)))))

;;;
;;; Entrypoints
;;;

(defun check-result-variable-positions (type env &optional (root-output-slot-p nil))
  "Reject Values binders outside whole function or Lisp output slots."
  (declare (type (or parser:ty parser:qualified-ty) type)
           (type partial-type-env env)
           (type boolean root-output-slot-p)
           (values null))
  (labels ((walk (type output-slot-p root-p shadowed)
             (typecase type
               (parser:tyvar
                (unless (member (parser:tyvar-name type) shadowed :test #'eq)
                  (let ((var (gethash (parser:tyvar-name type)
                                      (partial-type-env-ty-table env))))
                    (when (and (typep var 'tc:tyvar)
                               (tc:tyvar-allow-result-p var)
                               (not output-slot-p))
                      (tc-error "Invalid Values variable"
                                (tc-note type
                                         "Values variable ~S must occupy an entire function or Lisp output slot"
                                         (or (parser:tyvar-source-name type)
                                             (parser:tyvar-name type))))))))
               (parser:tycon
                nil)
               (parser:tapp
                (walk (parser:tapp-from type) nil nil shadowed)
                (walk (parser:tapp-to type) nil nil shadowed))
               (parser:keyword-ty-entry
                (walk (parser:keyword-ty-entry-type type) nil nil shadowed))
               (parser:function-ty
                (map nil (lambda (input)
                           (walk input nil nil shadowed))
                     (parser:function-ty-positional-input-types type))
                (map nil (lambda (entry)
                           (walk entry nil nil shadowed))
                     (parser:function-ty-keyword-input-types type))
                (let ((outputs (parser:function-ty-output-types type)))
                  (cond
                    ((null outputs)
                     nil)
                    ;; A single output slot may itself be result-polymorphic.
                    ;; Components of an explicit output pack are ordinary
                    ;; value types, not result-pack binders.
                    ((and (null (cdr outputs))
                          (not (typep (first outputs) 'parser:result-ty)))
                     (walk (first outputs) t nil shadowed))
                    (t
                     (map nil (lambda (output)
                                (walk output nil nil shadowed))
                          outputs)))))
               (parser:result-ty
                (map nil (lambda (output)
                           (walk output nil nil shadowed))
                     (parser:result-ty-output-types type)))
               (parser:qualified-ty
                (let ((next-shadowed
                        (if root-p
                            shadowed
                            (append (mapcar #'parser:keyword-src-name
                                            (parser:qualified-ty-explicit-variables type))
                                    shadowed))))
                  (map nil (lambda (pred)
                             (walk pred nil nil next-shadowed))
                       (parser:qualified-ty-predicates type))
                  (walk (parser:qualified-ty-type type) nil nil next-shadowed)))
               (parser:ty-predicate
                (map nil (lambda (pred-type)
                           (walk pred-type nil nil shadowed))
                     (parser:ty-predicate-types type)))
               (list
                (map nil (lambda (elt)
                           (walk elt nil nil shadowed))
                     type)))))
    (walk type root-output-slot-p t nil))
  nil)

(defun binder-kind (kind)
  "Translate a parsed binder annotation into an ordinary kind and result flag."
  (etypecase kind
    (null (values (tc:make-kvariable) nil))
    (parser:kind-atom
     (values tc:+kstar+ (eq (parser:kind-atom-name kind) 'coalton:Values)))
    (parser:kind-function
     (values (tc:make-kfun :from (binder-kind (parser:kind-function-from kind))
                           :to (binder-kind (parser:kind-function-to kind)))
             nil))))

(defun seed-qualified-type-variables (unparsed-ty partial-env)
  (declare (type parser:qualified-ty unparsed-ty)
           (type partial-type-env partial-env)
           (values tc:tyvar-list boolean &optional))
  (cond
    ((parser:qualified-ty-explicit-p unparsed-ty)
     (let ((explicit-vars (parser:qualified-ty-explicit-variables unparsed-ty)))
       (check-duplicates
        explicit-vars
        #'parser:keyword-src-name
        (lambda (first second)
          (tc-error "Duplicate quantified type variable"
                    (tc-note first "first binding here")
                    (tc-note second "second binding here"))))
       ;; An explicit forall has to list every new type variable.
       (setf (partial-type-env-new-vars-p partial-env) nil)
       (values
        (loop :for tvar :in explicit-vars
              :for name := (parser:keyword-src-name tvar)
              :collect (multiple-value-bind (kind allow-result-p)
                           (binder-kind (parser:type-variable-binding-kind tvar))
                         (partial-type-env-add-var partial-env
                                                   name
                                                   (or (parser:keyword-src-source-name tvar)
                                                       name)
                                                   allow-result-p
                                                   kind)))
        t)))
    (t
     (loop :for tvar :in (parser:collect-type-variables unparsed-ty)
           :for tvar-name := (parser:tyvar-name tvar)
           :do (partial-type-env-ensure-var partial-env
                                            tvar-name
                                            (or (parser:tyvar-source-name tvar)
                                                tvar-name)))
     (values nil nil))))

(defun parse-qualified-type-internal (unparsed-ty env)
  (declare (type parser:qualified-ty unparsed-ty)
           (type (or tc:environment partial-type-env) env)
           (values tc:qualified-ty tc:tyvar-list boolean &optional))
  (multiple-value-bind (qual-ty explicit-tvars explicit-p)
      (parse-qualified-type-info unparsed-ty env)
    (values qual-ty explicit-tvars explicit-p)))

(defun warn-on-unused-explicit-type-variables (unparsed-ty explicit-tvars qual-ty)
  (declare (type parser:qualified-ty unparsed-ty)
           (type tc:tyvar-list explicit-tvars)
           (type tc:qualified-ty qual-ty)
           (values null))
  (let* ((used-tvars (tc:type-variables qual-ty))
         (unused-vars
           (loop :for parser-var :in (parser:qualified-ty-explicit-variables unparsed-ty)
                 :for explicit-tvar :in explicit-tvars
                 :unless (find explicit-tvar used-tvars :test #'tc:ty=)
                   :collect parser-var)))
    (when unused-vars
      (apply #'source:warn
             (if (= 1 (length unused-vars))
                 "Unused quantified type variable"
                 "Unused quantified type variables")
             (source:note
              (source:location (first unused-vars))
              "quantified type variable ~S is not used in the declared type"
              (or (parser:keyword-src-source-name (first unused-vars))
                  (parser:keyword-src-name (first unused-vars))))
             (loop :for unused-var :in (rest unused-vars)
                   :collect (source:secondary-note
                             (source:location unused-var)
                             "quantified type variable ~S is not used in the declared type"
                             (or (parser:keyword-src-source-name unused-var)
                                 (parser:keyword-src-name unused-var)))))))
  nil)

(defun normalize-parser-function-output-types (output-types)
  "Mirror TC:NORMALIZE-FUNCTION-OUTPUT-TYPES on parser output types, so
parsed outputs stay aligned with the kind-inferred ones."
  (declare (type (or null parser:ty-list) output-types)
           (values (or null parser:ty-list) &optional))
  (if (and output-types
           (null (cdr output-types))
           (typep (car output-types) 'parser:result-ty))
      (parser:result-ty-output-types (car output-types))
      output-types))

(defgeneric apply-type-alias-substitutions (type parser-type env)
  (:documentation "Replace all type aliases in TYPE with the true types represented by them.")
  (:method ((type tc:tycon) parser-type env)
    (declare (type parser:ty parser-type)
             (type partial-type-env env)
             (values tc:ty))
    (let ((alias (tc:lookup-type-alias (partial-type-env-env env) (tc:tycon-name type) :no-error t)))
      (if alias
          ;; Kind information is tracked with type aliases.
          ;; So, kind mismatch is caught earlier and we do not check for it here.
          (if (zerop (length (tc:type-alias-entry-tyvars alias)))
              (setf type (tc:type-alias-entry-type alias))
              (tc-error "Incomplete type alias application"
                        (tc-note parser-type
                                 "Type alias ~S is applied to 0 arguments, but ~D argument~:P ~:*~[are~;is~:;are~] required."
                                 (tc:type-alias-entry-name alias)
                                 (length (tc:type-alias-entry-tyvars alias))))))
      type))

  (:method ((type tc:tapp) parser-type env)
    (declare (type parser:ty parser-type)
             (type partial-type-env env)
             (values tc:ty))
    ;; Flatten the type-checker and parser types.
    (let ((flattened-tapp (tc:flatten-type type))
          (flattened-parser-tapp (parser:flatten-type parser-type)))
      ;; Apply substitutions to the type arguments.
      (setf flattened-tapp (cons (first flattened-tapp)
                                 (loop :for tc-ty :in (rest flattened-tapp)
                                       :for parser-ty :in (rest flattened-parser-tapp)
                                       :collect (apply-type-alias-substitutions tc-ty parser-ty env))))
      ;; Check if the foremost tapp-from is an alias.
      (if (typep (first flattened-tapp) 'tc:tycon)
          (let ((alias (tc:lookup-type-alias (partial-type-env-env env) (tc:tycon-name (first flattened-tapp)) :no-error t)))
            (if alias
                (let ((var-count (length (tc:type-alias-entry-tyvars alias)))
                      (arg-count (length (rest flattened-tapp))))
                  ;; Kind mismatches are caught earlier.
                  ;; Ensure sufficient parameters are supplied.
                  (if (> var-count arg-count)
                      (tc-error "Incomplete type alias application"
                                (tc-note parser-type
                                         "Type alias ~S is applied to ~D argument~:P, but ~D argument~:P ~:*~[are~;is~:;are~] required."
                                         (tc:type-alias-entry-name alias)
                                         arg-count
                                         var-count))
                      ;; Apply the type parameters to the parametric type alias.
                      (let ((substs nil))
                        (loop :for var :in (tc:type-alias-entry-tyvars alias)
                              :for arg :in (subseq flattened-tapp 1 (1+ var-count))
                              :do (setf substs (tc:merge-substitution-lists substs (tc:match var arg))))
                        ;; Replace the alias and its parameters with the corresponding type
                        ;; in the flattened type.
                        (setf flattened-tapp (cons (tc:apply-substitution substs (tc:type-alias-entry-type alias))
                                                   (nthcdr var-count (rest flattened-tapp)))))))))
          ;; If the first type in the flattened type is not a tycon,
          ;; then apply alias substitutions directly to it.
          (setf flattened-tapp (cons (apply-type-alias-substitutions (first flattened-tapp) (first flattened-parser-tapp) env)
                                     (rest flattened-tapp))))
      (setf type (first flattened-tapp))
      ;; Reconstruct the flattened type with any remaining types to be applied.
      (loop :for arg :in (rest flattened-tapp)
            :do (setf type (nth-value 0 (tc:apply-type-argument type arg))))
      type))

  (:method ((entry tc:keyword-ty-entry) (parser-entry parser:keyword-ty-entry) env)
    (declare (type partial-type-env env))
    (tc:make-keyword-ty-entry
     :keyword (tc:keyword-ty-entry-keyword entry)
     :type (apply-type-alias-substitutions (tc:keyword-ty-entry-type entry)
                                           (parser:keyword-ty-entry-type parser-entry)
                                          env)))

  (:method ((type tc:function-ty) (parser-type parser:function-ty) env)
    (declare
             (type partial-type-env env)
             (values tc:function-ty))
    (tc:make-function-ty
     :alias (mapcar (lambda (alias)
                      (apply-type-alias-substitutions alias parser-type env))
                    (tc:ty-alias type))
     :positional-input-types
     (loop :for input :in (tc:function-ty-positional-input-types type)
           :for parser-input :in (parser:function-ty-positional-input-types parser-type)
           :collect (apply-type-alias-substitutions input parser-input env))
     :keyword-input-types
     (normalize-keyword-input-types
      (loop :for entry :in (tc:function-ty-keyword-input-types type)
            :for parser-entry :in (parser:function-ty-keyword-input-types parser-type)
            :collect (apply-type-alias-substitutions entry parser-entry env)))
     :keyword-open-p (tc:function-ty-keyword-open-p type)
     :output-types
     (tc:normalize-function-output-types
      (loop :for output :in (tc:function-ty-output-types type)
            :for parser-output :in (normalize-parser-function-output-types
                                    (parser:function-ty-output-types parser-type))
            :collect (apply-type-alias-substitutions output parser-output env)))))

  (:method ((type tc:function-ty) (parser-type parser:tapp) env)
    (declare (type partial-type-env env)
             (values tc:ty))
    ;; A fully applied (Arrow A B) is parsed as a type application but
    ;; kind inference turns it into a FUNCTION-TY.
    (let ((flattened-parser-type (parser:flatten-type parser-type)))
      (if (and (= 3 (length flattened-parser-type))
               (= 1 (length (tc:function-ty-positional-input-types type)))
               (null (tc:function-ty-keyword-input-types type))
               (= 1 (length (tc:function-ty-output-types type))))
          (tc:make-function-ty
           :alias (tc:ty-alias type)
           :positional-input-types
           (list (apply-type-alias-substitutions
                  (first (tc:function-ty-positional-input-types type))
                  (second flattened-parser-type)
                  env))
           :keyword-input-types nil
           :keyword-open-p (tc:function-ty-keyword-open-p type)
           :output-types
           (tc:normalize-function-output-types
            (list (apply-type-alias-substitutions
                   (first (tc:function-ty-output-types type))
                   (third flattened-parser-type)
                   env))))
          type)))

  (:method ((type tc:result-ty) (parser-type parser:result-ty) env)
    (declare (type partial-type-env env)
             (values tc:result-ty))
    (tc:make-result-ty
     :output-types
     (loop :for output :in (tc:result-ty-output-types type)
           :for parser-output :in (parser:result-ty-output-types parser-type)
           :collect (apply-type-alias-substitutions output parser-output env))))

  (:method ((type tc:qualified-ty) parser-type env)
    (declare (type parser:qualified-ty parser-type)
             (type partial-type-env env)
             (values tc:qualified-ty))
    (tc:make-qualified-ty
     ;; Predicates will have already had their aliases substituted.
     :predicates (tc:qualified-ty-predicates type)
     :type (apply-type-alias-substitutions (tc:qualified-ty-type type)
                                           (parser:qualified-ty-type parser-type)
                                          env)))

  (:method ((type tc:forall-ty) (parser-type parser:qualified-ty) env)
    (declare (type partial-type-env env)
             (values tc:ty))
    (let* ((qual-ty (apply-type-alias-substitutions (tc:forall-ty-type type)
                                                    parser-type
                                                    env))
           (preds (tc:qualified-ty-predicates qual-ty))
           (body (tc:qualified-ty-type qual-ty))
           (explicit-tvars (tc:forall-ty-binders type))
           (base-env (partial-type-env-env env)))
      (when (tc:forall-ty-explicit-p type)
        (warn-on-unused-explicit-type-variables parser-type explicit-tvars qual-ty))
      (check-for-ambiguous-variables preds body parser-type base-env)
      (check-for-reducible-by-fundeps preds body parser-type base-env)
      (check-for-reducible-context preds body parser-type base-env)
      (let ((used-binders
              (remove-if-not (lambda (v)
                               (find v (tc:type-variables qual-ty) :test #'tc:ty=))
                             explicit-tvars)))
        (if (and (null used-binders) (null preds))
            body
            (tc:make-forall-ty
             :alias (mapcar (lambda (alias)
                              (apply-type-alias-substitutions alias parser-type env))
                            (tc:ty-alias type))
             :explicit-p (tc:forall-ty-explicit-p type)
             :binders used-binders
             :type qual-ty)))))

  (:method ((type tc:ty) parser-type env)
    (declare (type parser:ty parser-type)
             (type partial-type-env env)
             (ignore env)
             (values tc:ty))
    type))

(defun check-no-impredicative-forall-types (type parser-node)
  "Reject FORALL-TY inside type constructor applications, multi-value packs, or predicates
that may have been introduced after expanding type aliases."
  (declare (type (or tc:ty tc:qualified-ty tc:ty-predicate) type)
           (values null &optional))
  (labels ((walk (ty)
             (typecase ty
               (tc:tapp
                (when (typep (tc:tapp-from ty) 'tc:forall-ty)
                  (tc-error "Malformed type"
                            (tc-note parser-node
                                     "quantified types cannot be applied as type constructors")))
                (when (typep (tc:tapp-to ty) 'tc:forall-ty)
                  (tc-error "Malformed type"
                            (tc-note parser-node
                                     "quantified types cannot be used as type arguments")))
                (walk (tc:tapp-from ty))
                (walk (tc:tapp-to ty)))
               (tc:keyword-ty-entry
                (walk (tc:keyword-ty-entry-type ty)))
               (tc:function-ty
                (mapc #'walk (tc:function-ty-positional-input-types ty))
                (mapc #'walk (tc:function-ty-keyword-input-types ty))
                (mapc #'walk (tc:function-ty-output-types ty)))
               (tc:result-ty
                (dolist (out (tc:result-ty-output-types ty))
                  (when (typep out 'tc:forall-ty)
                    (tc-error "Malformed type"
                              (tc-note parser-node
                                       "quantified types cannot appear as components of a multi-value type")))
                  (walk out)))
               (tc:forall-ty
                (walk (tc:forall-ty-type ty)))
               (tc:qualified-ty
                (mapc #'walk (tc:qualified-ty-predicates ty))
                (walk (tc:qualified-ty-type ty)))
               (tc:ty-predicate
                (dolist (arg (tc:ty-predicate-types ty))
                  (when (typep arg 'tc:forall-ty)
                    (tc-error "Malformed type predicate"
                              (tc-note parser-node
                                       "quantified types cannot be used as class predicate arguments")))
                  (walk arg))))))
    (walk type))
  nil)

(defun %parse-type (parser-ty env ksubs kind root-output-slot-p)
  (declare (type parser:ty parser-ty)
           (type (or tc:environment partial-type-env) env)
           (type tc:ksubstitution-list ksubs)
           (type tc:kind kind)
           (type boolean root-output-slot-p)
           (values tc:ty tc:ksubstitution-list &optional))

  (let ((partial-env (if (typep env 'tc:environment)
                         (make-partial-type-env :env env)
                         env)))

    (loop :for tvar :in (parser:collect-type-variables parser-ty)
          :for tvar-name := (parser:tyvar-name tvar)
          :do (partial-type-env-ensure-var partial-env
                                           tvar-name
                                           (or (parser:tyvar-source-name tvar)
                                               tvar-name)))

    (check-result-variable-positions parser-ty partial-env root-output-slot-p)

    (multiple-value-bind (ty ksubs)
        (infer-type-kinds parser-ty
                          kind
                          ksubs
                          partial-env)

      (setf ty (tc:apply-ksubstitution ksubs ty))
      (setf ksubs (tc:kind-monomorphize-subs (tc:kind-variables ty) ksubs))
      (setf ty (tc:apply-ksubstitution ksubs ty))
      (setf ty (apply-type-alias-substitutions ty parser-ty partial-env))
      (setf ty (tc:apply-substitution (partial-type-env-refinements partial-env) ty))
      (check-no-impredicative-forall-types ty parser-ty)
      (values ty ksubs))))

(defun parse-type (parser-ty env &optional ksubs (kind tc:+kstar+))
  (%parse-type parser-ty env ksubs kind nil))

(defun parse-output-slot-type (parser-ty env &optional ksubs (kind tc:+kstar+))
  "Parse PARSER-TY as a whole function/lisp output slot.

Unlike PARSE-TYPE, a scoped Values variable may occupy the whole output slot.
Unbound variables still denote ordinary single-value types."
  (%parse-type parser-ty env ksubs kind t))

(defun parse-qualified-type-info (unparsed-ty env &optional ksubs (run-context-checks-p t))
  "Parse UNPARSED-TY and return the parsed type plus explicit binder metadata.

The returned values are:
1. the parsed qualified type
2. the explicit forall binders as instantiated tyvars, in source order
3. whether the source type used an explicit forall
4. the updated kind substitution

When RUN-CONTEXT-CHECKS-P is false, ambiguity, fundep, and reducibility
checks are skipped. That mode is used while class definitions are still
being assembled."
  (declare (type parser:qualified-ty unparsed-ty)
           (type (or tc:environment partial-type-env) env)
           (type tc:ksubstitution-list ksubs)
           (values tc:qualified-ty tc:tyvar-list boolean tc:ksubstitution-list &optional))
  (let* ((partial-env (if (typep env 'tc:environment)
                          (make-partial-type-env :env env)
                          env))
         (base-env (partial-type-env-env partial-env)))
    (multiple-value-bind (explicit-tvars explicit-p)
        (seed-qualified-type-variables unparsed-ty partial-env)
      (check-result-variable-positions unparsed-ty partial-env)
      (multiple-value-bind (qual-ty ksubs)
          (infer-top-qualified-type-kinds unparsed-ty ksubs partial-env)

        (setf qual-ty (tc:apply-ksubstitution ksubs qual-ty))
        (setf qual-ty (tc:make-qualified-ty
                       :predicates (tc:qualified-ty-predicates qual-ty)
                       :type (tc:qualified-ty-type qual-ty)))
        (setf ksubs (tc:kind-monomorphize-subs
                     (tc:kind-variables (cons qual-ty explicit-tvars)) ksubs))

        (let* ((qual-ty (tc:apply-substitution
                         (partial-type-env-refinements partial-env)
                         (apply-type-alias-substitutions (tc:apply-ksubstitution ksubs qual-ty)
                                                        unparsed-ty partial-env)))
               (explicit-tvars (mapcar (lambda (tvar)
                                         (tc:apply-ksubstitution ksubs tvar))
                                       explicit-tvars)))
          ;; If a root type alias expanded to a FORALL-TY, lift its binders
          ;; and predicates into the top-level qualified type.
          (loop :while (typep (tc:qualified-ty-type qual-ty) 'tc:forall-ty)
                :do (let* ((inner (tc:qualified-ty-type qual-ty))
                           (inner-Alias (tc:ty-alias inner))
                           (fresh-binders (mapcar #'tc:fresh-type-renamer (tc:forall-ty-binders inner)))
                           (binder-subs (loop :for b :in (tc:forall-ty-binders inner)
                                              :for fb :in fresh-binders
                                              :collect (tc:make-substitution :from b :to fb)))
                           (inner-qual (tc:apply-substitution binder-subs (tc:forall-ty-type inner)))
                           (inner-body (tc:qualified-ty-type inner-qual)))
                      (when inner-alias
                        (dolist (a (reverse inner-alias))
                          (setf inner-body (tc:push-type-alias inner-body a))))
                      (setf explicit-tvars (append explicit-tvars fresh-binders)
                            explicit-p (or explicit-p (tc:forall-ty-explicit-p inner))
                            qual-ty (tc:make-qualified-ty
                                     :predicates (append (tc:qualified-ty-predicates qual-ty)
                                                         (tc:qualified-ty-predicates inner-qual))
                                     :type inner-body))))
          (let ((preds (tc:qualified-ty-predicates qual-ty))
                (ty (tc:qualified-ty-type qual-ty)))

            (when run-context-checks-p
              (check-no-impredicative-forall-types qual-ty unparsed-ty)
              (check-for-ambiguous-variables preds ty unparsed-ty base-env)
              (check-for-reducible-by-fundeps preds ty unparsed-ty base-env)
              (check-for-reducible-context preds ty unparsed-ty base-env))

            (values qual-ty explicit-tvars explicit-p ksubs)))))))

(defun parse-qualified-type (unparsed-ty env)
  (declare (type parser:qualified-ty unparsed-ty)
           (type (or tc:environment partial-type-env) env)
           (values tc:qualified-ty &optional))
  (nth-value 0 (parse-qualified-type-info unparsed-ty env)))

(defun parse-ty-scheme (ty env)
  (declare (type parser:qualified-ty ty)
           (type (or tc:environment partial-type-env) env)
           (values tc:ty-scheme &optional))

  (let ((in-scope-tvars
          (if (typep env 'partial-type-env)
              (tc:type-variables
               (tc:apply-substitution
                (partial-type-env-refinements env)
                (loop :for type :being :the :hash-values :of (partial-type-env-ty-table env)
                      :when (tc:tyvar-p type) :collect type)))
              nil)))
    (multiple-value-bind (qual-ty explicit-tvars explicit-p)
        (parse-qualified-type-internal ty env)
      (cond
        (explicit-p
         (warn-on-unused-explicit-type-variables ty explicit-tvars qual-ty)
         (tc:quantify-using-tvar-order
          (if (parser:qualified-ty-explicit-p ty)
              explicit-tvars
              (remove-duplicates
               (append (set-difference (tc:type-variables qual-ty)
                                       (append in-scope-tvars explicit-tvars)
                                       :test #'tc:ty=)
                       explicit-tvars)
               :test #'tc:ty=
               :from-end t))
          qual-ty
          t))
        (t
         (tc:quantify (set-difference (tc:type-variables qual-ty)
                                      in-scope-tvars
                                      :test #'tc:ty=)
                      qual-ty))))))

(defun check-for-ambiguous-variables (preds type qual-ty env)
  (declare (type tc:ty-predicate-list preds)
           (type tc:ty type)
           (type parser:qualified-ty qual-ty)
           (type tc:environment env))

  (let* ((type-vars (tc:type-variables type))
         (pred-vars (tc:type-variables preds))
         (fundeps (tc:collect-fundep-vars env preds))
         (closure (tc:generic-closure type-vars fundeps :test #'tc:ty=))
         (ambiguous-vars (set-difference pred-vars closure :test #'tc:ty=)))
    (when (consp ambiguous-vars)
      (tc-error
       "Invalid qualified type"
       (tc-note qual-ty
                "The type variable~p ~{~A~^ ~} ~[~;is~:;are~] ~
                 ambiguous in the type ~A"
                (length ambiguous-vars)
                (mapcar (lambda (var)
                          (type-object-string var env))
                        ambiguous-vars)
                (length ambiguous-vars)
                (type-object-string (tc:make-qualified-ty :predicates preds :type type)
                                   env))))))

(defun declared-type-restrictions (declared subs)
  "Return the substitutions on DECLARED's variables if SUBS makes it less general."
  (declare (type tc:qualified-ty declared)
           (type tc:substitution-list subs)
           (values tc:substitution-list &optional))
  (when subs
    (let* ((improved (tc:apply-substitution subs declared))
           (vars (tc:type-variables declared)))
      ;; Solving may identify hidden superclass variables, or choose one
      ;; as the representative of a declared variable. Neither restricts
      ;; the declaration if its type is unchanged up to renaming.
      (unless (or (eq declared improved)
                  (tc:ty-scheme= (tc:quantify vars declared)
                                 (tc:quantify (tc:type-variables improved) improved)))
        (remove-if-not (lambda (sub)
                         (find (tc:substitution-from sub) vars :test #'tc:ty=))
                       subs)))))

(defun check-for-reducible-by-fundeps (preds ty unparsed-ty env)
  "This check is used to ensure that PREDs cannot be reduced by instance
definitions in ENV or by each other. 

For example, consider the following class definition.

(define-class (C :a :b (:a -> :b)))

Now, the following predicate list would fail this check, because the
substitution :b +-> :c can be inferred.

((C :a :b) (C :a :c))

Consider the following instance definition.

(define-instance (C :a T))

Now, the following predicate list would also fail this check, because
the substitution :b +-> T can be inferred.

((C :a :b))."
  (declare (type tc:ty-predicate-list preds)
           (type tc:ty ty)
           (type parser:qualified-ty unparsed-ty)
           (type tc:environment env))
  (handler-case
      (let* ((declared (tc:qualify preds ty))
             (subs (declared-type-restrictions
                    declared (nth-value 1 (tc:solve-fundeps env preds nil)))))
        (when subs
          (tc-error
           "Declared context is too general"
           (tc-note
            unparsed-ty
            (with-shared-type-names ()
              (format nil "the substitution~p ~{~A +-> ~A~^, ~} ~[~;is~:;are~] ~
                           determined for ~A by functional dependencies."
                      (length subs)
                      (loop :for sub :in subs
                            :collect (type-object-string (tc:substitution-from sub) env)
                            :collect (type-object-string (tc:substitution-to sub) env))
                      (length subs)
                      (type-object-string declared env)))))))
    (tc:context-fundep-conflict (e)
      (with-shared-type-names ()
        (tc-error
         "Context conflicts with functional dependencies"
         (tc-note unparsed-ty
                  "the predicates ~A and ~A conflict with functional dependencies"
                  (type-object-string (tc:context-fundep-conflict-first-pred e) env)
                  (type-object-string (tc:context-fundep-conflict-second-pred e) env)))))
    (tc:fundep-nontermination (e)
      (with-shared-type-names ()
        (tc-error
         "Functional dependency improvement does not terminate"
         (tc-note unparsed-ty
                  "improving ~{~A~^, ~} with functional dependencies does not reach a fixed point"
                  (mapcar (lambda (pred) (type-object-string pred env))
                          (tc:fundep-nontermination-preds e))))))))

(defun check-for-reducible-context (preds ty qual-ty env)
  (declare (type tc:ty-predicate-list preds)
           (type tc:ty ty)
           (type parser:qualified-ty qual-ty)
           (type tc:environment env))

  (let ((reduced-preds (tc:reduce-context env preds nil)))
    (unless (null (set-exclusive-or preds reduced-preds :test #'tc:type-predicate=))
      (source:warn
       "Declared context can be reduced"
       (source:note
        (source:location qual-ty)
        (if (null reduced-preds)
            "declared predicates are redundant"
            (with-pprint-variable-context ()
              (format nil "qualified type can be reduced to ~A"
                      (type-object-string (tc:make-qualified-ty :predicates reduced-preds :type ty)
                                         env)))))))))

;;;
;;; Kind Mismatch Diagnostics
;;;

(defun symbol-token-name (token)
  "Return the name of the symbol written as TOKEN, without its package prefix.

Escape characters are interpreted like the Lisp reader does, so `A\\|B`
and `|A\\|B|` both name `A|B`. The case of the name is left as written."
  (declare (type string token)
           (values string &optional))
  (let ((name (make-string-output-stream))
        (single-escape-p nil)
        (multiple-escape-p nil))
    (loop :for char :across token
          :do (cond
                (single-escape-p
                 (write-char char name)
                 (setf single-escape-p nil))
                ((char= #\\ char)
                 (setf single-escape-p t))
                ((char= #\| char)
                 (setf multiple-escape-p (not multiple-escape-p)))
                ((and (char= #\: char) (not multiple-escape-p))
                 ;; Everything so far was a package prefix.
                 (get-output-stream-string name))
                (t
                 (write-char char name))))
    (get-output-stream-string name)))

(defun type-constructor-source-text (type)
  "Return the name of the type constructor TYPE as it is written in the source.

Return NIL if the location of TYPE is anything other than a single-line
spelling of its name. For example, a type constructor generated by a
macro may be located at the whole macro invocation, and the type
constructor of `#[A B]` is located at `#[`."
  (declare (type parser:tycon type)
           (values (or null string) &optional))
  (let* ((location (source:location type))
         (text (source:extract-source-text (source:location-source location)
                                           (source:location-span location))))
    (when (and text
               (not (find #\Newline text))
               (string-equal (symbol-token-name text)
                             (symbol-name (parser:tycon-name type))))
      text)))

(defun example-type-name (name)
  "Return a string that refers to the Coalton type NAME in the current package."
  (declare (type symbol name)
           (values string &optional))
  (format nil "~:[coalton:~;~]~:(~A~)"
          (eq name (find-symbol (symbol-name name)))
          (symbol-name name)))

(defun example-type-argument (kind)
  "Return the name of a type of kind KIND, or NIL if there is no simple example."
  (declare (type tc:kind kind)
           (values (or null string) &optional))
  (cond
    ((tc:kstar-p kind)
     (example-type-name 'coalton:String))
    ((and (tc:kfun-p kind)
          (tc:kstar-p (tc:kfun-from kind))
          (tc:kstar-p (tc:kfun-to kind)))
     (example-type-name 'coalton:List))))

(defun type-variables-in-scope (ksubs env)
  "Return the type variables that can be used as type arguments in ENV, oldest first."
  (declare (type tc:ksubstitution-list ksubs)
           (type partial-type-env env)
           (values tc:tyvar-list &optional))
  (let ((tyvars (loop :for type :being :the :hash-values :of (partial-type-env-ty-table env)
                      :when (and (tc:tyvar-p type) (tc:tyvar-source-name type))
                        :collect (tc:apply-ksubstitution ksubs type))))
    (remove-if #'tc:tyvar-allow-result-p
               ;; An inner binder shadows an outer one with the same name.
               (remove-duplicates (sort tyvars #'< :key #'tc:tyvar-id)
                                  :key #'tc:tyvar-source-name
                                  :test #'eq))))

(defun example-type-variables (kinds ksubs env)
  "Return the names of distinct type variables of the given KINDS that can be used in ENV.

Return NIL if there is no simple example for one of the KINDS."
  (declare (type tc:kind-list kinds)
           (type tc:ksubstitution-list ksubs)
           (type partial-type-env env)
           (values util:symbol-list &optional))
  (let ((tyvars (type-variables-in-scope ksubs env)))
    (cond
      ((not (partial-type-env-new-vars-p env))
       (loop :for kind :in kinds
             :for tyvar := (find kind tyvars :key #'tc:kind-of :test #'equalp)
             :unless tyvar
               :return nil
             :do (setf tyvars (remove tyvar tyvars))
             :collect (tc:tyvar-source-name tyvar)))
      ;; A new type variable can have any kind, but its name does not
      ;; explain what to use for a parameter that is not of kind *.
      ((notany #'tc:kfun-p kinds)
       (with-pprint-variable-scope ()
         (loop :for kind :in kinds
               :collect (loop :for name := (tc:next-pprint-variable)
                              :for tyvar := (find name tyvars :key #'tc:tyvar-source-name)
                              :when (or (null tyvar)
                                        (equalp kind (tc:kind-of tyvar)))
                                :return name)))))))

(defun example-type-applications (name kind ksubs env)
  "Return a string with examples of the type constructor NAME applied to all its arguments.

Return NIL if there is no simple example for one of the arguments."
  (declare (type string name)
           (type tc:kind kind)
           (type tc:ksubstitution-list ksubs)
           (type partial-type-env env)
           (values (or null string) &optional))
  (let* ((parameters (loop :for rest := kind :then (tc:kfun-to rest)
                           :while (tc:kfun-p rest)
                           :collect (tc:kfun-from rest)))
         ;; Inside a type definition, the kinds of its own parameters may
         ;; not be known yet. There is no example type for those.
         (types (mapcar #'example-type-argument parameters))
         (variables (let ((*print-case* ':downcase))
                      (mapcar #'prin1-to-string
                              (example-type-variables parameters ksubs env)))))
    (when (member nil types)
      (setf types nil))
    (when (or types variables)
      (format nil "~{`(~{~A~^ ~})`~^ or ~}"
              (loop :for arguments :in (list types variables)
                    :when arguments
                      :collect (cons name arguments))))))

(defun type-argument-help (type expected-kind ksubs env)
  "Return a list of help notes for a kind mismatch in TYPE.

The list is empty unless the type constructor at the head of TYPE has
too few or too many arguments, and is spelled out in the source."
  (declare (type parser:ty type)
           (type tc:kind expected-kind)
           (type tc:ksubstitution-list ksubs)
           (type partial-type-env env)
           (values list &optional))
  (destructuring-bind (head &rest arguments) (parser:flatten-type type)
    (when (typep head 'parser:tycon)
      (let* ((head-kind (tc:apply-ksubstitution
                         ksubs
                         (tc:kind-of (partial-type-env-lookup-type env head))))
             (arity (tc:kind-arity head-kind))
             (given (length arguments))
             (name (type-constructor-source-text head)))
        (cond
          ;; There is no source text to attach the help to.
          ((null name)
           nil)
          ;; The arity is not known yet.
          ((not (tc:kstar-p (tc:kind-return-type head-kind)))
           nil)
          ((< arity given)
           (list (source:help (source:location head) #'identity
                              "`~A` ~[does not take type arguments~:;takes only ~:*~D type argument~:P~]."
                              name
                              arity)))
          ((and (< given arity)
                (tc:kstar-p (tc:apply-ksubstitution ksubs expected-kind)))
           (list (source:help (source:location head) #'identity
                              "`~A` takes ~D type argument~:P.~@[ Try something like ~A.~]"
                              name
                              arity
                              (example-type-applications name head-kind ksubs env)))))))))

;;;
;;; Kind Inference
;;;

(defgeneric infer-type-kinds (type expected-kind ksubs env)
  (:method ((type parser:tyvar) expected-kind ksubs env)
    (declare (type tc:kind expected-kind)
             (type tc:ksubstitution-list ksubs)
             (type partial-type-env env)
             (values tc:ty tc:ksubstitution-list &optional))
    (let* ((tvar (partial-type-env-lookup-var
                  env
                  (parser:tyvar-name type)
                  type))
           (kvar (tc:kind-of tvar)))

      (setf kvar (tc:apply-ksubstitution ksubs kvar))

      (handler-case
          (progn
            (setf ksubs (tc:kunify kvar expected-kind ksubs))
            (values (tc:apply-ksubstitution ksubs tvar) ksubs))
        (tc:coalton-internal-type-error ()
          (tc-error "Kind mismatch"
                    (tc-note type "Expected kind '~S' but variable is of kind '~S'"
                             expected-kind
                             kvar))))))

  (:method ((type parser:tycon) expected-kind ksubs env)
    (declare (type tc:kind expected-kind)
             (type tc:ksubstitution-list ksubs)
             (type partial-type-env env)
             (values tc:ty tc:ksubstitution-list &optional))

    (let ((type_ (partial-type-env-lookup-type env type)))
      (handler-case
          (progn
            (setf ksubs (tc:kunify (tc:kind-of type_) expected-kind ksubs))
            (values (tc:apply-ksubstitution ksubs type_) ksubs))
        (tc:coalton-internal-type-error ()
          (let ((actual-kind
                  (tc:apply-ksubstitution
                   (tc:kind-monomorphize-subs
                    (tc:kind-variables
                     (tc:apply-ksubstitution ksubs (tc:kind-of type_)))
                    ksubs)
                   (tc:kind-of type_))))
            (apply #'tc-error "Kind mismatch"
                   (tc-note type "Expected kind '~S' but got kind '~S'"
                            expected-kind
                            actual-kind)
                   (type-argument-help type expected-kind ksubs env)))))))

  (:method ((type parser:tapp) expected-kind ksubs env)
    (declare (type tc:kind expected-kind)
             (type tc:ksubstitution-list ksubs)
             (type partial-type-env env)
             (values tc:ty tc:ksubstitution-list &optional))

    (let ((fun-kind (tc:make-kvariable))
          (arg-kind (tc:make-kvariable)))

      (multiple-value-bind (fun-ty ksubs)
          (infer-type-kinds (parser:tapp-from type) fun-kind ksubs env)

        (setf fun-kind (tc:apply-ksubstitution ksubs fun-kind))

        (when (tc:kfun-p fun-kind)
          ;; SAFETY: unification against variable will never fail
          (setf ksubs (tc:kunify arg-kind (tc:kfun-from fun-kind) ksubs))
          (setf arg-kind (tc:apply-ksubstitution ksubs arg-kind)))

        (multiple-value-bind (arg-ty ksubs)
            (infer-type-kinds (parser:tapp-to type) arg-kind ksubs env)

          (when (typep fun-ty 'tc:result-ty)
            (tc-error "Malformed type"
                      (tc-note (parser:tapp-from type)
                               "Void and multi-value types cannot be applied as ordinary types")))

          (when (typep arg-ty 'tc:result-ty)
            (tc-error "Malformed type"
                      (tc-note (parser:tapp-to type)
                               "Void and multi-value types cannot be used as type arguments")))

          (when (typep fun-ty 'tc:forall-ty)
            (tc-error "Malformed type"
                      (tc-note (parser:tapp-from type)
                               "quantified types cannot be applied as type constructors")))

          (when (typep arg-ty 'tc:forall-ty)
            (tc-error "Malformed type"
                      (tc-note (parser:tapp-to type)
                               "quantified types cannot be used as type arguments")))

          (handler-case
              (progn
                (setf ksubs (tc:kunify fun-kind (tc:make-kfun :from arg-kind
                                                              :to expected-kind)
                                       ksubs))
                (values
                 (tc:apply-type-argument fun-ty arg-ty :ksubs ksubs)
                 ksubs))
            (tc:coalton-internal-type-error ()
              (apply #'tc-error "Kind mismatch"
                     (tc-note (parser:tapp-from type) "Expected kind '~S' but got kind '~S'"
                              (tc:make-kfun
                               :from (tc:apply-ksubstitution ksubs arg-kind)
                               :to (tc:apply-ksubstitution ksubs expected-kind))
                              (tc:apply-ksubstitution ksubs fun-kind))
                     (type-argument-help type expected-kind ksubs env))))))))

  (:method ((entry parser:keyword-ty-entry) expected-kind ksubs env)
    (declare (ignore expected-kind)
             (type tc:ksubstitution-list ksubs)
             (type partial-type-env env)
             (values tc:keyword-ty-entry tc:ksubstitution-list &optional))
    (multiple-value-bind (type ksubs)
        (infer-type-kinds (parser:keyword-ty-entry-type entry) tc:+kstar+ ksubs env)
      (values (tc:make-keyword-ty-entry
               :keyword (parser:keyword-src-name
                         (parser:keyword-ty-entry-keyword entry))
               :type type)
              ksubs)))

  (:method ((type parser:function-ty) expected-kind ksubs env)
    (declare (type tc:kind expected-kind)
             (type tc:ksubstitution-list ksubs)
             (type partial-type-env env)
             (values tc:function-ty tc:ksubstitution-list &optional))
    (handler-case
        (setf ksubs (tc:kunify expected-kind tc:+kstar+ ksubs))
      (tc:coalton-internal-type-error ()
        (tc-error "Kind mismatch"
                  (tc-note type "Expected kind '~S' but function types are of kind '*'"
                           expected-kind))))
    (let ((positional-input-types
            (loop :for input :in (parser:function-ty-positional-input-types type)
                  :collect (multiple-value-bind (input-type ksubs_)
                               (infer-type-kinds input tc:+kstar+ ksubs env)
                             (setf ksubs ksubs_)
                             input-type)))
          (keyword-input-types
            (normalize-keyword-input-types
             (loop :for entry :in (parser:function-ty-keyword-input-types type)
                   :collect (multiple-value-bind (entry-type ksubs_)
                                (infer-type-kinds entry tc:+kstar+ ksubs env)
                              (setf ksubs ksubs_)
                              entry-type))))
          (output-types
            (tc:normalize-function-output-types
             (loop :for output :in (parser:function-ty-output-types type)
                   :collect (multiple-value-bind (output-type ksubs_)
                                (infer-type-kinds output tc:+kstar+ ksubs env)
                              (setf ksubs ksubs_)
                              output-type)))))
      (values (tc:make-function-ty
               :positional-input-types positional-input-types
               :keyword-input-types keyword-input-types
               :output-types output-types)
              ksubs)))

  (:method ((type parser:result-ty) expected-kind ksubs env)
    (declare (type tc:kind expected-kind)
             (type tc:ksubstitution-list ksubs)
             (type partial-type-env env)
             (values tc:result-ty tc:ksubstitution-list &optional))
    (handler-case
        (setf ksubs (tc:kunify expected-kind tc:+kstar+ ksubs))
      (tc:coalton-internal-type-error ()
        (tc-error "Kind mismatch"
                  (tc-note type "Expected kind '~S' but output packs are of kind '*'"
                           expected-kind))))
    (let ((output-types
            (loop :for output :in (parser:result-ty-output-types type)
                  :collect (multiple-value-bind (output-type ksubs_)
                               (infer-type-kinds output tc:+kstar+ ksubs env)
                             (when (typep output-type 'tc:forall-ty)
                               (tc-error "Malformed type"
                                         (tc-note output
                                                  "quantified types cannot appear as components of a multi-value type")))
                             (setf ksubs ksubs_)
                             output-type))))
      (values (tc:output-types-result-type output-types)
              ksubs)))

  (:method ((type parser:qualified-ty) expected-kind ksubs env)
    (declare (type tc:kind expected-kind)
             (type tc:ksubstitution-list ksubs)
             (type partial-type-env env)
             (values tc:forall-ty tc:ksubstitution-list &optional))
    (handler-case
        (setf ksubs (tc:kunify expected-kind tc:+kstar+ ksubs))
      (tc:coalton-internal-type-error ()
        (tc-error "Kind mismatch"
                  (tc-note type "Expected kind '~S' but quantified types are of kind '*'"
                           expected-kind))))
    (let ((child-env (make-partial-type-env
                      :env (partial-type-env-env env)
                      :ty-table (alexandria:copy-hash-table (partial-type-env-ty-table env))
                      :class-table (partial-type-env-class-table env)
                      :new-vars-p (partial-type-env-new-vars-p env))))
      (multiple-value-bind (explicit-tvars explicit-p)
          (seed-qualified-type-variables type child-env)
        (check-result-variable-positions type child-env)
        (let ((preds (loop :for pred :in (parser:qualified-ty-predicates type)
                           :collect (multiple-value-bind (pred ksubs_)
                                        (infer-predicate-kinds pred ksubs child-env)
                                      (setf ksubs ksubs_)
                                      pred))))
          (multiple-value-bind (body-ty ksubs)
              (infer-type-kinds (parser:qualified-ty-type type) tc:+kstar+ ksubs child-env)
            (when (typep body-ty 'tc:result-ty)
              (tc-error "Malformed type"
                        (tc-note type
                                 "cannot quantify over ~A directly; quantify over a function type instead"
                                 (if (null (tc:result-ty-output-types body-ty))
                                     "Void"
                                     "a multi-value type"))))
            (values (tc:make-forall-ty
                     :explicit-p explicit-p
                     :binders explicit-tvars
                     :type (tc:make-qualified-ty :predicates preds
                                                 :type body-ty))
                    ksubs)))))))

(defun infer-top-qualified-type-kinds (type ksubs env)
  (declare (type parser:qualified-ty type)
           (type tc:ksubstitution-list ksubs)
           (type partial-type-env env)
           (values tc:qualified-ty tc:ksubstitution-list &optional))

  (let ((preds (loop :for pred :in (parser:qualified-ty-predicates type)
                     :collect (multiple-value-bind (pred ksubs_)
                                  (infer-predicate-kinds pred ksubs env)
                                (setf ksubs ksubs_)
                                pred))))

    (multiple-value-bind (ty ksubs)
        (infer-type-kinds (parser:qualified-ty-type type) tc:+kstar+ ksubs env)
      (values (tc:make-qualified-ty :predicates preds
                                    :type ty)
              ksubs))))

(defun infer-predicate-kinds (pred ksubs env)
  (declare (type parser:ty-predicate pred)
           (type tc:ksubstitution-list ksubs)
           (type partial-type-env env)
           (values tc:ty-predicate tc:ksubstitution-list))

  (let* ((class-name
           (parser:identifier-src-name (parser:ty-predicate-class pred)))
         (class-pred
           (partial-type-env-lookup-class env pred))
         (class-arity
           (length (tc:ty-predicate-types class-pred))))

    ;; Check that pred has the correct number of arguments
    (unless (= class-arity (length (parser:ty-predicate-types pred)))
      (tc-error "Predicate arity mismatch"
                (tc-note pred "Expected ~D arguments but received ~D"
                         class-arity
                         (length (parser:ty-predicate-types pred)))))

    (let ((types (loop :for unparsed-ty :in (parser:ty-predicate-types pred)
                       :for class-ty :in (tc:ty-predicate-types class-pred)
                       :collect (progn
                                  (check-result-variable-positions unparsed-ty env)
                                  (multiple-value-bind (ty ksubs_)
                                      (infer-type-kinds unparsed-ty (tc:kind-of class-ty) ksubs env)
                                    (setf ty (tc:apply-ksubstitution ksubs_ ty))
                                    (setf ksubs_ (tc:kind-monomorphize-subs (tc:kind-variables ty) ksubs_))
                                    (setf ty (tc:apply-ksubstitution ksubs_ ty))
                                    (setf ty (apply-type-alias-substitutions ty unparsed-ty env))
                                    (when (typep ty 'tc:forall-ty)
                                      (tc-error "Malformed type predicate"
                                                (tc-note unparsed-ty
                                                         "quantified types cannot be used as class predicate arguments")))
                                    (setf ksubs ksubs_)
                                    ty)))))
      (values (tc:make-ty-predicate :class class-name
                                    :types types)
              ksubs))))
