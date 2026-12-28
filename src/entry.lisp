(defpackage #:coalton-impl/entry
  (:use
   #:cl)
  (:shadow
   #:compile)
  (:local-nicknames
   (#:settings #:coalton-impl/settings)
   (#:util #:coalton-impl/util)
   (#:algo #:coalton-impl/algorithm)
   (#:parser #:coalton-impl/parser)
   (#:source #:coalton-impl/source)
   (#:tc #:coalton-impl/typechecker)
   (#:analysis #:coalton-impl/analysis)
   (#:codegen #:coalton-impl/codegen))
  (:export
   #:*global-environment*
   #:*compiler-metadata-stripped*
   #:signal-compiler-metadata-stripped  ; FUNCTION
   #:check-compiler-metadata-available  ; FUNCTION
   #:entry-point                        ; FUNCTION
   #:expression-entry-point             ; FUNCTION
   #:codegen                            ; FUNCTION
   #:compile                            ; FUNCTION
   #:compile-coalton-toplevel           ; FUNCTION
   #:compile-to-lisp                    ; FUNCTION
   ))

(in-package #:coalton-impl/entry)

(defvar *global-environment* (tc:make-default-environment))

(defvar *compiler-metadata-stripped* nil
  "True after COALTON:STRIP-COMPILER-METADATA has stripped Coalton's compiler metadata.")

(define-condition coalton:compiler-metadata-stripped-error (error)
  ((operation :initarg :operation
              :initform nil
              :reader coalton:compiler-metadata-stripped-error-operation))
  (:documentation "Signaled when a Coalton compiler or environment-inspection operation is attempted after COALTON:STRIP-COMPILER-METADATA has run.")
  (:report (lambda (condition stream)
             (let ((operation (coalton:compiler-metadata-stripped-error-operation condition)))
               (cond
                 (operation
                  (format stream
                          "Cannot perform ~S because Coalton compiler metadata has been stripped via COALTON:STRIP-COMPILER-METADATA."
                          operation))
                 (t
                  (format stream
                          "Coalton compiler metadata has been stripped via COALTON:STRIP-COMPILER-METADATA.")))))))

(defun signal-compiler-metadata-stripped (&optional operation)
  "Signal COALTON:COMPILER-METADATA-STRIPPED-ERROR for OPERATION."
  (error 'coalton:compiler-metadata-stripped-error :operation operation))

(defun check-compiler-metadata-available (&optional operation)
  "Signal COALTON:COMPILER-METADATA-STRIPPED-ERROR if compiler metadata has been stripped."
  (when *compiler-metadata-stripped*
    (signal-compiler-metadata-stripped operation))
  (values))

(defun warn-ineffective-inline-attributes (program env)
  (declare (type parser:program program)
           (type tc:environment env))
  (dolist (form (append (parser:program-defines program)
                       (parser:program-declares program)))
    (multiple-value-bind (attribute name)
        (etypecase form
          (parser:toplevel-define
           (values (parser:toplevel-define-inline form)
                   (parser:node-variable-name (parser:toplevel-define-name form))))
          (parser:toplevel-declare
           (values (parser:toplevel-declare-inline form)
                   (parser:identifier-src-name (parser:toplevel-declare-name form)))))
      (when (and attribute
                 (not (tc:lookup-function env name :no-error t)))
        (source:style-warn "Ineffective inline attribute"
                           (source:note attribute
                                        "inline has no effect on the value ~A" name))))))

(defun instance-selection-vector (selections)
  "Keep the first occurrence of each choice in this batch. Choices already
in the compiling environment must still be recorded in the client's FASL."
  (let ((seen (make-hash-table :test #'eq)))
    (coerce
     (loop :for selection :in selections
           :for (pred instance) := selection
           :for types := (unless (eq pred ':closed-class) (tc:ty-predicate-types pred))
           :for heads := (alexandria:ensure-gethash instance seen (make-hash-table :test #'equalp))
           :unless (gethash types heads)
             :do (setf (gethash types heads) t)
             :and :collect selection)
     'simple-vector)))

(defun entry-point (program)
  (check-compiler-metadata-available 'entry-point)
  (let* ((selections nil)
         (tc:*defer-instance-validation* t)
         (tc:*changed-instance-classes* nil)
         (tc:*instance-selection-hook*
           (lambda (pred instance)
             (push (list pred instance (or *compile-file-truename* *load-truename*
                                          (package-name *package*))) selections))))
    (multiple-value-bind (code env) (tc:with-shared-metadata () (%entry-point program))
      (setf env (tc:register-instance-selections env (instance-selection-vector selections)))
      (dolist (class tc:*changed-instance-classes*) (tc:validate-instance-selections env class))
      (values code env))))

(defun define-program-types-and-classes (program env)
  "Typecheck and register types, structs, aliases, and classes in dependency order."
  (let ((types (parser:program-types program))
        (structs (parser:program-structs program))
        (aliases (parser:program-type-aliases program))
        (classes (parser:program-classes program)))
    (flet ((def-name (def)
             (parser:identifier-src-name (parser:type-definition-name def)))
           (cls-name (cls)
             (parser:identifier-src-name (parser:toplevel-define-class-name cls)))
           (ref-classes (def)
             (mapcar #'parser:identifier-src-name (parser:collect-referenced-classes def)))
           (ref-types (item)
             (mapcar #'parser:tycon-name (parser:collect-referenced-types item))))
      (let* ((all-type-defs (append types structs aliases))
             (local-class-names (mapcar #'cls-name classes)))
        (unless (and classes
                     (some (lambda (def)
                             (intersection (ref-classes def) local-class-names :test #'eq))
                           all-type-defs))
          (multiple-value-bind (type-definitions instances env)
              (tc:toplevel-define-type types structs aliases env)
            (unless (settings:coalton-release-p)
              (tc:validate-gadt-redefinitions *global-environment* env
                                              (mapcar #'tc:type-definition-name type-definitions)))
            (multiple-value-bind (class-definitions env)
                (tc:toplevel-define-class classes env)
              (return-from define-program-types-and-classes
                (values type-definitions instances class-definitions env)))))
        ;; Duplicates may span waves that will be checked separately.
        (tc:check-duplicate-type-definitions all-type-defs)
        (tc:check-duplicate-class-definitions classes)
        (let ((type-by-name (make-hash-table :test #'eq))
              (class-by-name (make-hash-table :test #'eq)))
          (dolist (def all-type-defs)
            (setf (gethash (def-name def) type-by-name) def))
          (dolist (cls classes)
            (setf (gethash (cls-name cls) class-by-name) cls))
          (flet ((item-edges (item)
                   (nconc (loop :for tname :in (remove-duplicates (ref-types item) :test #'eq)
                                :for target := (gethash tname type-by-name)
                                :when target :collect target)
                          (loop :for cname :in (remove-duplicates (ref-classes item) :test #'eq)
                                :for target := (gethash cname class-by-name)
                                :when target :collect target))))
            (let* ((graph (nconc (loop :for def :in all-type-defs
                                       :collect (cons def (item-edges def)))
                                 (loop :for cls :in classes
                                       :collect (cons cls (item-edges cls)))))
                   (sccs (algo:tarjan-scc graph))
                   (type-definitions nil)
                   (instances nil)
                   (class-definitions nil))
              (dolist (scc sccs)
                (let ((scc-types (remove-if-not (lambda (x) (typep x 'parser:type-definition)) scc))
                      (scc-classes (remove-if-not (lambda (x) (typep x 'parser:toplevel-define-class)) scc)))
                  (when (and scc-types scc-classes)
                    (let ((first-type (find-if (lambda (d) (member d scc-types :test #'eq)) all-type-defs))
                          (first-class (find-if (lambda (c) (member c scc-classes :test #'eq)) classes)))
                      (tc:tc-error "Cyclic type and class definitions"
                                   (tc:tc-note first-type
                                               "type ~S and class ~S cannot be defined in a cycle through constructor constraints"
                                               (def-name first-type)
                                               (cls-name first-class))
                                   (tc:tc-secondary-location
                                    (parser:toplevel-define-class-head-location first-class)
                                    "class ~S defined here"
                                    (cls-name first-class)))))))
              (loop :while sccs
                    :do (if (typep (first (first sccs)) 'parser:type-definition)
                            (let ((wave-set (make-hash-table :test #'eq)))
                              (loop :while (and sccs (typep (first (first sccs)) 'parser:type-definition))
                                    :do (dolist (d (pop sccs))
                                          (setf (gethash d wave-set) t)))
                              (let ((ready-types (remove-if-not (lambda (d) (gethash d wave-set)) types))
                                    (ready-structs (remove-if-not (lambda (d) (gethash d wave-set)) structs))
                                    (ready-aliases (remove-if-not (lambda (d) (gethash d wave-set)) aliases)))
                                (multiple-value-bind (wave-types wave-instances next-env)
                                    (tc:toplevel-define-type ready-types ready-structs ready-aliases env)
                                  (unless (settings:coalton-release-p)
                                    (tc:validate-gadt-redefinitions *global-environment* next-env
                                                                    (mapcar #'tc:type-definition-name wave-types)))
                                  (setf env next-env
                                        type-definitions (append type-definitions wave-types)
                                        instances (append instances wave-instances)))))
                            (let ((wave-set (make-hash-table :test #'eq)))
                              (loop :while (and sccs (typep (first (first sccs)) 'parser:toplevel-define-class))
                                    :do (dolist (c (pop sccs))
                                          (setf (gethash c wave-set) t)))
                              (let ((ready-classes (remove-if-not (lambda (c) (gethash c wave-set)) classes)))
                                (multiple-value-bind (wave-classes next-env)
                                    (tc:toplevel-define-class ready-classes env)
                                  (setf env next-env
                                        class-definitions (append class-definitions wave-classes)))))))
              (values type-definitions instances class-definitions env))))))))

(defun %entry-point (program)
  (declare (type parser:program program))

  (let ((*package* (parser:program-lisp-package program))

        (orig-program program)
        (program (parser:rename-variables program))

        (env *global-environment*))

    (setf (parser:program-defines program)
          (tc:resolve-control-flow (parser:program-defines program)))
    (setf (parser:program-instances program)
          (tc:resolve-control-flow (parser:program-instances program)))

    (multiple-value-bind (type-definitions instances class-definitions env)
        (define-program-types-and-classes program env)

        (let ((all-instances
                (append instances
                        (parser:program-instances program)
                        (tc:derive-class-instances (parser:program-types program)
                                                   (parser:program-structs program)
                                                   env)))) 

          (multiple-value-bind (ty-instances env)
              (tc:toplevel-define-instance all-instances env)


            (multiple-value-bind (toplevel-definitions env)
                (tc:toplevel-define (parser:program-defines program)
                                    (parser:program-declares program)
                                    env)

              (multiple-value-bind (toplevel-instances)
                  (tc:toplevel-typecheck-instance ty-instances
                                                  all-instances
                                                  env)

                (setf env (tc:toplevel-specialize (parser:program-specializations program) env))

                (let ((monomorphize-table (make-hash-table :test #'eq))

                      (inline-p-table (make-hash-table :test #'eq))

                      (calling-convention-table (make-hash-table :test #'eq))

                      (translation-unit
                        (tc:make-translation-unit
                         :types type-definitions
                         :definitions toplevel-definitions
                         :classes class-definitions
                         :instances toplevel-instances
                         :lisp-forms (parser:program-lisp-forms program)
                         :package *package*)))

                  (loop :for define :in (parser:program-defines program)
                        :for name := (parser:node-variable-name (parser:toplevel-define-name define))
                        :when (parser:toplevel-define-monomorphize define)
                          :do (setf (gethash name monomorphize-table) t)
                        :when (parser:toplevel-define-inline define)
                          :do (setf (gethash name inline-p-table) t)
                        :when (parser:toplevel-define-calling-convention define)
                          :do (setf (gethash name calling-convention-table)
                                    (parser:keyword-src-name
                                     (parser:attribute-calling-convention-type
                                      (parser:toplevel-define-calling-convention define)))))

                  (loop :for declare :in (parser:program-declares program)
                        :for name := (parser:identifier-src-name (parser:toplevel-declare-name declare))
                        :when (parser:toplevel-declare-monomorphize declare)
                          :do (setf (gethash name monomorphize-table) t)
                        :when (parser:toplevel-declare-inline declare)
                          :do (setf (gethash name inline-p-table) t)
                        :when (parser:toplevel-declare-calling-convention declare)
                          :do (setf (gethash name calling-convention-table)
                                    (parser:keyword-src-name
                                     (parser:attribute-calling-convention-type
                                      (parser:toplevel-declare-calling-convention declare)))))

                  (loop :for ty-instance :in ty-instances
                        :for parsed-instance :in all-instances
                        :for instance-sym := (tc:ty-class-instance-codegen-sym ty-instance)
                        :for global-p := (null (cdr (tc:instance-dictionary-signature ty-instance)))
                        :for method-codegen-inline-p := (tc:ty-class-instance-method-codegen-inline-p ty-instance)
                        :for method-codegen-syms := (tc:ty-class-instance-method-codegen-syms ty-instance)
                        :for class := (tc:lookup-class env (tc:ty-predicate-class (tc:ty-class-instance-predicate ty-instance)))
                        :for class-methods := (tc:ty-class-unqualified-methods class)
                        :do (loop :for (method-codegen-sym . inline-p) :in method-codegen-inline-p
                                  :do (when inline-p (setf (gethash method-codegen-sym inline-p-table) t)))
                            (loop :for class-method :in class-methods
                                  :for method-name := (tc:ty-class-method-name class-method)
                                  :for method-codegen-sym :in method-codegen-syms
                                  :for parsed-method := (find method-name
                                                              (parser:toplevel-define-instance-methods parsed-instance)
                                                              :key (lambda (m)
                                                                     (parser:node-variable-name
                                                                      (parser:instance-method-definition-name m))))
                                  ;; A contextual initializer is not a direct method entry,
                                  ;; even if the value it produces is a function.
                                  :do (setf env (tc:set-method-inline env method-name instance-sym
                                                                    (when (or global-p (parser:binding-function-p parsed-method))
                                                                      method-codegen-sym)))
                                  :when (parser:instance-method-definition-calling-convention parsed-method)
                                    :do (setf (gethash method-codegen-sym calling-convention-table)
                                              (parser:keyword-src-name
                                               (parser:attribute-calling-convention-type
                                                (parser:instance-method-definition-calling-convention parsed-method))))))

                  (analysis:analyze-translation-unit translation-unit env)
                  (analysis:find-global-shadowing orig-program env)

                  (multiple-value-bind (code env)
                      (codegen:compile-translation-unit translation-unit
                                                       monomorphize-table
                                                       inline-p-table
                                                       env
                                                       calling-convention-table)
                    (warn-ineffective-inline-attributes program env)
                    (values code env))))))))))


;; When loading a native FASL, ECL can evaluate LOAD-TIME-VALUE before
;; reconstructing the quoted predicates and instances it references.
;; For a quoted SELECTION-LOAD-ACTION, MAKE-LOAD-FORM returns the
;; registration code as the creation form. ECL then reconstructs those
;; objects before registering the expression's instance selections.
#+ecl
(defstruct selection-load-action
  (form nil :type list :read-only t))

#+ecl
(defmethod make-load-form ((action selection-load-action) &optional environment)
  (declare (ignore environment))
  (selection-load-action-form action))

(defun make-type-variable-reservation (metadata)
  ;; The allocator covers IDs created during this compilation, even those
  ;; stored only in generated code. Scan this batch of typechecker metadata
  ;; for higher IDs imported from another image.
  `(tc:ensure-next-variable-id-at-least
    ,(max (1- tc:*next-variable-id*) (tc:max-type-variable-id metadata))))

(defun expression-entry-point (node)
  (check-compiler-metadata-available 'expression-entry-point)
  (let* ((selections nil)
         (tc:*instance-selection-hook*
           (lambda (pred instance)
             (push (list pred instance (or *compile-file-truename* *load-truename*
                                          (package-name *package*))) selections)))
         (code (tc:with-fundep-errors ((source:location node) *global-environment*)
                 (%expression-entry-point node)))
         (selections (instance-selection-vector selections)))
    (setf *global-environment* (tc:register-instance-selections *global-environment* selections))
    (let ((register `(progn
                       (check-compiler-metadata-available ':load)
                       ,(make-type-variable-reservation selections)
                       (setf *global-environment*
                             (tc:register-instance-selections *global-environment*
                                                              ,(util:runtime-quote selections)))
                       nil)))
      `(progn
         (load-time-value
          #+ecl ',(make-selection-load-action :form register)
          #-ecl ,register
          t)
         ,code))))

(defun discharge-fundep-preds (env preds subs)
  "Remove PREDS that instance resolution with functional dependency improvement
fully discharges. REDUCE-CONTEXT cannot discharge predicates whose instance
contexts mention variables determined only by functional dependencies."
  (remove-if (lambda (pred)
               (null (tc:solve-fundeps env (list pred) subs)))
             preds))

(defun %expression-entry-point (node)
  (declare (type parser:node node))

  (let ((env *global-environment*)
        (orig-node node))

    (multiple-value-bind (ty preds accessors node subs pending)
        (tc:infer-expression-for-defaulting (tc:resolve-control-flow (parser:rename-variables node))
                                            (tc:make-variable :kind tc:+kstar+ :allow-result-p t)
                                            nil (tc:make-tc-env :env env))

      (multiple-value-bind (preds accessors subs parameters pending)
          (tc:solve-expression-fields preds accessors subs env pending)
        (declare (ignore parameters))
        (when accessors
          (tc:tc-error "Ambiguous accessor"
                       (source:note (first accessors)
                                    "accessor is ambiguous")))

        (multiple-value-setq (preds subs)
          (tc:default-builder-context env nil preds subs :outward ty :pending pending))

        (let* ((preds (discharge-fundep-preds env (tc:reduce-context env preds subs) subs))
               (subs (tc:compose-substitution-lists
                      (tc:default-subs env nil preds)
                      subs))
               (preds (discharge-fundep-preds env (tc:reduce-context env preds subs) subs))

               (node (tc:apply-substitution subs node))
               (ty (tc:apply-substitution subs ty))

               (qual-ty (tc:qualify preds ty))
               (scheme (tc:quantify (tc:type-variables qual-ty) qual-ty)))

          (analysis:analyze-expression-patterns node env)
          (when (null preds)
            (analysis:find-global-shadowing orig-node env)
            (return-from %expression-entry-point
              (codegen:codegen-expression
               (codegen:optimize-expression-node
                (codegen:translate-expression node nil env)
                env)
               env)))

          (tc:tc-error "Unable to codegen"
                       (tc:tc-note node
                                   "expression has ambiguous type ~A"
                                   (tc:type-to-string scheme env))
                       (tc:tc-note node
                                   "Add a type assertion with THE to resolve ambiguity")))))))

(defmacro with-environment-updates (updates &body body)
  "Collect environment updates into a vector bound to UPDATES."
  `(let* ((,updates (make-array 0 :adjustable t :fill-pointer 0))
          (tc:*update-hook* (lambda (name arg-list)
                              (vector-push-extend (cons name arg-list) ,updates))))
     ,@body))

(defun final-environment-updates (log)
  "Discard intermediate optimizer bodies and function entrypoints. No other
environment updater reads either table, so only their last writes matter."
  (let ((code (make-hash-table :test #'eq))
        (functions (make-hash-table :test #'eq))
        (updates nil))
    (loop :for i :downfrom (1- (length log)) :to 0
          :for update := (aref log i)
          :for (fn name) := update
          :for seen := (case fn
                         (tc:set-code code)
                         ((tc:set-function tc:unset-function) functions))
          :unless (and seen (gethash name seen))
            :do (when seen (setf (gethash name seen) t))
                (push update updates))
    updates))

(defun make-environment-updater (update-log)
  "Produce source form of the contents of an environment UPDATE-LOG (i.e., calls to functions in typechecker/environment)."
  (let* ((updates (final-environment-updates update-log))
         (type-names (unless (settings:coalton-release-p)
                       (loop :for (fn name) :in updates
                             :when (eq fn 'tc:set-type) :collect name))))
    `(progn
       (check-compiler-metadata-available ':load)
       ;; Overlap checks can allocate fresh variables during replay.
       ,(make-type-variable-reservation updates)
       (let ((env *global-environment*)
             (tc:*defer-instance-validation* t)
             (tc:*changed-instance-classes* nil))
         ,@(loop :for (fn . args) :in updates
                 :collect `(setf env (,fn env ,@(mapcar #'util:runtime-quote args))))
         (dolist (class tc:*changed-instance-classes*) (tc:validate-instance-selections env class))
         ,@(when type-names
             `((tc:validate-gadt-redefinitions *global-environment* env ',type-names)))
         (setf *global-environment* env)
         nil))))

(defun compile-coalton-toplevel (program)
  "Compile PROGRAM and return a single form suitable for direct inclusion by Lisp compiler. For implementing coalton-toplevel macro."
  (check-compiler-metadata-available 'compile-coalton-toplevel)
  (with-environment-updates updates
    (multiple-value-bind (program env)
        (entry-point program)
      (setf *global-environment* env)
      `(progn
         ,(make-prologue)
         ,(make-environment-updater updates)
         ,program))))

(defun make-prologue ()
  "Return source form of an assertion that prevents mixing development and release modes
or loading compiled Coalton code after compiler metadata has been stripped."
  `(eval-when (:load-toplevel)
     (check-compiler-metadata-available ':load)
     (unless (eq (settings:coalton-release-p) ,(settings:coalton-release-p))
       ,(if (settings:coalton-release-p)
            `(error "~A was compiled in release mode but loaded in development."
                    ,(or *compile-file-pathname* *load-truename*))
            `(error "~A was compiled in development mode but loaded in release."
                    ,(or *compile-file-pathname* *load-truename*))))))

(defun print-form (stream form &optional (package "CL"))
  "Print a FORM to a STREAM, separated by 2 lines."
  (with-standard-io-syntax
    (let ((*package* (find-package package))
          (*print-case* ':downcase)
          ;; *print-circle* t allows gensym-generated, uninterned
          ;; *symbols to serve as variables in readable source.
          (*print-circle* t)
          (*print-pretty* t)
          (*print-right-margin* 80))
      (prin1 form stream)
      (terpri stream)
      (terpri stream))))

(defun compile-to-lisp (source output)
  "Read Coalton source from SOURCE and write Lisp source to OUTPUT. NAME may be the filename related to the input stream."
  (declare (optimize (debug 3)))
  (check-compiler-metadata-available 'compile-to-lisp)
  (source:with-source-text-cache
    (with-open-stream (stream (source:source-stream source))
      (parser:with-reader-context stream
        (with-environment-updates updates
          (let* ((program (parser:read-program stream source ':file))
                 (program-text (entry-point program))
                 (program-package (parser:program-package program))
                 (package-name (parser:toplevel-package-name program-package)))
            (print-form output (make-prologue))
            (print-form output (make-environment-updater updates))
            (print-form output (parser:make-defpackage program-package))
            (print-form output `(in-package ,package-name))
            ;; coalton-impl/codegen/program:compile-translation-unit wraps
            ;; definitions in progn to provide a single expression as the
            ;; macroexpansion of coalton-toplevel: unwrap for better
            ;; readability
            (dolist (form (cdr program-text))
              (print-form output form package-name))))))))

(defun codegen (source)
  "Compile Coalton source from SOURCE and return Lisp program text. NAME may be the filename related to the input stream."
  (check-compiler-metadata-available 'codegen)
  (with-output-to-string (output)
    (compile-to-lisp source output)))

(defun compile (source &key (load t) (output-file nil))
   "Compile Coalton code in SOURCE, returning the pathname of the generated .fasl file. If OUTPUT-FILE is nil, the built-in compiler default output location will be used."
   (check-compiler-metadata-available 'compile)
   (uiop:with-temporary-file (:stream lisp-stream
                              :pathname lisp-file
                              :type "lisp"
                              :direction ':output)
     (compile-to-lisp source lisp-stream)
     :close-stream
     (cond ((null output-file)
            (setf output-file (compile-file lisp-file)))
           (t
            (compile-file lisp-file :output-file output-file)))
     (when load
       (load output-file))
     output-file))
