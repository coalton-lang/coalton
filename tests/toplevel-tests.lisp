(in-package #:coalton-tests)

(defun parse-form (string fn)
  "Parse the form in STRING."
  (let ((source (source:make-source-string string :name "test")))
    (with-open-stream (stream (source:source-stream source))
      (parser:with-reader-context stream
        (funcall fn (parser:maybe-read-form stream parser::*coalton-eclector-client*) source)))))

(defun parse-package (string)
  (parse-form string
              (lambda (form source)
                (coalton-impl/parser/toplevel::parse-package
                 (coalton-impl/parser/cursor:make-cursor form source "Unit Test")))))

(deftest declared-constructors-and-function-valued-fields ()
  (check-coalton-types
   "(define-type Callback (MkCallback (Integer -> String)))
    (define-type (Term :a)
      (declare IntLit (Integer -> Term Integer)) \"An integer literal.\"
      (declare Truth (Term Boolean)))"
   '("MkCallback" . "((Integer -> String) -> Callback)")
   '("IntLit" . "(Integer -> Term Integer)")
   '("Truth" . "(Term Boolean)")))

(deftest test-lisp-package ()
  "Lisp packages can be constructed from parsed Coalton package forms."
  (flet ((del-pkg (package-designator)
           (when (find-package package-designator)
             (delete-package package-designator)))
         (ext-syms (p)
           (let ((symbols nil))
             (do-external-symbols (s p)
               (pushnew s symbols))
             symbols))
         (use-pkgs (p)
           (sort (mapcar #'package-name (package-use-list p)) #'string<)))

    (del-pkg 'coalton-unit-test/package-b)
    (del-pkg 'coalton-unit-test/package-a)
    (del-pkg 'coalton-unit-test/package-c)

    (let* ((pkg-a (parse-package
                   "(package coalton-unit-test/package-a
                     (export a b c))"))
           (lisp-pkg-a (coalton-impl/parser/toplevel::lisp-package pkg-a)))
      (is (= 3 (length (ext-syms lisp-pkg-a))))
      (is (equal '("COALTON")
                 (use-pkgs lisp-pkg-a))))

    (let* ((pkg-b (parse-package
     "(package coalton-unit-test/package-b
        (import coalton-unit-test/package-a
          (coalton/list as list))
        (export d e f))"))
           (lisp-pkg-b (coalton-impl/parser/toplevel::lisp-package pkg-b)))
      (is (= 3 (length (ext-syms lisp-pkg-b))))
      (is (equal '("COALTON" "COALTON-UNIT-TEST/PACKAGE-A")
                 (use-pkgs lisp-pkg-b))))

    (let* ((pkg-c (parse-package
     "(package coalton-unit-test/package-c
        (shadow not))"))
           (lisp-pkg-c (coalton-impl/parser/toplevel::lisp-package pkg-c)))
      (is (= 1 (length (package-shadowing-symbols lisp-pkg-c))))
      (is (equal "NOT"
                 (symbol-name (first
                               (package-shadowing-symbols lisp-pkg-c))))))))

(defun declaim-under-locally-p (form &optional under-locally-p)
  (cond
    ((atom form)
     nil)
    ((and under-locally-p
          (eq 'cl:declaim (first form)))
     t)
    (t
     (let ((under-locally-p (or under-locally-p
                                (eq 'cl:locally (first form)))))
       (some (lambda (subform)
               (declaim-under-locally-p subform under-locally-p))
             form)))))

(deftest test-generated-declaims-remain-top-level ()
  "Generated DECLAIM forms must not be nested inside LOCALLY."
  (let* ((package-name (format nil "COALTON-DECL-TOPLEVEL-~A" (gensym)))
         (package (make-package package-name
                                :use '("COALTON" "COALTON-PRELUDE"))))
    (unwind-protect
         (let* ((*package* package)
                (source (source:make-source-string
                         "(declare *width* Integer)
                          (define *width* 400)

                          (declare *aspect-ratio* Fraction)
                          (define *aspect-ratio* 16/9)

                          (declare height-from-aspect-ratio
                            (Integer * Fraction -> Integer))
                          (define (height-from-aspect-ratio width ratio)
                            (floor (/ (into width) ratio)))"
                         :name "test"))
                (program
                  (with-open-stream (stream (source:source-stream source))
                    (parser:with-reader-context stream
                      (parser:read-program stream source))))
                (lisp-form (entry:entry-point program)))
           (is (not (declaim-under-locally-p lisp-form))))
      (delete-package package))))

(defun run-file-program-in-fresh-package (package-name text)
  (when (find-package package-name)
    (delete-package package-name))
  (unwind-protect
       (let ((entry:*global-environment* (tc:make-default-environment))
             (source (source:make-source-string text :name "test")))
         (with-open-stream (stream (source:source-stream source))
           (parser:with-reader-context stream
             (entry:entry-point (parser:read-program stream source ':file)))))
    (when (find-package package-name)
      (delete-package package-name))))

(deftest inline-on-ordinary-values-signals-style-warning ()
  (dolist (text '("(inline) (declare value String) (define value \"value\")"
                  "(declare value String) (inline) (define value \"value\")"
                  "(inline) (define value \"value\")"))
    (let ((package-name (format nil "COALTON-INLINE-VALUE-~A" (gensym)))
          (warnings nil)
          (diagnostics nil))
      (let ((source:*source-diagnostic-hook*
              (lambda (condition) (push condition diagnostics))))
        (handler-bind ((source:source-warning
                         (lambda (condition)
                           (push condition warnings)
                           (muffle-warning condition))))
          (run-file-program-in-fresh-package
           package-name
           (format nil "(package ~A) ~A" package-name text))))
      (is (= 1 (length warnings)))
      (let* ((warning (first warnings))
             (location (source:location (first (source:notes warning)))))
        (is (typep warning 'style-warning))
        (is (eq :style-warning (source:severity warning)))
        (is (equal warnings diagnostics))
        (is (string= "Ineffective inline attribute" (source:message warning)))
        (is (search "inline has no effect on the value VALUE"
                    (princ-to-string warning)))
        (is (string= "(inline)"
                     (source:extract-source-text (source:location-source location)
                                                 (source:location-span location))))))))

(deftest inline-on-callable-bindings-does-not-warn ()
  (let ((package-name (format nil "COALTON-INLINE-CALLABLE-~A" (gensym)))
        (warnings nil))
    (handler-bind ((source:source-warning
                     (lambda (condition)
                       (push condition warnings)
                       (muffle-warning condition))))
      (run-file-program-in-fresh-package
       package-name
       (format nil "(package ~A)
                    (inline)
                    (define (identity x) x)
                    (inline)
                    (define lambda-value (fn (x) x))
                    (inline)
                    (define (nullary) \"value\")
                    (define-class (Witness :a)
                      (witness :a))
                    (inline)
                    (declare constrained (Witness :a => :a))
                    (define constrained witness)
                    (define ordinary \"value\")"
               package-name)))
    (is (null warnings))))

(deftest toplevel-redefinition-dependencies ()
  (with-codegen-test-environment
    (let ((coalton-impl/redef-detection:*dependency-registry*
            (coalton-impl/redef-detection:make-dependency-registry)))
      (codegen-test-compile
       "(define (helper x) x)
        (define (take-key &key (key \"\")) key)
        (define payload \"global\")")
      ;; The standalone extractor also accepts expressions before renaming.
      (is (equal (list (intern "TAKE-KEY"))
                 (coalton-impl/redef-detection:extract-function-dependencies
                  (parse-form "(fn (helper x) (helper (take-key :key x)))"
                              #'parser:parse-expression)
                  entry:*global-environment*)))
      (codegen-test-compile
       "(define (argument-user x) (take-key :key (helper x)))
        (define (default-user x &key (k (helper x))) k)
        (define lambda-user (fn (x &key (k (helper x))) k))
        (define (shadow-user helper &key (k (helper))) k)
        (define (lisp-user) (lisp (-> String) (payload) payload))
        (define (lisp-shadow payload) (lisp (-> String) (payload) payload))")
      (flet ((callers (name)
               (coalton-impl/redef-detection:get-function-callers (intern name))))
        (is (set-equalp (mapcar #'intern '("ARGUMENT-USER" "DEFAULT-USER" "LAMBDA-USER"))
                        (callers "HELPER")))
        (is (equal (list (intern "ARGUMENT-USER")) (callers "TAKE-KEY")))
        (is (equal (list (intern "LISP-USER")) (callers "PAYLOAD")))))))

(deftest exported-define-without-declare-signals-deprecation-warning ()
  "Exported definitions without declares are currently deprecated."
  (let* ((package-name (format nil "COALTON-EXPORTED-NO-DECLARE-~A" (gensym)))
         (captured nil))
    (handler-bind ((coalton:deprecation-warning
                     (lambda (condition)
                       (setf captured condition)
                       (muffle-warning condition))))
      (run-file-program-in-fresh-package
       package-name
       (format nil "(package ~A~%  (export f))~%~%(define (f x) x)"
               package-name)))
    (is captured)
    (is (typep captured 'style-warning))
    (is (typep captured 'source:source-style-warning))
    (is (typep captured 'source:source-warning))
    (is (eq ':style-warning (source:severity captured)))))

(deftest exported-define-with-declare-does-not-signal-deprecation-warning ()
  "Exported definitions with declares do not warn."
  (let* ((package-name (format nil "COALTON-EXPORTED-WITH-DECLARE-~A" (gensym)))
         (captured nil))
    (handler-bind ((coalton:deprecation-warning
                     (lambda (condition)
                       (setf captured condition)
                       (muffle-warning condition))))
      (run-file-program-in-fresh-package
       package-name
       (format nil "(package ~A~%  (export f))~%~%(declare f (:a -> :a))~%(define (f x) x)"
               package-name)))
    (is (null captured))))

(deftest exported-function-valued-define-without-declare-signals-deprecation-warning ()
  "Function-valued definitions also require declares."
  (let* ((package-name (format nil "COALTON-EXPORTED-FN-VALUE-NO-DECLARE-~A" (gensym)))
         (captured nil))
    (handler-bind ((coalton:deprecation-warning
                     (lambda (condition)
                       (setf captured condition)
                       (muffle-warning condition))))
      (run-file-program-in-fresh-package
       package-name
       (format nil "(package ~A~%  (export f))~%~%(define f (fn (x) x))"
               package-name)))
    (is captured)
    (is (typep captured 'style-warning))))

(deftest exported-value-without-declare-signals-deprecation-warning ()
  "All exported definitions require declares, including non-functions."
  (let* ((package-name (format nil "COALTON-EXPORTED-VALUE-NO-DECLARE-~A" (gensym)))
         (captured nil))
    (handler-bind ((coalton:deprecation-warning
                     (lambda (condition)
                       (setf captured condition)
                       (muffle-warning condition))))
      (run-file-program-in-fresh-package
       package-name
       (format nil "(package ~A~%  (export x))~%~%(define x \"value\")"
               package-name)))
    (is captured)
    (is (typep captured 'style-warning))))

(deftest exported-value-with-declare-does-not-signal-deprecation-warning ()
  "Declared exported non-function definitions do not warn."
  (let* ((package-name (format nil "COALTON-EXPORTED-VALUE-WITH-DECLARE-~A" (gensym)))
         (captured nil))
    (handler-bind ((coalton:deprecation-warning
                     (lambda (condition)
                       (setf captured condition)
                       (muffle-warning condition))))
      (run-file-program-in-fresh-package
       package-name
       (format nil "(package ~A~%  (export x))~%~%(declare x String)~%(define x \"value\")"
               package-name)))
    (is (null captured))))

(deftest exported-define-without-declare-can-be-configured-as-error ()
  "The deprecation can be promoted to an error for migration testing."
  (let ((package-name (format nil "COALTON-EXPORTED-DECLARE-ERROR-~A" (gensym)))
        (coalton-impl/settings:*coalton-deprecation-warnings-as-errors* t))
    (signals coalton-impl/typechecker:tc-error
      (run-file-program-in-fresh-package
       package-name
       (format nil "(package ~A~%  (export f))~%~%(define (f x) x)"
               package-name)))))

(defun collect-shadowing-warnings-in-prelude (toplevel-string)
  "Compile TOPLEVEL-STRING in a fresh package using `COALTON' and
`COALTON-PRELUDE', returning all signaled `coalton:shadowing-warning'
conditions and emitted source diagnostics."
  (let* ((package-name (format nil "COALTON-SHADOW-TEST-~A" (gensym)))
         (*package* (make-package package-name :use '("COALTON" "COALTON-PRELUDE")))
         (warnings nil)
         (diagnostics nil))
    (unwind-protect
         (let ((source:*source-diagnostic-hook*
                 (lambda (condition)
                   (push condition diagnostics)))
               (source (source:make-source-string toplevel-string :name "test")))
           (handler-bind ((coalton:shadowing-warning
                            (lambda (condition)
                              (push condition warnings)
                              (muffle-warning condition))))
             (with-open-stream (stream (source:source-stream source))
               (let ((program (parser:with-reader-context stream
                                (parser:read-program stream source))))
                 (entry:entry-point program))))
           (values (nreverse warnings) (nreverse diagnostics)))
      (delete-package *package*))))

(deftest shadowing-global-signals-shadowing-warning ()
  "Lexically shadowing global values, functions, methods, and constructors signals `coalton:shadowing-warning'."
  (multiple-value-bind (warnings diagnostics)
      (collect-shadowing-warnings-in-prelude
       "(define gval 1)
        (define (gfn x) x)
        (define-class (GClass :a)
          (gmethod (:a -> :a)))
        (define-type GType
          (GCtor Integer))
        (define-instance (GClass Integer)
          (define (gmethod gval) gval))
        (define (use-params gval &key (gfn 1)) (+ gval gfn))
        (define (use-forms x)
          (let ((gval 1))
            (+ gval x))
          (let* ((gfn 2))
            (+ gfn x))
          (let GCtor = 3)
          (let (values gmethod _unused) = (values 4 5))
          (match x
            (gval gval))
          ((fn (gval &key (gfn 1)) (+ gval gfn)) 1)
          (rec gfn ((gval 0))
            (if (== gval 0) 0 (gfn (- gval 1))))
          (for ((gval 0 (+ gval 1))) :while (< gval 1) Unit)
          (for* ((gfn 0 (+ gfn 1))) :while (< gfn 1) Unit)
          (let _ = [gval :for gval :in [1 2]])
          (let _ = (do (gval <- (Some 1)) (pure gval)))
          (+ GCtor gmethod))")
    (is (= 16 (length warnings)))
    (is (equal warnings diagnostics))
    (dolist (warning warnings)
      (is (typep warning 'coalton:shadowing-warning))
      (is (typep warning 'source:source-style-warning))
      (is (typep warning 'source:source-warning))
      (is (typep warning 'style-warning))
      (is (not (typep warning 'coalton:deprecation-warning)))
      (is (eq ':style-warning (source:severity warning)))
      (is (string= "Shadowed global variable" (source:message warning))))
    (let ((rendered (mapcar #'princ-to-string warnings)))
      (is (some (lambda (s) (search "shadows global value GVAL" s)) rendered))
      (is (some (lambda (s) (search "shadows global function GFN" s)) rendered))
      (is (some (lambda (s) (search "shadows global method GMETHOD" s)) rendered))
      (is (some (lambda (s) (search "shadows global constructor GCTOR" s)) rendered)))
    (let* ((first-warning (first warnings))
           (location (source:location (first (source:notes first-warning)))))
      (is (string= "gval"
                   (source:extract-source-text (source:location-source location)
                                               (source:location-span location)))))))

(deftest shadowing-warning-muffles-independently ()
  "Muffling `coalton:shadowing-warning' does not suppress other style warnings."
  (let ((package-name (format nil "COALTON-SHADOW-MUFFLE-~A" (gensym)))
        (other-warnings nil)
        (shadow-warnings nil))
    (handler-bind ((coalton:shadowing-warning
                     (lambda (condition)
                       (push condition shadow-warnings)
                       (muffle-warning condition)))
                   (source:source-warning
                     (lambda (condition)
                       (push condition other-warnings)
                       (muffle-warning condition))))
      (run-file-program-in-fresh-package
       package-name
       (format nil "(package ~A~%  (export f))~%~%(inline)~%(define val \"v\")~%(define (f val) val)"
               package-name)))
    (is (= 1 (length shadow-warnings)))
    (is (= 2 (length other-warnings)))
    (is (some (lambda (c) (typep c 'coalton:deprecation-warning)) other-warnings))
    (is (some (lambda (c) (string= "Ineffective inline attribute" (source:message c)))
              other-warnings))))

(deftest shadowing-warning-edge-cases ()
  "Check nested rebinding, dynamic-bind, match constructors, package resolution, and standalone expressions."
  ;; Nested rebinding warns once; sibling branches warn separately; dynamic-bind does not warn.
  (multiple-value-bind (warnings)
      (collect-shadowing-warnings-in-prelude
       "(define g 1)
        (declare *dyn* Integer)
        (define *dyn* 1)
        (define (nested g)
          (let* ((g (+ g 1)))
            (let g = (+ g 2))
            g))
        (define (siblings x)
          (match x
            ((Some g) g)
            ((None) (let ((g 0)) g))))
        (define (dynamic-ok)
          (dynamic-bind ((*dyn* 2))
            (let *dyn* = 3)
            *dyn*))")
    (is (= 3 (length warnings))))

  ;; Match constructor variable gets Pattern warning only; non-match constructor binding warns.
  (let* ((package-name (format nil "COALTON-SHADOW-CTOR-~A" (gensym)))
         (*package* (make-package package-name :use '("COALTON" "COALTON-PRELUDE")))
         (shadow-warnings nil)
         (pattern-warnings nil))
    (unwind-protect
         (let ((source (source:make-source-string
                        "(define-type Box (Box Integer))
                         (define (use-match b)
                           (match b
                             ((Box x) x)))
                         (define (bad-match b)
                           (match b
                             (Box 0)))
                         (define (shadow-ctor)
                           (let ((Box 1)) Box))"
                        :name "test")))
           (handler-bind ((coalton:shadowing-warning
                            (lambda (c)
                              (push c shadow-warnings)
                              (muffle-warning c)))
                          (source:source-warning
                            (lambda (c)
                              (when (string= "Pattern warning" (source:message c))
                                (push c pattern-warnings))
                              (muffle-warning c))))
             (with-open-stream (stream (source:source-stream source))
               (entry:entry-point
                (parser:with-reader-context stream
                  (parser:read-program stream source))))))
      (delete-package *package*))
    (is (= 1 (length pattern-warnings)))
    (is (= 1 (length shadow-warnings))))

  ;; Same-spelling unimported symbol does not warn; imported global does with package qualification.
  (let* ((pkg-a-name (format nil "COALTON-SHADOW-A-~A" (gensym)))
         (pkg-b-name (format nil "COALTON-SHADOW-B-~A" (gensym)))
         (saved-env entry:*global-environment*)
         (warnings-unimported nil)
         (warnings-imported nil))
    (unwind-protect
         (progn
           (let* ((pkg-a (make-package pkg-a-name :use '("COALTON" "COALTON-PRELUDE")))
                  (sym (intern "SHARED-VAL" pkg-a)))
             (export sym pkg-a)
             (let ((*package* pkg-a)
                   (source (source:make-source-string
                            "(declare shared-val Integer) (define shared-val 1)"
                            :name "test")))
               (with-open-stream (stream (source:source-stream source))
                 (setf entry:*global-environment*
                       (nth-value 1
                                  (entry:entry-point
                                   (parser:with-reader-context stream
                                     (parser:read-program stream source))))))))
           ;; Package B does NOT import pkg-a: local symbol SHARED-VAL is distinct.
           (let ((*package* (make-package pkg-b-name :use '("COALTON" "COALTON-PRELUDE")))
                 (source (source:make-source-string
                          "(define (f shared-val) shared-val)"
                          :name "test")))
             (handler-bind ((coalton:shadowing-warning
                              (lambda (c)
                                (push c warnings-unimported)
                                (muffle-warning c))))
               (with-open-stream (stream (source:source-stream source))
                 (entry:entry-point
                  (parser:with-reader-context stream
                    (parser:read-program stream source))))))
           ;; Package C imports pkg-a: SHARED-VAL resolves to pkg-a:shared-val.
           (let* ((pkg-c (make-package (format nil "COALTON-SHADOW-C-~A" (gensym))
                                       :use (list "COALTON" "COALTON-PRELUDE" pkg-a-name)))
                  (*package* pkg-c)
                  (source (source:make-source-string
                           "(define (f shared-val) shared-val)"
                           :name "test")))
             (unwind-protect
                  (handler-bind ((coalton:shadowing-warning
                                   (lambda (c)
                                     (push c warnings-imported)
                                     (muffle-warning c))))
                    (with-open-stream (stream (source:source-stream source))
                      (entry:entry-point
                       (parser:with-reader-context stream
                         (parser:read-program stream source)))))
               (delete-package pkg-c)))
           ;; Standalone (coalton ...) expression entry point also warns.
           (let* ((pkg-d (make-package (format nil "COALTON-SHADOW-D-~A" (gensym))
                                       :use (list "COALTON" "COALTON-PRELUDE" pkg-a-name)))
                  (*package* pkg-d)
                  (expr-warnings nil)
                  (source (source:make-source-string "(let ((shared-val 2)) shared-val)" :name "test")))
             (unwind-protect
                  (handler-bind ((coalton:shadowing-warning
                                   (lambda (c)
                                     (push c expr-warnings)
                                     (muffle-warning c))))
                    (with-open-stream (stream (source:source-stream source))
                      (entry:expression-entry-point
                       (parser:with-reader-context stream
                         (parser:read-expressions stream source)))))
               (delete-package pkg-d))
             (is (= 1 (length expr-warnings)))))
      (setf entry:*global-environment* saved-env)
      (when (find-package pkg-b-name) (delete-package pkg-b-name))
      (when (find-package pkg-a-name) (delete-package pkg-a-name)))
    (is (null warnings-unimported))
    (is (= 1 (length warnings-imported)))
    (is (search (format nil "~A:SHARED-VAL" pkg-a-name)
                (princ-to-string (first warnings-imported))))))
