(in-package #:coalton-tests)

(deftest test-extract-delivery-metadata ()
  (multiple-value-bind (type-names class-names coalton-syms coalton-type-names)
      (env:extract-delivery-metadata entry:*global-environment*)
    (is (string= "Integer" (gethash 'coalton:Integer type-names)))
    (is (string= "Result" (gethash 'coalton/classes:Result type-names)))
    (is (string= "Num" (gethash 'coalton/classes:Num class-names)))
    (is (gethash 'coalton/list:length coalton-syms))
    (is (gethash 'coalton/classes:Result coalton-type-names))
    (is (subtypep 'coalton:compiler-metadata-stripped-error 'cl:error))
    (let ((err (make-condition 'coalton:compiler-metadata-stripped-error :operation 'coalton:coalton)))
      (is (eq 'coalton:coalton (coalton:compiler-metadata-stripped-error-operation err))))))

#+sbcl
(progn
  (defun strip-test-source-directories ()
    (remove-duplicates
     (loop :for name :in (asdf:already-loaded-systems)
           :for path := (asdf:system-source-file name)
           :when path :collect (uiop:pathname-directory-pathname path))
     :test #'equal))

  (defun strip-test-app-source ()
    "(cl:defpackage #:strip-test-user-lisp
       (:use #:cl)
       (:export #:unrelated-fn #:unrelated-struct #:make-unrelated-struct))

     (cl:in-package #:strip-test-user-lisp)

     (defun unrelated-fn ()
       \"Unrelated Lisp docstring.\"
       42)

     (defstruct unrelated-struct
       \"Unrelated Lisp struct docstring.\"
       (slot 0))

     (defmethod make-load-form ((obj unrelated-struct) &optional env)
       (make-load-form-saving-slots obj :environment env))

     (cl:defpackage #:strip-test-app
       (:use #:coalton #:coalton-prelude)
       (:local-nicknames
        (#:show #:coalton/show)
        (#:ht #:coalton/hashtable)
        (#:opt #:coalton/optional)
        (#:types #:coalton/types))
       (:export #:run-runtime-checks
                #:show-concrete-type
                #:show-poly-type
                #:show-tuple-type
                #:show-result-type
                #:MyResult
                #:MyOk
                #:MyErr
                #:MyPoint
                #:MyClass
                #:my-op
                #:add-points))

     (cl:in-package #:strip-test-app)
     (named-readtables:in-readtable coalton:coalton)

     (coalton-toplevel
       (define-type (MyResult :e :a)
         \"Custom mixed-case result type.\"
         (MyOk :a)
         (MyErr :e))

       (define-struct MyPoint
         \"Custom mixed-case point struct.\"
         (x F64)
         (y F64))

       (define-class (MyClass :a)
         \"Custom mixed-case class.\"
         (my-op \"Custom class method.\" (:a -> Integer)))

       (define-instance (MyClass Integer)
         (define (my-op x) (+ x 1)))

       (define-exception MyEx
         (MyExVal String))

       (define-resumption (MyResume Integer))

       (declare add-points (MyPoint * MyPoint -> MyPoint))
       (define (add-points a b)
         \"Add two points.\"
         (MyPoint (+ (.x a) (.x b))
                  (+ (.y a) (.y b))))

       (declare run-runtime-checks (Unit -> String))
       (define (run-runtime-checks _)
         (let p = (add-points (MyPoint 1.5d0 2.5d0) (MyPoint 3.5d0 4.5d0)))
         (let r = (the (MyResult String MyPoint) (MyOk p)))
         (let sum = (match r
                      ((MyOk pt) (+ (.x pt) (.y pt)))
                      ((MyErr _) 0.0d0)))
         (let ex-val = (catch (progn (throw (MyExVal \"boom\")) \"bad\")
                         ((MyExVal s) s)))
         (let res-val = (resumable (progn (resume-to (MyResume 77)) 0)
                          ((MyResume n) n)))
         (let h = (ht:new))
         (ht:set! h \"k\" (the Integer 123))
         (let hv = (opt:from-some \"missing\" (ht:get h \"k\")))
         (let repr-str = (show:show-as-string (types:runtime-repr (the (types:Proxy UFix) types:Proxy))))
         (mconcat [ (show:show-as-string sum) \"|\"
                    ex-val \"|\"
                    (show:show-as-string res-val) \"|\"
                    (show:show-as-string hv) \"|\"
                    (show:show-as-string (my-op 9)) \"|\"
                    repr-str ]))

       (declare show-concrete-type (Unit -> String))
       (define (show-concrete-type _)
         (show:show-as-string (type-of (the (MyResult String MyPoint) (MyErr \"x\")))))

       (declare show-poly-type (Unit -> String))
       (define (show-poly-type _)
         (show:show-as-string (type-of (fn (x) (my-op x)))))

       (declare show-tuple-type (Unit -> String))
       (define (show-tuple-type _)
         (show:show-as-string (type-of (Tuple (the Integer 1) \"hi\"))))

       (declare show-result-type (Unit -> String))
       (define (show-result-type _)
         (show:show-as-string (type-of (the (Result String Integer) (Ok 1))))))

     (cl:in-package #:cl-user)
     (named-readtables:in-readtable :standard)")

  (defun strip-test-extra-fasl-source ()
    "(cl:defpackage #:strip-test-extra
       (:use #:coalton #:coalton-prelude))
     (cl:in-package #:strip-test-extra)
     (named-readtables:in-readtable coalton:coalton)
     (coalton-toplevel
       (declare extra-fn (Integer -> Integer))
       (define (extra-fn x) (+ x 1)))
     (cl:in-package #:cl-user)
     (named-readtables:in-readtable :standard)")

  (defun run-strip-subprocess (script-body)
    "Run SCRIPT-BODY in a fresh SBCL image with Coalton and the test app loaded."
    (let* ((directories (strip-test-source-directories))
           (fasl-type (pathname-type (compile-file-pathname "strip-test.lisp"))))
      (uiop:with-temporary-file (:stream app-out :pathname app-src :type "lisp")
        (write-string (strip-test-app-source) app-out)
        :close-stream
        (uiop:with-temporary-file (:stream extra-out :pathname extra-src :type "lisp")
          (write-string (strip-test-extra-fasl-source) extra-out)
          :close-stream
          (uiop:with-temporary-file (:pathname app-fasl :type fasl-type)
            (uiop:with-temporary-file (:pathname extra-fasl :type fasl-type)
              (uiop:with-temporary-file (:stream script-out :pathname script :type "lisp")
                (with-standard-io-syntax
                  (let ((*package* (find-package "CL-USER")))
                    (dolist (form `((require :asdf)
                                    ,@(when asdf:*output-translations-parameter*
                                        `((asdf:initialize-output-translations ',asdf:*output-translations-parameter*)))
                                    (asdf:initialize-source-registry
                                     '(:source-registry
                                       ,@(loop :for dir :in directories :collect `(:directory ,dir))
                                       :ignore-inherited-configuration))
                                    ,@(when (coalton-impl/settings:coalton-release-p)
                                        '((pushnew ':coalton-release *features*)))
                                    (asdf:load-system "coalton")
                                    (assert (not (nth-value 2 (compile-file ,app-src :output-file ,app-fasl :verbose nil :print nil))))
                                    (load ,app-fasl :verbose nil)
                                    (assert (not (nth-value 2 (compile-file ,extra-src :output-file ,extra-fasl :verbose nil :print nil))))
                                    (defparameter ,(intern "*EXTRA-FASL*" "CL-USER") ,extra-fasl)))
                      (print form script-out)))
                  (terpri script-out)
                  (write-string script-body script-out)
                  (terpri script-out))
                :close-stream
                (uiop:run-program
                 (list (namestring sb-ext:*runtime-pathname*)
                       "--noinform" "--no-userinit" "--no-sysinit"
                       "--script" (namestring script))
                 :output *standard-output*
                 :error-output *error-output*))))))))

  (deftest test-strip-compiler-metadata-default ()
    (finishes
      (run-strip-subprocess
       "(defun snapshot-outputs ()
          (list :runtime (coalton:call-coalton-function #'strip-test-app:run-runtime-checks coalton:Unit)
                :concrete (coalton:call-coalton-function #'strip-test-app:show-concrete-type coalton:Unit)
                :poly (coalton:call-coalton-function #'strip-test-app:show-poly-type coalton:Unit)
                :tuple (coalton:call-coalton-function #'strip-test-app:show-tuple-type coalton:Unit)
                :result (coalton:call-coalton-function #'strip-test-app:show-result-type coalton:Unit)))

        (compile 'snapshot-outputs)

        (defun assert-stripped-error (expected-op thunk)
          (let ((caught nil))
            (handler-case (funcall thunk)
              (coalton:compiler-metadata-stripped-error (c)
                (setf caught c)))
            (assert caught () \"Expected compiler-metadata-stripped-error for ~S\" expected-op)
            (assert (eq expected-op (coalton:compiler-metadata-stripped-error-operation caught))
                    ()
                    \"Expected operation ~S, got ~S\"
                    expected-op
                    (coalton:compiler-metadata-stripped-error-operation caught))))

        (let ((before (snapshot-outputs)))
          ;; Sanity check preconditions before stripping
          (assert (documentation 'strip-test-app:add-points 'function))
          (assert (documentation 'strip-test-user-lisp:unrelated-fn 'function))
          (assert (get 'coalton:as ':coalton-macro))
          (assert (find-method #'make-load-form nil (list (find-class 'strip-test-app:MyResult)) nil))
          (assert (find-method #'make-load-form nil (list (find-class 'strip-test-user-lisp:unrelated-struct)) nil))

          ;; Strip with defaults
          (coalton:strip-compiler-metadata)

          (assert (null coalton-impl/entry:*global-environment*))
          (assert coalton-impl/entry:*compiler-metadata-stripped*)

          ;; Runtime execution and TypeScheme source casing are preserved identically
          (let ((after (snapshot-outputs)))
            (assert (equal before after) () \"Outputs differed:~%before=~S~%after=~S\" before after))

          ;; set-type-printing-mode keeps working at runtime
          (assert (eq ':aliases (coalton:set-type-printing-mode ':aliases)))
          (assert (eq ':types (coalton:set-type-printing-mode ':types)))

          ;; Coalton docstrings, plists, make-load-form, and SBCL inline info are cleared
          (assert (null (documentation 'strip-test-app:add-points 'function)))
          (assert (null (documentation 'coalton/list:length 'function)))
          (assert (null (get 'coalton:as ':coalton-macro)))
          (assert (get 'coalton-impl/runtime/optional::cl-optional ':cache))
          (assert (null (find-method #'make-load-form nil (list (find-class 'strip-test-app:MyResult)) nil)))
          (let ((info-fn (symbol-function (find-symbol \"INFO\" \"SB-INT\"))))
            (assert (null (funcall info-fn ':function ':inlining-data 'coalton/list:length)))
            (assert (null (funcall info-fn ':function ':inlinep 'coalton/list:length))))

          ;; Unrelated user Lisp definitions remain untouched
          (assert (string= \"Unrelated Lisp docstring.\"
                           (documentation 'strip-test-user-lisp:unrelated-fn 'function)))
          (assert (= 42 (strip-test-user-lisp:unrelated-fn)))
          (assert (find-method #'make-load-form nil (list (find-class 'strip-test-user-lisp:unrelated-struct)) nil))

          ;; Compiler packages remain present when :unload-packages is NIL
          (assert (find-package \"COALTON-IMPL/PARSER/READER\"))
          (assert (find-package \"COALTON-IMPL/CODEGEN/PROGRAM\"))

          ;; Guardrails signal compiler-metadata-stripped-error with the right operation
          (assert-stripped-error 'coalton:coalton (lambda () (macroexpand-1 '(coalton:coalton 1))))
          (assert-stripped-error 'coalton:coalton-toplevel (lambda () (macroexpand-1 '(coalton:coalton-toplevel))))
          (assert-stripped-error 'coalton:coalton-codegen (lambda () (macroexpand-1 '(coalton:coalton-codegen))))
          (assert-stripped-error 'coalton:define-expression-macro
                                 (lambda () (macroexpand-1 '(coalton:define-expression-macro foo () 1))))
          (assert-stripped-error 'coalton:describe-type-of (lambda () (coalton:describe-type-of 'coalton:True)))
          (assert-stripped-error 'coalton:print-value-db (lambda () (coalton:print-value-db)))
          (assert-stripped-error 'coalton:lookup-code (lambda () (coalton:lookup-code 'coalton/list:length)))
          (assert-stripped-error 'coalton:kind-of (lambda () (coalton:kind-of 'coalton:Integer)))
          (assert-stripped-error 'coalton-impl/entry:codegen (lambda () (coalton-impl/entry:codegen nil)))
          (assert-stripped-error ':load (lambda () (load *extra-fasl* :verbose nil)))

          ;; Idempotency: a second strip call succeeds and preserves TypeScheme source names
          (coalton:strip-compiler-metadata)
          (assert (equal before (snapshot-outputs))))")))

  (deftest test-strip-compiler-metadata-unload-packages ()
    (finishes
      (run-strip-subprocess
       "(defun snapshot-outputs ()
          (list :runtime (coalton:call-coalton-function #'strip-test-app:run-runtime-checks coalton:Unit)
                :concrete (coalton:call-coalton-function #'strip-test-app:show-concrete-type coalton:Unit)
                :poly (coalton:call-coalton-function #'strip-test-app:show-poly-type coalton:Unit)
                :tuple (coalton:call-coalton-function #'strip-test-app:show-tuple-type coalton:Unit)
                :result (coalton:call-coalton-function #'strip-test-app:show-result-type coalton:Unit)))

        (compile 'snapshot-outputs)

        (defun assert-stripped-error (expected-op thunk)
          (let ((caught nil))
            (handler-case (funcall thunk)
              (coalton:compiler-metadata-stripped-error (c)
                (setf caught c)))
            (assert caught () \"Expected compiler-metadata-stripped-error for ~S\" expected-op)
            (assert (eq expected-op (coalton:compiler-metadata-stripped-error-operation caught))
                    ()
                    \"Expected operation ~S, got ~S\"
                    expected-op
                    (coalton:compiler-metadata-stripped-error-operation caught))))

        (defparameter *before* (snapshot-outputs))

        ;; Activate Coalton's readtable before stripping to verify that in-flight
        ;; source loading continues reading subsequent CL forms cleanly after unload.
        (named-readtables:in-readtable coalton:coalton)
        (coalton:strip-compiler-metadata :unload-packages t)

        ;; Subsequent forms in the same stream must still read cleanly.
        (assert (null coalton-impl/entry:*global-environment*))
        (assert (null (named-readtables:find-readtable 'coalton:coalton)))

        ;; Compiler-only packages were deleted
        (dolist (pkg-name '(\"COALTON-IMPL/PARSER/READER\"
                            \"COALTON-IMPL/CODEGEN/PROGRAM\"
                            \"COALTON-IMPL/ANALYSIS/ANALYSIS\"
                            \"COALTON-IMPL/TYPECHECKER/ENVIRONMENT\"
                            \"COALTON-IMPL/REDEF-DETECTION/DEPENDENCIES\"
                            \"COALTON-IMPL/ALGORITHM/AVL-TREE\"
                            \"COALTON-IMPL/SOURCE\"
                            \"COALTON-IMPL/READER\"
                            \"COALTON-IMPL/DEBUG\"
                            \"COALTON-IMPL/FAUX-MACROS\"
                            \"COALTON/DERIVERS\"))
          (assert (null (find-package pkg-name)) () \"Expected package ~A to be unloaded\" pkg-name))

        ;; Runtime kernel and type-printing packages remain loaded
        (dolist (pkg-name '(\"COALTON\"
                            \"COALTON-IMPL/RUNTIME\"
                            \"COALTON-IMPL/GLOBAL-LEXICAL\"
                            \"COALTON-IMPL/UTIL\"
                            \"COALTON-IMPL/SETTINGS\"
                            \"COALTON-IMPL/ENTRY\"
                            \"COALTON-IMPL/STRIP\"
                            \"COALTON-IMPL/TYPECHECKER/TYPE-STRING\"))
          (assert (find-package pkg-name) () \"Expected package ~A to remain loaded\" pkg-name))

        ;; Runtime execution, TypeScheme source casing, and tuple formatting still match
        (assert (equal *before* (snapshot-outputs)))
        (assert (eq ':aliases (coalton:set-type-printing-mode ':aliases)))
        (assert (eq ':types (coalton:set-type-printing-mode ':types)))

        ;; Guardrails still function after unloading compiler packages
        (assert-stripped-error 'coalton:coalton (lambda () (macroexpand-1 '(coalton:coalton 1))))
        (assert-stripped-error 'coalton:coalton-toplevel (lambda () (macroexpand-1 '(coalton:coalton-toplevel))))
        (assert-stripped-error 'coalton:describe-type-of (lambda () (coalton:describe-type-of 'coalton:True)))
        (assert-stripped-error 'coalton:print-value-db (lambda () (coalton:print-value-db)))
        (assert-stripped-error 'coalton-impl/entry:compile (lambda () (coalton-impl/entry:compile nil)))
        (assert-stripped-error ':load (lambda () (coalton-impl/entry:check-compiler-metadata-available ':load)))
        ;; Loading a precompiled Coalton FASL fails cleanly after unloading packages
        (let ((failed nil))
          (handler-case (load *extra-fasl* :verbose nil)
            (error () (setf failed t)))
          (assert failed))

        ;; Unrelated user Lisp definitions remain intact
        (assert (= 42 (strip-test-user-lisp:unrelated-fn)))

        ;; Idempotency after unloading packages
        (coalton:strip-compiler-metadata :unload-packages t)
        (assert (equal *before* (snapshot-outputs)))")))

  (deftest test-strip-compiler-metadata-preserve-options ()
    (finishes
      (run-strip-subprocess
       "(defun show-concrete ()
          (coalton:call-coalton-function #'strip-test-app:show-concrete-type coalton:Unit))
        (compile 'show-concrete)

        (let ((before (show-concrete)))
          (coalton:strip-compiler-metadata :docstrings nil
                                           :compiler-hints nil
                                           :make-load-forms nil
                                           :unload-packages nil)
          (assert (null coalton-impl/entry:*global-environment*))
          (assert (string= before (show-concrete)))
          (assert (documentation 'strip-test-app:add-points 'function))
          (assert (get 'coalton:as ':coalton-macro))
          (assert (find-method #'make-load-form nil (list (find-class 'strip-test-app:MyResult)) nil))
          (assert (find-package \"COALTON-IMPL/PARSER/READER\"))
          (let ((caught nil))
            (handler-case (coalton:describe-type-of 'coalton:True)
              (coalton:compiler-metadata-stripped-error (c)
                (setf caught c)))
            (assert (and caught
                         (eq 'coalton:describe-type-of
                             (coalton:compiler-metadata-stripped-error-operation caught))))))"))))

#+miser
(deftest test-miser-executable-feature-registered ()
  (let* ((pkg (find-package "MISER-INTERNAL/EXT/STRIPPING"))
         (plan-fn (and pkg (find-symbol "PLAN-STRIPPING" pkg)))
         (keeps-fn (and pkg (find-symbol "PLAN-KEEPS-P" pkg))))
    (is (and plan-fn (fboundp plan-fn)))
    (is (and keeps-fn (fboundp keeps-fn)))
    (let ((plan-l1 (funcall plan-fn 1 nil nil))
          (plan-l2 (funcall plan-fn 2 nil nil))
          (plan-l2-keep (funcall plan-fn 2 '(:keep-coalton-compiler t) nil))
          (plan-l3 (funcall plan-fn 3 nil nil)))
      (is (funcall keeps-fn plan-l1 ':coalton-compiler))
      (is (not (funcall keeps-fn plan-l2 ':coalton-compiler)))
      (is (funcall keeps-fn plan-l2-keep ':coalton-compiler))
      (is (not (funcall keeps-fn plan-l3 ':coalton-compiler))))))
