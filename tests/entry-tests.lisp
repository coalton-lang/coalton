(in-package #:coalton-tests)

(uiop:define-package #:coalton-tests/entry-name-preservation
  (:use #:coalton #:coalton-prelude)
  (:export #:identity))

(defun compile-test-file ()
  (test-file "examples/small-coalton-programs/src/fact-fib.coal"))

(defun source-forms (string)
  (let ((*readtable* (copy-readtable nil)))
    (with-input-from-string (stream string)
      (loop :for form := (read stream nil nil)
            :while form
            :collect form))))

#+sbcl
(deftest test-compiler-fasls-across-modes ()
  "Load this compiler's FASLs in a fresh Lisp targeting the other mode."
  (let ((release-p (not (coalton-impl/settings:coalton-release-p)))
        ;; Load the files directly so ASDF cannot rebuild them in the child.
        (fasls (asdf:input-files 'asdf:monolithic-compile-bundle-op "coalton-compiler")))
    (uiop:with-temporary-file (:stream out :pathname script :type "lisp")
      (with-standard-io-syntax
        (print '(require ':asdf) out)
        (print `(mapc #'load ',fasls) out)
        (print `(assert (eq (coalton-impl/settings:coalton-release-p) ,release-p)) out))
      :close-stream
      (finishes
        (uiop:run-program
         (list (namestring sb-ext:*runtime-pathname*) "--noinform" "--no-userinit"
               "--no-sysinit" "--script" (namestring script))
         :environment (cons (if release-p "COALTON_ENV=release" "COALTON_ENV=development")
                            (remove-if (lambda (s) (uiop:string-prefix-p "COALTON_ENV=" s))
                                       (sb-ext:posix-environ)))
         :output *standard-output* :error-output *error-output*)))))

(deftest test-compile-to-lisp ()
  "Test that the Coalton compiler compiles a test file into something that looks like Lisp source."
  (let* ((file (source:make-source-file (compile-test-file)))
         (source-form-types (mapcar #'first
                                    (source-forms (entry:codegen file)))))
    (dolist (expect-type '(defpackage in-package eval-when locally))
      (is (position expect-type source-form-types)
          "Missing expected ~A form in generated code" expect-type))))

(deftest test-compile-to-fasl ()
  "Test that the Coalton compiler compiles a test file into a working .fasl that persists environment updates."
  (flet ((test-sym ()
           (let ((p (find-package "SMALL-COALTON-PROGRAMS/FACT-FIB")))
             (when p
               (intern "FACT" p)))))
    (let ((fact (test-sym)))
      (fmakunbound fact)
      (setf entry:*global-environment* (tc:unset-function entry:*global-environment* fact)))
    (let ((file (source:make-source-file (compile-test-file) :name "test")))
      (let ((*readtable* (copy-readtable nil)))
        (entry:compile file :load t))
      (let ((fact (test-sym)))
        (is (fboundp fact)
            "Test function was bound as side effect of loading fasl")
        (is (= 120 (funcall fact 5))
            "Test function is callable")
        (is (equalp (tc:make-function-env-entry :name fact :arity 1 :inline-p nil)
                    (tc:lookup-function entry:*global-environment* fact :no-error t))
            "Environment was restored")))))

(deftest test-compile-to-fasl-with-polymorphic-declare ()
  "Test that preserved type variable names do not break declared-vs-inferred scheme comparison during compile-file."
  (with-coalton-compilation (:package #:coalton-tests/entry-name-preservation)
    (coalton-toplevel
      (declare identity (:a -> :a))
      (define (identity x)
        x)))
  (is (fboundp 'coalton-tests/entry-name-preservation:identity)
      "Polymorphic identity was bound as side effect of loading fasl"))
