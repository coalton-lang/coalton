;;; Run with: sbcl --dynamic-space-size 4096 --noinform --non-interactive --load mine/tests/run.lisp
;;; Resolve all project paths from this file, independently of the working directory.
(require ':asdf)

(let* ((tests-directory (uiop:pathname-directory-pathname *load-truename*))
       (mine-directory (truename (merge-pathnames "../" tests-directory)))
       (repository (truename (merge-pathnames "../" mine-directory))))
  (load (merge-pathnames "coalton-config.lisp" mine-directory))
  (asdf:initialize-source-registry
   `(:source-registry (:tree ,repository) :inherit-configuration))
  (asdf:load-system "mine-tests"))

(handler-case
    (unless (uiop:symbol-call ':mine-tests ':run-mine-tests)
      (uiop:quit 1))
  (error (condition)
    (format *error-output* "~&Mine test failure: ~A~%" condition)
    (uiop:quit 1)))
(format t "~&All mine tests passed.~%")
