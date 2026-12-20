;;; Run with: miser mine/tests/run.lisp
;;; Resolve all project paths from this file, independently of the working directory.
(require "asdf")

(load (merge-pathnames "../coalton-config.lisp" (uiop:pathname-directory-pathname *load-truename*)))
(asdf:load-system "mine-tests")

(handler-case
    (unless (uiop:symbol-call ':mine-tests ':run-mine-tests)
      (uiop:quit 1))
  (error (condition)
    (format *error-output* "~&Mine test failure: ~A~%" condition)
    (uiop:quit 1)))
(format t "~&All mine tests passed.~%")
