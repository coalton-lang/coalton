;;;; image.lisp -- Prepare Coalton images and launch compiler workers.

(defpackage #:mine/runtime/image
  (:use #:cl)
  (:export #:prepare #:save-runtime-world))

(in-package #:mine/runtime/image)

(defun prepare (&key release)
  (unless (eq release (coalton-impl/settings:coalton-release-p))
    (error "Expected Coalton in ~:[development~;release~] mode." release))
  (mine/runtime/asdf-setup:prepare
   '("asdf" "miser-socket" "miser-thread" "miser-concurrency"
     "miser-gray" "miser-term" "miser-ffi" "miser-prof" "miser-deflate"
     "miser-fiber")))

(defun runtime-main ()
  (mine/runtime/asdf-setup:restore
   (if (coalton-impl/settings:coalton-release-p) "release" "development"))
  (let ((args (miser-sys:program-arguments)))
    (cond
      ((equal args '("--runtime-server"))
       (mine/runtime/server-main:main))
      ((equal (first args) "--build-executable")
       (handler-case
           (destructuring-bind (asd output entry level &rest roots) (rest args)
             (mine/runtime/asdf:build-executable asd output entry roots :level (parse-integer level)))
         (error (condition)
           (format *error-output* "~&;; Build failed: ~A~%" condition)
           (miser-sys:exit :code 2))))
      (t
       (error "Expected a runtime server or project build command.")))))

(defun save-runtime-world (path &key release)
  (prepare :release release)
  ;; Both modes serve interactive REPLs. Stripping source locations or docs
  ;; disables lookup even for new definitions. Argument hints need debug info.
  (miser-exe:save-the-world path :level 0 :toplevel #'runtime-main))
