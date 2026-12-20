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
     "miser-gray" "miser-term" "miser-ffi" "miser-prof" "miser-deflate")))

(defun runtime-main ()
  (mine/runtime/asdf-setup:restore
   (if (coalton-impl/settings:coalton-release-p) "release" "development"))
  (unless (equal (miser-sys:program-arguments) '("--runtime-server"))
    (error "Expected a runtime server command."))
  (mine/runtime/server-main:main))

(defun save-runtime-world (path &key release)
  (prepare :release release)
  (miser-exe:save-the-world path :level 0 :toplevel #'runtime-main))
