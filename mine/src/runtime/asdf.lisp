;;;; asdf.lisp -- ASDF integration for the runtime server.
;;;;
;;;; Loads systems, queries dependencies, and enumerates source files.

(in-package #:mine/runtime/asdf)

;;; Public API

(defun project-directory (path)
  "Resolve PATH as a directory relative to the working directory, or home for ~/."
  (uiop:ensure-directory-pathname
   (if (uiop:string-prefix-p "~/" path)
       (merge-pathnames (subseq path 2) (user-homedir-pathname))
       (merge-pathnames path))))

(defun register-project-roots (roots)
  "Search ROOTS for new systems without rebuilding systems baked into mine."
  (let ((loaded (asdf:already-loaded-systems)))
    (mapc #'asdf:register-immutable-system loaded)
    (asdf:initialize-source-registry
     `(:source-registry
       ,@(loop :for root :in roots :collect `(:tree ,(project-directory root)))
       :inherit-configuration))
    ;; ASDF skips DEFINE-OP for immutable primaries. Read their definitions
    ;; directly so secondary systems in the user's trees are discoverable.
    (maphash
     (lambda (name path)
       (when (and (not (find #\/ name))
                  (member name loaded :test #'string-equal))
         (handler-case
             (let ((*package* (find-package ':asdf-user))
                   (*default-pathname-defaults* (uiop:pathname-directory-pathname path)))
               (load path))
           (error (condition)
             (warn "Could not read secondary systems from ~A: ~A" path condition)))))
     asdf/source-registry::*source-registry*)))

(defun load-system (system-name)
  "Load the ASDF system named SYSTEM-NAME.
Returns T on success, or (values NIL error-message) on failure."
  (handler-case
      (progn
        (asdf:load-system system-name)
        t)
    (error (c)
      (values nil (format nil "~A" c)))))

(defun beam-system (system-name &optional asd-path)
  "Load ASD-PATH and SYSTEM-NAME, allowing the caller's debugger to handle errors."
  (when (and (stringp asd-path) (plusp (length asd-path)))
    (asdf:load-asd (truename asd-path)))
  (asdf:load-system system-name)
  t)
