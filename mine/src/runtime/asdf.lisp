;;;; asdf.lisp -- ASDF integration for the runtime server.
;;;;
;;;; Loads systems, queries dependencies, and enumerates source files.

(in-package #:mine/runtime/asdf)

;;; Public API

(defun register-project-roots (roots)
  "Search ROOTS for new systems without rebuilding systems baked into mine."
  (let ((loaded (asdf:already-loaded-systems)))
    (mapc #'asdf:register-immutable-system loaded)
    (initialize-project-source-registry roots)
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

(defun build-executable (asd-path output-path entry-point project-roots)
  "Load the saved project in this fresh compiler world and deliver its entry point."
  (let* ((asd (project-asd-pathname asd-path))
         (system (pathname-name asd))
         (root (namestring (uiop:pathname-directory-pathname asd)))
         ;; Snapshot before loading the project so we never drop a user's packages.
         (mine-packages (loop :for package :in (list-all-packages)
                              :for name = (package-name package)
                              :when (or (string= name "MINE") (uiop:string-prefix-p "MINE/" name))
                                :collect name)))
    (format t "~&;; Build worker starting~%;; Coalton mode: ~:[Development~;Release~]~%"
            (coalton-impl/settings:coalton-release-p))
    (format t ";; Project: ~A~%;; System:  ~A~%;; Output:  ~A~%;; Entry:   ~A~%"
            asd-path system output-path entry-point)
    (force-output)
    (register-project-roots (cons root project-roots))
    (asdf:load-asd asd)
    (format t ";; Loading system ~A...~%" system)
    (force-output)
    (asdf:load-system system :verbose t)
    (let ((entry (mine/protocol/server::%find-symbol-flexibly
                  (string-trim '(#\Space #\Tab) entry-point) "CL-USER")))
      (unless (and entry (fboundp entry) (not (macro-function entry)) (not (special-operator-p entry)))
        (error "Not a function: ~A" entry-point))
      (format t ";; Stripping compiler metadata and saving executable to ~A...~%" output-path)
      (force-output)
      (miser-exe:save-executable output-path :toplevel (fdefinition entry)
                                            :level 3 :drop-packages mine-packages))))
