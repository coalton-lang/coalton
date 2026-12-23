;;;; asdf.lisp -- ASDF integration for the runtime server.
;;;;
;;;; Registers project roots, loads systems, and builds executables.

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

(defun beam-system (system-name &optional asd-path)
  "Load ASD-PATH and SYSTEM-NAME, allowing the caller's debugger to handle errors."
  (when (and (stringp asd-path) (plusp (length asd-path)))
    (asdf:load-asd (truename asd-path)))
  (asdf:load-system system-name)
  t)

(defun graphics-project-p (system)
  ;; Immutable systems are omitted from the plan, but not from the direct
  ;; dependencies of each project system. Follow ASDF's feature/version rules.
  (let ((graphics (mapcar #'asdf:find-system '("coalton/graphics" "coalton/graphics/raylib")))
        (prepare (asdf:make-operation 'asdf:prepare-op)))
    (some (lambda (component)
            (and (typep component 'asdf:system)
                 (some (lambda (action) (member (cdr action) graphics))
                       (asdf/plan:direct-dependencies prepare component))))
          (asdf:required-components (asdf:find-system system) :other-systems t))))

(defun same-file-contents-p (source target)
  (with-open-file (in source :element-type '(unsigned-byte 8))
    (with-open-file (existing target :element-type '(unsigned-byte 8))
      (and (= (file-length in) (file-length existing))
           (let ((a (make-array 65536 :element-type '(unsigned-byte 8)))
                 (b (make-array 65536 :element-type '(unsigned-byte 8))))
             (loop :for n := (read-sequence a in)
                   :always (and (= n (read-sequence b existing))
                                (not (mismatch a b :end1 n :end2 n)))
                   :until (zerop n)))))))

(defun deliver-raylib (output)
  (let* ((source (funcall coalton/graphics/raylib:*library-source*))
         (directory (uiop:pathname-directory-pathname (merge-pathnames output)))
         (target (merge-pathnames (file-namestring source) directory)))
    (when (string-equal (file-namestring target) (file-namestring output))
      (error "The executable and its graphics library need different filenames."))
    (format t "~&;; Graphics library: ~A~%" target)
    (cond
      ((probe-file target)
       (unless (or (equal (truename target) source) (same-file-contents-p source target))
         (error "Refusing to overwrite a different graphics library at ~A." target)))
      (t
       (uiop:with-temporary-file (:pathname temporary :directory directory)
         (uiop:copy-file source temporary)
         (miser-sys:replace-file temporary target :if-exists ':error))))))

(defun build-executable (asd-path output-path entry-point project-roots &key (level 3))
  "Load the saved project in this fresh compiler world and deliver its entry point."
  (check-type level (integer 0 4))
  (let* ((asd (project-asd-pathname asd-path))
         (system (pathname-name asd))
         (root (namestring (uiop:pathname-directory-pathname asd)))
         ;; Only tree shaking supports :DROP-PACKAGES. Snapshot before loading user code.
         (mine-packages (when (>= level 3)
                          (loop :for package :in (list-all-packages)
                                :for name = (package-name package)
                                :when (or (string= name "MINE") (uiop:string-prefix-p "MINE/" name))
                                  :collect name))))
    (format t "~&;; Build worker starting~%;; Coalton mode: ~:[Development~;Release~]~%"
            (coalton-impl/settings:coalton-release-p))
    (format t ";; Strip level: ~D~%" level)
    (format t ";; Project: ~A~%;; System:  ~A~%;; Output:  ~A~%;; Entry:   ~A~%"
            asd-path system output-path entry-point)
    (force-output)
    (mine/runtime/graphics:configure)
    (register-project-roots (cons root project-roots))
    ;; A second ASDF session can reload :DEFSYSTEM-DEPENDS-ON from the build
    ;; machine's paths. Inspect the same definitions that loaded the project.
    (let* ((graphics-p
             (asdf/session:with-asdf-session ()
               (asdf:load-asd asd)
               (format t ";; Loading system ~A...~%" system)
               (force-output)
               (asdf:load-system system :verbose t)
               (graphics-project-p system)))
           (entry (mine/protocol/server::%find-symbol-flexibly
                   (string-trim '(#\Space #\Tab) entry-point) "CL-USER")))
      (unless (and entry (fboundp entry) (not (macro-function entry)) (not (special-operator-p entry)))
        (error "Not a function: ~A" entry-point))
      (when graphics-p
        (deliver-raylib output-path)
        (pushnew 'coalton/graphics/runtime:close-screen miser-sys:*exit-hooks*))
      ;; The pinned CFFI port selects its struct call expander at startup.
      ;; Without a compiler that hook only keeps the expander and ASDF alive,
      ;; even for console programs. Keep CFFI's runtime cache/callback hook.
      (when (>= level 2)
        (setf miser-sys:*init-hooks* (remove 'cffi::%sync-miser-fsbv miser-sys:*init-hooks*)))
      (format t ";; Saving executable to ~A...~%" output-path)
      (force-output)
      (miser-exe:save-executable output-path :toplevel (fdefinition entry)
                                            :level level :drop-packages mine-packages))))
