;;;; executable.lisp -- Build the mine executable image.

(defpackage #:mine/app/executable
  (:use #:cl)
  (:local-nicknames (#:server #:mine/protocol/server))
  (:export #:build))

(in-package #:mine/app/executable)

(defun %detect-version ()
  "Return a version string from the environment or git."
  (or (uiop:getenvp "MINE_VERSION")
      (ignore-errors
        (let ((hash (string-trim
                     '(#\Space #\Newline #\Return)
                     (with-output-to-string (s)
                       (uiop:run-program '("git" "rev-parse" "--short" "HEAD")
                                         :output s)))))
          (when (plusp (length hash))
            (format nil "[~A]" hash))))
      "[unknown-build]"))

(defun main ()
  (dolist (arg (miser-sys:program-arguments))
    (when (and (uiop:string-prefix-p "--" arg)
               (not (member arg '("--best-effort" "--setup" "--print-font-config") :test #'string=)))
      (format *error-output* "Unknown Mine option: ~A~%" arg)
      (miser-sys:exit :code 1)))
  (uiop:call-image-restore-hook)
  (handler-bind
      ((error
         (lambda (c)
           (ignore-errors
             (with-open-file (f "mine-error.log"
                                :direction ':output
                                :if-exists ':supersede
                                :if-does-not-exist ':create)
               (format f "MINE ERROR: ~A~%~%Backtrace:~%" c)
               (miser-ext:backtrace :stream f :count 30)))
           (ignore-errors
             (mine/bindings/terminal:terminal-disable-raw-mode))
           (format t "~&MINE ERROR: ~A~%Written to mine-error.log~%" c)
           (miser-sys:exit :code 1))))
    (mine/app/mine:mine-main)))

(defun %compress-world (world)
  (with-open-file (in world :element-type '(unsigned-byte 8))
    (miser-deflate:deflate in :format ':raw)))

(defun %launch-worker (compressed args)
  ;; RUN-WORLD takes ownership of the open file only on success.
  (with-open-stream (file (miser-sys:open-temporary-file :element-type '(unsigned-byte 8)))
    (miser-deflate:inflate compressed :format ':raw :destination file)
    ;; This fresh child never entered terminal mode. Without the editor's
    ;; exit hook, RUN-WORLD can validate and install the image in one pass.
    (let ((miser-sys:*exit-hooks* nil))
      (miser-exe:run-world file :arguments args))))

(defun %make-toplevel (development-world release-world project-world)
  (let ((development (%compress-world development-world))
        (release (%compress-world release-world))
        (project (%compress-world project-world)))
    (lambda ()
      (let* ((args (miser-sys:program-arguments))
             (command (first args)))
        (cond
          ((equal command "--development") (%launch-worker development (rest args)))
          ((equal command "--release") (%launch-worker release (rest args)))
          ((equal command "--project-reader") (%launch-worker project (rest args)))
          ((equal command "--runtime-server") (%launch-worker release args))
          (t
           ;; Children re-execute Mine; the editor needs none of the payloads.
           (setf development nil release nil project nil)
           (main)))))))

(defun %editor-library-packages ()
  ;; Offline indentation and reading :REPL-INIT resolve library symbols by name.
  (loop :for package :in (list-all-packages)
        :for name = (package-name package)
        :unless (or (uiop:string-prefix-p "MINE/" name)
                    (uiop:string-prefix-p "MISER-INTERNAL/" name)
                    (coalton-impl/strip::compiler-only-package-p package))
          :collect package))

(defun %freeze-indent-rules (packages)
  "Preserve offline indentation, including &BODY rules, before losing MACRO-FUNCTION."
  (let ((rules (make-hash-table :test 'eq)))
    (dolist (package packages)
      (do-symbols (symbol package)
        (when (eq package (symbol-package symbol))
          (let ((rule (server::%image-indent-rule-for-symbol symbol)))
            (when rule (setf (gethash symbol rules) rule))))))
    (setf server::*indent-rule-lookup* (lambda (symbol) (gethash symbol rules)))))

(defun build (development-world release-world project-world)
  (mine/runtime/image:prepare :release t)
  (mine/bindings/terminal:terminal-reset-for-image-save)
  (setf mine/version:*mine-version* (%detect-version))
  (let ((packages (%editor-library-packages)))
    (%freeze-indent-rules packages)
    ;; Level 3 omits the cold section. The launcher still needs RUN-WORLD.
    (miser-exe:save-executable #+win32 "mine.exe" #-win32 "mine"
                               :toplevel (%make-toplevel development-world release-world project-world)
                               :level 3 :keep-exe t :keep-packages (mapcar #'package-name packages))))
