;;;; executable.lisp -- Build the mine executable image.

(defpackage #:mine/app/executable
  (:use #:cl)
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

(defun build ()
  ;; Bake Miser's shipped modules and ASDF into the saved image so the
  ;; standalone executable has zero external module dependencies at runtime.
  (let ((modules '("asdf" "miser-socket" "miser-thread" "miser-concurrency"
                   "miser-gray" "miser-term" "miser-ffi" "miser-prof")))
    (dolist (name modules)
      (require name))
    ;; Register each with ASDF as immutable now, since `require' may
    ;; bypass ASDF and the modules wouldn't be caught by the
    ;; immutability loop below.
    (dolist (name modules)
      (asdf:register-immutable-system name)))
  ;; Reset transient terminal state before saving the image.
  (mine/bindings/terminal:terminal-reset-for-image-save)
  ;; Reject accidental host Quicklisp contamination instead of mutating packages.
  (when (or (member ':quicklisp *features*)
            (find-package "QUICKLISP")
            (find-package "QUICKLISP-CLIENT"))
    (error "Refusing to build mine executable from a session with Quicklisp loaded."))
  ;; Clear ASDF state that contains build-machine paths.  Without this,
  ;; *central-registry* and output-translations point at the builder's
  ;; directories, causing errors on the end-user's machine.  The runtime
  ;; re-populates these from the user's config.
  (setf asdf:*central-registry* nil)
  (asdf:clear-output-translations)
  (asdf:clear-source-registry)
  ;; Mark all loaded systems as immutable so ASDF never tries to
  ;; recompile them or probe their (now stale) source paths.  Remove
  ;; unloaded systems entirely -- their source won't exist on the
  ;; user's machine.
  (let ((to-remove nil))
    (asdf:map-systems
     (lambda (s)
       (cond
         ((asdf:component-loaded-p s)
          (asdf:register-immutable-system (asdf:component-name s)))
         (t
          (push (asdf:component-name s) to-remove)))))
    (dolist (name to-remove)
      (asdf:clear-system name)))
  (setf mine/version:*mine-version* (%detect-version))
  (let ((toplevel (lambda ()
                    ;; The build bypasses uiop:dump-image, so UIOP's image
                    ;; restore hooks haven't run.  Call them now to recompute
                    ;; *user-cache* (and other state) from the runtime user's
                    ;; environment instead of the build machine's.
                    (uiop:call-image-restore-hook)
                    (handler-bind
                        ((error
                           (lambda (c)
                             ;; Write error + backtrace to log file before unwinding
                             (ignore-errors
                               (with-open-file (f "mine-error.log"
                                                  :direction ':output
                                                  :if-exists ':supersede
                                                  :if-does-not-exist ':create)
                                 (format f "MINE ERROR: ~A~%~%Backtrace:~%" c)
                                 (miser-ext:backtrace :stream f :count 30)))
                             ;; Restore terminal and print to stdout
                             (ignore-errors
                               (mine/bindings/terminal:terminal-disable-raw-mode))
                             (format t "~&MINE ERROR: ~A~%Written to mine-error.log~%" c)
                             (miser-sys:exit :code 1))))
                      (mine/app/mine:mine-main))
                    (miser-sys:exit))))
    ;; Save at level 0 so mine keeps the compiler, debugger, debug info,
    ;; docstrings, MISER-EXE, and the Coalton compiler.
    (miser-exe:save-executable
     #+win32 "mine.exe" #-win32 "mine"
     :toplevel toplevel
     :level 0)))
