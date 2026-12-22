(in-package #:mine-tests)

(defun %test-state ()
  "Construct the real application model without terminal or runtime side effects."
  (mine/app/state:mine-state-new (mine/config/parser:default-config)))

(defun %test-current-buffer (state)
  (app::%coalton-optional-value-or-nil
   (mine/buffer/manager:bufmgr-current (mine/app/state:get-bufmgr state))))

(defun %receive-runtime-messages (state &rest messages)
  "Deliver a batch through the same mailbox and decoder used by the UI loop."
  (let ((mailbox (session::readers-mailbox (session::ensure-readers state))))
    (dolist (message messages)
      (miser-concurrency:send-message mailbox message)))
  (app::process-protocol-messages! state))

(defmacro with-test-diagnostics (&body body)
  "Isolate an editor's diagnostics and release any outstanding compile snapshots."
  `(coalton:coalton
     (coalton:dynamic-bind ((diagnostics::*diagnostic-store* (store:diagnostic-store-new)))
       (coalton:lisp (coalton:-> Void) ()
         (unwind-protect (progn ,@body)
           (diagnostics:forget-all-requests!))
         (values)))))

(defun %test-clipboard-command (form)
  "Run a real command without accessing the system clipboard."
  (list (namestring (miser-sys:executable-pathname))
        (list "-e" (with-standard-io-syntax (prin1-to-string form)))))

(defun %random-name-suffix ()
  "A random 64-bit integer from the operating system, to make the names of temporary files and directories unique."
  (coalton:coalton (coalton/random:draw-u64! (coalton/random:make-os-entropy))))

(defmacro with-test-directory ((directory) &body body)
  "Run BODY with a fresh temporary directory and remove only that directory."
  `(let ((,directory
           (merge-pathnames
            (format nil "mine-regression-~A-~X/" (symbol-name (gensym))
                    (%random-name-suffix))
            (uiop:temporary-directory))))
     (ensure-directories-exist ,directory)
     (unwind-protect (progn ,@body)
       (uiop:delete-directory-tree ,directory :validate t :if-does-not-exist ':ignore))))

(defun %test-terminal (cols rows &optional (runtime (mine/term/terminal::%terminal-input-runtime-new)))
  "Construct an offscreen terminal for rendering the application."
  (mine/term/terminal:Terminal (mine/term/screen:screen-new cols rows)
                               (coalton/cell:new coalton:False)
                               runtime
                               (coalton/cell:new (coalton/vector:new))
                               (coalton/cell:new cols)
                               (coalton/cell:new rows)))
