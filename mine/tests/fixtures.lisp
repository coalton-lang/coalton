(in-package #:mine-tests)

(defmacro define-state-accessors (&rest accessors)
  "Define a function for each (NAME FIELD) that reads FIELD of the application state."
  `(coalton:coalton-toplevel
     ,@(loop :for (name field) :in accessors
             :collect `(coalton:define (,name state)
                         (,field (coalton:the mine/app/state:MineState state))))))

(define-state-accessors
  (get-status-bar .ms-status)
  (get-pending-error-cell .ms-pending-error)
  (get-editor-pane .ms-editor)
  (get-bufmgr .ms-bufmgr)
  (get-cursor-state .ms-cursor)
  (get-repl-pane .ms-repl)
  (get-focus-mgr .ms-focus)
  (get-repl-package-cell .ms-repl-package)
  (get-debugger-snapshot-cell .ms-debugger-snapshot)
  (get-debugger-scroll-cell .ms-debugger-scroll)
  (get-jump-stack .ms-jump-stack)
  (get-io-request-data .ms-io-request-data)
  (get-completion .ms-completion)
  (get-quick-result-state .ms-quick-result-state)
  (get-quick-result-request-id-cell .ms-quick-result-request-id)
  (get-active-request-cell .ms-active-request)
  (get-debugger-active-cell .ms-debugger-active)
  (get-tree-pane .ms-tree)
  (get-project-asd-path-cell .ms-project-asd-path)
  (get-update-check-state .ms-update-check-state))

(defun %test-state ()
  "Construct the real application model without terminal or runtime side effects."
  (mine/app/state:mine-state-new (mine/config/parser:default-config)))

(defun %test-current-buffer (state)
  (app::%coalton-optional-value-or-nil
   (mine/buffer/manager:bufmgr-current (get-bufmgr state))))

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

(defun %test-clipboard-copy (path)
  "A copy command that adds each copied line to the file at PATH."
  (%test-clipboard-command
   `(with-open-file (*standard-output* ,(namestring path) :direction ':output :if-exists ':append
                                                          :if-does-not-exist ':create)
      (write-line (read-line)))))

(defun %no-background (terminal)
  "Draw nothing behind a dialog."
  (declare (ignore terminal))
  (values))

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
                               runtime
                               (coalton/cell:new (coalton/vector:new))
                               (coalton/cell:new cols)
                               (coalton/cell:new rows)))

(coalton:coalton-toplevel
  (coalton:declare %test-screen (term:Terminal coalton:-> mine/term/screen:Screen))
  (coalton:define %test-screen .terminal-screen))
