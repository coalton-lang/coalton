;;;; server-main.lisp -- Runtime server entry point.
;;;;
;;;; When mine is invoked with --runtime-server, this module starts
;;;; the server loop that handles evaluation requests from the TUI.

(in-package #:mine/runtime/server-main)

;;; Entry point

(defun main (&optional port)
  "Start the runtime server on PORT (default: 0 = auto-assign).
PORT can be an integer or a string that will be parsed as an integer.
Blocks until the server finishes (via :quit message or connection loss)."
  (let ((port-number (etypecase port
                       (null 0)
                       (integer port)
                       (string (or (parse-integer port :junk-allowed t) 0)))))
    (setf miser-ext:*invoke-debugger-hook* 'mine/protocol/server::report-unhandled-error)
    (format *error-output* ";; mine runtime server starting (port=~D)~%"
            port-number)
    (force-output *error-output*)
    (handler-case
        (mine/protocol/server:start-server port-number)
      (error (c)
        (format *error-output* ";; mine runtime server fatal error: ~A~%" c)
        (force-output *error-output*)
        (miser-sys:exit :code 1)))))
