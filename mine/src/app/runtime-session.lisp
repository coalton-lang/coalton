(defpackage #:mine/app/runtime-session
  (:use #:cl)
  (:local-nicknames
   (#:client #:mine/protocol/client)
   (#:lifecycle #:mine/protocol/lifecycle)
   (#:msg #:mine/protocol/messages)
   (#:requests #:mine/app/requests)
   (#:server #:mine/protocol/server)
   (#:state #:mine/app/state)
   (#:thread #:mine/bindings/thread)
   (#:wire #:mine/protocol/wire))
  (:export #:start-reader #:drain-responses
           #:send-background #:sync-request
           #:disconnect-background #:disconnect))

(in-package #:mine/app/runtime-session)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require ':sb-concurrency))

(defstruct readers
  (mailbox (sb-concurrency:make-mailbox :name "mine-proto"))
  foreground
  background)

(defun ensure-readers (st)
  (let ((box (state:get-protocol-readers st)))
    (or (state::%native-box-value box)
        (setf (state::%native-box-value box) (make-readers)))))

(defstruct reader-loss connection)

(defun read-responses (conn stream mailbox)
  "Readers only enqueue wire data. Each captures the mailbox of its own session."
  (loop :for message = (server::read-message stream)
        :do (sb-concurrency:send-message mailbox (or message (make-reader-loss :connection conn)))
            (mine/term/terminal:terminal-post-wakeup)
        :while message))

(defun start-reader (st conn &key background)
  (let* ((readers (ensure-readers st))
         (current (if background (readers-background readers) (readers-foreground readers)))
         (stream (client::%connection-stream conn)))
    (cond
      ((and current (thread:thread-alive-p current)) current)
      ((and stream (open-stream-p stream))
       (let* ((mailbox (readers-mailbox readers))
              (thread (thread:make-thread
                       (if background "mine-bg-proto-reader" "mine-proto-reader")
                       (lambda () (read-responses conn stream mailbox)))))
         (if background
             (setf (readers-background readers) thread)
             (setf (readers-foreground readers) thread)))))))

(defun decode-message (manager raw)
  (cond
    ((reader-loss-p raw)
     ;; A delayed EOF must not invalidate a replacement connection.
     (let ((conn (reader-loss-connection raw)))
       (cond
         ((eq conn (lifecycle::%runtime-manager-connection manager))
          msg:ResponseConnectionLost)
         ((eq conn (lifecycle::%runtime-manager-background-connection manager))
          msg:ResponseBackgroundConnectionLost))))
    (t
     (let ((expr (coalton/optional:from-some-or nil (wire:raw-to-sexpr raw))))
       (when expr
         (coalton/optional:from-some-or nil (msg:decode-response expr)))))))

(defun drain-responses (st)
  "Decode the current batch in arrival order. Only the UI thread applies replies."
  (let ((readers (state::%native-box-value (state:get-protocol-readers st)))
        (manager (state:get-runtime-mgr st)))
    (when readers
      (loop :for raw :in (sb-concurrency:receive-pending-messages (readers-mailbox readers))
            :for response = (decode-message manager raw)
            :when response :collect response))))

(defun disconnect-background (st)
  "Retire the editor-service stream and requests without disturbing the REPL."
  (let* ((manager (state:get-runtime-mgr st))
         (conn (lifecycle::%runtime-manager-background-connection manager))
         (readers (state::%native-box-value (state:get-protocol-readers st))))
    (when conn
      (client:connection-deactivate! conn)
      (let ((stream (client::%connection-stream conn)))
        (when stream (ignore-errors (close stream :abort t))))
      (setf (client::%connection-stream conn) nil
            (lifecycle::%runtime-manager-background-connection manager) nil))
    (when readers (setf (readers-background readers) nil))
    (requests:request-state-clear! (state:get-requests st))
    (values)))

(defun disconnect (st)
  (disconnect-background st)
  (setf (state::%native-box-value (state:get-protocol-readers st)) nil)
  (let ((conn (lifecycle::%runtime-manager-connection (state:get-runtime-mgr st))))
    (when conn (client:connection-deactivate! conn)))
  (values))

(defun send-background (st id request pending)
  "Register the reply handler data only if the request was sent."
  (let ((conn (lifecycle::%runtime-ensure-background-connection-raw (state:get-runtime-mgr st))))
    (when conn
      (start-reader st conn :background t)
      (cond
        ((client:connection-send-checked! conn request)
         (requests:request-register! (state:get-requests st) (msg:request-id-value id) pending)
         t)
        (t (disconnect-background st) nil)))))

(defun sync-request (st request timeout-seconds)
  "Use a short-lived connection and a bounded budget for editor metadata."
  (let* ((manager (state:get-runtime-mgr st))
         (port (lifecycle::%runtime-manager-port manager))
         (conn nil))
    (when (and (lifecycle:runtime-process-alive? manager) (plusp port))
      (unwind-protect
           (handler-case
               (sb-ext:with-timeout timeout-seconds
                 (setf conn (lifecycle::%runtime-open-connection port))
                 (when (client:connection-send-checked! conn request)
                   (server::read-message (client::%connection-stream conn))))
             (sb-ext:timeout () nil)
             (#.mine/bindings/socket:+socket-error+ () nil)
             (stream-error () nil))
        (when conn
          (mine/bindings/socket:socket-close (client::%connection-stream conn))
          (client:connection-deactivate! conn))))))
