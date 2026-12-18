;;;; socket.lisp -- Miser TCP socket bindings.
;;;;
;;;; Thin wrappers around miser-socket for use from Coalton
;;;; via the `lisp` escape hatch.

(in-package #:mine/bindings/socket)

;;; Error sentinel

(define-condition socket-error (error)
  ((message :initarg :message :reader socket-error-message))
  (:report (lambda (c s)
             (format s "Socket error: ~A" (socket-error-message c)))))

(defconstant +socket-error+ 'socket-error
  "Condition type for socket errors, exported for handler-case matching.")

;;; Public API

(defun socket-listen (port)
  "Create an IPv4 TCP listener bound to 127.0.0.1:PORT.
PORT = 0 means the OS assigns an ephemeral port (retrieve it via
SOCKET-LOCAL-PORT afterwards).  Returns the listening socket object."
  (declare (type (integer 0 65535) port))
  (handler-case
      (miser-socket:tcp-listen "127.0.0.1" port :backlog 4)
    (error (c)
      (error 'socket-error
             :message (format nil "Listen on port ~D failed: ~A" port c)))))

(defun socket-accept (listening-socket)
  "Accept a connection on LISTENING-SOCKET.
Blocks until a client connects.
Returns a duplex binary stream for the accepted connection."
  (let ((client-socket (miser-socket:tcp-accept listening-socket
                                                :element-type '(unsigned-byte 8)
                                                :buffering ':full)))
    (miser-socket:socket-stream client-socket)))

(defun socket-connect (port)
  "Connect to 127.0.0.1:PORT.
Returns a duplex binary stream for the connection."
  (declare (type (integer 1 65535) port))
  (handler-case
      (let ((sock (miser-socket:tcp-connect "127.0.0.1" port
                                            :element-type '(unsigned-byte 8)
                                            :buffering ':full)))
        (miser-socket:socket-stream sock))
    (error (c)
      (error 'socket-error
             :message (format nil "Connect to port ~D failed: ~A" port c)))))

(defun socket-write-string (stream string)
  "Write STRING to STREAM as UTF-8 encoded bytes."
  (declare (type string string))
  (let ((octets (miser-ext:string-to-octets string :external-format ':utf-8)))
    (write-sequence octets stream)
    (force-output stream))
  (values))

(defun socket-close (socket-or-stream)
  "Close SOCKET-OR-STREAM.
Works for both miser-socket:socket objects and CL streams.  Closing a
listening socket wakes any thread blocked in TCP-ACCEPT."
  (ignore-errors
    (etypecase socket-or-stream
      (miser-socket:socket
       (miser-socket:socket-close socket-or-stream :abort t))
      (stream
       (close socket-or-stream))))
  (values))

(defun socket-local-port (listening-socket)
  "Return the port number that LISTENING-SOCKET is bound to.
Useful when the socket was bound with port 0 (OS-assigned)."
  (nth-value 1 (miser-socket:socket-local-address listening-socket)))
