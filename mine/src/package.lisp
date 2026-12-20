;;;; package.lisp -- CL binding and runtime package definitions for mine.
;;;;
;;;; Only defines packages needed by mine/runtime (the server-only system).
;;;; Editor-only bindings (process and terminal) define their own packages in
;;;; their respective .lisp files.

;;; CL binding packages (used via `lisp` escape from Coalton)

(defpackage #:mine/bindings/socket
  (:use #:cl)
  (:export
   #:socket-listen
   #:socket-accept
   #:socket-connect
   #:socket-write-string
   #:socket-close
   #:socket-local-port
   #:+socket-error+))

(defpackage #:mine/bindings/thread
  (:use #:cl)
  (:export
   #:make-thread
   #:make-mutex
   #:with-mutex
   #:make-waitqueue
   #:condition-wait
   #:condition-notify
   #:thread-alive-p
   #:thread-name))

;;; Protocol server (CL side)

(defpackage #:mine/protocol/server
  (:use #:cl)
  (:import-from #:mine/protocol/forms #:encode-protocol-sexp)
  (:export
   #:start-server
   #:stop-server
   #:tui-input-stream))

(defpackage #:mine/protocol/diagnostics
  (:use #:cl)
  (:export
   #:condition-diagnostics))

;;; Runtime packages (CL side)

(defpackage #:mine/runtime/eval
  (:use #:cl)
  (:export
   #:safe-eval
   #:eval-in-package
   #:debug-eval
   #:quick-result
   #:compile-file-for-beam
   #:compile-string-source-prefix
   #:debug-compile-string))

(defpackage #:mine/runtime/introspect
  (:use #:cl)
  (:export
   #:symbol-info
   #:function-arglist))

(defpackage #:mine/runtime/asdf
  (:use #:cl)
  (:import-from #:mine/runtime/asdf-setup
                #:project-directory
                #:project-asd-pathname
                #:initialize-project-source-registry)
  (:export
   #:project-directory
   #:register-project-roots
   #:load-system
   #:build-executable
   #:beam-system))

(defpackage #:mine/runtime/server-main
  (:use #:cl)
  (:export
   #:main))
