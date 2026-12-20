;;; Run with: COALTON_ENV=release miser mine/tests/image-smoke.lisp ./mine/mine
;;; The harness runs in Miser, not inside the delivered editor.

(require "asdf")
(load (merge-pathnames "../coalton-config.lisp" (uiop:pathname-directory-pathname *load-truename*)))
(asdf:load-system "mine")

(defpackage #:mine-image-smoke
  (:use #:cl)
  (:local-nicknames (#:client #:mine/protocol/client)
                    (#:msg #:mine/protocol/messages)
                    (#:server #:mine/protocol/server)
                    (#:runtime #:mine/protocol/lifecycle)))
(in-package #:mine-image-smoke)

(defun read-until (connection predicate)
  (miser-thread:with-timeout 15
    (loop :for message = (server::read-message (client::%connection-stream connection))
          :do (assert message)
          :when (funcall predicate message) :return message
          :when (eq ':debug (first message)) :do (error "Unexpected debugger: ~S" message))))

(defun request (connection request)
  (assert (client:connection-send-checked! connection request))
  (let* ((id (client::%connection-foreground-request-id connection))
         (reply (read-until connection (lambda (m) (and (eq ':return (first m)) (eql id (second m)))))))
    (client:connection-finish-request! connection (msg:RequestId id))
    (assert (eq ':ok (first (third reply))) () "Request failed: ~S" reply)
    (server::decode-protocol-sexp (second (third reply)))))

(defun check-interruption (manager connection)
  (assert (equal '(:values ("42"))
                 (request connection (msg:ReqEval (msg:RequestId 1)
                                      "(defun mine-image-smoke-value () 42) (mine-image-smoke-value)"
                                      "CL-USER" coalton:False))))
  (assert (client:connection-send-checked!
           connection (msg:ReqEval (msg:RequestId 2)
                       "(progn (write-string \"image-loop-started\") (force-output) (loop))"
                       "CL-USER" coalton:False)))
  (read-until connection (lambda (m) (equal '(:notify (:output-chunk 2 "image-loop-started")) m)))
  (assert (runtime:runtime-interrupt! manager))
  (read-until connection (lambda (m) (and (eq ':debug (first m)) (eql 2 (second m)))))
  (assert (client:connection-send-checked! connection (msg:ReqDebugAbort (msg:RequestId 2))))
  (let ((reply (read-until connection (lambda (m) (and (eq ':return (first m)) (eql 2 (second m)))))))
    (assert (eq ':error (first (third reply)))))
  (client:connection-finish-request! connection (msg:RequestId 2))
  (assert (equal '(:values ("42"))
                 (request connection (msg:ReqEval (msg:RequestId 3)
                                      "(mine-image-smoke-value)" "CL-USER" coalton:False))))
  (assert (runtime:runtime-process-alive? manager))
  (assert (not (runtime:runtime-interrupt! manager))))

(defun check-builds ()
  ;; Both workers must compile the same source, not reuse the other mode's tape.
  (let* ((root (merge-pathnames
                (format nil "mine-build-~{~2,'0X~}/" (coerce (miser-sys:os-random-bytes 12) 'list))
                (uiop:temporary-directory)))
         (project (merge-pathnames "project files/" root))
         (dependency (merge-pathnames "library root/mine-mode-library.asd" root))
         (roots (list (namestring (uiop:pathname-directory-pathname dependency))))
         (asd (merge-pathnames "mine-mode-smoke.asd" project))
         (log (merge-pathnames "build.log" root))
         (output (merge-pathnames #+win32 "demo app.exe" #-win32 "demo app" root)))
    (ensure-directories-exist asd)
    (unwind-protect
         (progn
           (ensure-directories-exist dependency)
           (alexandria:write-string-into-file "(asdf:defsystem \"mine-mode-library\")" dependency)
           (alexandria:write-string-into-file
            "(assert (not (find-package \"MINE/APP/MINE\")))
             (asdf:defsystem \"mine-mode-smoke\"
               :defsystem-depends-on (\"coalton-asdf\" \"mine-mode-library\")
               :depends-on (\"coalton\") :components ((:ct-file \"main\")))" asd)
           (alexandria:write-string-into-file
            "(cl:defpackage #:mine-mode-smoke (:use #:coalton #:coalton-prelude))
             (cl:in-package #:mine-mode-smoke)
             (cl:assert (cl:notany #'cl:find-package '(#:mine/app/mine #:mine/protocol/client)))
             (cl:defconstant +mode+ #+coalton-release \"Release\" #-coalton-release \"Development\")
             (coalton-toplevel
               (declare main (Void -> Void))
               (define (main)
                 (lisp (-> Void) () (cl:write-line +mode+) (cl:values))))"
            (merge-pathnames "main.ct" project))
           (dolist (mode (list runtime:Release runtime:Development))
             (let ((code (mine/app/build::%run-build
                          (namestring asd) (namestring output) (namestring log)
                          "mine-mode-smoke::main" mode roots #'identity)))
               (assert (eql 0 code) () "Build failed: ~A" (uiop:read-file-string log)))
             (assert (string= (runtime:compiler-mode-name mode)
                              (uiop:stripln (uiop:run-program (list (namestring output)) :output ':string))))
             (delete-file output)))
      (uiop:delete-directory-tree root :validate t))))

(defun check-compiler (connection development-p)
  (let ((mode (request connection
                       (msg:ReqEval (msg:RequestId 4)
                        "(assert (equal (miser-sys:program-arguments) '(\"--runtime-server\")))
                         (values (coalton-impl/settings:coalton-release-p)
                                 (remove-if-not #'find-package
                                  '(#:mine/app/mine #:mine/pane/editor #:mine/bindings/terminal
                                    #:mine/bindings/process #:mine/protocol/client
                                    #:mine/protocol/lifecycle #:mine/protocol/messages #:mine/protocol/wire)))"
                        "CL-USER" coalton:False))))
    (assert (equal (if development-p '(:values ("NIL" "NIL")) '(:values ("T" "NIL"))) mode)))
  (flet ((beam (id text)
           (request connection (msg:ReqCompileString (msg:RequestId id) text
                                "buffer://mode" "COALTON-USER" 0 0 coalton:True)))
         (quick (id)
           (let ((reply (request connection (msg:ReqQuickResult (msg:RequestId id)
                                              "(mine-caller 41)" "COALTON-USER" coalton:True))))
             (assert (eq ':quick-result (first reply)))
             (getf (rest reply) ':values))))
    ;; Release can fold a scalar binding into its caller. Development must
    ;; read the current binding even when only the binding is beamed again.
    (beam 5 "(coalton-toplevel
               (declare mine-offset Integer)
               (define mine-offset 1)
               (define (mine-caller x) (+ x mine-offset)))")
    (assert (equal '("42") (quick 6)))
    (when development-p
      (beam 7 "(coalton-toplevel
                 (declare mine-offset Integer)
                 (define mine-offset 2))")
      (assert (equal '("43") (quick 8)))
      (check-builds)
      (assert (equal '("43") (quick 9))))))

;; REEXEC-PROGRAM normally gets the editor path from argv[0].
(let ((miser-sys:*command-line* (list (namestring (truename (first (miser-sys:program-arguments))))))
      (manager (runtime:runtime-manager-new)))
  (assert (eq runtime:Development (runtime:runtime-mode manager)))
  (dolist (mode (list runtime:Development runtime:Release))
    (runtime:runtime-set-mode! manager mode)
    (assert (runtime:runtime-start! manager))
    (let ((connection (runtime::%runtime-manager-connection manager)))
      (unwind-protect
           (progn
             (check-interruption manager connection)
             (check-compiler connection (eq mode runtime:Development)))
        (runtime:runtime-stop! manager))
      (format t "~&Saved mine executable: ~A passed.~%" (runtime:compiler-mode-name mode)))))