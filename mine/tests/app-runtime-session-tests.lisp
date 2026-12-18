(in-package #:mine-tests)

(defun %call-with-app-connection (function &optional (state (%test-state)))
  (with-test-directory (directory)
    (with-open-file (output (merge-pathnames "session-wire.bin" directory)
                            :direction ':io :element-type '(unsigned-byte 8)
                            :if-exists ':supersede :if-does-not-exist ':create)
      (let ((connection (mine/protocol/client::make-%connection :stream output :active t)))
        (setf (mine/protocol/lifecycle::%runtime-manager-connection
               (mine/app/state:get-runtime-mgr state)) connection)
        (unwind-protect (funcall function state connection (cons output 0))
          (mine/app/diagnostics:forget-all-diagnostic-requests))))))

(defun %app-sent-messages (output)
  (let* ((stream (car output))
         (end (file-position stream)))
    (file-position stream (cdr output))
    (unwind-protect
         (loop while (< (file-position stream) end)
               for message = (mine/protocol/server::read-message stream)
               do (%check message "Malformed outbound request frame")
               collect message)
      (setf (cdr output) end)
      (file-position stream end))))

(defun %active-app-id (state)
  (let ((request (app::%coalton-optional-value-or-nil
                  (coalton/cell:read (mine/app/state:get-active-request-cell state)))))
    (and request (mine/protocol/messages:request-id-value request))))

(defun check-config-rejects-malformed-settings ()
  (with-test-directory (directory)
    (let ((path (namestring (merge-pathnames ".mine" directory)))
          (*source-read-marker* nil))
      (dolist (text '("(:repl-language)" "(:repl-init nil) ()"
                      "#1=(:structural-editing t . #1#)"
                      "(:structural-editing t :structural-editing nil)"
                      "(:structural-editing 1)" "(:auto-hide-tree-pane :no)"
                      "(:check-for-updates \"no\")" "(:default-package cl-user)"
                      "(:repl-language :lisp)" "(:repl-language \"other\")"
                      "(:project-roots 1)" "(:project-roots (\"root\" 1))"
                      "(:project-roots (\"root\" . \"tail\"))"
                      "(:project-roots #1=(\"root\" . #1#))"
                      "(:repl-heap-size-megabytes 255)" "(:repl-heap-size-megabytes 1024.5)"
                      "(:repl-heap-size-megabytes 17592186044416)"
                      "(:repl-heap-size-megabytes 18446744073709551616)"
                      "(:app-font-family nil)" "(:app-font-size 0)" "(:app-font-size 65536)"
                      "(:repl-init #.(setf mine-tests::*source-read-marker* t))"))
        (%write-utf8-file path text)
        (%check (coalton/result:err? (mine/config/parser:load-config path))
                "Config reader accepted ~S" text))
      (%check (null *source-read-marker*) "Config reader evaluated a reader form"))))

(defun check-setup-preserves-unedited-settings ()
  (with-test-directory (directory)
    (let* ((*default-pathname-defaults* directory)
           (path (namestring (merge-pathnames ".mine" directory)))
           (project (merge-pathnames "first/" directory))
           (roots '("first" "second\\work" "~/third")))
      (%write-utf8-file path
        "(:project-roots (\"first\" \"second\\\\work\" \"~/third\") :auto-hide-tree-pane nil
          :default-package \"MY-PACKAGE\" :repl-init (values 42) :repl-heap-size-megabytes 8192
          :app-font-family \"Mine \\\"Wide\\\"\" :app-font-size 17 :other-option (:a 1))")
      (flet ((save (input)
               (%editor-result-ok (mine/app/setup::write-config! path nil "lisp" t t input))
               (let ((*readtable* (copy-readtable nil)))
                 (set-dispatch-macro-character #\# #\A
                   (lambda (&rest args)
                     (declare (ignore args))
                     (error "Setup wrote a string using #A array syntax")))
                 (uiop:read-file-form path :external-format ':utf-8))))
        (%check (equal roots (getf (save "") ':project-roots)) "Skip discarded project roots")
        (let* ((options (save "first"))
               (config (%editor-result-ok (mine/config/parser:load-config path)))
               (state (mine/app/state:mine-state-new config)))
          (%check (and (uiop:directory-exists-p project)
                       (equal (cons (namestring project) (rest roots)) (getf options ':project-roots))
                       (not (getf options ':structural-editing t))
                       (string= "lisp" (getf options ':repl-language))
                       (getf options ':check-for-updates))
                  "Setup did not apply the chosen settings")
          (%check (and (not (getf options ':auto-hide-tree-pane t))
                       (equal '(values 42) (getf options ':repl-init))
                       (equal '(:a 1) (getf options ':other-option))
                       (string= "MY-PACKAGE" (coalton/cell:read (mine/app/state:get-repl-package-cell state)))
                       (= 8192 (mine/protocol/lifecycle::%runtime-manager-heap-size
                                (mine/app/state:get-runtime-mgr state)))
                       (string= (format nil "17~%Mine \"Wide\"~%") (mine/config/parser:font-config config)))
                  "Setup changed options outside the wizard"))))))

(defun check-setup-reports-write-failure ()
  (with-test-directory (directory)
    (let* ((path (namestring (merge-pathnames ".mine" directory)))
           (original "(:repl-init (values 42))")
           (runtime (term::make-%terminal-input-runtime))
           (terminal (%test-terminal 100 36 runtime))
           (mailbox (term::%terminal-input-runtime-mailbox runtime))
           (*standard-output* (make-broadcast-stream))
           (attempted nil))
      (%write-utf8-file path original)
      ;; Welcome, three defaults, skip the root, then dismiss the error.
      (dolist (key (list input:KeyEnter input:KeyEnter input:KeyEnter input:KeyEnter
                         input:KeyEscape input:KeyEscape))
        (sb-concurrency:send-message mailbox (input:IEvKey key input:ModNone)))
      (%call-with-replaced-runtime-function
       'mine/utils/file-system:write-file-atomically
       (lambda (file text &key external-format)
         (declare (ignore text external-format))
         (setf attempted t)
         (error 'file-error :pathname file))
       (lambda ()
         (let ((previous (%editor-result-ok (mine/config/parser:load-config path))))
           (sb-ext:with-timeout 5
             (%check (eq previous (mine/app/setup::%run-setup terminal path previous))
                     "Setup applied unsaved settings")))))
      (%check (zerop (sb-concurrency:mailbox-count mailbox)) "Setup left queued keys unused")
      (%check (and attempted (string= original (%read-utf8-file path)))
              "Failed setup did not retain the old configuration"))))

(defun check-initialization-uses-loaded-config ()
  (with-test-directory (directory)
    (let* ((*default-pathname-defaults* (merge-pathnames "work/" directory))
           (path (namestring (merge-pathnames ".mine" directory)))
           (projects (merge-pathnames "projects/"))
           (asd (merge-pathnames "demo/mine-config-test.asd" projects))
           (*source-read-marker* nil))
      (ensure-directories-exist asd)
      (%write-utf8-file asd "(asdf:defsystem \"mine-config-test\")")
      (%write-utf8-file path
        "(:project-roots \"projects\"
          :repl-init (push (asdf/source-registry:sysdef-source-registry-search \"mine-config-test\")
                           mine-tests::*source-read-marker*))")
      (let* ((config (%editor-result-ok (mine/config/parser:load-config path)))
             (state (mine/app/state:mine-state-new config)))
        (%check (string= (namestring projects) (mine/app/dialogs:new-project-default-location config))
                "New Project did not resolve the relative root")
        (delete-file path)
        (%call-with-app-connection
         (lambda (state connection output)
           (%call-with-replaced-runtime-function
            'app::%start-foreground-proto-reader-cl
            (lambda (state connection) (declare (ignore state connection)))
            (lambda () (app::%send-repl-init! state connection)))
           (let* ((messages (%app-sent-messages output))
                  (message (first messages)))
             (%check (and (= 1 (length messages)) (eq ':eval (first message)))
                     "Expected a single initialization request")
             ;; Register only the fixture tree, without freezing the test runner's systems.
             (let ((asdf/system-registry:*registered-systems* (make-hash-table :test 'equal))
                   (asdf/source-registry:*default-source-registries* nil)
                   (asdf/source-registry:*source-registry* nil)
                   (asdf/source-registry:*source-registry-parameter* nil))
               (mine/runtime/eval::%debug-eval (third message) (fourth message)))
             (%check (and (first *source-read-marker*)
                          (equal (truename asd) (truename (first *source-read-marker*))))
                     "The configured roots must be registered before the custom init")))
         state)))))

(defun check-initialization-owns-prompts-and-defers-first-evaluation ()
  (%call-with-app-connection
   (lambda (state connection output)
     (app::%start-initialization! state connection "initialization")
     (%check (eql 0 (%active-app-id state)) "Initialization is not the active request")
     (app::%send-request! state connection
       (mine/protocol/messages:ReqEval (mine/protocol/messages:RequestId 901)
                                       "user-form" "old-package" coalton:False))
     (let ((sent (%app-sent-messages output)))
       (%check (and (= 1 (length sent)) (eq ':eval (first (first sent)))
                    (eql 0 (second (first sent)))
                    (search "initialization" (third (first sent))))
               "The first evaluation was sent before initialization completed"))
     (%check (eql 0 (mine/protocol/client::%connection-foreground-request-id connection))
             "A deferred request stole the initialization interrupt target")
     (app::handle-proto-msg! state (app::%parse-one-message '(:io-request 0 "init input")))
     (%check (coalton/cell:read (mine/app/state:get-io-request-active-cell state))
             "Initialization input was discarded")
     (app::handle-proto-msg! state
       (app::%parse-one-message '(:debug 0 "init condition" ((0 "ABORT" "Abort")) nil)))
     (%check (coalton/cell:read (mine/app/state:get-debugger-active-cell state))
             "Initialization debugger was discarded")
     (app::handle-proto-msg! state (app::%parse-one-message '(:notify (:package 0 "exact-init-package"))))
     (app::handle-proto-msg! state (app::%parse-one-message '(:return 0 (:ok "(:values ())"))))
     (%check (eql 901 (%active-app-id state)) "Deferred evaluation was not activated")
     (%check (equal '((:eval 901 "user-form" "exact-init-package" nil)) (%app-sent-messages output))
             "Deferred REPL evaluation did not inherit the acknowledged package")
     (app::handle-proto-msg! state (app::%parse-one-message '(:return 901 (:ok "(:values (\"42\"))"))))
     (%check (null (%active-app-id state)) "Deferred evaluation did not complete")
     (%check (null (mine/protocol/client::%connection-foreground-request-id connection))
             "Completed evaluation remained interruptible"))))

(defun check-initialization-failure-cancels-deferred-request ()
  (%call-with-app-connection
   (lambda (state connection output)
     (app::%start-initialization! state connection "initialization")
     (app::%send-request! state connection
       (mine/protocol/messages:ReqEval (mine/protocol/messages:RequestId 902)
                                       "user-form" "CL-USER" coalton:False))
     (%app-sent-messages output)
     (app::handle-proto-msg! state (app::%parse-one-message '(:return 0 (:error "Aborted."))))
     (%check (null (%app-sent-messages output)) "Initialization failure still ran deferred code")
     (%check (null (%active-app-id state)) "Initialization failure left a phantom active request")
     (%check (some (lambda (line) (search "deferred request cancelled" line))
                   (repl:repl-pane-output-lines (mine/app/state:get-repl-pane state)))
             "A cancelled deferred request was not explained"))))

(defun check-initialization-preserves-default-package-unless-explicitly-changed ()
  (dolist (example '(("(cl:values 42)" "COALTON-USER")
                     ("(cl:in-package :cl-user) (cl:values 42)" "COMMON-LISP-USER")))
    (%call-with-app-connection
     (lambda (state connection output)
       (app::%start-initialization! state connection (first example))
       (let ((message (first (%app-sent-messages output))))
         (%check (equal '("CL-USER" nil) (cdddr message))
                 "Initialization must use the Common Lisp reader context")
         (multiple-value-bind (result ignored-output package)
             (mine/runtime/eval::%debug-eval (third message) (fourth message))
           (declare (ignore ignored-output))
           (%check (equal '(:values ("42")) (mine/protocol/server::decode-protocol-sexp result))
                   "Initialization did not evaluate the Lisp form")
           (%check (string= (second example) package)
                   "Initialization chose ~A instead of ~A" package (second example))
           (app::handle-proto-msg! state (app::%parse-one-message `(:notify (:package 0 ,package))))
           (app::handle-proto-msg! state (app::%parse-one-message `(:return 0 (:ok ,result))))
           (%check (string= package (coalton/cell:read (mine/app/state:get-repl-package-cell state)))
                   "The acknowledged initialization package was not retained")))))))

(defun check-initialization-prints-runtime-package-as-plain-string ()
  ;; The runtime reports SBCL package names, which are base strings.
  (%call-with-app-connection
   (lambda (state connection output)
     (coalton/cell:write! (mine/app/state:get-repl-package-cell state)
                          (package-name (find-package "COALTON-USER")))
     (app::%start-initialization! state connection "(cl:values 42)")
     (let ((source (third (first (%app-sent-messages output)))))
       (%check (search "(cl:find-package \"COALTON-USER\")" source)
               "Initialization printed the package name in host-specific syntax: ~A" source)))))

(defun check-failed-cancellation-preserves-foreground-request ()
  (let* ((state (%test-state))
         (id (mine/protocol/messages:RequestId 903)))
    (coalton/cell:write! (mine/app/state:get-active-request-cell state) (coalton:Some id))
    (coalton/cell:write! (mine/app/state:get-quick-result-request-id-cell state) (coalton:Some id))
    (%call-with-replaced-runtime-function
     'app::%send-quick-result-interrupt-cl (lambda (&rest args) (declare (ignore args)) nil)
     (lambda () (app::%cancel-quick-result! state)))
    (%check (eql 903 (%active-app-id state)) "Failed cancellation forgot the live foreground evaluation")
    (%check (not (coalton-impl/runtime/optional:cl-none-p
                  (coalton/cell:read (mine/app/state:get-quick-result-request-id-cell state))))
            "Failed cancellation cannot be retried")))

(defun check-runtime-restart-resets-obsolete-package ()
  (let ((state (%test-state)))
    (coalton/cell:write! (mine/app/state:get-repl-package-cell state) "vanished-user-package")
    (%call-with-replaced-runtime-function
     'mine/protocol/lifecycle::%runtime-do-stop (lambda (manager) (declare (ignore manager)) nil)
     (lambda ()
       (%call-with-replaced-runtime-function
        'mine/protocol/lifecycle::%runtime-do-start (lambda (manager) (declare (ignore manager)) nil)
        (lambda () (app::restart-runtime! state)))))
    (%check (not (string= "vanished-user-package"
                         (coalton/cell:read (mine/app/state:get-repl-package-cell state))))
            "Restart retained a package belonging to the old image")))

(defun check-runtime-restart-reports-progress-in-order ()
  (let* ((state (%test-state))
         (repl (mine/app/state:get-repl-pane state)))
    (repl:repl-pane-clear-output! repl)
    (%call-with-replaced-runtime-function
     'mine/protocol/lifecycle::%runtime-do-stop (lambda (manager) (declare (ignore manager)) nil)
     (lambda ()
       (%call-with-replaced-runtime-function
        'mine/protocol/lifecycle::%runtime-do-start
        (lambda (manager)
          (setf (mine/protocol/lifecycle::%runtime-manager-connection manager)
                (mine/protocol/client::make-%connection :stream (make-broadcast-stream) :active t))
          t)
        (lambda ()
          (%call-with-replaced-runtime-function
           'app::%send-repl-init!
           (lambda (state connection)
             (declare (ignore connection))
             (repl:repl-pane-append-system! (mine/app/state:get-repl-pane state)
                                            ";; Running :repl-init..."))
           (lambda () (app::repl-command! state "restart")))))))
    (let ((lines (repl:repl-pane-output-lines repl)))
      (%check (equal '(";; Restarting runtime..." ";; Runtime connected." ";; Running :repl-init...")
                     lines)
              "Restarting reported its progress as ~S" lines))))

(defun check-compile-temporary-belongs-to-compile-after-startup ()
  (with-test-directory (directory)
    (let* ((state (%test-state))
           (path (namestring (merge-pathnames "unsaved.lisp" directory)))
           (wire-path (merge-pathnames "protocol.bin" directory))
           (initialization-id 9110)
           (mine/app/diagnostics::*diagnostic-store*
             (mine/app/diagnostic-store:diagnostic-store-new)))
      (%write-utf8-file path "original")
      (app::open-loose-file! state path)
      (let ((buffer (%test-current-buffer state)))
        (ops:insert-string! buffer (buf:buffer-undo buffer)
                            (mine/app/state:get-cursor-state state) "unsaved ")
        (with-open-file (wire wire-path :direction ':output :element-type '(unsigned-byte 8))
          (let ((connection (mine/protocol/client::make-%connection :stream wire :active t)))
            (unwind-protect
                 (%call-with-replaced-runtime-function
                  'mine/protocol/lifecycle::%runtime-get-connection
                  (lambda (manager)
                    (declare (ignore manager))
                    ;; Model initialization being tracked while ensure-runtime!
                    ;; establishes the first connection for this command.
                    (mine/app/diagnostics:track-diagnostic-request initialization-id)
                    (coalton:Some connection))
                  (lambda ()
                    (%call-with-replaced-runtime-function
                     'app::%start-foreground-proto-reader-cl
                     (lambda (state connection) (declare (ignore state connection)) t)
                     (lambda () (app::compile-file! state)))
                    (let* ((request (app::%coalton-optional-value-or-nil
                                     (coalton/cell:read (mine/app/state:get-active-request-cell state))))
                           (compile-id (mine/protocol/messages:request-id-value request))
                           (temporary-files
                             (mine/app/diagnostic-store:store-request-temporary-files
                              mine/app/diagnostics::*diagnostic-store* compile-id)))
                      (%check (null (mine/app/diagnostic-store:store-request-temporary-files
                                     mine/app/diagnostics::*diagnostic-store* initialization-id))
                              "Initialization captured the pending compile source")
                      (%check (= 1 (length temporary-files)) "Compile request did not own its source")
                      (let ((temporary (first temporary-files)))
                        (mine/app/diagnostics:forget-diagnostic-request initialization-id)
                        (%check (probe-file temporary) "Completing initialization deleted compile input")
                        (%check (string= (buf:buffer-document-key buffer)
                                         (mine/app/diagnostics::remap-diagnostic-filepath temporary compile-id))
                                "Compile diagnostic did not map to the unsaved document")
                        (mine/app/diagnostics:forget-diagnostic-request compile-id)
                        (%check (not (probe-file temporary)) "Completing compilation leaked its source")))))
              (mine/app/diagnostics:forget-all-diagnostic-requests))))))))

(defun run-app-runtime-session-tests ()
  (dolist (test '(check-config-rejects-malformed-settings
                  check-setup-preserves-unedited-settings
                  check-setup-reports-write-failure
                  check-initialization-uses-loaded-config
                  check-initialization-owns-prompts-and-defers-first-evaluation
                  check-initialization-failure-cancels-deferred-request
                  check-initialization-preserves-default-package-unless-explicitly-changed
                  check-initialization-prints-runtime-package-as-plain-string
                  check-failed-cancellation-preserves-foreground-request
                  check-runtime-restart-resets-obsolete-package
                  check-runtime-restart-reports-progress-in-order
                  check-compile-temporary-belongs-to-compile-after-startup))
    (format t "~&~A~%" test)
    (funcall test))
  t)
