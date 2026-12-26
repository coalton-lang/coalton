(in-package #:mine-tests)

(defun %call-with-app-connection (function &optional (state (%test-state)))
  (with-test-directory (directory)
    (with-open-file (output (merge-pathnames "session-wire.bin" directory)
                            :direction ':io :element-type '(unsigned-byte 8)
                            :if-exists ':supersede :if-does-not-exist ':create)
      (let ((connection (mine/protocol/client::make-%connection :stream output :active t)))
        (setf (mine/protocol/lifecycle::%runtime-manager-connection
               (mine/app/state:get-runtime-mgr state)) connection)
        ;; The fixture reads the outbound frames back from this same file.
        (unwind-protect
             (%call-with-replaced-runtime-function
              'session:start-reader
              (lambda (state connection) (declare (ignore state connection)))
              (lambda () (funcall function state connection (cons output 0))))
          (diagnostics:forget-all-requests!))))))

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
                  (coalton/cell:read (get-active-request-cell state)))))
    (and request (mine/protocol/messages:request-id-value request))))

(defun check-new-project-switch ()
  (with-test-directory (root)
    (let* ((asd (merge-pathnames "old/mine-switch-old.asd" root))
           (source (namestring (merge-pathnames "old/main.lisp" root)))
           (outside (namestring (merge-pathnames "loose.lisp" root)))
           (target (merge-pathnames "mine-switch-new/mine-switch-new.asd" root))
           (config (mine/config/parser::%make-config (list ':project-roots (namestring root))))
           (state (mine/app/state:mine-state-new config))
           (input (term::make-%terminal-input-runtime))
           (terminal (%test-terminal 100 30 input))
           (yes (input:IEvKey (input:KeyChar #\y) input:ModNone))
           (no (input:IEvKey (input:KeyChar #\n) input:ModNone))
           (name (input:IEvPaste "mine-switch-new"))
           (enter (input:IEvKey input:KeyEnter input:ModNone))
           (*standard-output* (make-broadcast-stream)))
      (ensure-directories-exist asd)
      (%write-utf8-file asd "(asdf:defsystem \"mine-switch-old\" :components ((:file \"main\")))")
      (%write-utf8-file source "original")
      (app::open-project-at-path! state (namestring asd))
      (flet ((edit ()
               (let ((buffer (%test-current-buffer state)))
                 (ops:insert-string! buffer (buf:buffer-undo buffer) (get-cursor-state state) "edited ")
                 buffer))
             (buffer-at (path)
               (app::%coalton-optional-value-or-nil
                (mine/buffer/manager:bufmgr-find-by-path (get-bufmgr state) path)))
             (create (&rest events)
               (dolist (event events)
                 (miser-concurrency:send-message (term::%terminal-input-runtime-mailbox input) event))
               (app::dispatch-menu-action! state terminal mine/pane/menubar:ActionNewProject)))
        (let ((old (edit)))
          (app::open-loose-file! state outside)
          (let ((other (edit)))
            (%call-with-app-connection
             (lambda (st connection output)
               (declare (ignore connection))
               (miser-thread:with-timeout 10
                 (create no)
                 (create yes (input:IEvKey input:KeyEscape input:ModNone))
                 (%check (and (eq old (buffer-at source)) (buf:buffer-dirty? old)
                              (string= "original" (uiop:read-file-string source)))
                         "Cancelling New Project saved or closed the old file")
                 (%write-utf8-file source "external")
                 (create yes name enter no)
                 (%check (and (eq old (buffer-at source)) (buf:buffer-dirty? old)
                              (string= "external" (uiop:read-file-string source))
                              (not (probe-file target)) (null (%app-sent-messages output)))
                         "Cancelling a save conflict did not stop the project switch")
                 (create yes name enter yes)
                 (%check (and (null (buffer-at source))
                              (string= "edited original" (uiop:read-file-string source))
                              (eq other (buffer-at outside)) (buf:buffer-dirty? other)
                              (not (probe-file outside)))
                         "Switching projects did not save and close only the old project's files")
                 (%check (equal (list (list ':beam-system (%active-app-id st) "mine-switch-new"
                                            (namestring (truename target))))
                                (%app-sent-messages output))
                         "Switching projects did not beam just the new system")))
             state)))))))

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
               (%editor-result-ok (mine/app/setup::write-config! path nil "lisp" t input))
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
                       (eql 8192 (getf options ':repl-heap-size-megabytes))
                       (equal '(:a 1) (getf options ':other-option))
                       (string= "MY-PACKAGE" (coalton/cell:read (get-repl-package-cell state)))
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
      ;; Change the first answer, keep the other defaults, skip the root, then dismiss the error.
      (dolist (key (list input:KeyEnter input:KeyDown input:KeyEnter input:KeyEnter input:KeyEnter
                         input:KeyEscape input:KeyEscape))
        (miser-concurrency:send-message mailbox (input:IEvKey key input:ModNone)))
      (%call-with-replaced-runtime-function
       'mine/utils/file-system:write-file-atomically
       (lambda (file text &key external-format)
         (declare (ignore text external-format))
         (setf attempted t)
         (error 'file-error :pathname file))
       (lambda ()
         (let ((previous (%editor-result-ok (mine/config/parser:load-config path))))
           (miser-thread:with-timeout 5
             (%check (equalp previous (mine/app/setup::%run-setup terminal path previous))
                     "Setup applied unsaved settings")))))
      (%check (zerop (miser-concurrency:mailbox-count mailbox)) "Setup left queued keys unused")
      (%check (and attempted (string= original (%read-utf8-file path)))
              "Failed setup did not retain the old configuration"))))

(defun check-setup-browses-for-the-project-folder ()
  (with-test-directory (directory)
    (let* ((path (namestring (merge-pathnames ".mine" directory)))
           (chosen (merge-pathnames "roots/games/" directory))
           (runtime (term::make-%terminal-input-runtime))
           (terminal (%test-terminal 100 36 runtime))
           (mailbox (term::%terminal-input-runtime-mailbox runtime))
           (*standard-output* (make-broadcast-stream)))
      (ensure-directories-exist chosen)
      ;; The saved root lacks its final slash, but the list still shows what's in it.
      (%write-utf8-file path (format nil "(:project-roots ~S)" (namestring (merge-pathnames "roots" directory))))
      ;; Keep the other answers and choose games/. The first click on Accept goes into it, and the
      ;; second accepts it. Releasing the button must not dismiss the first of the two last screens.
      (dolist (event (append (loop :for key :in (list input:KeyEnter input:KeyEnter input:KeyEnter input:KeyEnter
                                                      input:KeyDown)
                                   :collect (input:IEvKey key input:ModNone))
                             (list (input:IEvMouse input:MousePress input:MouseLeft 40 25)
                                   (input:IEvMouse input:MouseRelease input:MouseLeft 40 25)
                                   (input:IEvMouse input:MousePress input:MouseLeft 40 25)
                                   (input:IEvMouse input:MouseRelease input:MouseLeft 40 25)
                                   (input:IEvKey input:KeyEnter input:ModNone)
                                   (input:IEvKey input:KeyEnter input:ModNone))))
        (miser-concurrency:send-message mailbox event))
      (miser-thread:with-timeout 5
        (mine/app/setup::%run-setup terminal path (%editor-result-ok (mine/config/parser:load-config path))))
      (%check (equal (list (namestring chosen))
                     (getf (uiop:read-file-form path :external-format ':utf-8) ':project-roots))
              "Setup saved ~S" (uiop:read-file-string path))
      (%check (zerop (miser-concurrency:mailbox-count mailbox)) "A screen was dismissed by the mouse"))))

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
           (app::%send-repl-init! state connection)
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
     (%receive-runtime-messages state '(:io-request 0 "init input"))
     (%check (coalton/optional:some? (coalton/cell:read (get-io-request-data state)))
             "Initialization input was discarded")
     (%receive-runtime-messages state '(:debug 0 "init condition" ((0 "ABORT" "Abort")) nil))
     (%check (coalton/cell:read (get-debugger-active-cell state))
             "Initialization debugger was discarded")
     (%receive-runtime-messages state '(:notify (:package 0 "exact-init-package"))
                                '(:return 0 (:ok "(:values ())")))
     (%check (eql 901 (%active-app-id state)) "Deferred evaluation was not activated")
     (%check (equal '((:eval 901 "user-form" "exact-init-package" nil)) (%app-sent-messages output))
             "Deferred REPL evaluation did not inherit the acknowledged package")
     (%receive-runtime-messages state '(:return 901 (:ok "(:values (\"42\"))")))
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
     (%receive-runtime-messages state '(:return 0 (:error "Aborted.")))
     (%check (null (%app-sent-messages output)) "Initialization failure still ran deferred code")
     (%check (null (%active-app-id state)) "Initialization failure left a phantom active request")
     (%check (some (lambda (line) (search "deferred request cancelled" line))
                   (repl:repl-pane-output-lines (get-repl-pane state)))
             "A cancelled deferred request was not explained"))))

(defun check-initialization-preserves-default-package-unless-explicitly-changed ()
  (dolist (example '(("(cl:values 42)" "COALTON-USER")
                     ("(cl:in-package :cl-user) (cl:values 42)" "CL-USER")))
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
           (%receive-runtime-messages state `(:notify (:package 0 ,package)) `(:return 0 (:ok ,result)))
           (%check (string= package (coalton/cell:read (get-repl-package-cell state)))
                   "The acknowledged initialization package was not retained")))))))

(defun check-initialization-prints-runtime-package-as-plain-string ()
  ;; Package names must be printed as plain strings without host-specific syntax.
  (%call-with-app-connection
   (lambda (state connection output)
     (coalton/cell:write! (get-repl-package-cell state)
                          (package-name (find-package "COALTON-USER")))
     (app::%start-initialization! state connection "(cl:values 42)")
     (let ((source (third (first (%app-sent-messages output)))))
       (%check (search "(cl:find-package \"COALTON-USER\")" source)
               "Initialization printed the package name in host-specific syntax: ~A" source)))))

(defun check-failed-cancellation-preserves-foreground-request ()
  (let* ((state (%test-state))
         (id (mine/protocol/messages:RequestId 903)))
    (coalton/cell:write! (get-active-request-cell state) (coalton:Some id))
    (coalton/cell:write! (get-quick-result-request-id-cell state) (coalton:Some id))
    (app::%cancel-quick-result! state)
    (%check (coalton/optional:some? (coalton/cell:read (get-pending-error-cell state)))
            "A disconnected cancellation did not report the failure")
    (%check (eql 903 (%active-app-id state)) "Failed cancellation forgot the live foreground evaluation")
    (%check (not (coalton-impl/runtime/optional:cl-none-p
                  (coalton/cell:read (get-quick-result-request-id-cell state))))
            "Failed cancellation cannot be retried")))

(defun check-runtime-restart-resets-obsolete-package ()
  (let ((state (%test-state))
        (*standard-output* (make-broadcast-stream)))
    (coalton/cell:write! (get-repl-package-cell state) "vanished-user-package")
    (%call-with-replaced-runtime-function
     'mine/protocol/lifecycle::%runtime-do-stop (lambda (manager) (declare (ignore manager)) nil)
     (lambda ()
       (%call-with-replaced-runtime-function
        'mine/protocol/lifecycle::%runtime-do-start (lambda (manager) (declare (ignore manager)) nil)
        (lambda () (app::restart-runtime! state (%test-terminal 80 24) lifecycle:Development)))))
    (%check (not (string= "vanished-user-package"
                         (coalton/cell:read (get-repl-package-cell state))))
            "Restart retained a package belonging to the old image")))

(defun check-runtime-restart-reports-progress-in-order ()
  (let* ((state (%test-state))
         (repl (get-repl-pane state))
         (*standard-output* (make-broadcast-stream)))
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
             (repl:repl-pane-append-system! (get-repl-pane state)
                                            ";; Running :repl-init..."))
           (lambda () (app::repl-command! state (%test-terminal 80 24) "restart")))))))
    (let ((lines (repl:repl-pane-output-lines repl)))
      (%check (equal '(";; Restarting runtime..." ";; Runtime connected." ";; Running :repl-init...")
                     lines)
              "Restarting reported its progress as ~S" lines))))

(defun check-repl-compiler-mode-switch ()
  (with-test-directory (directory)
    (let* ((state (%test-state))
           (manager (mine/app/state:get-runtime-mgr state))
           (input (term::make-%terminal-input-runtime))
           (terminal (%test-terminal 100 30 input))
           (handler (app::make-handler state terminal))
           (starts nil)
           (progress-visible nil)
           (*standard-output* (make-string-output-stream)))
      (app::open-loose-file! state (namestring (merge-pathnames "unsaved.ct" directory)))
      (let ((buffer (%test-current-buffer state)))
        (ops:insert-string! buffer (buf:buffer-undo buffer) (get-cursor-state state) "edits"))
      (flet ((answer (char)
               (miser-concurrency:send-message (term::%terminal-input-runtime-mailbox input)
                                               (input:IEvKey (input:KeyChar char) input:ModNone)))
             (key (key) (funcall handler (input:IEvKey key input:ModNone)))
             (command (text) (app::repl-command! state terminal text)))
        (unwind-protect
             (%call-with-replaced-runtime-function
              'lifecycle::%runtime-do-start
              (lambda (mgr)
                ;; Observe terminal output at the blocking boundary, not after the handler returns.
                (let ((line (car (last (repl:repl-pane-output-lines (get-repl-pane state)))))
                      (frame (get-output-stream-string *standard-output*)))
                  (setf progress-visible (and line (search line frame))))
                (push (lifecycle:runtime-mode mgr) starts)
                (setf (lifecycle::%runtime-manager-connection mgr)
                      (mine/protocol/client::make-%connection :stream (make-broadcast-stream) :active t))
                t)
              (lambda ()
                (miser-thread:with-timeout 10
                  (key (input:KeyCtrl #\r))
                  (%check progress-visible "Ctrl+r waited for the runtime before drawing the REPL")
                  (let ((connection (lifecycle::%runtime-manager-connection manager)))
                    (command "lisp")
                    (answer #\n)
                    (command "restart release")
                    (%check (and (eq connection (lifecycle::%runtime-manager-connection manager))
                                 (mine/protocol/client::%connection-active connection)
                                 (eq lifecycle:Development (lifecycle:runtime-mode manager))
                                 (string= "CL-USER" (coalton/cell:read (get-repl-package-cell state))))
                            "Cancelling a switch changed the live REPL")
                    (answer #\y)
                    (key (input:KeyF 4))
                    (key input:KeyUp)
                    (key input:KeyEnter)
                    (%check progress-visible "The restart dialog was not replaced by progress before launch")
                    (%check (not (mine/protocol/client::%connection-active connection))
                            "Switching modes kept the previous connection"))
                  (command "coalton")
                  (command "rs")
                  (app::dispatch-menu-action! state terminal mine/pane/menubar:ActionRestartRepl)
                  (answer #\y)
                  (command "restart development")
                  (%check (equal starts (list lifecycle:Development lifecycle:Release
                                              lifecycle:Release lifecycle:Release lifecycle:Development))
                          "Compiler choices did not survive restart: ~S" starts)
                  (let ((buffer (%test-current-buffer state)))
                    (%check (and (buf:buffer-dirty? buffer)
                                 (string= "edits" (gap:gap-to-string (buf:buffer-gap buffer))))
                            "Switching runtime lost unsaved work")))))
          (app::%stop-runtime! state))))))

(defun check-repl-shows-each-line-of-input-and-replies ()
  ;; A final newline ends submitted input, but starts an empty line in a reply.
  (%call-with-app-connection
   (lambda (state connection output)
     (declare (ignore connection))
     (let ((pane (get-repl-pane state))
           (input (format nil "(list 1~%~%      2)~%")))
       (loop :for (reply . lines)
               :in `(((:ok ,(format nil "(:values (\"a~%b~%\"))")) "=> a" "  b" "  ")
                     ((:ok ,(format nil "(:values (\"a~%b\" \"\"))")) "0> a" "   b" "1> ")
                     ((:error ,(format nil "a~%b~%")) "ERROR: a" "b" ""))
             :do (repl:repl-pane-clear-output! pane)
                 (repl:repl-pane-paste-to-input! pane input)
                 (app::repl-eval! state (%test-terminal 80 24))
                 (%check (equal input (third (first (%app-sent-messages output))))
                         "Displaying the input changed the evaluation request")
                 (%receive-runtime-messages state (list ':return (%active-app-id state) reply))
                 (let ((actual (repl:repl-pane-output-lines pane)))
                   (%check (equal (list* "COALTON-USER> (list 1"
                                         "              "
                                         "                    2)"
                                         lines)
                                  actual)
                           "The REPL showed ~S for ~S" actual reply)))))))

(defun check-compile-temporary-belongs-to-compile-after-startup ()
  (with-test-directory (directory)
    (let* ((state (%test-state))
           (path (namestring (merge-pathnames "unsaved.lisp" directory)))
           (wire-path (merge-pathnames "protocol.bin" directory))
           (initialization-id 9110))
      (%write-utf8-file path "original")
      (app::open-loose-file! state path)
      (let ((buffer (%test-current-buffer state)))
        (ops:insert-string! buffer (buf:buffer-undo buffer)
                            (get-cursor-state state) "unsaved ")
        (with-open-file (wire wire-path :direction ':output :element-type '(unsigned-byte 8))
          (let ((connection (mine/protocol/client::make-%connection :stream wire :active t)))
            (with-test-diagnostics
              (%call-with-replaced-runtime-function
               'mine/protocol/lifecycle::%runtime-get-connection
               (lambda (manager)
                 (declare (ignore manager))
                 ;; Model initialization being tracked while ensure-runtime!
                 ;; establishes the first connection for this command.
                 (diagnostics:track-request! initialization-id)
                 (coalton:Some connection))
               (lambda ()
                 (%call-with-replaced-runtime-function
                  'session:start-reader
                  (lambda (state connection) (declare (ignore state connection)) t)
                  (lambda () (app::compile-file! state)))))
              (let* ((request (app::%coalton-optional-value-or-nil
                               (coalton/cell:read (get-active-request-cell state))))
                     (compile-id (mine/protocol/messages:request-id-value request))
                     (temporary-files (store:store-request-temporary-files
                                       diagnostics::*diagnostic-store* compile-id)))
                (%check (null (store:store-request-temporary-files diagnostics::*diagnostic-store* initialization-id))
                        "Initialization captured the pending compile source")
                (%check (= 1 (length temporary-files)) "Compile request did not own its source")
                (let ((temporary (first temporary-files)))
                  (%receive-runtime-messages state (list ':return initialization-id '(:ok "done")))
                  (%check (probe-file temporary) "Completing initialization deleted compile input")
                  (%receive-runtime-messages
                   state
                   (list ':notify (list ':diagnostic ':file temporary ':request compile-id ':severity ':warning))
                   (list ':return compile-id '(:ok "done")))
                  (%check (= 3 (diagnostics:rank-for-file (buf:buffer-document-key buffer)))
                          "Compile diagnostic did not map to the unsaved document")
                  (%check (not (probe-file temporary)) "Completing compilation leaked its source"))))))))))

(defun run-app-runtime-session-tests ()
  (dolist (test '(check-new-project-switch
                  check-config-rejects-malformed-settings
                  check-setup-preserves-unedited-settings
                  check-setup-reports-write-failure
                  check-setup-browses-for-the-project-folder
                  check-initialization-uses-loaded-config
                  check-initialization-owns-prompts-and-defers-first-evaluation
                  check-initialization-failure-cancels-deferred-request
                  check-initialization-preserves-default-package-unless-explicitly-changed
                  check-initialization-prints-runtime-package-as-plain-string
                  check-failed-cancellation-preserves-foreground-request
                  check-runtime-restart-resets-obsolete-package
                  check-runtime-restart-reports-progress-in-order
                  check-repl-compiler-mode-switch
                  check-repl-shows-each-line-of-input-and-replies
                  check-compile-temporary-belongs-to-compile-after-startup))
    (format t "~&~A~%" test)
    (funcall test))
  t)
