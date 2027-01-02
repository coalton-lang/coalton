(in-package #:mine-tests)

(defun %runtime-check (value control &rest arguments)
  (unless value
    (error "~A" (apply #'format nil control arguments))))

(defun %call-with-runtime-wire-file (function)
  (let ((path (merge-pathnames (format nil "mine-runtime-wire-~A.bin" (gensym))
                              (uiop:temporary-directory))))
    (unwind-protect
         (with-open-file (stream path :direction ':io :element-type '(unsigned-byte 8)
                                     :if-exists ':supersede :if-does-not-exist ':create)
           (funcall function stream))
      (ignore-errors (delete-file path)))))

(defun check-runtime-protocol-io-isolation ()
  (let ((*print-base* 16) (*print-radix* t) (*print-length* 1) (*print-level* 1)
        (*read-base* 16) (*readtable* (copy-readtable nil)))
    (setf (readtable-case *readtable*) ':preserve)
    (%call-with-runtime-wire-file
     (lambda (stream)
       (%runtime-check
        (mine/protocol/server::write-message stream '(:return 12 (:ok "result")))
        "Expected protocol write to succeed")
       (file-position stream 0)
       (%runtime-check
        (equal '(:return 12 (:ok "result"))
               (mine/protocol/server::read-message stream))
        "Protocol round trip inherited user reader/printer controls")))
    (%runtime-check
     (string= "12" (mine/protocol/wire:encode-sexpr (mine/protocol/wire:SInteger 12)))
     "Coalton wire integer encoding inherited printer controls")
    (let* ((*print-base* 10) (*print-radix* nil)
           (payload (mine/runtime/eval::%encode-result-values
                    (list (list 1 2)) (find-package "CL-USER"))))
      (%runtime-check
       (equal (list ':values (list "(1 ...)"))
              (mine/protocol/server::decode-protocol-sexp payload))
       "Nested value transport must preserve payload structure and user value printing"))))

(defun check-runtime-protocol-rejects-reader-evaluation ()
  (%runtime-check
   (handler-case
       (progn (mine/protocol/server::decode-protocol-sexp "#.(+ 1 2)") nil)
     (error () t))
   "Protocol reader accepted read-time evaluation")
  (%runtime-check
   (handler-case
       (progn (mine/protocol/server::decode-protocol-sexp "(:ping 1) (:quit 2)") nil)
     (error () t))
   "Protocol reader accepted trailing data"))

(defclass runtime-octet-output-stream (miser-gray:fundamental-binary-output-stream)
  ((octets :initform (make-array 0 :element-type '(unsigned-byte 8)
                                 :adjustable t :fill-pointer 0)
           :reader runtime-stream-octets)
   (write-hook :initform nil :accessor runtime-stream-write-hook)
   (yield-p :initarg :yield-p :initform nil :reader runtime-stream-yield-p)))

(defmethod stream-element-type ((stream runtime-octet-output-stream))
  '(unsigned-byte 8))

(defmethod miser-gray:stream-write-byte ((stream runtime-octet-output-stream) byte)
  (vector-push-extend byte (runtime-stream-octets stream))
  (let ((hook (runtime-stream-write-hook stream)))
    (when hook
      (setf (runtime-stream-write-hook stream) nil)
      (funcall hook)))
  (when (runtime-stream-yield-p stream)
    (miser-thread:thread-yield))
  byte)

(defun %runtime-decode-frames (stream)
  (let ((octets (runtime-stream-octets stream))
        (position 0)
        (messages nil))
    (loop while (< position (length octets))
          do (%runtime-check (<= (+ position 6) (length octets))
                             "Incomplete protocol frame header")
             (let* ((header (miser-ext:octets-to-string octets :external-format ':utf-8
                                                               :start position :end (+ position 6)))
                    (length (parse-integer header :radix 16))
                    (end (+ position 6 length)))
               (%runtime-check (<= end (length octets)) "Incomplete protocol frame payload")
               (push (mine/protocol/server::decode-protocol-sexp
                      (miser-ext:octets-to-string octets :external-format ':utf-8
                                                         :start (+ position 6) :end end))
                     messages)
               (setf position end)))
    (nreverse messages)))

(defun check-runtime-protocol-frames-defer-interrupts ()
  (let* ((stream (make-instance 'runtime-octet-output-stream))
         (paused (miser-thread:make-semaphore))
         (resume (miser-thread:make-semaphore))
         (iterations 16)
         (output '(:notify (:output-chunk 301 "output λ")))
         (debug '(:debug 301 "interrupt" nil nil))
         (thread nil)
         (worker-error nil))
    (unwind-protect
         (progn
           (setf thread
                 (miser-thread:make-thread
                  (lambda ()
                    (handler-case
                        (dotimes (i iterations)
                          (setf (runtime-stream-write-hook stream)
                                (lambda ()
                                  ;; Queue the interrupt after the first byte,
                                  ;; without relying on scheduler timing.
                                  (miser-thread:signal-semaphore paused)
                                  (%runtime-check
                                   (miser-thread:wait-on-semaphore resume :timeout 1)
                                   "Interrupted writer was not resumed")))
                          (%runtime-check (mine/protocol/server::write-message stream output)
                                          "Output frame write failed"))
                      (serious-condition (condition) (setf worker-error condition))))
                  :name "mine-frame-interrupt-regression"))
           (dotimes (i iterations)
             (%runtime-check (miser-thread:wait-on-semaphore paused :timeout 1)
                             "Writer did not reach a partial frame: ~A" worker-error)
             (miser-thread:interrupt-thread
              thread
              (lambda ()
                (%runtime-check (mine/protocol/server::write-message stream debug)
                                "Interrupt frame write failed")))
             (miser-thread:signal-semaphore resume))
           (%runtime-check
            (not (eq ':timeout (miser-thread:join-thread thread :timeout 1 :default ':timeout)))
            "Interrupted frame writer did not finish")
           (%runtime-check (null worker-error) "Frame writer failed: ~A" worker-error)
           (let ((messages (%runtime-decode-frames stream)))
             (%runtime-check (= iterations (count output messages :test #'equal))
                             "Output frames were lost: ~S" messages)
             (%runtime-check (= iterations (count debug messages :test #'equal))
                             "Interrupt frames were lost: ~S" messages)
             (%runtime-check (= (* 2 iterations) (length messages))
                             "Unexpected protocol frames: ~S" messages)))
      (when (and thread (miser-thread:thread-alive-p thread))
        (miser-thread:terminate-thread thread)))))

(defun check-runtime-protocol-frames-serialize-writers ()
  (let ((stream (make-instance 'runtime-octet-output-stream :yield-p t))
        (threads nil)
        (worker-errors (make-array 3 :initial-element nil)))
    (unwind-protect
         (progn
           (dotimes (i 3)
             (let ((index i))
               (push (miser-thread:make-thread
                      (lambda ()
                        (handler-case
                            (dotimes (j 8)
                              (%runtime-check
                               (mine/protocol/server::write-message
                                stream (list ':notify (list ':output-chunk index "concurrent λ")))
                               "Concurrent frame write failed"))
                          (serious-condition (condition)
                            (setf (aref worker-errors index) condition))))
                      :name "mine-frame-writer-regression")
                     threads)))
           (dolist (thread threads)
             (%runtime-check
              (not (eq ':timeout (miser-thread:join-thread thread :timeout 1 :default ':timeout)))
              "Concurrent frame writer did not finish"))
           (%runtime-check (every #'null worker-errors)
                           "Concurrent frame writers failed: ~S" worker-errors)
           (let ((messages (%runtime-decode-frames stream)))
             (%runtime-check (= 24 (length messages)) "Concurrent frames were lost")
             (dotimes (i 3)
               (%runtime-check
                (= 8 (count (list ':notify (list ':output-chunk i "concurrent λ"))
                            messages :test #'equal))
                "Concurrent writer ~D lost frames" i))))
      (dolist (thread threads)
        (when (miser-thread:thread-alive-p thread)
          (miser-thread:terminate-thread thread))))))

(defun check-runtime-terminal-reply-retires-request ()
  (let ((stream (make-instance 'runtime-octet-output-stream)))
    (dolist (result '((:ok "done") (:error "Aborted.")))
      (unwind-protect
           (progn
             (mine/protocol/server::%remember-active-request 302)
             (%runtime-check
              (mine/protocol/server::write-message stream '(:notify (:output-chunk 302 "output")))
              "Output notification write failed")
             (mine/protocol/server::%reject-unexpected-message-during-wait
              stream '(:eval 303 "1" "CL-USER") "input")
             (mine/protocol/server::dispatch-message '(:interrupt-request 304 999) stream)
             (%runtime-check
              (eq miser-thread:*current-thread* (mine/protocol/server::%active-request-thread 302))
              "Unrelated replies retired the active request")
             (setf (runtime-stream-write-hook stream)
                   (lambda ()
                     (%runtime-check (null (mine/protocol/server::%active-request-thread 302))
                                     "Request was still interruptible when its reply began")))
             (%runtime-check
              (mine/protocol/server::write-message stream (list ':return 302 result))
              "Terminal reply write failed")
             (%runtime-check (null (mine/protocol/server::%active-request-thread 302))
                             "Completed request remained registered")
             (%runtime-check (null (mine/protocol/server::%interrupt-active-request 302))
                             "Completed request accepted a late interrupt"))
        (mine/protocol/server::%forget-active-request 302)))))

(defun check-runtime-failed-reply-disconnects ()
  (let ((stream (make-instance 'runtime-octet-output-stream)))
    (setf (runtime-stream-write-hook stream)
          (lambda () (error 'stream-error :stream stream)))
    (server::dispatch-message '(:ping 307) stream)
    (%runtime-check (not (open-stream-p stream))
                    "A failed terminal write left the connection open")
    (%runtime-check (= 1 (length (runtime-stream-octets stream)))
                    "The server retried a partially written frame")))

(defun check-runtime-unrelated-reply-preserves-active-request ()
  (let ((stream (make-instance 'runtime-octet-output-stream))
        (ready (miser-thread:make-semaphore))
        (finish (miser-thread:make-semaphore))
        (thread nil))
    (unwind-protect
         (progn
           (setf thread
                 (miser-thread:make-thread
                  (lambda ()
                    (mine/protocol/server::%with-active-request (303)
                      (miser-thread:signal-semaphore ready)
                      (miser-thread:wait-on-semaphore finish :timeout 1)))
                  :name "mine-unrelated-reply-regression"))
           (%runtime-check (miser-thread:wait-on-semaphore ready :timeout 1)
                           "Other request did not become active")
           (mine/protocol/server::%reject-unexpected-message-during-wait
            stream '(:eval 303 "1" "CL-USER") "the debugger")
           (%runtime-check (eq thread (mine/protocol/server::%active-request-thread 303))
                           "Nested protocol rejection retired another thread's request")
           (mine/protocol/server::dispatch-message '(:interrupt-request 303 999) stream)
           (%runtime-check (eq thread (mine/protocol/server::%active-request-thread 303))
                           "Interrupt reply retired another thread's request"))
      (miser-thread:signal-semaphore finish)
      (when thread
        (%runtime-check
         (not (eq ':timeout (miser-thread:join-thread thread :timeout 1 :default ':timeout)))
         "Other request did not finish")))))

(defun %call-with-replaced-runtime-function (name replacement function)
  (let ((original (symbol-function name)))
    (unwind-protect
         (progn (setf (symbol-function name) replacement) (funcall function))
      (setf (symbol-function name) original))))

(defun %call-with-tui-responses (responses function)
  (let ((requests 0))
    (%call-with-replaced-runtime-function
     'mine/protocol/server::%request-input-from-tui
     (lambda (stream prompt)
       (declare (ignore stream prompt))
       (incf requests)
       (pop responses))
     (lambda ()
       (funcall function (make-instance 'mine/protocol/server:tui-input-stream))))
    requests))

(defun check-runtime-input-preserves-lines-and-unread ()
  (%runtime-check
   (= 1 (%call-with-tui-responses
         '("42")
         (lambda (stream) (%runtime-check (= 42 (read stream)) "READ joined submissions"))))
   "READ should consume one submitted numeric line")
  (%runtime-check
   (= 1 (%call-with-tui-responses
         '("abc")
         (lambda (stream)
           (%runtime-check (char= #\a (read-char stream)) "Wrong first character")
           (%runtime-check (string= "bc" (read-line stream)) "READ-LINE discarded buffered text"))))
   "READ-LINE must use remaining buffered characters")
  (%call-with-tui-responses
   '("")
   (lambda (stream)
     (%runtime-check (char= #\Newline (read-char stream)) "Empty line lost its newline")
     (unread-char #\Newline stream)
     (%runtime-check (listen stream) "Unread newline should be available")
     (multiple-value-bind (text eof-p) (read-line stream)
       (%runtime-check (and (string= text "") (not eof-p)) "Unread newline was not restored"))))
  (%runtime-check
   (= 1 (%call-with-tui-responses
         '(nil)
         (lambda (stream)
           (%runtime-check (eq ':eof (read-char stream nil ':eof)) "Expected EOF")
           (%runtime-check (eq ':eof (read-char stream nil ':eof)) "Expected persistent EOF"))))
   "EOF should not repeatedly request input"))

(defun %call-with-runtime-messages (function &optional replies)
  (let ((messages nil))
    (%call-with-replaced-runtime-function
     'mine/protocol/server::write-message
     (lambda (stream message)
       (declare (ignore stream))
       (push message messages)
       t)
     (lambda ()
       (%call-with-replaced-runtime-function
        'mine/protocol/server::read-message
        (lambda (stream) (declare (ignore stream)) (pop replies))
        function)))
    (nreverse messages)))

(defun check-runtime-output-flushes-before-debugger-and-abort ()
  (let* ((messages
           (%call-with-runtime-messages
            (lambda ()
              (mine/protocol/server::handle-eval
               41 "(progn (write-string \"before-error\") (error \"boom\"))"
               "CL-USER" ':test-wire nil))
            '((:debug-abort 41))))
         (first (first messages)))
    (%runtime-check (equal '(:notify (:output-chunk 41 "before-error")) first)
                    "Expected stdout before debugger, got ~S" first)
    (%runtime-check (eq ':debug (first (second messages))) "Expected interactive debugger")
    (%runtime-check (equal '(:return 41 (:error "Aborted.")) (car (last messages)))
                    "Expected an abort reply"))
  (let ((messages
          (%call-with-runtime-messages
           (lambda ()
             (mine/protocol/server::call-with-tui-io
              ':test-wire 42
              (lambda ()
                (write-string "a")
                (force-output)
                (write-string "b" *error-output*)
                (write-string "c" *trace-output*)))))))
    (%runtime-check
     (equal '((:notify (:output-chunk 42 "a")) (:notify (:output-chunk 42 "bc"))) messages)
     "Output chunks lost explicit flush boundaries or stream ordering: ~S" messages)))

(defun %runtime-eval-values (text &optional (package "CL-USER") coalton-p)
  (second (mine/protocol/server::decode-protocol-sexp
           (mine/runtime/eval:debug-eval text package nil nil coalton-p))))

(defun check-runtime-multiform-eval-and-history ()
  (let ((+ nil) (++ nil) (+++ nil) (* nil) (** nil) (*** nil)
        (/ nil) (// nil) (/// nil))
    (%runtime-check (equal '("7") (%runtime-eval-values "(+ 1 2) (+ 3 4)"))
                    "REPL ignored trailing forms")
    (%runtime-check (equal '("(+ 3 4)") (%runtime-eval-values "+"))
                    "+ should refer to the previously evaluated form")
    (%runtime-check (equal '("-") (%runtime-eval-values "-"))
                    "- should refer to the form currently being evaluated")
    (%runtime-eval-values "(values 1 2)")
    (%runtime-eval-values "(values)")
    (%runtime-check (equal '("NIL") (%runtime-eval-values "/"))
                    "/ must record zero values")
    (%runtime-check (null (%runtime-eval-values "; only a comment"))
                    "Comment-only input should return no values")))

(defun check-runtime-evaluation-preserves-caller-read-eval ()
  (let* ((*read-eval* t)
         (symbol (intern (symbol-name (gensym "MINE-LOADED-READ-EVAL-"))
                         (find-package "CL-USER")))
         (source (format nil "(defparameter ~S #.(+ 40 2))" symbol))
         (submission (format nil "(load (make-string-input-stream ~S)) ~S" source symbol)))
    (unwind-protect
         (progn
           (%runtime-check (equal '("42") (%runtime-eval-values submission))
                           "Evaluated LOAD inherited disabled reader evaluation")
           (%runtime-check (and (boundp symbol) (eql 42 (symbol-value symbol)))
                           "Evaluated LOAD did not define its read-time value")
           (let ((*read-eval* nil))
             (%runtime-check (equal '("NIL") (%runtime-eval-values "*read-eval*"))
                             "Evaluation did not preserve the caller's reader policy")))
      (unintern symbol (find-package "CL-USER")))))

(defun check-runtime-submission-rejects-reader-evaluation ()
  (let ((*read-eval* t))
    (dolist (submission '("#.(+ 1 2)" "(+ 1 2) #.(+ 3 4)"))
      (%runtime-check
       (handler-case (progn (%runtime-eval-values submission) nil)
         (reader-error () t))
       "REPL submission accepted reader evaluation: ~S" submission))))

(defun check-runtime-package-identity-and-success-reporting ()
  (let* ((name (string-downcase (symbol-name (gensym "mine-exact-package-"))))
         (package (make-package name :use '("CL")))
         (missing (symbol-name (gensym "MINE-MISSING-PACKAGE-"))))
    (unwind-protect
         (progn
           (%runtime-check
            (eq package (mine/runtime/eval::find-evaluation-package name))
            "Lowercase package resolved to a different package")
           (let ((messages
                   (%call-with-runtime-messages
                    (lambda ()
                      (mine/protocol/server::handle-eval
                       51 (format nil "(cl:in-package ~S) (+ 1 2)" name)
                       "CL-USER" ':test-wire nil)))))
             (%runtime-check (member (list ':notify (list ':package 51 name)) messages :test #'equal)
                             "Successful qualified IN-PACKAGE was not reported"))
           ;; Packages with shorter nicknames should report the shortest nickname.
           (let ((messages
                   (%call-with-runtime-messages
                    (lambda ()
                      (mine/protocol/server::handle-eval
                       510 "(cl:in-package :common-lisp-user) 1"
                       name ':test-wire nil)))))
             (%runtime-check (member '(:notify (:package 510 "CL-USER")) messages :test #'equal)
                             "Expected shortest package nickname CL-USER, got ~S" messages))
           (let ((messages
                   (%call-with-runtime-messages
                    (lambda ()
                      (mine/protocol/server::handle-eval
                       52 (format nil "(in-package ~S)" missing)
                       "CL-USER" ':test-wire nil)))))
             (%runtime-check
              (notany (lambda (message)
                        (and (eq ':notify (first message))
                             (eq ':package (first (second message))))) messages)
              "Failed package change was reported as successful")
             (%runtime-check (null (find-package missing)) "Missing package was silently created")))
      (delete-package package))))

(defun check-runtime-compile-preparation-errors-return-replies ()
  (let ((package-name (symbol-name (gensym "MINE-ABSENT-COMPILE-PACKAGE-"))))
    (dolist (auto-coalton-p '(nil t))
      (let* ((messages
               (%call-with-runtime-messages
                (lambda ()
                  (mine/protocol/server::dispatch-message
                   (list ':compile-string 53 "(+ 1 2)" "buffer://missing-package"
                         package-name 0 0 auto-coalton-p)
                   ':test-wire))))
             (returns (remove ':return messages :key #'first :test-not #'eq))
             (reply (first returns)))
        (%runtime-check (= 1 (length returns))
                        "Compile preparation did not complete exactly once: ~S" messages)
        (%runtime-check (and (eql 53 (second reply))
                             (eq ':error (first (third reply)))
                             (stringp (second (third reply)))
                             (search "Package error:" (second (third reply))))
                        "Compile preparation did not return a structured package error: ~S" reply)
        (%runtime-check (null (mine/protocol/server::%active-request-thread 53))
                        "Failed compile preparation leaked its active request")))
    (%runtime-check (null (find-package package-name))
                    "Invalid compilation package was silently created")))

(defun check-runtime-beam-preserves-working-definition ()
  (let* ((name (symbol-name (gensym "MINE-BEAM-")))
         (package (make-package name :use '("CL")))
         (target (intern "TARGET" package))
         (broken "(defun target () (if t 1 2 3))"))
    (flet ((beam (request status severity)
             (let* ((id (second request))
                    (messages (%collect-server-messages
                               (lambda (stream) (server::dispatch-message request stream))
                               (list (list ':debug-abort id))))
                    (reply (car (last messages))))
               (%runtime-check (and (= 1 (count-if #'%return-message-p messages))
                                    (not (find ':debug messages :key #'first))
                                    (eql id (second reply))
                                    (%return-payload-text reply status))
                               "Unexpected Beam reply for ~S: ~S" request messages)
               (%runtime-check (loop for message in messages
                                     for item = (%message-diagnostic-plist message)
                                     thereis (and (eql id (getf item ':request))
                                                  (eq severity (getf item ':severity))))
                               "Missing ~S diagnostic for ~S: ~S" severity request messages)
               (%runtime-check (eql 42 (funcall target))
                               "Beam lost the working definition after ~S" request))))
      (unwind-protect
           (progn
             (beam (list ':compile-string 55 "(defun target () (let ((unused 1)) 42))"
                         "buffer://beam" name 0 0)
                   ':ok ':style-warning)
             (beam (list ':compile-string 551
                         "(defmacro warn-now () (warn \"ordinary compile warning\") 42) (defun target () (warn-now))"
                         "buffer://beam" name 0 0)
                   ':ok ':warning)
             (beam (list ':compile-string 56 broken "buffer://beam" name 0 0) ':error ':error)
             (uiop:with-temporary-file (:stream source :pathname path :type "lisp"
                                        :prefix "mine-beam-failure-")
               (format source "(in-package ~S)~%~A" name broken)
               :close-stream
               (unwind-protect
                    (dolist (load-p '(t nil))
                      (beam (list ':compile-file 57 (namestring path) load-p) ':error ':error)
                      (%runtime-check (not (probe-file (compile-file-pathname path)))
                                      "Beam File published a failed compilation"))
                 (uiop:delete-file-if-exists (compile-file-pathname path)))))
        (delete-package package)))))

(defun check-runtime-beam-reader-and-eof-locations ()
  (let* ((name (symbol-name (gensym "MINE-BEAM-READ-")))
         (package (make-package name :use '("CL"))))
    (unwind-protect
         (progn
           ;; Reader error inside compile-file must keep its live stream location
           ;; and must not emit duplicate diagnostics after unwinding.
           (let* ((messages (%collect-server-messages
                             (lambda (stream)
                               (server::dispatch-message
                                (list ':compile-string 560 "(+ 1 #\\NoSuchChar)" "buffer://read" name 100 0)
                                stream))))
                  (diags (remove nil (mapcar #'%message-diagnostic-plist messages))))
             (%runtime-check (= 1 (length diags))
                             "Expected 1 reader-error diagnostic, got ~S" diags)
             (%runtime-check (> (getf (first diags) ':start) 100)
                             "Reader-error diagnostic lost offset-base location: ~S" (first diags)))
           ;; Unexpected EOF inside compile-file must emit a diagnostic at live stream EOF.
           (let* ((messages (%collect-server-messages
                             (lambda (stream)
                               (server::dispatch-message
                                (list ':compile-string 561 "(defun incomplete (x)" "buffer://eof" name 100 0)
                                stream))))
                  (diags (remove nil (mapcar #'%message-diagnostic-plist messages))))
             (%runtime-check (= 1 (length diags))
                             "Expected 1 EOF diagnostic, got ~S" diags)
             (%runtime-check (> (getf (first diags) ':start) 100)
                             "EOF diagnostic lost offset-base location: ~S" (first diags))))
      (delete-package package))))

(defun check-runtime-definition-char-offset-after-temp-delete ()
  (let* ((name (symbol-name (gensym "MINE-DEF-UTF8-")))
         (package (make-package name :use '("CL"))))
    (unwind-protect
         (progn
           ;; Unsaved Beam File with multi-byte UTF-8 prefix: temp file deleted before M-.
           (let* ((prefix (format nil "(in-package ~S)~%;; ~C~%" name (code-char #x03BB)))
                  (body "(defun file-target () 1)")
                  (source (concatenate 'string prefix body))
                  (expected-char-offset (length prefix))
                  (deleted-path nil))
             (uiop:with-temporary-file (:stream out :pathname path :type "lisp"
                                        :external-format ':utf-8)
               (write-string source out)
               :close-stream
               (setf deleted-path (namestring (truename path)))
               (unwind-protect
                    (%collect-server-messages
                     (lambda (stream)
                       (server::dispatch-message (list ':compile-file 562 deleted-path t) stream)))
                 (uiop:delete-file-if-exists (compile-file-pathname path))))
             (%runtime-check (not (probe-file deleted-path)) "Test temp file still existed")
             (let* ((messages (%collect-server-messages
                               (lambda (stream)
                                 (server::dispatch-message
                                  (list ':find-definition 563 "FILE-TARGET" name) stream))))
                    (reply (car (last messages)))
                    (entries (and (eq ':ok (first (third reply))) (second (third reply))))
                    (entry (first entries)))
               (%runtime-check (eql expected-char-offset (cdr (assoc ':offset entry)))
                               "Deleted temp file definition returned byte offset instead of char offset ~D: ~S"
                               expected-char-offset entry)))
           ;; Beam Form with multi-byte UTF-8 prefix and non-zero position base.
           (let* ((form-prefix (format nil ";; ~C~%" (code-char #x03BB)))
                  (form (concatenate 'string form-prefix "(defun form-target () 2)"))
                  (expected-offset (+ 100 (length form-prefix))))
             (%collect-server-messages
              (lambda (stream)
                (server::dispatch-message
                 (list ':compile-string 564 form "buffer://unicode-form" name 100 0) stream)))
             (let* ((messages (%collect-server-messages
                               (lambda (stream)
                                 (server::dispatch-message
                                  (list ':find-definition 565 "FORM-TARGET" name) stream))))
                    (reply (car (last messages)))
                    (entries (and (eq ':ok (first (third reply))) (second (third reply))))
                    (entry (first entries)))
               (%runtime-check (and (equal "buffer://unicode-form" (cdr (assoc ':file entry)))
                                    (eql expected-offset (cdr (assoc ':offset entry))))
                               "Beam Form definition lost document/char offset ~D: ~S"
                               expected-offset entry))))
      (delete-package package))))

(defun check-runtime-beam-after-removing-export ()
  (flet ((beam (request)
           (let ((messages (%collect-server-messages
                            (lambda (stream) (server::dispatch-message request stream))
                            (list (list ':debug-abort (second request))))))
             (%runtime-check (%return-payload-text (car (last messages)) ':ok)
                             "Beam failed after removing an export: ~S" messages))))
    (dolist (kind '(:compile-string :compile-file))
      (let* ((name (symbol-name (gensym "MINE-BEAM-EXPORT-")))
             (package (make-package name :use '("CL")))
             (target (intern "TARGET" package))
             (source (format nil "(defpackage ~S (:use :cl))~%(in-package ~S)~%(defun target () 42)"
                             name name)))
        (unwind-protect
             (progn
               (export target package)
               (setf (symbol-function target) (constantly 0))
               (ecase kind
                 (:compile-string
                  (beam (list kind 58 source "buffer://beam" name 0 0)))
                 (:compile-file
                  (uiop:with-temporary-file (:stream file :pathname path :type "lisp")
                    (write-string source file)
                    :close-stream
                    (unwind-protect
                         (beam (list kind 59 (namestring path) t))
                      (uiop:delete-file-if-exists (compile-file-pathname path))))))
               (%runtime-check (eql 42 (funcall target))
                               "~S did not load the updated definition" kind))
          (delete-package package))))))

(defun check-runtime-coalton-multiform-eval ()
  (let* ((name (symbol-name (gensym "MINE-RUNTIME-VALUE-")))
         (input (format nil "(define ~A 10) (+ ~A 2)" name name)))
    (%runtime-check (equal '("12") (%runtime-eval-values input "COALTON-USER" t))
                    "Coalton wrapping must be selected separately for each form")))

(defun check-runtime-coalton-compile-string-package-prefix ()
  ;; Package names must be printed as plain strings without host-specific #A syntax,
  ;; which the Coalton source reader rejects in the IN-PACKAGE prefix.
  (let* ((name (symbol-name (gensym "MINE-BEAM-SQUARE-")))
         (messages
           (%call-with-runtime-messages
            (lambda ()
              (mine/protocol/server::dispatch-message
               (list ':compile-string 54 (format nil "(define (~A x)~%  (* x x))" name)
                     "buffer://beam-form" "COALTON-USER" 0 0 t)
               ':test-wire))
            '((:debug-abort 54))))
         (returns (remove ':return messages :key #'first :test-not #'eq))
         (errors (remove-if-not
                  (lambda (message)
                    (and (eq ':notify (first message))
                         (eq ':diagnostic (first (second message)))
                         (eq ':error (getf (rest (second message)) ':severity))))
                  messages)))
    (%runtime-check (null errors) "Coalton compilation reported errors: ~S" errors)
    (%runtime-check (and (= 1 (length returns))
                         (eql 54 (second (first returns)))
                         (eq ':ok (first (third (first returns)))))
                    "Coalton compilation did not succeed: ~S" messages)
    (%runtime-check (equal '("9") (%runtime-eval-values (format nil "(~A 3)" name) "COALTON-USER" t))
                    "Coalton compilation did not define its function")))

(defun check-runtime-debugger-interactive-and-invalid-restarts ()
  (let ((interactive-called nil) (result nil))
    (let ((messages
            (%call-with-runtime-messages
             (lambda ()
               (setf result
                     (restart-case
                         (mine/protocol/server::%enter-debugger
                          61 (make-condition 'simple-error :format-control "test") ':test-wire)
                       (supply (value)
                         :report "Supply a value"
                         :interactive (lambda () (setf interactive-called t) (list 42))
                         value))))
             '((:debug-restart 61 999) (:debug-restart 61 0)))))
      (%runtime-check (and interactive-called (eql result 42))
                      "Restart arguments were not collected interactively")
      (%runtime-check
       (find ':debug-restart-rejected messages
             :key (lambda (message) (and (eq ':notify (first message)) (first (second message)))))
       "Invalid restart should be rejected while keeping the debugger active"))))

(defun check-runtime-beam-errors-reach-debugger ()
  (let ((messages
          (%call-with-runtime-messages
           (lambda ()
             (mine/protocol/server::handle-beam-system
              62 (string-downcase (symbol-name (gensym "mine-absent-system-"))) "" ':test-wire))
           '((:debug-abort 62)))))
    (%runtime-check (find ':debug messages :key #'first)
                    "System-load error was swallowed before reaching the debugger")
    (%runtime-check (equal '(:return 62 (:error "Aborted.")) (car (last messages)))
                    "System-load debugger should return a completed abort")))

(defun check-runtime-request-scoped-interruption ()
  (let ((thread nil) (worker-error nil))
    (unwind-protect
         (let ((messages
                 (%call-with-runtime-messages
                  (lambda ()
                    (setf thread
                          (miser-thread:make-thread
                           (lambda ()
                             (handler-case
                                 (mine/protocol/server::dispatch-message
                                  '(:eval 71 "(loop (sleep 1))" "CL-USER" nil) ':test-wire)
                               (serious-condition (condition) (setf worker-error condition))))
                           :name "mine-interrupt-regression"))
                    (let ((deadline (+ (get-internal-real-time) (* 3 internal-time-units-per-second))))
                      (loop until (mine/protocol/server::%active-request-thread 71)
                            do (%runtime-check (< (get-internal-real-time) deadline)
                                               "Evaluation did not register its active request")
                               (sleep 0.01)))
                    (%runtime-check (mine/protocol/server::%interrupt-active-request 71)
                                    "Request-scoped interrupt was not delivered")
                    (%runtime-check
                     (not (eq ':timeout (miser-thread:join-thread thread :timeout 5 :default ':timeout)))
                     "Interrupted evaluation did not finish"))
                  '((:debug-abort 71)))))
           (%runtime-check (null worker-error) "Worker failed: ~A" worker-error)
           (%runtime-check (null (mine/protocol/server::%active-request-thread 71))
                           "Completed request remained interruptible")
           (%runtime-check (equal '(:return 71 (:error "Aborted.")) (car (last messages)))
                           "Interrupted REPL evaluation should recover through its debugger"))
      (when (and thread (miser-thread:thread-alive-p thread))
        (miser-thread:terminate-thread thread)))))

(defun check-runtime-registers-every-foreground-request ()
  (dolist (entry '((mine/protocol/server::handle-compile-string
                    (:compile-string 72 "(+ 1 2)" "buffer" "CL-USER" 0 0 nil))
                   (mine/protocol/server::handle-compile-file
                    (:compile-file 72 "file.lisp" t))
                   (mine/protocol/server::handle-beam-system
                    (:beam-system 72 "system" ""))))
    (%call-with-replaced-runtime-function
     (first entry)
     (lambda (&rest args)
       (declare (ignore args))
       (%runtime-check (eq miser-thread:*current-thread*
                           (mine/protocol/server::%active-request-thread 72))
                       "Foreground request was not registered"))
     (lambda () (mine/protocol/server::dispatch-message (second entry) ':test-wire)))
    (%runtime-check (null (mine/protocol/server::%active-request-thread 72))
                    "Foreground request registration leaked")))

(defun check-runtime-typed-control-requests-and-send-status ()
  (let* ((rid (mine/protocol/messages:RequestId 81))
         (request (mine/protocol/messages:ReqInterruptRequest rid (mine/protocol/messages:RequestId 71))))
    (%runtime-check
     (equal '(:interrupt-request 81 71)
            (mine/protocol/server::decode-protocol-sexp
             (mine/protocol/wire:encode-sexpr (mine/protocol/messages:request-to-sexpr request))))
     "Typed interrupt request has the wrong wire shape"))
  (%runtime-check
   (equal '(:indent-rules 82 ("let" "when") "PROJECT" "CL-USER")
          (mine/protocol/server::decode-protocol-sexp
           (mine/protocol/wire:encode-sexpr
            (mine/protocol/messages:request-to-sexpr
             (mine/protocol/messages:ReqIndentRules
              (mine/protocol/messages:RequestId 82) '("let" "when") "PROJECT" "CL-USER")))))
   "Typed indentation request has the wrong wire shape")
  (%call-with-runtime-wire-file
   (lambda (stream)
     (let* ((conn (mine/protocol/client::make-%connection :stream stream :active t))
            (rid (mine/protocol/messages:RequestId 83))
            (request (mine/protocol/messages:ReqEval rid "1" "CL-USER" coalton:False)))
       (%runtime-check (mine/protocol/client:connection-send-checked! conn request)
                       "Expected successful typed send")
       (mine/protocol/client:connection-finish-request! conn (mine/protocol/messages:RequestId 82))
       (%runtime-check (= 83 (mine/protocol/client::%connection-foreground-request-id conn))
                       "Unrelated return cleared the interrupt target")
       (mine/protocol/client:connection-finish-request! conn rid)
       (%runtime-check (null (mine/protocol/client::%connection-foreground-request-id conn))
                       "Matching return did not clear the interrupt target")
       (close stream)
       (%runtime-check (not (mine/protocol/client:connection-send-checked! conn request))
                       "Closed connection reported successful delivery")))))

(coalton:coalton-toplevel
  (coalton:declare %typed-response-valid? (mine/protocol/wire:RawSExpr coalton:-> coalton:Boolean))
  (coalton:define (%typed-response-valid? raw)
    (coalton:match (mine/protocol/wire:raw-to-sexpr raw)
      ((coalton:Some expr)
       (coalton:match (mine/protocol/messages:decode-response expr)
         ((coalton:Some coalton:_) coalton:True)
         ((coalton:None) coalton:False)))
      ((coalton:None) coalton:False)))

  (coalton:declare %typed-wire-roundtrip (mine/protocol/wire:RawSExpr coalton:-> mine/protocol/wire:RawSExpr))
  (coalton:define (%typed-wire-roundtrip raw)
    (coalton:match (mine/protocol/wire:raw-to-sexpr raw)
      ((coalton:Some expr) (mine/protocol/wire:sexpr-to-raw expr))
      ((coalton:None) (mine/protocol/wire:sexpr-to-raw mine/protocol/wire:SNil))))

  (coalton:declare %typed-response-payload (mine/protocol/wire:RawSExpr coalton:-> mine/protocol/wire:RawSExpr))
  (coalton:define (%typed-response-payload raw)
    (coalton:match (mine/protocol/wire:raw-to-sexpr raw)
      ((coalton:Some expr)
       (coalton:match (mine/protocol/messages:decode-response expr)
         ((coalton:Some (mine/protocol/messages:ResponseReturn coalton:_ (coalton-prelude:Ok payload)))
          (mine/protocol/wire:sexpr-to-raw payload))
         (coalton:_ (mine/protocol/wire:sexpr-to-raw mine/protocol/wire:SNil))))
      ((coalton:None) (mine/protocol/wire:sexpr-to-raw mine/protocol/wire:SNil))))

  (coalton:declare %typed-debugger-summary (mine/protocol/wire:RawSExpr coalton:-> coalton:List coalton:String))
  (coalton:define (%typed-debugger-summary raw)
    (coalton:match (mine/protocol/wire:raw-to-sexpr raw)
      ((coalton:Some expr)
       (coalton:match (mine/protocol/messages:decode-response expr)
         ((coalton:Some (mine/protocol/messages:ResponseDebugger snapshot))
          (coalton:make-list
           (coalton-prelude:into (mine/protocol/messages:request-id-value
                                  (mine/protocol/messages:debugger-request-id snapshot)))
           (mine/protocol/messages:debugger-condition snapshot)
           (coalton:match (mine/protocol/messages:debugger-restarts snapshot)
             ((coalton:Cons restart coalton:_)
              (mine/protocol/messages:restart-report restart))
             (coalton:_ ""))
           (coalton:match (mine/protocol/messages:debugger-frames snapshot)
             ((coalton:Cons frame coalton:_)
              (mine/protocol/messages:frame-description frame))
             (coalton:_ ""))))
         (coalton:_ coalton:Nil)))
      ((coalton:None) coalton:Nil))))

(defun check-runtime-oversized-reply-recovers ()
  ;; Exercise the byte limit with a small payload that fits in characters.
  (let ((server::*frame-payload-limit* 128)
        (stream (make-instance 'runtime-octet-output-stream)))
    (server::dispatch-message
     '(:quick-result 305 "(make-string 40 :initial-element (code-char #x10000))" "CL-USER") stream)
    (%runtime-check (<= (length (runtime-stream-octets stream)) (+ 6 server::*frame-payload-limit*))
                    "The replacement reply exceeded the frame limit")
    (server::dispatch-message '(:ping 306) stream)
    (let* ((messages (%runtime-decode-frames stream))
           (reply (first messages)))
      (%runtime-check (and (%typed-response-valid? reply)
                           (eql 305 (second reply))
                           (%return-payload-text reply ':error))
                      "Oversized reply did not produce a terminal error: ~S" messages)
      (%runtime-check (equal '((:return 306 (:ok :pong))) (rest messages))
                      "Protocol did not recover after oversized reply: ~S" messages))))

(defun check-runtime-typed-response-payloads-and-snapshots ()
  (let ((payload '((:name . "foo") (:arglist x &optional y) (:heap . (12 . 4096)))))
    (%runtime-check (equal payload (%typed-response-payload (list ':return 91 (list ':ok payload))))
                    "Typed return boundary lost dotted pairs or nested metadata")
    (%runtime-check (equal payload (%typed-wire-roundtrip payload))
                    "Raw S-expression conversion failed its alist round trip"))
  (%runtime-check (equal '("92" "boom" "Supply a value" "frame description")
                         (%typed-debugger-summary
                          '(:debug 92 "boom" ((0 "USE-VALUE" "Supply a value"))
                            ((0 "frame description")))))
                  "Typed debugger snapshot lost its structured fields")
  (dolist (message '((:return 1 (:ok nil))
                     (:return 1 (:error "failed"))
                     (:debug 1 "boom" nil nil)
                     (:io-request 1 "")
                     (:notify (:output "line"))
                     (:notify (:output-chunk 1 "text"))
                     (:notify (:package 1 "lowercase-package"))
                     (:notify (:debug-restart-rejected 1 "unavailable"))
                     (:notify (:diagnostic :request-id 1 :summary "failure"))
                     (:connection-lost)
                     (:background-connection-lost)))
    (%runtime-check (%typed-response-valid? message) "Valid reply was rejected: ~S" message)))

(defun check-runtime-typed-response-rejects-malformed-data ()
  (dolist (message (list '(:return -1 (:ok nil))
                         (list ':return (ash 1 100) '(:ok nil))
                         '(:return "1" (:ok nil))
                         '(:return 1 (:error nil))
                         '(:return 1 (:ok))
                         '(:return 1 (:ok 2 3))
                         '(:return 1 (:maybe "unknown"))
                         '(:debug 1 "boom" ((-1 "X" "bad")) nil)
                         '(:debug 1 "boom" nil ((0 12)))
                         '(:io-request 1 nil)
                         '(:notify (:output-chunk -1 "text"))
                         '(:notify (:package 1))
                         '(:connection-lost 1)))
    (%runtime-check (not (%typed-response-valid? message))
                    "Malformed reply was accepted: ~S" message))
  (let ((cycle (list ':cycle)))
    (setf (cdr cycle) cycle)
    (%runtime-check (eq coalton:None (mine/protocol/wire:raw-to-sexpr cycle))
                    "Circular host data should be rejected"))
  (%runtime-check (eq coalton:None (mine/protocol/wire:raw-to-sexpr (make-hash-table)))
                  "Unsupported host objects should be rejected"))

(defun %runtime-completion-names (prefix package-name)
  (let* ((messages (%call-with-runtime-messages
                    (lambda ()
                      (mine/protocol/server::handle-complete 96 prefix package-name ':test-wire))))
         (result (third (car (last messages)))))
    (%runtime-check (eq ':ok (first result)) "Completion failed: ~S" result)
    (mapcar #'first (second result))))

(defmacro %hint-example (&whole form
                         (target &key ((:size n) 10 n-p) (mode ':plain) &allow-other-keys)
                         &environment env &optional (initial 0 supplied) &body body &aux hidden)
  (declare (ignore form target n n-p mode env initial supplied body hidden))
  nil)

(defun check-runtime-caller-parameters ()
  (let ((args (mine/runtime/introspect:function-arglist "%hint-example" "MINE-TESTS")))
    (%runtime-check (string= "((target &key size mode &allow-other-keys) &optional initial &body body)" args)
                    "Expected caller-visible parameters and the external key name, got ~S" args)))

(defun check-runtime-symbol-spelling-and-completion ()
  (let* ((suffix (string-downcase (symbol-name (gensym))))
         (context-name (concatenate 'string "mine-context-" suffix))
         (target-name (concatenate 'string "mine:lower-" suffix))
         (context (make-package context-name :use '("CL")))
         (target (make-package target-name :use '("CL")))
         (case-symbol (intern "case:Name" context))
         (colon-symbol (intern "FOO:BAR" context))
         (public (intern "Mixed:Name" target))
         (private (intern "HIDDEN" target)))
    (unwind-protect
         (progn
           (dolist (symbol (list case-symbol colon-symbol public private))
             (setf (symbol-function symbol) (lambda (value) value)))
           (export public target)
           (miser-ext:add-package-local-nickname "nick:Case" target context)
           (%runtime-check
            (eq case-symbol (mine/protocol/server::%find-symbol-flexibly "|case:Name|" context-name))
            "Escaped symbol spelling or exact package identity was lost")
           (%runtime-check
            (eq colon-symbol (mine/protocol/server::%find-symbol-flexibly "foo\\:bar" context-name))
            "Escaped colon was treated as a package separator")
           (%runtime-check
            (eq public (mine/protocol/server::%find-symbol-flexibly
                        "|nick:Case|:|Mixed:Name|" context-name))
            "Package-local nickname did not resolve in its source context")
           (%runtime-check
            (null (mine/protocol/server::%find-symbol-flexibly
                   "|nick:Case|:|Mixed:Name|" "CL-USER"))
            "Lookup borrowed a local nickname from an unrelated package")
           (%runtime-check
            (string= "case:Name" (cdr (assoc ':name (mine/runtime/introspect:symbol-info
                                                  "|case:Name|" context-name))))
            "Symbol information ignored escaped spelling")
           (%runtime-check
            (plusp (length (mine/runtime/introspect:function-arglist
                            "|nick:Case|:|Mixed:Name|" context-name)))
            "Arglist lookup ignored the source package's local nickname")
           ;; Macro arglists must omit &WHOLE, &ENVIRONMENT, and &AUX meta-parameters.
           (let ((push-arglist (mine/runtime/introspect:function-arglist "push" "CL-USER")))
             (%runtime-check (and (plusp (length push-arglist))
                                  (not (search "&ENVIRONMENT" push-arglist :test #'char-equal)))
                             "Macro arglist for PUSH leaked &ENVIRONMENT: ~S" push-arglist))
           (%runtime-check
            (member "|case:Name|" (%runtime-completion-names "|case:" context-name) :test #'string=)
            "Completion did not preserve a partial vertical-bar symbol escape")
           (%runtime-check
            (member "|FOO:BAR|" (%runtime-completion-names "foo\\:" context-name) :test #'string=)
            "Completion did not emit a readable spelling for an escaped colon")
           (%runtime-check
            (member "|nick:Case|:|Mixed:Name|"
                    (%runtime-completion-names "|nick:Case|:|Mixed" context-name) :test #'string=)
            "Qualified completion lost escaped case or local nickname identity")
           (%runtime-check
            (null (%runtime-completion-names "|nick:Case|:hid" context-name))
            "Single-colon completion offered an inaccessible internal symbol")
           (%runtime-check
            (member "|nick:Case|::hidden"
                    (%runtime-completion-names "|nick:Case|::hid" context-name) :test #'string=)
            "Double-colon completion omitted an internal symbol")
           (%runtime-check
            (null (%runtime-completion-names "mine-nonexistent-package:car" context-name))
            "Unknown explicit qualifier fell back to the current package")
           (%runtime-check
            (member (concatenate 'string "|" target-name "|:")
                    (%runtime-completion-names (concatenate 'string "|" target-name) context-name)
                    :test #'string=)
            "Package completion did not preserve significant case and colons")
           (let ((unknown (concatenate 'string "MINE-UNKNOWN-" suffix)))
             (mine/protocol/server::%read-symbol-token-in-package unknown context-name)
             (%runtime-check (null (find-symbol (string-upcase unknown) context))
                             "Introspection interned an unknown source token")))
      (delete-package context)
      (delete-package target))))

;;; A separate Miser process exercises the real socket/Windows lifecycle. Only
;;; the saved-image launcher is substituted: start, interrupt, and stop use the
;;; production manager, client, protocol server, and OS process adapters.

(defun %runtime-child-source-directories ()
  (let ((directories nil))
    (asdf:map-systems
     (lambda (system)
       (let ((source (asdf:system-source-file system)))
         (when source
           (pushnew (uiop:pathname-directory-pathname source)
                    directories :test #'equal)))))
    (nreverse directories)))

(defun %call-with-runtime-process (function)
  (uiop:with-temporary-file (:stream bootstrap :pathname bootstrap-path :type "lisp")
    (with-standard-io-syntax
      (dolist (form
                (append
                 (list '(require "asdf")
                       `(asdf:initialize-output-translations ',asdf:*output-translations-parameter*)
                       `(asdf:initialize-source-registry
                         '(:source-registry
                           ,@(mapcar (lambda (path) (list ':directory path))
                                     (%runtime-child-source-directories))
                           :ignore-inherited-configuration))
                       `(setf (symbol-plist ':coalton-config)
                              ',(copy-list (symbol-plist ':coalton-config))))
                 '((let ((*standard-output* *error-output*))
                     (asdf:load-system "mine/runtime"))
                   (mine/runtime/server-main:main))))
        (write form :stream bootstrap)
        (terpri bootstrap)))
    :close-stream
    (uiop:with-temporary-file (:stream errors :pathname error-path :type "log")
      (finish-output errors)
      :close-stream
      (let ((manager (lifecycle::make-%runtime-manager)))
        (unwind-protect
             (handler-case
                 (%call-with-replaced-runtime-function
                  'mine/bindings/process:spawn-subprocess
                  (lambda (program args)
                    (declare (ignore program args))
                    (let ((process (miser-sys:run-program
                                    (list (namestring (miser-sys:executable-pathname))
                                          (namestring bootstrap-path))
                                    :input nil :output ':stream :error error-path
                                    :if-error-exists ':supersede :wait nil :search t))
                          (ready-p nil))
                      (unwind-protect
                           (progn
                             ;; Loading source into pristine Miser takes longer than
                             ;; launching the production saved image. Leave the port
                             ;; unread so the real lifecycle handshake still reads it.
                             (miser-thread:with-timeout 60
                               (loop until (listen (miser-sys:process-output process))
                                     do (%runtime-check (miser-sys:process-alive-p process)
                                                        "Runtime child exited while loading")
                                        (sleep 0.01)))
                             (setf ready-p t)
                             process)
                        (unless ready-p
                          (mine/bindings/process:process-kill process)
                          (miser-sys:process-close process)))))
                  (lambda ()
                    (%runtime-check (mine/protocol/lifecycle::%runtime-do-start manager)
                                    "Controlled runtime process did not start")
                    (funcall function manager)))
               (serious-condition (condition)
                 (error "Runtime process test failed: ~A~%Child stderr:~%~A"
                        condition (uiop:read-file-string error-path))))
          (let ((process (mine/protocol/lifecycle::%runtime-manager-process manager)))
            (mine/protocol/lifecycle::%runtime-do-stop manager)
            (when process (miser-sys:process-close process))))))))

(defun %runtime-read-until (manager predicate)
  (let ((stream (mine/protocol/client::%connection-stream
                 (mine/protocol/lifecycle::%runtime-manager-connection manager))))
    (miser-thread:with-timeout 5
      (loop for message = (mine/protocol/server::read-message stream)
            do (%runtime-check message "Runtime connection ended unexpectedly")
            when (funcall predicate message) return message))))

(defun %runtime-process-send-eval (manager id text)
  (%runtime-check
   (mine/protocol/client:connection-send-checked!
    (mine/protocol/lifecycle::%runtime-manager-connection manager)
    (mine/protocol/messages:ReqEval (mine/protocol/messages:RequestId id)
                                    text "CL-USER" coalton:False))
   "Could not send evaluation ~D to runtime process" id))

(defun %runtime-process-return (manager id)
  (let ((message (%runtime-read-until
                  manager (lambda (message)
                            (and (eq ':return (first message)) (eql id (second message)))))))
    (mine/protocol/client:connection-finish-request!
     (mine/protocol/lifecycle::%runtime-manager-connection manager)
     (mine/protocol/messages:RequestId id))
    message))

(defun %runtime-process-check-definition (manager id)
  (%runtime-process-send-eval manager id "(mine-regression-retained-definition)")
  (let ((message (%runtime-process-return manager id)))
    (%runtime-check
     (and (eq ':ok (first (third message)))
          (equal '(:values ("42"))
                 (mine/protocol/server::decode-protocol-sexp (second (third message)))))
     "Runtime lost the previously defined function: ~S" message))
  (%runtime-check (mine/protocol/lifecycle:runtime-process-alive? manager)
                  "Cancellation terminated the runtime process")
  (%runtime-check (not (mine/protocol/lifecycle:runtime-interrupt! manager))
                  "Completed request remained the lifecycle interrupt target"))

(defun %runtime-process-interrupt-and-abort (manager id)
  (%runtime-check (mine/protocol/lifecycle:runtime-interrupt! manager)
                  "Lifecycle did not deliver a scoped interrupt for request ~D" id)
  (%runtime-read-until manager (lambda (message)
                                (and (eq ':debug (first message)) (eql id (second message)))))
  (%runtime-check
   (mine/protocol/client:connection-send-checked!
    (mine/protocol/lifecycle::%runtime-manager-connection manager)
    (mine/protocol/messages:ReqDebugAbort (mine/protocol/messages:RequestId id)))
   "Could not send debugger abort for request ~D" id)
  (%runtime-check (equal (list ':return id '(:error "Aborted."))
                         (%runtime-process-return manager id))
                  "Interrupted request ~D did not finish through debugger abort" id))

(defun check-runtime-process-survives-scoped-interruption ()
  (%call-with-runtime-process
   (lambda (manager)
     (%runtime-process-send-eval
      manager 101 "(defun mine-regression-retained-definition () 42)")
     (%runtime-check (eq ':ok (first (third (%runtime-process-return manager 101))))
                     "Could not define function in controlled runtime")
     ;; READ-LINE is blocked in the input protocol, while a separate connection
     ;; carries the interrupt.  The original connection then accepts DEBUG-ABORT.
     (%runtime-process-send-eval manager 102 "(read-line)")
     (%runtime-read-until manager (lambda (message)
                                   (and (eq ':io-request (first message))
                                        (eql 102 (second message)))))
     (%runtime-process-interrupt-and-abort manager 102)
     (%runtime-process-check-definition manager 103)
     ;; A flushed marker proves the looping evaluation is active before Ctrl-C.
     (%runtime-process-send-eval
      manager 104 "(progn (write-string \"loop-started\") (force-output) (loop))")
     (%runtime-read-until manager (lambda (message)
                                   (equal '(:notify (:output-chunk 104 "loop-started"))
                                          message)))
     (%runtime-process-interrupt-and-abort manager 104)
     (%runtime-process-check-definition manager 105)
     ;; An unloaded source package fails during compile preparation. It must
     ;; produce an error reply, leaving this connection and its definitions usable.
     (%runtime-check
      (mine/protocol/client:connection-send-checked!
       (mine/protocol/lifecycle::%runtime-manager-connection manager)
       (mine/protocol/messages:ReqCompileString
        (mine/protocol/messages:RequestId 106) "(+ 1 2)" "buffer://missing-package"
        (symbol-name (gensym "MINE-ABSENT-COMPILE-PACKAGE-")) 0 0 coalton:False))
      "Could not send compile request with an unloaded package")
     (let ((reply (%runtime-process-return manager 106)))
       (%runtime-check (and (eq ':error (first (third reply)))
                            (stringp (second (third reply)))
                            (search "Package error:" (second (third reply))))
                       "Missing compile package did not produce a structured error: ~S" reply))
     (%runtime-process-check-definition manager 107))))

(defun %runtime-output-chunk-containing-p (message text)
  (and (eq ':notify (first message))
       (consp (second message))
       (eq ':output-chunk (first (second message)))
       (search text (third (second message)))))

(defun check-runtime-process-reports-background-threads ()
  (%call-with-runtime-process
   (lambda (manager)
     (%runtime-process-send-eval
      manager 111 "(defun mine-regression-retained-definition () 42)")
     (%runtime-check (eq ':ok (first (third (%runtime-process-return manager 111))))
                     "Could not define function in controlled runtime")
     ;; New threads do not see a request's stream bindings.
     (%runtime-process-send-eval
      manager 112
      "(miser-thread:join-thread (miser-thread:make-thread (lambda () (format t \"thread-said-hello~%\"))))")
     (%runtime-read-until manager (lambda (message)
                                   (%runtime-output-chunk-containing-p message "thread-said-hello")))
     (%runtime-process-return manager 112)
     ;; With the debugger disabled, as in the saved image, an error that no handler
     ;; in its thread takes used to exit the runtime.
     (%runtime-process-send-eval
      manager 113
      "(miser-thread:join-thread (miser-thread:make-thread (lambda () (error \"thread-went-wrong\"))) :default nil)")
     (%runtime-read-until manager (lambda (message)
                                   (%runtime-output-chunk-containing-p message "thread-went-wrong")))
     (%runtime-process-return manager 113)
     (%runtime-process-check-definition manager 114))))

(defun check-runtime-process-exits-with-its-editor-connection ()
  (%call-with-runtime-process
   (lambda (manager)
     (let ((process (mine/protocol/lifecycle::%runtime-manager-process manager))
           (connection (mine/protocol/lifecycle::%runtime-manager-connection manager)))
       ;; An editor that dies without stopping the runtime only closes its sockets.
       (close (mine/protocol/client::%connection-stream connection))
       (%runtime-check (loop :repeat 500
                             :thereis (not (miser-sys:process-alive-p process))
                             :do (sleep 0.01))
                       "The runtime outlived its connection to the editor")))))

(defun check-runtime-restart-retires-disconnected-child ()
  (%call-with-runtime-process
   (lambda (manager)
     (let* ((old-process (mine/protocol/lifecycle::%runtime-manager-process manager))
            (old-output (miser-sys:process-output old-process))
            (old-connection (mine/protocol/lifecycle::%runtime-manager-connection manager))
            (old-background (mine/protocol/lifecycle::%runtime-manager-background-connection manager))
            (old-stream (mine/protocol/client::%connection-stream old-connection))
            (old-background-stream (mine/protocol/client::%connection-stream old-background)))
       ;; This is the state after a foreground transport failure, before the
       ;; child has exited or released either manager-owned connection.
       (mine/protocol/client:connection-deactivate! old-connection)
       (%runtime-check (miser-sys:process-alive-p old-process)
                       "Expected the disconnected child to remain alive before replacement")
       (%runtime-check (mine/protocol/lifecycle:runtime-start! manager)
                       "Could not replace the disconnected runtime")
       (%runtime-check (not (miser-sys:process-alive-p old-process))
                       "Runtime startup orphaned its previous child")
       (%runtime-check (not (open-stream-p old-output))
                       "Runtime startup left the previous process output handle open")
       (dolist (stream (list old-stream old-background-stream))
         (%runtime-check (not (open-stream-p stream))
                         "Runtime startup left a previous protocol stream open"))
       (dolist (connection (list old-connection old-background))
         (%runtime-check (and (not (mine/protocol/client::%connection-active connection))
                              (null (mine/protocol/client::%connection-stream connection)))
                         "Retired connection still exposes an active stream"))
       (%runtime-check (not (eq old-process (mine/protocol/lifecycle::%runtime-manager-process manager)))
                       "Replacement runtime retained the previous process handle")
       (%runtime-process-send-eval manager 108 "42")
       (let ((reply (%runtime-process-return manager 108)))
         (%runtime-check
          (and (eq ':ok (first (third reply)))
               (equal '(:values ("42"))
                      (mine/protocol/server::decode-protocol-sexp (second (third reply)))))
          "Replacement runtime was not usable: ~S" reply))))))

(defun check-runtime-failed-start-cleans-child ()
  (let ((manager (lifecycle::make-%runtime-manager))
        (process nil))
    (unwind-protect
         (%call-with-replaced-runtime-function
          'mine/bindings/process:spawn-subprocess
          (lambda (program args)
            (declare (ignore program args))
            (setf process
                  (miser-sys:run-program
                   (list (namestring (miser-sys:executable-pathname))
                         "-e" "(progn (format t \"1~%\") (force-output) (sleep 30))")
                   :input nil :output ':stream :error ':stream :wait nil :search t)))
          (lambda ()
            (%call-with-replaced-runtime-function
             'mine/protocol/lifecycle::%runtime-open-connection
             (lambda (port) (declare (ignore port)) (error 'miser-thread:timeout))
             (lambda ()
               (let ((*error-output* (make-string-output-stream)))
                 (%runtime-check (not (mine/protocol/lifecycle::%runtime-do-start manager))
                                 "Timed-out startup should report failure"))))
            (%runtime-check (and process (not (miser-sys:process-alive-p process)))
                            "Failed startup left its child process running")
            (%runtime-check (null (mine/protocol/lifecycle::%runtime-manager-process manager))
                            "Failed startup retained its process handle")))
      (mine/protocol/lifecycle::%runtime-do-stop manager)
      (when process
        (mine/bindings/process:process-kill process)
        (miser-sys:process-wait process)
        (miser-sys:process-close process))))
  ;; A silent child exits normally if the port read waits for EOF. A timeout
  ;; must instead terminate the child while it still holds the pipe open.
  (let ((manager (lifecycle::make-%runtime-manager :mode lifecycle:Release))
        (process nil))
    (unwind-protect
         (%call-with-replaced-runtime-function
          'mine/bindings/process:spawn-subprocess
          (lambda (program args)
            (declare (ignore program args))
            (setf process
                  (miser-sys:run-program
                   (list (namestring (miser-sys:executable-pathname))
                         "-e" "(sleep 30)")
                   :input nil :output ':stream :error ':stream :wait nil :search t)))
          (lambda ()
            (let ((lifecycle::*runtime-start-timeout-seconds* 0.25)
                  (*error-output* (make-string-output-stream)))
              (%runtime-check (not (mine/protocol/lifecycle::%runtime-do-start manager))
                              "Silent child startup should time out and report failure"))
            (%runtime-check (and process (eq ':signaled (miser-sys:process-status process)))
                            "Startup did not terminate the silent child before EOF")
            (%runtime-check (null (mine/protocol/lifecycle::%runtime-manager-process manager))
                            "Timed-out startup retained its process handle")))
      (mine/protocol/lifecycle::%runtime-do-stop manager)
      (when process
        (mine/bindings/process:process-kill process)
        (miser-sys:process-wait process)
        (miser-sys:process-close process)))))

(defun check-runtime-interrupt-timeout-is-recoverable ()
  (let* ((connection (mine/protocol/client::make-%connection
                      :active t :foreground-request-id 110))
         (manager (mine/protocol/lifecycle::make-%runtime-manager :connection connection)))
    (%call-with-replaced-runtime-function
     'mine/protocol/lifecycle::%runtime-open-connection
     (lambda (port) (declare (ignore port)) (error 'miser-thread:timeout))
     (lambda ()
       (%runtime-check (not (mine/protocol/lifecycle:runtime-interrupt! manager))
                       "An interrupt transport timeout should report failure")))
    (%runtime-check (mine/protocol/client::%connection-active connection)
                    "Control connection timeout deactivated the foreground session")
    (%runtime-check (= 110 (mine/protocol/client::%connection-foreground-request-id connection))
                    "Unsent interrupt lost the active request target")))

(defun run-runtime-regression-tests ()
  (dolist (test '(check-runtime-protocol-io-isolation
                  check-runtime-protocol-rejects-reader-evaluation
                  check-runtime-protocol-frames-defer-interrupts
                  check-runtime-protocol-frames-serialize-writers
                  check-runtime-terminal-reply-retires-request
                  check-runtime-oversized-reply-recovers
                  check-runtime-failed-reply-disconnects
                  check-runtime-unrelated-reply-preserves-active-request
                  check-runtime-input-preserves-lines-and-unread
                  check-runtime-output-flushes-before-debugger-and-abort
                  check-runtime-multiform-eval-and-history
                  check-runtime-evaluation-preserves-caller-read-eval
                  check-runtime-submission-rejects-reader-evaluation
                  check-runtime-package-identity-and-success-reporting
                  check-runtime-compile-preparation-errors-return-replies
                  check-runtime-beam-preserves-working-definition
                  check-runtime-beam-reader-and-eof-locations
                  check-runtime-definition-char-offset-after-temp-delete
                  check-runtime-beam-after-removing-export
                  check-runtime-coalton-multiform-eval
                  check-runtime-coalton-compile-string-package-prefix
                  check-runtime-debugger-interactive-and-invalid-restarts
                  check-runtime-beam-errors-reach-debugger
                  check-runtime-request-scoped-interruption
                  check-runtime-registers-every-foreground-request
                  check-runtime-typed-control-requests-and-send-status
                  check-runtime-typed-response-payloads-and-snapshots
                  check-runtime-typed-response-rejects-malformed-data
                  check-runtime-caller-parameters
                  check-runtime-symbol-spelling-and-completion
                  check-runtime-process-survives-scoped-interruption
                  check-runtime-process-reports-background-threads
                  check-runtime-process-exits-with-its-editor-connection
                  check-runtime-restart-retires-disconnected-child
                  check-runtime-failed-start-cleans-child
                  check-runtime-interrupt-timeout-is-recoverable))
    (handler-case (funcall test)
      (error (condition)
        (format *error-output* "~&Runtime regression ~A failed: ~A~%" test condition)
        (error condition))))
  t)
