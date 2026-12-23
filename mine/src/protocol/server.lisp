;;;; server.lisp -- Protocol server (CL side).
;;;;
;;;; Handles incoming connections from the TUI client and dispatches
;;;; requests to the runtime modules.  Uses the wire format:
;;;;   6-byte uppercase hex length header + UTF-8 S-expression payload.

(in-package #:mine/protocol/server)

;;; Uninteresting warnings

(defun %uninteresting-warning-p (w)
  "Return T if W is a warning that ASDF/SWANK would normally muffle."
  (declare (ignore w))
  nil)

;;; Wire format

(defun decode-protocol-sexp (text)
  "Read exactly one protocol object without reader evaluation or user syntax."
  (with-standard-io-syntax
    (let ((*read-eval* nil))
      (multiple-value-bind (object end) (read-from-string text)
        (unless (every (lambda (ch) (find ch '(#\Space #\Tab #\Newline #\Return)))
                       (subseq text end))
          (error "Trailing data in protocol message"))
        object))))

(defun read-message (stream)
  "Read one message from STREAM using the 6-byte hex header protocol.
Returns the parsed S-expression, or NIL on EOF/error."
  (handler-case
      (let ((header (make-array 6 :element-type '(unsigned-byte 8))))
        ;; Read the 6-byte length header
        (let ((n (read-sequence header stream)))
          (when (< n 6)
            (return-from read-message nil)))
        (let* ((header-string (miser-ext:octets-to-string
                               header :external-format ':utf-8))
               (length (parse-integer header-string :radix 16)))
          (when (or (null length) (<= length 0))
            (return-from read-message nil))
          ;; Read the payload
          (let ((payload (make-array length
                                     :element-type '(unsigned-byte 8))))
            (let ((n (read-sequence payload stream)))
              (when (< n length)
                (return-from read-message nil)))
            (let ((text (miser-ext:octets-to-string
                         payload :external-format ':utf-8)))
              ;; Parse the S-expression
              (handler-case
                  (decode-protocol-sexp text)
                (error (c)
                  (declare (ignore c))
                  nil))))))
    (end-of-file () nil)
    (error () nil)))

(defvar *stream-write-locks* (make-hash-table :test #'eq :weakness ':key))

(defvar *stream-write-locks-lock*
  (mine/bindings/thread:make-mutex "mine-stream-write-locks"))

(defun %stream-write-lock (stream)
  (mine/bindings/thread:with-mutex (*stream-write-locks-lock*)
    (or (gethash stream *stream-write-locks*)
        (setf (gethash stream *stream-write-locks*)
              (mine/bindings/thread:make-mutex "mine-stream-write")))))

(defvar *frame-payload-limit* #xffffff)
(declaim (type (unsigned-byte 24) *frame-payload-limit*))

(defun %encode-frame (sexp)
  "Return a complete frame, or NIL if the UTF-8 payload is too large."
  (let ((text (encode-protocol-sexp sexp)))
    (when (> (length text) *frame-payload-limit*)
      (return-from %encode-frame nil))
    (let* ((octets (miser-ext:string-to-octets text :external-format ':utf-8))
           (length (length octets)))
      (when (<= length *frame-payload-limit*)
        (let ((header (miser-ext:string-to-octets (format nil "~6,'0X" length)
                                                  :external-format ':utf-8)))
          (concatenate '(vector (unsigned-byte 8)) header octets))))))

(defun write-message (stream sexp)
  "Write an interrupt-safe frame, substituting a small error for an oversized reply."
  (let* ((tag (and (consp sexp) (first sexp)))
         (reply-id (and (eq tag ':return) (second sexp)))
         (frame
           (handler-case
               (or (%encode-frame sexp)
                   (when reply-id
                     (%encode-frame
                      `(:return ,reply-id (:error "Response exceeds the protocol frame limit.")))))
             (error () nil))))
    ;; An unsent notification need not prevent the request's eventual reply.
    (when (and (null frame) (eq tag ':notify))
      (return-from write-message nil))
    ;; User-created output threads can share a connection. Defer interrupts
    ;; until its writer lock is released, so debugger writes cannot nest.
    (miser-thread:without-interrupts
      (mine/bindings/thread:with-mutex ((%stream-write-lock stream))
        (when reply-id
          (%retire-active-request reply-id))
        (handler-case
            (when frame
              (write-sequence frame stream)
              (force-output stream)
              (return-from write-message t))
          (error () nil))
        ;; Never retry a partial frame. EOF lets the editor retire pending work.
        (ignore-errors (close stream :abort t))
        nil))))

(defun %reject-unexpected-message-during-wait (stream msg context)
  "Return an error for MSG when a nested protocol wait cannot handle it."
  (let ((id (and (consp msg) (integerp (second msg)) (second msg))))
    (when id
      (write-message stream
                     `(:return ,id
                       (:error ,(format nil "Runtime is waiting for ~A." context)))))))

(defvar *active-request-threads* (make-hash-table :test #'eql)
  "Map request IDs to the runtime thread currently evaluating them.")

(defvar *active-request-threads-lock*
  (mine/bindings/thread:make-mutex "mine-active-requests"))

(defun %remember-active-request (id)
  "Remember that ID is running on the current thread."
  (mine/bindings/thread:with-mutex (*active-request-threads-lock*)
    (setf (gethash id *active-request-threads*) miser-thread:*current-thread*)))

(defun %forget-active-request (id)
  "Forget the runtime thread for ID."
  (mine/bindings/thread:with-mutex (*active-request-threads-lock*)
    (remhash id *active-request-threads*)))

(defun %retire-active-request (id)
  "Stop accepting interrupts for ID only when its owning thread replies."
  (mine/bindings/thread:with-mutex (*active-request-threads-lock*)
    (when (eq (gethash id *active-request-threads*) miser-thread:*current-thread*)
      (remhash id *active-request-threads*))))

(defmacro %with-active-request ((id) &body body)
  "Run BODY while ID can be interrupted by :interrupt-request."
  `(unwind-protect
        (progn
          (%remember-active-request ,id)
          ,@body)
     (%forget-active-request ,id)))

(defun %active-request-thread (id)
  "Return the thread handling ID, or NIL."
  (mine/bindings/thread:with-mutex (*active-request-threads-lock*)
    (gethash id *active-request-threads*)))

(defun %interrupt-active-request (id)
  "Interrupt the thread handling ID without signaling the whole runtime process."
  (when (eq id ':animation)
    (return-from %interrupt-active-request (mine/runtime/graphics:interrupt-frame)))
  (let (thread)
    ;; A synchronous DRAW! or STEP! runs on behalf of the request. Select
    ;; its frame before the client thread can retire ID and start another.
    (mine/bindings/thread:with-mutex (*active-request-threads-lock*)
      (setf thread (gethash id *active-request-threads*))
      (when (and thread (mine/runtime/graphics:interrupt-frame thread))
        (return-from %interrupt-active-request t)))
    (when (and thread
               (not (eq thread miser-thread:*current-thread*))
               (miser-thread:thread-alive-p thread))
      (miser-thread:interrupt-thread
       thread
       (lambda ()
         ;; A delayed interrupt must not spill into the next request on this thread.
         (when (eq (%active-request-thread id) miser-thread:*current-thread*)
           (error 'miser-sys:interactive-interrupt))))
      t)))

;;; TUI output stream

(defclass tui-output-stream (miser-gray:fundamental-character-output-stream)
  ((wire-stream :initarg :wire-stream :reader tos-wire-stream)
   (msg-id :initarg :msg-id :reader tos-msg-id)
   (buffer :initform (make-array 256 :element-type 'character :adjustable t :fill-pointer 0)
           :reader tos-buffer)
   (column :initform 0 :accessor tos-column)))

(defun %flush-tui-output (stream)
  (let ((buffer (tos-buffer stream)))
    (when (plusp (length buffer))
      (let ((text (coerce buffer 'simple-string)))
        (setf (fill-pointer buffer) 0)
        (write-message (tos-wire-stream stream)
                       (list ':notify (list ':output-chunk (tos-msg-id stream) text))))))
  nil)

(defmethod miser-gray:stream-write-char ((stream tui-output-stream) char)
  (vector-push-extend char (tos-buffer stream))
  (setf (tos-column stream) (if (char= char #\Newline) 0 (1+ (tos-column stream))))
  (when (or (char= char #\Newline) (>= (length (tos-buffer stream)) 4096))
    (%flush-tui-output stream))
  char)

(defmethod miser-gray:stream-write-string ((stream tui-output-stream) string &optional (start 0) end)
  (let ((buffer (tos-buffer stream))
        (limit (or end (length string)))
        (pos start))
    (loop :while (< pos limit)
          :do (when (>= (length buffer) 4096)
                (%flush-tui-output stream))
              (let* ((nl (position #\Newline string :start pos :end limit))
                     (room (- 4096 (length buffer)))
                     (chunk-end (min (if nl (1+ nl) limit) (+ pos room)))
                     (old-len (length buffer))
                     (chunk-len (- chunk-end pos))
                     (new-len (+ old-len chunk-len)))
                (when (> new-len (array-total-size buffer))
                  (adjust-array buffer (max new-len (* 2 (array-total-size buffer)))
                                :fill-pointer new-len))
                (setf (fill-pointer buffer) new-len)
                (replace buffer string :start1 old-len :end1 new-len
                                       :start2 pos :end2 chunk-end)
                (cond
                  ((and nl (= chunk-end (1+ nl)))
                   (setf (tos-column stream) 0)
                   (%flush-tui-output stream))
                  (t
                   (incf (tos-column stream) chunk-len)
                   (when (>= (length buffer) 4096)
                     (%flush-tui-output stream))))
                (setf pos chunk-end))))
  string)

(defmethod miser-gray:stream-force-output ((stream tui-output-stream))
  (%flush-tui-output stream))

(defmethod miser-gray:stream-finish-output ((stream tui-output-stream))
  (%flush-tui-output stream))

(defmethod miser-gray:stream-line-column ((stream tui-output-stream))
  (tos-column stream))


;;; Output and errors outside requests

(defclass background-output-stream (tui-output-stream)
  ((lock :initform (miser-thread:make-mutex :name "mine background output") :reader bos-lock))
  (:documentation "A TUI output stream that any thread may write, for output outside requests.
Output is dropped once the editor's connection is gone."))

(defmethod miser-gray:stream-write-char :around ((stream background-output-stream) char)
  (miser-thread:with-recursive-lock ((bos-lock stream))
    (handler-case (call-next-method) (error () char))))

(defmethod miser-gray:stream-write-string :around ((stream background-output-stream) string
                                                   &optional start end)
  (declare (ignore start end))
  (miser-thread:with-recursive-lock ((bos-lock stream))
    (handler-case (call-next-method) (error () string))))

(defmethod miser-gray:stream-force-output :around ((stream background-output-stream))
  (miser-thread:with-recursive-lock ((bos-lock stream))
    (handler-case (call-next-method) (error () nil))))

(defmethod miser-gray:stream-finish-output :around ((stream background-output-stream))
  (miser-thread:with-recursive-lock ((bos-lock stream))
    (handler-case (call-next-method) (error () nil))))

(defvar *runtime-output-streams* nil
  "The runtime's own global output streams, while background output goes to the editor.")

(defun %send-background-output-to (wire-stream)
  "Send output that threads write outside requests to the REPL of WIRE-STREAM.
Requests bind the standard streams for their own thread only. Other threads,
such as a web server's workers, write to the global streams, which are the
runtime's standard output and error; the editor stops reading those once it
has the port, so their output was lost and could eventually block the writer."
  (let ((stream (make-instance 'background-output-stream :wire-stream wire-stream :msg-id 0)))
    (unless *runtime-output-streams*
      (setf *runtime-output-streams*
            (mapcar (lambda (name) (cons name (miser-ext:symbol-global-value name)))
                    '(*standard-output* *error-output* *trace-output*))))
    (dolist (entry *runtime-output-streams*)
      (setf (miser-ext:symbol-global-value (car entry)) stream))))

(defun %restore-runtime-output ()
  (dolist (entry *runtime-output-streams*)
    (setf (miser-ext:symbol-global-value (car entry)) (cdr entry)))
  (setf *runtime-output-streams* nil))

(defun report-unhandled-error (condition hook)
  "Report an error that no handler in its thread took, and abort that thread.
Installed as MISER-EXT:*INVOKE-DEBUGGER-HOOK* in the runtime. The saved image
runs with the debugger disabled, which would otherwise exit the runtime, losing
its state, whenever a thread outside a request signaled an unhandled error."
  (declare (ignore hook))
  (let ((output (miser-ext:symbol-global-value '*error-output*))
        (name (miser-thread:thread-name miser-thread:*current-thread*)))
    (ignore-errors
      (format output "~&;; Unhandled error in ~:[an unnamed thread~;thread ~:*~S~], ~
                      which was aborted:~%;;   ~A~%"
              name condition)
      (finish-output output)))
  (let ((restart (find-restart 'abort condition)))
    (if restart
        (invoke-restart restart)
        (miser-thread:abort-thread))))

(defun %drain-runtime-output (stream)
  "Flush live output, or return text from a legacy string capture."
  (cond
    ((typep stream 'tui-output-stream)
     (finish-output stream)
     "")
    (t
     (get-output-stream-string stream))))

(defun call-with-tui-io (wire-stream msg-id function)
  "Run FUNCTION with ordered interactive IO; flush even after a nonlocal exit."
  (let* ((output (make-instance 'tui-output-stream :wire-stream wire-stream :msg-id msg-id))
         (input (make-instance 'tui-input-stream :wire-stream wire-stream :msg-id msg-id
                              :stdout-capture output))
         (interactive (make-two-way-stream input output))
         (*standard-output* output)
         (*error-output* output)
         (*trace-output* output)
         (*standard-input* input)
         (*query-io* interactive)
         (*terminal-io* interactive)
         (*debug-io* interactive))
    (unwind-protect (funcall function)
      (finish-output output))))

;;; TUI input stream (Gray stream for interactive IO)

(defclass tui-input-stream (miser-gray:fundamental-character-input-stream)
  ((wire-stream    :initarg :wire-stream    :accessor tis-wire-stream)
   (msg-id         :initarg :msg-id         :accessor tis-msg-id)
   (stdout-capture :initarg :stdout-capture :accessor tis-stdout-capture)
   (buffer         :initform ""             :accessor tis-buffer)
   (buffer-pos     :initform 0             :accessor tis-buffer-pos)
   (unread-char    :initform nil           :accessor tis-unread-char)
   (eof-p          :initform nil           :accessor tis-eof-p))
  (:documentation
   "A Gray stream that routes reads through the wire protocol to the TUI.
When CL code calls READ-LINE or READ on this stream, it sends an :io-request
message to the TUI and blocks until the user provides input."))

(defun %request-input-from-tui (tis prompt)
  "Send :io-request to TUI and block until :io-response or :io-abort.
Flushes any pending captured output first so the user sees it.
Returns the input text string, or NIL for EOF/abort."
  (let ((wire (tis-wire-stream tis))
        (id   (tis-msg-id tis))
        (capture (tis-stdout-capture tis)))
    ;; Flush pending output (e.g., y-or-n-p prompt text) before requesting input
    (when capture
      (let ((text (%drain-runtime-output capture)))
        (when (plusp (length text))
          (dolist (line (split-string-by-newline text))
            (when (plusp (length line))
              (write-message wire `(:notify (:output ,line))))))))
    (write-message wire `(:io-request ,id ,(or prompt "")))
    (loop
      (let ((msg (read-message wire)))
        (cond
          ((null msg) (return nil))
          ((and (consp msg) (eq (first msg) ':io-response) (eql (second msg) id))
           (return (third msg)))
          ((and (consp msg) (eq (first msg) ':io-abort) (eql (second msg) id))
           (return nil))
          (t
           (%reject-unexpected-message-during-wait wire msg "input")))))))

(defmethod miser-gray:stream-read-char ((stream tui-input-stream))
  "Read submitted lines as a single character stream, including their newlines."
  (cond
    ((tis-unread-char stream)
     (prog1 (tis-unread-char stream) (setf (tis-unread-char stream) nil)))
    ((< (tis-buffer-pos stream) (length (tis-buffer stream)))
     (prog1 (char (tis-buffer stream) (tis-buffer-pos stream))
       (incf (tis-buffer-pos stream))))
    ((tis-eof-p stream) ':eof)
    (t
     (let ((text (%request-input-from-tui stream "")))
       (cond
         ((null text)
          (setf (tis-eof-p stream) t)
          ':eof)
         (t
          (setf (tis-buffer stream) (concatenate 'string text (string #\Newline))
                (tis-buffer-pos stream) 0)
          (miser-gray:stream-read-char stream)))))))

(defmethod miser-gray:stream-read-line ((stream tui-input-stream))
  "Read through the shared character buffer so mixed reads preserve input."
  (let ((eof-p nil))
    (values
     (with-output-to-string (out)
       (loop for ch = (miser-gray:stream-read-char stream)
             do (cond
                  ((eq ch ':eof)
                   (setf eof-p t)
                   (return))
                  ((char= ch #\Newline)
                   (return))
                  (t
                   (write-char ch out)))))
     eof-p)))

(defmethod miser-gray:stream-unread-char ((stream tui-input-stream) char)
  "Push back CHAR, including a newline or a character crossing a refill."
  (when (tis-unread-char stream)
    (error "Cannot unread more than one character"))
  (setf (tis-unread-char stream) char)
  nil)

(defmethod miser-gray:stream-listen ((stream tui-input-stream))
  (or (not (null (tis-unread-char stream)))
      (< (tis-buffer-pos stream) (length (tis-buffer stream)))))

(defmethod miser-gray:stream-clear-input ((stream tui-input-stream))
  (setf (tis-buffer stream) ""
        (tis-buffer-pos stream) 0
        (tis-unread-char stream) nil)
  nil)

;;; Message dispatch

(defun dispatch-message (msg stream)
  "Dispatch a protocol message MSG and send the response on STREAM.
Returns :quit if the server should shut down, T otherwise."
  (unless (consp msg)
    (return-from dispatch-message t))
  (let ((tag (first msg)))
    (case tag
      (:ping
       (let ((id (second msg)))
         (write-message stream `(:return ,id (:ok :pong)))))

      (:heap-info
       (let ((id (second msg)))
         (let ((used (miser-ext:dynamic-usage)))
           (write-message stream `(:return ,id (:ok ,used))))))

      (:quit
       (let ((id (second msg)))
         (write-message stream `(:return ,id (:ok :goodbye)))
         (return-from dispatch-message ':quit)))

      (:eval
       (destructuring-bind (id form-string package-name &optional auto-coalton-p) (rest msg)
         (%with-active-request (id)
           (handle-eval id form-string package-name stream auto-coalton-p))))

      (:quick-result
       (destructuring-bind (id form-string package-name &optional auto-coalton-p) (rest msg)
         (%with-active-request (id)
           (handle-quick-result id form-string package-name stream auto-coalton-p))))

      (:interrupt-request
       (destructuring-bind (id target-id) (rest msg)
         (cond
           ((%interrupt-active-request target-id)
            (write-message stream `(:return ,id (:ok t))))
           (t
            (write-message stream `(:return ,id (:error "No active request")))))))

      (:compile-string
       (destructuring-bind (id string document-key package-name position client-prefix-length
                               &optional auto-coalton-p)
           (rest msg)
         (%with-active-request (id)
           (handle-compile-string id string document-key package-name position
                                  client-prefix-length stream auto-coalton-p))))

      (:compile-file
       (destructuring-bind (id filename load-p) (rest msg)
         (%with-active-request (id)
           (handle-compile-file id filename load-p stream))))

      (:beam-system
       (destructuring-bind (id system-name asd-path) (rest msg)
         (%with-active-request (id)
           (handle-beam-system id system-name asd-path stream))))

      (:type-of
       (destructuring-bind (id symbol-name package-name) (rest msg)
         (handle-type-of id symbol-name package-name stream)))

      (:find-definition
       (destructuring-bind (id symbol-name package-name) (rest msg)
         (handle-find-definition id symbol-name package-name stream)))

      (:complete
       (destructuring-bind (id prefix package-name &optional limit) (rest msg)
         (handle-complete id prefix package-name stream limit)))

      (:arglist
       (destructuring-bind (id function-name package-name) (rest msg)
         (handle-arglist id function-name package-name stream)))

      (:indent-rules
       (destructuring-bind (id heads package-name &optional fallback-package-name) (rest msg)
         (handle-indent-rules id heads package-name stream fallback-package-name)))

      (:coalton-type-of
       (destructuring-bind (id symbol-name package-name) (rest msg)
         (handle-coalton-type-of id symbol-name package-name stream)))

      (otherwise
       (let ((id (if (cdr msg) (second msg) 0)))
         (write-message stream
                        `(:return ,id
                          (:error ,(format nil "Unknown message tag: ~S"
                                          tag))))))))
  t)

;;; Handler functions

(defun %find-indent-package (package-name)
  "Resolve the exact package context, allowing ordinary uppercase shorthand."
  (and (stringp package-name)
       (or (find-package package-name)
           (find-package (string-upcase package-name)))))

(defun %decode-symbol-spelling (spelling &optional partial-p)
  "Decode a symbol-name fragment without invoking reader macros or interning.
Unescaped letters use the standard reader's uppercase convention.  Completion
prefixes may end inside a vertical-bar escape or after a single escape."
  (let ((bars-p nil) (escape-p nil) (valid-p t))
    (let ((name
            (with-output-to-string (out)
              (loop for char across spelling do
                (cond
                  (escape-p
                   (write-char char out)
                   (setf escape-p nil))
                  ((char= char #\\) (setf escape-p t))
                  ((char= char #\|) (setf bars-p (not bars-p)))
                  (bars-p (write-char char out))
                  ((find char '(#\: #\Space #\Tab #\Newline #\Return
                                #\( #\) #\" #\' #\; #\` #\,))
                   (setf valid-p nil))
                  (t (write-char (char-upcase char) out)))))))
      (values name (and valid-p (or partial-p (not (or bars-p escape-p))))))))

(defun %symbol-qualifier-colons (token)
  "Return positions of colons that are outside symbol escapes."
  (let ((bars-p nil) (escape-p nil) (positions nil))
    (loop for char across token for position from 0 do
      (cond
        (escape-p (setf escape-p nil))
        ((char= char #\\) (setf escape-p t))
        ((char= char #\|) (setf bars-p (not bars-p)))
        ((and (not bars-p) (char= char #\:)) (push position positions))))
    (nreverse positions)))

(defun %parse-symbol-token (token package-name &optional partial-p)
  "Return decoded name, lookup package, raw qualifier, visibility, and validity.
Package-local nicknames are resolved only within the supplied source package."
  (let* ((context (%find-indent-package package-name))
         (colons (%symbol-qualifier-colons token))
         (count (length colons)))
    (unless (and context
                 (or (zerop count) (= count 1)
                     (and (= count 2) (= (second colons) (1+ (first colons)))
                          (plusp (first colons)))))
      (return-from %parse-symbol-token (values "" nil "" ':accessible nil)))
    (let* ((separator (first colons))
           (symbol-start (if colons (1+ (car (last colons))) 0))
           (qualifier (subseq token 0 symbol-start))
           (visibility (if (= count 1) ':external ':accessible)))
      (multiple-value-bind (name valid-p)
          (%decode-symbol-spelling (subseq token symbol-start) partial-p)
        (unless (and valid-p (or partial-p (< symbol-start (length token))))
          (return-from %parse-symbol-token (values "" nil qualifier visibility nil)))
        (cond
          ((null separator) (values name context qualifier visibility t))
          ((zerop separator)
           (values name (find-package "KEYWORD") qualifier visibility t))
          (t
           (multiple-value-bind (package-token package-valid-p)
               (%decode-symbol-spelling (subseq token 0 separator))
             (let ((*package* context))
               (values name (and package-valid-p (find-package package-token))
                       qualifier visibility package-valid-p)))))))))

(defun %find-symbol-flexibly (symbol-token package-name)
  "Resolve raw SYMBOL-TOKEN in its exact source package without interning it."
  (multiple-value-bind (name package qualifier visibility valid-p)
      (%parse-symbol-token symbol-token package-name)
    (declare (ignore qualifier))
    (when (and valid-p package)
      (multiple-value-bind (symbol status) (find-symbol name package)
        (when (and status (or (eq visibility ':accessible) (eq status ':external)))
          (values symbol status))))))

(defun %read-symbol-token-in-package (token package-name)
  "Resolve source symbol spelling for indentation without reader side effects."
  (%find-symbol-flexibly token package-name))

(defun %symbol-insertion-spelling (name)
  "Print NAME as a readable symbol fragment, retaining significant case/escapes."
  (with-standard-io-syntax
    (let ((*print-readably* nil) (*print-gensym* nil) (*print-case* ':downcase))
      (write-to-string (make-symbol name)))))

(defun %symbol-named-p (sym package-name symbol-name)
  (let ((pkg (find-package package-name)))
    (and pkg
         (multiple-value-bind (found status)
             (find-symbol symbol-name pkg)
           (and status (eq sym found))))))

(defun %symbol-name-member-p (sym package-name symbol-names)
  (let ((target-package (find-package package-name))
        (symbol-package (symbol-package sym)))
    (and target-package
         symbol-package
         (eq symbol-package target-package)
         (member (symbol-name sym) symbol-names :test #'string=))))

(defun %known-indent-rule-for-symbol (sym)
  "Return indentation metadata for standard Lisp and Coalton forms."
  (flet ((rule (body-start lambda-index
                &key if local-bindings defmethod bindings clauses loop tagbody)
           (list body-start lambda-index
                 (and if t) (and local-bindings t) (and defmethod t)
                 bindings clauses (and loop t) (and tagbody t))))
    (cond
      ((or (%symbol-named-p sym "COMMON-LISP" "IF")
           (%symbol-named-p sym "COALTON" "IF"))
       (rule nil nil :if t))
      ((%symbol-named-p sym "COMMON-LISP" "COND")
       (rule 1 nil :clauses 1))
      ((%symbol-named-p sym "COMMON-LISP" "TAGBODY")
       (rule 1 nil :tagbody t))
      ((%symbol-name-member-p sym "COMMON-LISP" '("PROGN" "LOCALLY" "LOOP"))
       (rule 1 nil))
      ((%symbol-name-member-p sym "COMMON-LISP"
                              '("LAMBDA"))
       (rule 2 1))
      ((%symbol-name-member-p sym "COMMON-LISP"
                              '("LET" "LET*"))
       (rule 2 nil :bindings 1))
      ((%symbol-name-member-p sym "COMMON-LISP"
                              '("WHEN" "UNLESS"
                                "EVAL-WHEN" "BLOCK" "CATCH" "UNWIND-PROTECT"
                                "DEFSTRUCT" "DEFVAR" "DEFPARAMETER"
                                "DEFCONSTANT"))
       (rule 2 nil))
      ((%symbol-name-member-p sym "COMMON-LISP"
                              '("WITH-OPEN-FILE" "WITH-OPEN-STREAM"
                                "WITH-INPUT-FROM-STRING" "WITH-OUTPUT-TO-STRING"))
       (rule 2 nil :bindings 1))
      ((%symbol-name-member-p sym "COMMON-LISP" '("HANDLER-BIND" "RESTART-BIND"))
       (rule 2 nil :bindings 1))
      ((%symbol-name-member-p sym "COMMON-LISP" '("DOLIST" "DOTIMES"))
       (rule 2 nil :bindings 1))
      ((%symbol-name-member-p sym "COMMON-LISP" '("DO" "DO*"))
       (rule 3 nil :bindings 1 :tagbody t))
      ((%symbol-name-member-p sym "COMMON-LISP"
                              '("HANDLER-CASE" "RESTART-CASE"
                                "CASE" "CCASE" "ECASE" "TYPECASE" "CTYPECASE"
                                "ETYPECASE"))
       (rule 2 nil :clauses 2))
      ((%symbol-name-member-p sym "COMMON-LISP"
                              '("FLET" "LABELS" "MACROLET" "SYMBOL-MACROLET"))
       (rule 2 nil :local-bindings t :bindings 1))
      ((%symbol-name-member-p sym "COMMON-LISP"
                              '("DEFUN" "DEFMACRO" "DEFINE-COMPILER-MACRO"
                                "DEFTYPE"))
       (rule 3 2))
      ((%symbol-name-member-p sym "COMMON-LISP"
                              '("DESTRUCTURING-BIND" "MULTIPLE-VALUE-BIND"))
       (rule 3 1))
      ((%symbol-named-p sym "COMMON-LISP" "DEFMETHOD")
       (rule 3 nil :defmethod t))
      ((%symbol-name-member-p sym "COMMON-LISP"
                              '("WITH-SLOTS" "WITH-ACCESSORS"))
       (rule 3 nil :bindings 1))
      ((%symbol-name-member-p sym "COMMON-LISP"
                              '("DEFGENERIC" "DEFINE-CONDITION" "DEFCLASS"))
       (rule 3 nil))
      ((%symbol-named-p sym "COMMON-LISP" "DEFPACKAGE")
       (rule 1 nil))
      ((%symbol-name-member-p sym "COMMON-LISP" '("PROG" "PROG*"))
       (rule 3 nil :bindings 1 :tagbody t))
      ((%symbol-name-member-p sym "COMMON-LISP" '("PROG1"))
       (rule 1 nil))
      ((%symbol-name-member-p sym "COMMON-LISP" '("PROG2"))
       (rule 2 nil))
      ((%symbol-name-member-p sym "COMMON-LISP" '("PROGV"))
       (rule 3 nil :bindings 1))
      ((%symbol-name-member-p sym "COMMON-LISP"
                              '("MULTIPLE-VALUE-PROG1"))
       (rule 1 nil))
      ((%symbol-name-member-p sym "COMMON-LISP"
                              '("MULTIPLE-VALUE-CALL"))
       (rule 2 nil))
      ((%symbol-name-member-p sym "COMMON-LISP" '("DEFSETF" "DEFINE-SETF-EXPANDER"
                                                  "DEFINE-MODIFY-MACRO"))
       (rule 3 2))
      ((%symbol-name-member-p sym "COMMON-LISP" '("DEFINE-SYMBOL-MACRO"))
       (rule 2 nil))
      ((%symbol-name-member-p sym "COALTON"
                              '("LET" "LET*"))
       (rule 2 nil :bindings 1))
      ((%symbol-named-p sym "COALTON" "REC")
       (rule 3 nil :bindings 2))
      ((%symbol-named-p sym "COALTON" "DYNAMIC-BIND")
       (rule 2 nil :bindings 1))
      ((%symbol-name-member-p sym "COALTON" '("FOR" "FOR*"))
       (rule nil nil :bindings 1 :loop t))
      ((%symbol-named-p sym "COALTON" "COND")
       (rule 1 nil :clauses 1))
      ((%symbol-name-member-p sym "COALTON"
                              '("MATCH" "CATCH" "HANDLE" "RESUMABLE"))
       (rule 2 nil :clauses 2))
      ((%symbol-name-member-p sym "COALTON" '("WHEN" "UNLESS" "PROTECT"))
       (rule 2 nil))
      ((%symbol-name-member-p sym "COALTON" '("PROGN" "DO"))
       (rule 1 nil))
      ((%symbol-named-p sym "COALTON" "FORALL")
       (rule 1 nil :bindings 1))
      ((%symbol-named-p sym "COALTON" "FN")
       (rule 2 1))
      ((%symbol-name-member-p sym "COALTON"
                              '("COALTON" "COALTON-TOPLEVEL" "DEFINE" "DEFINE-TYPE"
                                "DEFINE-STRUCT" "DEFINE-CLASS"
                                "DEFINE-INSTANCE" "REPR" "COALTON-CODEGEN"))
       (rule 1 nil))
      ((%symbol-name-member-p sym "COALTON"
                              '("DEFINE-TYPE-ALIAS" "DEFINE-EXCEPTION"
                                "LISP-TOPLEVEL"))
       (rule 2 nil))
      ((%symbol-named-p sym "COALTON" "DEFINE-TOPLEVEL-MACRO")
       (rule 3 2))
      ((%symbol-named-p sym "COALTON" "LISP")
       (rule 3 nil))
      ((%symbol-named-p sym "COALTON" "DEFINE-EXPRESSION-MACRO")
       (rule 3 2))
      ((%symbol-named-p sym "COALTON++" "UNSAFE")
       (rule 1 nil))
      (t nil))))

(defun %lambda-list-body-start (lambda-list)
  "Derive a conservative body start from a macro lambda list with &BODY.
Returns the form element index where body indentation begins, or NIL."
  (let ((arg-count 0)
        (skip-next nil))
    (dolist (item lambda-list)
      (let ((name (and (symbolp item) (symbol-name item))))
        (cond
          ((and name (string= name "&BODY"))
           (return-from %lambda-list-body-start (1+ arg-count)))
          (skip-next
           (setf skip-next nil))
          ((and name (member name '("&WHOLE" "&ENVIRONMENT") :test #'string=))
           (setf skip-next t))
          ((and name (>= (length name) 1) (char= (char name 0) #\&))
           nil)
          (t
           (incf arg-count)))))
    nil))

(defun %image-indent-rule-for-symbol (sym)
  "Return indentation rule metadata from the live image for SYM.
Known CL/Coalton symbol identities are exact. For other macros, derive body
indentation only when the runtime can expose a macro lambda list containing
&BODY."
  (or (%known-indent-rule-for-symbol sym)
      (let ((property (get sym 'common-lisp-indent-function)))
        (when (and (integerp property) (>= property 0))
            (list (1+ property) nil nil nil nil nil nil nil nil)))
      (when (macro-function sym)
        (multiple-value-bind (lambda-list known)
            (ignore-errors
              (miser-ext:function-lambda-list (macro-function sym)))
          (let ((body-start (and known
                                 (listp lambda-list)
                                 (%lambda-list-body-start lambda-list))))
            (when body-start
              (list body-start nil nil nil nil nil nil nil nil)))))))

(defparameter *indent-rule-lookup* #'%image-indent-rule-for-symbol
  "The server inspects live macros. The stripped editor uses a saved lookup table.")

(defun %indent-rule-spec-for-head (head package-name)
  "Return a protocol-friendly indentation rule spec for HEAD."
  (let* ((sym (%read-symbol-token-in-package head package-name))
         (rule (and sym (funcall *indent-rule-lookup* sym))))
    (if rule
        (destructuring-bind (body-start lambda-index if-p local-bindings-p defmethod-p
                             &optional binding-index clause-index loop-p tagbody-p)
            rule
          (append (list head body-start lambda-index
                        (and if-p t)
                        (and local-bindings-p t)
                        (and defmethod-p t))
                  (when (or binding-index clause-index loop-p tagbody-p)
                    (list binding-index clause-index (and loop-p t) (and tagbody-p t)))))
        (list head nil nil nil nil nil))))

(defun %indent-rule-specs-for-heads (heads package-name &optional fallback-package-name)
  "Return indentation rule specs for HEADS resolved in PACKAGE-NAME.
Until that package exists, as before its project is loaded, resolve HEADS in
FALLBACK-PACKAGE-NAME instead."
  (let ((package-name (if (and fallback-package-name
                               (not (%find-indent-package package-name)))
                          fallback-package-name
                          package-name))
        (seen (make-hash-table :test 'equal))
        (result nil))
    (dolist (head heads (nreverse result))
      (when (and (stringp head) (not (gethash head seen)))
        (setf (gethash head seen) t)
        (push (%indent-rule-spec-for-head head package-name) result)))))

(defun handle-indent-rules (id heads package-name stream &optional fallback-package-name)
  "Handle an :indent-rules request."
  (handler-case
      (write-message stream
                     `(:return ,id
                       (:ok ,(%indent-rule-specs-for-heads
                              (if (listp heads) heads nil)
                              package-name
                              fallback-package-name))))
    (error (c)
      (write-message stream
                     `(:return ,id
                       (:error ,(format nil "~A" c)))))))

(defun split-string-by-newline (string)
  "Split STRING into a list of substrings at newline boundaries."
  (loop :for start = 0 :then (1+ end)
        :for end = (position #\Newline string :start start)
        :collect (subseq string start (or end (length string)))
        :while end))

(defun %coalton-package-p (pkg)
  "True if PKG is a Coalton package.
Matches \"COALTON\" itself, \"COALTON++\", \"COALTON-PRELUDE\", any
\"COALTON/...\" stdlib package, or packages that use COALTON."
  (let ((name (package-name pkg)))
    (or (string-equal "COALTON" name)
        (string-equal "COALTON++" name)
        (string-equal "COALTON-PRELUDE" name)
        (and (>= (length name) 8)
             (string-equal "COALTON/" name :end2 8))
        (let ((coalton-pkg (find-package "COALTON")))
          (and coalton-pkg
               (member coalton-pkg (package-use-list pkg)))))))

(defun %coalton-repl-context (sym)
  (let ((context (and (symbolp sym) (get sym ':coalton-repl-context))))
    (and (member context '(:wrapper :toplevel :expression) :test #'eq)
         context)))

(defun %coalton-wrapper-symbol-p (sym)
  (or (eq (%coalton-repl-context sym) ':wrapper)
      (member sym
              '(coalton:coalton-toplevel
                coalton:coalton-codegen
                coalton:coalton-codegen-types
                coalton:coalton-codegen-ast
                coalton:pprint-coalton-codegen
                coalton:pprint-coalton-codegen-types
                coalton:pprint-coalton-codegen-ast
                coalton:coalton)
              :test #'eq)))

(defun %coalton-symbol-named-p (sym name)
  (let ((coalton-pkg (find-package "COALTON")))
    (and coalton-pkg
         (symbolp sym)
         (eq (symbol-package sym) coalton-pkg)
         (string= (symbol-name sym) name))))

(defun %coalton-define-symbol-p (sym)
  (let ((coalton-pkg (find-package "COALTON")))
    (and coalton-pkg
         (symbolp sym)
         (eq (symbol-package sym) coalton-pkg)
         (let ((name (symbol-name sym)))
           (or (string= name "DEFINE")
               (and (>= (length name) 7)
                    (string= "DEFINE-" name :end2 7)))))))

(defun %coalton-toplevel-symbol-p (sym)
  (or (eq (%coalton-repl-context sym) ':toplevel)
      (%coalton-define-symbol-p sym)
      (%coalton-symbol-named-p sym "DECLARE")
      (%coalton-symbol-named-p sym "LISP-TOPLEVEL")
      (%coalton-symbol-named-p sym "SPECIALIZE")
      (%coalton-symbol-named-p sym "MONOMORPHIZE")
      (%coalton-symbol-named-p sym "INLINE")
      (%coalton-symbol-named-p sym "REPR")
      (%coalton-symbol-named-p sym "DERIVE")))

(defun %coalton-expression-symbol-p (sym)
  (eq (%coalton-repl-context sym) ':expression))

(defun %coalton-value-symbol-p (sym)
  (and (symbolp sym)
       (let ((env (%coalton-env)))
         (or (coalton-impl/typechecker/environment:lookup-value-type env sym :no-error t)
             (coalton-impl/typechecker/environment:lookup-constructor env sym :no-error t)))))

(defun %lisp-callable-symbol-p (sym)
  (and (symbolp sym)
       (or (macro-function sym)
           (special-operator-p sym)
           (fboundp sym))))

(defun %find-runtime-package (package-name)
  (and (stringp package-name)
       (or (find-package package-name)
           (find-package (string-upcase package-name)))))

(defun %auto-coalton-context-p (package-name auto-coalton-p)
  (let ((pkg (%find-runtime-package package-name)))
    (values (and auto-coalton-p pkg (%coalton-package-p pkg))
            pkg)))

(defun %whitespace-or-form-delimiter-p (char)
  (member char '(#\Space #\Tab #\Newline #\Return #\( #\)) :test #'char=))

(defun %skip-space-and-line-comments (text start end)
  (loop :with pos = start
        :do (loop :while (and (< pos end)
                              (find (char text pos)
                                    '(#\Space #\Tab #\Newline #\Return)
                                    :test #'char=))
                  :do (incf pos))
            (cond
              ((and (< pos end) (char= (char text pos) #\;))
               (let ((line-end (position #\Newline text :start pos)))
                 (setf pos (if line-end (1+ line-end) end))))
              (t
               (return pos)))))

(defun %first-list-head-token (text)
  "Return the first symbol token after TEXT's opening list paren, or NIL."
  (let* ((end (length text))
         (open-pos (%skip-space-and-line-comments text 0 end)))
    (when (and (< open-pos end) (char= (char text open-pos) #\())
      (let* ((head-start (%skip-space-and-line-comments text (1+ open-pos) end))
             (head-end (loop :for pos :from head-start :below end
                             :when (%whitespace-or-form-delimiter-p (char text pos))
                               :return pos
                             :finally (return end))))
        (when (< head-start head-end)
          (subseq text head-start head-end))))))

(defun %first-token (text)
  "Return TEXT's first token when it is not a list form, or NIL."
  (let* ((end (length text))
         (start (%skip-space-and-line-comments text 0 end)))
    (when (and (< start end) (not (char= (char text start) #\()))
      (let ((token-end (loop :for pos :from start :below end
                             :when (%whitespace-or-form-delimiter-p (char text pos))
                               :return pos
                             :finally (return end))))
        (subseq text start token-end)))))

(defun %read-token-symbol (token package)
  "Read TOKEN as one symbol in PACKAGE. Return NIL for invalid or non-symbol tokens."
  (handler-case
      (let ((*package* package)
            (*read-eval* nil))
        (multiple-value-bind (object position)
            (read-from-string token nil nil)
          (and (symbolp object)
               (= position (length token))
               object)))
    (error () nil)))

(defun %non-coalton-symbol-p (sym)
  (let ((home (and (symbolp sym) (symbol-package sym))))
    (and home (not (%coalton-package-p home)))))

(defun %wrap-with-coalton (form-string)
  (let ((prefix "(coalton:coalton "))
    (values (concatenate 'string prefix form-string ")")
            (length prefix))))

(defun %wrap-with-coalton-toplevel (form-string)
  (let ((prefix "(coalton:coalton-toplevel "))
    (values (concatenate 'string prefix form-string ")")
            (length prefix))))

(defun %wrap-coalton-input (form-string package-name auto-coalton-p)
  "Return FORM-STRING and the wrapper prefix length after optional Coalton wrapping.
AUTO-COALTON-P is supplied by the client language mode. Package and nickname
resolution intentionally happens in the runtime image, where Quicklisp loads and
user package changes are visible."
  (multiple-value-bind (auto-coalton-context-p pkg)
      (%auto-coalton-context-p package-name auto-coalton-p)
    (if (not auto-coalton-context-p)
        (values form-string 0)
        (let* ((head-token (%first-list-head-token form-string))
               (head-sym (and head-token (%read-token-symbol head-token pkg))))
          (cond
            ((and head-token
                  (member head-token '("in-package" "defpackage")
                          :test #'string-equal))
             (values form-string 0))
            ((and head-sym (%coalton-wrapper-symbol-p head-sym))
             (values form-string 0))
            ((and head-sym (member head-sym '(cl:in-package cl:defpackage) :test #'eq))
             (values form-string 0))
            ((and head-sym (%coalton-toplevel-symbol-p head-sym))
             (%wrap-with-coalton-toplevel form-string))
            ((and head-sym (%coalton-expression-symbol-p head-sym))
             (%wrap-with-coalton form-string))
            ((and head-sym (%coalton-value-symbol-p head-sym))
             (%wrap-with-coalton form-string))
            ((and head-sym (%lisp-callable-symbol-p head-sym))
             (values form-string 0))
            ((and head-sym (%non-coalton-symbol-p head-sym))
             (values form-string 0))
            (head-token
             (%wrap-with-coalton form-string))
            (t
             (let* ((token (%first-token form-string))
                    (sym (and token (%read-token-symbol token pkg))))
               (if (and sym (%non-coalton-symbol-p sym))
                   (values form-string 0)
                   (%wrap-with-coalton form-string)))))))))

(defun %enter-debugger (id condition stream)
  "Enter interactive debug mode. Send debug info to TUI, wait for restart choice."
  (force-output *standard-output*)
  (let* ((condition-text (handler-case (format nil "~A" condition)
                           (error () "[unprintable condition]")))
         (restarts (compute-restarts condition))
         (restart-list
           (handler-case
               (loop :for r :in restarts
                     :for i :from 0
                     :collect (list i
                                    (format nil "~A" (restart-name r))
                                    (handler-case (format nil "~A" r)
                                      (error () "[unprintable]"))))
             (error () nil)))
         (frames
           (handler-case
               (let ((bt (with-output-to-string (s)
                           (miser-ext:backtrace :stream s :count 20))))
                 (loop :for line :in (split-string-by-newline bt)
                       :for i :from 0
                       :when (plusp (length line))
                       :collect (list i line)))
             (error () (list (list 0 "[backtrace unavailable]"))))))
    ;; Send debug event
    (handler-case
        (write-message stream `(:debug ,id ,condition-text ,restart-list ,frames))
      (error (e)
        ;; If we can't send the debug message, send an error and bail
        (handler-case
            (write-message stream `(:return ,id (:error ,(format nil "Debugger failed: ~A / Original: ~A" e condition-text))))
          (error () nil))
        (throw '%debugger-abort nil)))
    ;; Wait for user choice
    (loop
      (let ((msg (read-message stream)))
        (when (null msg) (return))  ;; connection lost
        (when (consp msg)
          (case (first msg)
            (:debug-restart
             (let ((restart-idx (third msg)))
               (cond
                 ((and (eql (second msg) id)
                       (integerp restart-idx)
                       (<= 0 restart-idx)
                       (< restart-idx (length restarts)))
                  (invoke-restart-interactively (nth restart-idx restarts)))
                 (t
                  (write-message stream
                                 (list ':notify
                                       (list ':debug-restart-rejected id
                                             "That restart is not available.")))))))
            (:debug-abort
             (let ((abort-restart (find-restart 'abort condition)))
               (cond
                 (abort-restart
                  (invoke-restart abort-restart))
                 (t
                  (write-message stream
                                 `(:return ,id (:error ,(format nil "Aborted: ~A" condition-text))))
                  (throw '%debugger-abort nil)))))
            (otherwise
             (%reject-unexpected-message-during-wait stream msg "the debugger"))))))))

(defun %flush-stderr-capture (stderr-capture stream)
  "Send any captured stderr output as :notify messages, then reset the stream."
  (handler-case
      (let ((text (%drain-runtime-output stderr-capture)))
        (when (plusp (length text))
          (dolist (line (split-string-by-newline text))
            (when (plusp (length line))
              (write-message stream `(:notify (:output ,line)))))))
    (error () nil)))

(defun %emit-diagnostics (stream diagnostics)
  "Emit normalized diagnostic plists as protocol notifications."
  (dolist (diagnostic diagnostics)
    (write-message stream `(:notify (:diagnostic ,@diagnostic)))))

(defun %make-diagnostic-state ()
  "Return mutable diagnostic state: #(items next-group seen-source-conditions authoritative-error-summaries)."
  (vector nil 0 (make-hash-table :test #'eq) nil))

(defun %diagnostic-items (state)
  (svref state 0))

(defun %diagnostic-seen-source-conditions (state)
  (svref state 2))

(defun %diagnostic-authoritative-error-summaries (state)
  (svref state 3))

(defun %diagnostic-count (state)
  (length (%diagnostic-items state)))

(defun %coalton-source-condition-p (condition)
  (or (typep condition 'coalton-impl/source:source-error)
      (typep condition 'coalton-impl/source:source-warning)))

(defun %coalton-source-condition (condition)
  (cond
    ((%coalton-source-condition-p condition)
     condition)
    (t nil)))

(defun %seen-condition-p (state condition)
  (and condition
       (gethash condition (%diagnostic-seen-source-conditions state))))

(defun %remember-condition! (state condition)
  (when condition
    (setf (gethash condition (%diagnostic-seen-source-conditions state)) t)))

(defun %authoritative-error-summary-match-p (state summary)
  (and (stringp summary)
       (plusp (length summary))
       (loop :for authoritative :in (%diagnostic-authoritative-error-summaries state)
             :thereis (or (search authoritative summary :test #'char-equal)
                          (search summary authoritative :test #'char-equal)))))

(defun %record-authoritative-error-summaries! (state items)
  (dolist (item items)
    (let ((summary (getf item ':summary)))
      (when (and (eq (getf item ':severity) ':error)
                 (stringp summary)
                 (plusp (length summary)))
        (pushnew summary
                 (svref state 3)
                 :test #'string=)))))

(defun %shadowed-by-authoritative-source-error-p (state condition items)
  (and (%diagnostic-authoritative-error-summaries state)
       (not (%coalton-source-condition condition))
       (every (lambda (item)
                (and (eq (getf item ':severity) ':error)
                     (%authoritative-error-summary-match-p state
                                                          (getf item ':summary))))
              items)))

(defun %collect-diagnostics (condition request-id state
                               &key file-override (offset-base 0) (synthetic-prefix 0))
  "Normalize CONDITION and append any diagnostics into STATE."
  (handler-case
      (let ((source-condition (%coalton-source-condition condition)))
        (unless (%seen-condition-p state condition)
          (let* ((group (svref state 1))
                 (items (mine/protocol/diagnostics:condition-diagnostics
                         condition
                         :request request-id
                         :group group
                         :file-override file-override
                         :offset-base offset-base
                         :synthetic-prefix synthetic-prefix)))
            (when (and items
                       (not (%shadowed-by-authoritative-source-error-p
                             state condition items)))
              (%remember-condition! state condition)
              (when source-condition
                (%record-authoritative-error-summaries! state items))
              (incf (svref state 1))
              (setf (svref state 0)
                    (nconc (svref state 0) items))))))
    (error () nil)))

(defun %flush-diagnostics (stream state)
  "Emit and clear all queued diagnostics."
  (let ((diagnostics (%diagnostic-items state)))
    (when diagnostics
      (%emit-diagnostics stream diagnostics)
      (setf (svref state 0) nil))))

(defun %handle-compile-warning (warning id state &rest location)
  (unless (%uninteresting-warning-p warning)
    (apply #'%collect-diagnostics warning id state location))
  ;; Muffle the warning so compile-file does not treat it as an unhandled failure.
  (let ((restart (find-restart 'muffle-warning warning)))
    (when restart
      (invoke-restart restart))))

(defun %diagnostic-error-summary (state)
  "Return the first error-level diagnostic summary from STATE, or NIL."
  (loop :for diagnostic :in (%diagnostic-items state)
        :for severity = (getf diagnostic ':severity)
        :for summary = (getf diagnostic ':summary)
        :when (and (eq severity ':error)
                   (stringp summary)
                   (plusp (length summary)))
          :return summary))

(defvar *beam-compile-error-hook* nil
  "Optional hook called with a compile-time error before COMPILE-FILE-FOR-BEAM returns NIL.")

(defvar *beam-compile-source-hook* nil
  "Optional hook called with the temporary compile file path before COMPILE-FILE-FOR-BEAM.")

(defvar *compiled-source-records* (make-hash-table :test #'equal)
  "Maps resolved source pathnames of compiled snapshots to byte-offset/target metadata.")

(defun %record-compiled-source! (path &key target-file (offset-base 0) (synthetic-prefix 0))
  "Record byte-to-char offset mapping (and optional target document mapping) for PATH.
Stores the record under both the resolved truename and the merged pathname so
lookups still match across symlinked temp directories (e.g. /var -> /private/var)."
  (let* ((merged (ignore-errors (merge-pathnames path)))
         (true (ignore-errors (truename path)))
         (primary (or true merged))
         (primary-key (and primary (mine/protocol/diagnostics::%resolve-source-file primary)))
         (merged-key (and merged (mine/protocol/diagnostics::%resolve-source-file merged))))
    (when primary-key
      (let ((st (mine/protocol/diagnostics::%cached-file-source-text primary-key)))
        (when (or st target-file)
          (let ((record (list ':byte-offsets (and st (coalton-impl/source::source-text-byte-offsets st))
                              ':target-file (and (stringp target-file)
                                                 (plusp (length target-file))
                                                 target-file)
                              ':offset-base (or offset-base 0)
                              ':synthetic-prefix (or synthetic-prefix 0))))
            (setf (gethash primary-key *compiled-source-records*) record)
            (when (and merged-key (not (string= merged-key primary-key)))
              (setf (gethash merged-key *compiled-source-records*) record))))))))

(defun %source-diagnostic-hook (request-id state &key file-override (offset-base 0) (synthetic-prefix 0))
  "Return a Coalton source diagnostic hook that feeds directly into STATE."
  (lambda (condition)
    (%collect-diagnostics condition request-id state
                          :file-override file-override
                          :offset-base offset-base
                          :synthetic-prefix synthetic-prefix)))

(defun handle-eval (id form-string package-name stream &optional auto-coalton-p)
  "Handle an :eval request with interactive debugger support."
  (let ((stderr-capture (make-string-output-stream)))
    (catch '%debugger-abort
      (handler-bind
          ((serious-condition
             (lambda (condition)
               (unless (or (typep condition 'reader-error)
                           (typep condition 'end-of-file)
                           (typep condition 'package-error))
                 ;; Flush captured stderr so the user sees compilation details
                 (%flush-stderr-capture stderr-capture stream)
                 (%enter-debugger id condition stream))))
           (warning
             (lambda (w)
               (unless (%uninteresting-warning-p w)
                 (handler-case
                     (let* ((class-name (string-downcase
                                         (class-name (class-of w))))
                            (text (format nil "~A" w)))
                       (write-message stream
                         `(:notify (:output ,(format nil ";; ~A: ~A"
                                                     class-name
                                                     (string-trim '(#\Newline #\Space) text))))))
                   (error () nil))))))
        (let ((*error-output* stderr-capture))
          (restart-case
              (handler-case
                  (multiple-value-bind (result output final-package)
                      (mine/runtime/eval:debug-eval form-string package-name stream id auto-coalton-p)
                    (when (and output (plusp (length output)))
                      (dolist (line (split-string-by-newline output))
                        (write-message stream `(:notify (:output ,line)))))
                    (write-message stream `(:notify (:package ,id ,final-package)))
                    (write-message stream `(:return ,id (:ok ,(or result "NIL")))))
                (reader-error (c)
                  (write-message stream `(:return ,id (:error ,(format nil "Read error: ~A" c)))))
                (end-of-file (c)
                  (declare (ignore c))
                  (write-message stream `(:return ,id (:error "Read error: unexpected end of input"))))
                (package-error (c)
                  (write-message stream `(:return ,id (:error ,(format nil "Package error: ~A" c))))))
            (abort ()
              :report "Abort evaluation and return to REPL"
              (write-message stream `(:return ,id (:error "Aborted."))))
            (continue ()
              :report "Continue, returning NIL"
              (write-message stream `(:return ,id (:ok "NIL"))))))))))

(defun handle-quick-result (id form-string package-name stream &optional auto-coalton-p)
  "Handle a :quick-result request without debugger or diagnostic side effects."
  (handler-case
      (multiple-value-bind (quick-string _prefix-length)
          (%wrap-coalton-input form-string package-name auto-coalton-p)
        (declare (ignore _prefix-length))
        (multiple-value-bind (display error-text)
            (mine/runtime/eval:quick-result
             quick-string package-name
             (%auto-coalton-context-p package-name auto-coalton-p))
          (cond
            (error-text
             (write-message stream `(:return ,id (:error ,error-text))))
            (t
             (write-message stream `(:return ,id (:ok ,display)))))))
    (miser-sys:interactive-interrupt (c)
      (declare (ignore c))
      (write-message stream `(:return ,id (:error "Interrupted."))))
    (error (c)
      (write-message stream `(:return ,id (:error ,(format nil "~A" c)))))))

(defun %finish-compilation (stream id state result output)
  "Send compiler output and diagnostics before the terminal reply."
  (when (plusp (length output))
    (dolist (line (split-string-by-newline output))
      (write-message stream `(:notify (:output ,line)))))
  (let ((reply (if result
                   (list ':ok result)
                   (list ':error (or (%diagnostic-error-summary state) "Compilation failed.")))))
    (%flush-diagnostics stream state)
    (write-message stream (list ':return id reply))))

(defun handle-compile-string (id form-string document-key package-name position client-prefix-length
                              stream &optional auto-coalton-p)
  "Handle a :compile-string request with interactive debugger support.
Uses compile-file + load for correct eval-when toplevel semantics."
  (let ((stderr-capture (make-string-output-stream))
        (diag-state (%make-diagnostic-state))
        (file-override (and (stringp document-key) (plusp (length document-key)) document-key))
        (synthetic-prefix (or client-prefix-length 0)))
    (coalton-impl/source:with-source-text-cache
      (catch '%debugger-abort
        (handler-bind
            ((serious-condition
               (lambda (condition)
                 (unless (or (typep condition 'reader-error)
                             (typep condition 'end-of-file)
                             (typep condition 'package-error))
                   (%collect-diagnostics condition id diag-state
                                         :file-override file-override
                                         :offset-base position
                                         :synthetic-prefix synthetic-prefix)
                   (%flush-stderr-capture stderr-capture stream)
                   (%flush-diagnostics stream diag-state)
                   (%enter-debugger id condition stream))))
             (warning
               (lambda (w)
                 (%handle-compile-warning w id diag-state
                                          :file-override file-override
                                          :offset-base position
                                          :synthetic-prefix synthetic-prefix))))
          (let ((*error-output* stderr-capture))
            (restart-case
                (handler-case
                    ;; Package lookup and source preparation can fail before
                    ;; compilation starts; they need the same reply boundary.
                    (multiple-value-bind (compile-string runtime-prefix-length)
                        (%wrap-coalton-input form-string package-name auto-coalton-p)
                      (setf synthetic-prefix
                            (+ (length (mine/runtime/eval:compile-string-source-prefix package-name))
                               (or client-prefix-length 0) runtime-prefix-length))
                      (let ((coalton-impl/source:*source-diagnostic-hook*
                              (%source-diagnostic-hook id diag-state
                                                       :file-override file-override
                                                       :offset-base position
                                                       :synthetic-prefix synthetic-prefix))
                            (*beam-compile-error-hook*
                              (lambda (condition)
                                (%collect-diagnostics condition id diag-state
                                                      :file-override file-override
                                                      :offset-base position
                                                      :synthetic-prefix synthetic-prefix)))
                            (*beam-compile-source-hook*
                              (lambda (tmp-path)
                                (%record-compiled-source! tmp-path
                                                          :target-file file-override
                                                          :offset-base position
                                                          :synthetic-prefix synthetic-prefix))))
                        (multiple-value-bind (result output)
                            (mine/runtime/eval:debug-compile-string
                             compile-string package-name stream id
                             (%auto-coalton-context-p package-name auto-coalton-p))
                          (%finish-compilation stream id diag-state result output))))
                  (reader-error (c)
                    (%collect-diagnostics c id diag-state
                                          :file-override file-override
                                          :offset-base position
                                          :synthetic-prefix synthetic-prefix)
                    (%flush-stderr-capture stderr-capture stream)
                    (%flush-diagnostics stream diag-state)
                    (write-message stream `(:return ,id (:error ,(format nil "Read error: ~A" c)))))
                  (end-of-file (c)
                    (%collect-diagnostics c id diag-state
                                          :file-override file-override
                                          :offset-base position
                                          :synthetic-prefix synthetic-prefix)
                    (%flush-stderr-capture stderr-capture stream)
                    (%flush-diagnostics stream diag-state)
                    (write-message stream `(:return ,id (:error "Read error: unexpected end of input"))))
                  (package-error (c)
                    (%collect-diagnostics c id diag-state
                                          :file-override file-override
                                          :offset-base position
                                          :synthetic-prefix synthetic-prefix)
                    (%flush-stderr-capture stderr-capture stream)
                    (%flush-diagnostics stream diag-state)
                    (write-message stream `(:return ,id (:error ,(format nil "Package error: ~A" c))))))
              (abort ()
                :report "Abort compilation and return to REPL"
                (%flush-stderr-capture stderr-capture stream)
                (%flush-diagnostics stream diag-state)
                (write-message stream `(:return ,id (:error "Aborted."))))
              (continue ()
                :report "Continue, returning NIL"
                (%flush-stderr-capture stderr-capture stream)
                (%flush-diagnostics stream diag-state)
                (write-message stream `(:return ,id (:ok "T")))))))))))

(defun %ct-file-p (filename)
  "Return T if FILENAME has a .ct extension."
  (let ((len (length filename)))
    (and (> len 3)
         (string-equal ".ct" filename :start2 (- len 3)))))

(defun handle-compile-file (id filename load-p stream)
  (call-with-tui-io stream id (lambda () (%handle-compile-file id filename load-p stream))))

(defun %handle-compile-file (id filename load-p stream)
  "Handle a :compile-file request. Captures structured diagnostics.
For .ct files, uses LOAD instead of COMPILE-FILE since Coalton's compiler
runs during macroexpansion and needs the full runtime environment.
Binds IO streams so interactive reads (y-or-n-p, read, etc.) work via the TUI."
  (let* ((diag-state (%make-diagnostic-state))
         (stdout-capture *standard-output*)
         (tis (make-instance 'tui-input-stream
                :wire-stream stream :msg-id id
                :stdout-capture stdout-capture)))
    (coalton-impl/source:with-source-text-cache
      (handler-case
          (handler-bind
              ((warning
                 (lambda (w)
                   (%handle-compile-warning w id diag-state)))
               (error
                 (lambda (c)
                   (%collect-diagnostics c id diag-state))))
            (let* ((*standard-output* stdout-capture)
                   (*standard-input* tis)
                   (*query-io* (make-two-way-stream tis *standard-output*))
                   (*terminal-io* (make-two-way-stream tis *standard-output*))
                   (coalton-impl/source:*source-diagnostic-hook*
                     (%source-diagnostic-hook id diag-state))
                   (*beam-compile-error-hook*
                     (lambda (condition)
                       (%collect-diagnostics condition id diag-state)))
                   (path (pathname filename))
                   (ok (progn
                         (%record-compiled-source! path)
                         (cond
                           ((%ct-file-p filename)
                            (let ((*readtable* (named-readtables:ensure-readtable 'coalton:coalton)))
                              (load path :external-format (coalton-impl/source:source-external-format))))
                           (t
                            (let ((tape (mine/runtime/eval:compile-file-for-beam path)))
                              (and tape (or (not load-p) (load tape)))))))))
              (%finish-compilation stream id diag-state
                                   (and ok (format nil "Compiled ~A (~D diagnostic~:P)"
                                                   filename (%diagnostic-count diag-state)))
                                   (%drain-runtime-output stdout-capture))))
        (miser-sys:interactive-interrupt ()
          (%drain-runtime-output stdout-capture)
          (%flush-diagnostics stream diag-state)
          (write-message stream (list ':return id (list ':error "Interrupted."))))
        (error (c)
          ;; Send any captured output even on error
          (let ((output (%drain-runtime-output stdout-capture)))
            (when (plusp (length output))
              (dolist (line (split-string-by-newline output))
                (write-message stream `(:notify (:output ,line))))))
          (%flush-diagnostics stream diag-state)
          (write-message stream
                         `(:return ,id
                           (:error ,(format nil "~A" c)))))))))

(defun handle-beam-system (id system-name asd-path stream)
  (call-with-tui-io stream id (lambda () (%handle-beam-system id system-name asd-path stream))))

(defun %handle-beam-system (id system-name asd-path stream)
  "Handle a :beam-system request with structured diagnostics and debugger support."
  (let ((stderr-capture *standard-output*)
        (diag-state (%make-diagnostic-state)))
    (coalton-impl/source:with-source-text-cache
      (catch '%debugger-abort
        (handler-bind
            ((serious-condition
               (lambda (condition)
                 (cond
                   ((or (typep condition 'reader-error)
                        (typep condition 'end-of-file))
                    (%collect-diagnostics condition id diag-state))
                   ((typep condition 'package-error)
                    nil)
                   (t
                    (%collect-diagnostics condition id diag-state)
                    (%flush-stderr-capture stderr-capture stream)
                    (%flush-diagnostics stream diag-state)
                    (%enter-debugger id condition stream)))))
             (warning
               (lambda (w)
                 (%handle-compile-warning w id diag-state))))
          (let ((*standard-output* stderr-capture)
                (*error-output* stderr-capture)
                (*trace-output* stderr-capture)
                (coalton-impl/source:*source-diagnostic-hook*
                  (%source-diagnostic-hook id diag-state)))
            (restart-case
                (handler-case
                    (multiple-value-bind (ok err)
                        (mine/runtime/asdf:beam-system
                         system-name
                         (and (stringp asd-path) (plusp (length asd-path)) asd-path))
                      (let ((output (%drain-runtime-output stderr-capture))
                            (diagnostic-error (%diagnostic-error-summary diag-state)))
                        (when (plusp (length output))
                          (dolist (line (split-string-by-newline output))
                            (write-message stream `(:notify (:output ,line)))))
                        (%flush-diagnostics stream diag-state)
                        (cond
                          (ok
                           (write-message stream
                                          `(:return ,id (:ok ,(format nil "Loaded system ~A" system-name)))))
                          (t
                           (write-message stream
                                          `(:return ,id
                                            (:error ,(or diagnostic-error
                                                         err
                                                         (format nil "Failed to load system ~A" system-name)))))))))
                  (reader-error (c)
                    (%collect-diagnostics c id diag-state)
                    (%flush-stderr-capture stderr-capture stream)
                    (%flush-diagnostics stream diag-state)
                    (write-message stream `(:return ,id (:error ,(format nil "Read error: ~A" c)))))
                  (end-of-file (c)
                    (%collect-diagnostics c id diag-state)
                    (%flush-stderr-capture stderr-capture stream)
                    (%flush-diagnostics stream diag-state)
                    (write-message stream `(:return ,id (:error "Read error: unexpected end of input"))))
                  (package-error (c)
                    (%collect-diagnostics c id diag-state)
                    (%flush-stderr-capture stderr-capture stream)
                    (%flush-diagnostics stream diag-state)
                    (write-message stream `(:return ,id (:error ,(format nil "Package error: ~A" c))))))
              (abort ()
                :report "Abort system load and return to REPL"
                (%flush-stderr-capture stderr-capture stream)
                (%flush-diagnostics stream diag-state)
                (write-message stream `(:return ,id (:error "Aborted."))))
              (continue ()
                :report "Continue, returning NIL"
                (%flush-stderr-capture stderr-capture stream)
                (%flush-diagnostics stream diag-state)
                (write-message stream `(:return ,id (:ok "T")))))))))))

(defun handle-type-of (id symbol-name package-name stream)
  "Handle a :type-of request."
  (let ((info (mine/runtime/introspect:symbol-info
               symbol-name package-name)))
    (cond
      (info
       (write-message stream
                      `(:return ,id (:ok ,info))))
      (t
       (write-message stream
                      `(:return ,id
                        (:error ,(format nil "Symbol ~A not found in ~A"
                                        symbol-name package-name))))))))

(defun %try-coalton-source-location (sym)
  "Look up Coalton source location for SYM.
Returns (((:file . path) (:offset . n))) or NIL."
  (handler-case
      (let* ((env coalton-impl/entry:*global-environment*)
             (entry (coalton-impl/typechecker/environment:lookup-name env sym)))
        (when entry
          (let* ((loc (slot-value entry 'coalton-impl/typechecker/environment::location))
                 (source (coalton-impl/source:location-source loc))
                 (span (coalton-impl/source:location-span loc)))
            (when (and (typep source 'coalton-impl/source::source-file)
                       (consp span))
              (let ((filepath (slot-value source 'coalton-impl/source::name))
                    (char-offset (car span)))
                (when (and filepath (numberp char-offset))
                  (list (list (cons ':file filepath)
                              (cons ':form-path nil)
                              (cons ':offset char-offset)))))))))
    (error () nil)))

(defun %format-miser-source (file byte-pos)
  "Format a (FILE BYTE-POS) pair from MISER-EXT:DEFINITION-SOURCE for the client."
  (let ((path (mine/protocol/diagnostics::%resolve-source-file file)))
    (when path
      (let* ((record (gethash path *compiled-source-records*))
             (byte-offsets (and record (getf record ':byte-offsets)))
             (target-file (and record (getf record ':target-file)))
             (char-offset
               (cond
                 ((not (and (integerp byte-pos) (>= byte-pos 0)))
                  0)
                 ((and byte-offsets (not (probe-file path)))
                  (coalton-impl/source::byte-offset-to-char-offset byte-offsets byte-pos))
                 ((probe-file path)
                  (mine/protocol/diagnostics::%byte-offset-to-char-offset path byte-pos))
                 (byte-offsets
                  (coalton-impl/source::byte-offset-to-char-offset byte-offsets byte-pos))
                 (t
                  byte-pos)))
             (final-file (or target-file path))
             (final-offset
               (if target-file
                   (+ (or (getf record ':offset-base) 0)
                      (max 0 (- char-offset (or (getf record ':synthetic-prefix) 0))))
                   char-offset)))
        (list (cons ':file final-file)
              (cons ':form-path nil)
              (cons ':offset final-offset))))))

(defun %find-miser-definition-sources (sym)
  "Query MISER-EXT:DEFINITION-SOURCE for SYM across definition kinds."
  (let ((sources nil)
        (seen (make-hash-table :test #'equal)))
    (dolist (kind '(:function :macro :generic-function :compiler-macro
                    :variable :constant :symbol-macro :class :structure
                    :condition :type :setf-expander :method-combination))
      (handler-case
          (multiple-value-bind (file pos)
              (miser-ext:definition-source sym kind)
            (let ((entry (%format-miser-source file pos)))
              (when entry
                (let ((key (cons (cdr (assoc ':file entry))
                                 (cdr (assoc ':offset entry)))))
                  (unless (gethash key seen)
                    (setf (gethash key seen) t)
                    (push entry sources))))))
        (error () nil)))
    (nreverse sources)))

(defun handle-find-definition (id symbol-name package-name stream)
  "Handle a :find-definition request. Tries Coalton source first, then miser-ext."
  (handler-case
      (let* ((sym (%find-symbol-flexibly symbol-name package-name)))
        (cond
          ((null sym)
           (write-message stream
                          `(:return ,id
                            (:error ,(format nil "Symbol ~A not found in ~A"
                                            symbol-name package-name)))))
          (t
           ;; Try Coalton source first (more accurate for .ct files)
           (let ((coalton-sources (%try-coalton-source-location sym)))
             (cond
               (coalton-sources
                (write-message stream
                               `(:return ,id (:ok ,coalton-sources))))
               (t
                (let ((all-sources (%find-miser-definition-sources sym)))
                  (cond
                    (all-sources
                     (write-message stream
                                    `(:return ,id (:ok ,all-sources))))
                    (t
                     (write-message stream
                                    `(:return ,id
                                      (:error "No definition found"))))))))))))
    (error (c)
      (write-message stream
                     `(:return ,id
                       (:error ,(format nil "~A" c)))))))

(defun %coalton-env ()
  "Return the Coalton global environment."
  coalton-impl/entry:*global-environment*)

(defun %symbol-kind-tag (sym)
  "Return a short kind tag for SYM."
  (let ((env (%coalton-env)))
    (cond
      ((coalton-impl/typechecker/environment:lookup-type env sym :no-error t)        "type")
      ((coalton-impl/typechecker/environment:lookup-class env sym :no-error t)       "class")
      ((coalton-impl/typechecker/environment:lookup-constructor env sym :no-error t)  "ctor")
      ((coalton-impl/typechecker/environment:lookup-value-type env sym :no-error t)   "fn")
      ((and (fboundp sym) (macro-function sym))             "mac")
      ((and (fboundp sym) (special-operator-p sym))         "sf")
      ((and (fboundp sym) (typep (fdefinition sym) 'generic-function)) "gen")
      ((fboundp sym)                                        "fn")
      ((find-class sym nil)                                 "type")
      ((constantp sym)                                      "const")
      ((boundp sym)                                         "var")
      (t                                                    "sym"))))

(defun %symbol-type-sig (sym)
  "Return a Coalton type string for SYM, or CL arglist, or empty string."
  (let* ((env (%coalton-env))
         (ty (coalton-impl/typechecker/environment:lookup-value-type env sym :no-error t)))
    (cond
      (ty (coalton-impl/typechecker/type-string:type-to-string ty env))
      ((fboundp sym) (or (ignore-errors (mine/runtime/introspect::%get-arglist sym)) ""))
      (t ""))))

(defun %coalton-known-p (sym)
  "True if SYM is known to the Coalton type environment."
  (let ((env (%coalton-env)))
    (or (coalton-impl/typechecker/environment:lookup-value-type env sym :no-error t)
        (coalton-impl/typechecker/environment:lookup-type env sym :no-error t)
        (coalton-impl/typechecker/environment:lookup-class env sym :no-error t))))

(defun %symbol-defined-p (sym pkg)
  "True if SYM has a useful definition.
Coalton-known symbols always pass.  Coalton macros/special forms (fboundp in a
Coalton home package) also pass.  CL-only symbols pass only in non-Coalton packages."
  (or (%coalton-known-p sym)
      (and (macro-function sym)
           (let ((home (symbol-package sym)))
             (and home (%coalton-package-p home))))
      (and (not (%coalton-package-p pkg))
           (or (fboundp sym)
               (boundp sym)
               (find-class sym nil)
               (constantp sym)))))

(defun %parse-prefix-qualifier (raw-prefix buffer-package-name)
  "Decode a completion prefix using the source package's exact reader spelling."
  (%parse-symbol-token raw-prefix buffer-package-name t))

(defun %matching-package-names (prefix buf-pkg)
  "Complete readable package names and source-local nicknames."
  (multiple-value-bind (decoded valid-p) (%decode-symbol-spelling prefix t)
    (unless (and valid-p buf-pkg) (return-from %matching-package-names nil))
    (let ((len (length decoded)) (seen (make-hash-table :test 'equal)) (matches nil))
      (flet ((consider (name)
               (when (and (>= (length name) len)
                          (string= decoded name :end2 len)
                          (not (gethash name seen)))
                 (setf (gethash name seen) t)
                 (push (list (concatenate 'string (%symbol-insertion-spelling name) ":")
                             "pkg" "")
                       matches))))
        (dolist (pair (miser-ext:package-local-nicknames buf-pkg))
          (consider (car pair)))
        (dolist (pkg (list-all-packages))
          (dolist (name (cons (package-name pkg) (package-nicknames pkg)))
            (consider name))))
      (sort matches #'string< :key #'first))))

(defun handle-complete (id raw-prefix buffer-package-name stream &optional limit)
  "Handle a :complete request for symbol completion.
RAW-PREFIX may contain a package qualifier (e.g. \"vec:push\").
BUFFER-PACKAGE-NAME is the package context for resolving local nicknames.
Returns annotated results: each match is (qualified-name kind type-sig).
When no colon in prefix, also completes package names/nicknames."
  (handler-case
      (multiple-value-bind (sym-prefix pkg qualifier visibility valid-p)
          (%parse-prefix-qualifier raw-prefix buffer-package-name)
        (let ((matches nil)
              (has-qualifier (plusp (length qualifier))))
          ;; Symbol completions
          (when (and valid-p pkg)
            (flet ((%prefix-matches-p (sym)
                     (and (or (eq visibility ':accessible)
                              (eq ':external (nth-value 1 (find-symbol (symbol-name sym) pkg))))
                          (%symbol-defined-p sym pkg)
                          (>= (length (symbol-name sym))
                               (length sym-prefix))
                          (string= sym-prefix (symbol-name sym)
                                   :end2 (length sym-prefix)))))
              (cond
                (has-qualifier
                 ;; Qualified: own-package symbols first, then inherited
                 (let ((own nil) (inherited nil))
                   (do-symbols (sym pkg)
                     (when (%prefix-matches-p sym)
                       (let* ((name (concatenate 'string qualifier
                                      (%symbol-insertion-spelling (symbol-name sym))))
                              (entry (list name
                                          (%symbol-kind-tag sym)
                                          (%symbol-type-sig sym))))
                         (cond
                           ((eq (symbol-package sym) pkg)
                            (unless (find name own :key #'first :test #'string=)
                              (push entry own)))
                           (t
                            (unless (find name inherited :key #'first :test #'string=)
                              (push entry inherited)))))))
                   (setf matches (nconc (sort own #'string< :key #'first)
                                        (sort inherited #'string< :key #'first)))))
                (t
                 ;; Unqualified: all accessible symbols, sorted alphabetically
                 (do-symbols (sym pkg)
                   (when (%prefix-matches-p sym)
                     (let ((name (%symbol-insertion-spelling (symbol-name sym))))
                       (unless (find name matches :key #'first :test #'string=)
                         (push (list name
                                     (%symbol-kind-tag sym)
                                     (%symbol-type-sig sym))
                               matches)))))
                 (setf matches (sort matches #'string< :key #'first))))))
          ;; Package name completions (only when no qualifier present)
          (when (and valid-p (not has-qualifier))
            (setf matches
                  (nconc matches (%matching-package-names raw-prefix pkg))))
          (when (and (integerp limit) (>= limit 0))
            (setf matches (subseq matches 0 (min limit (length matches)))))
          (write-message stream
                         `(:return ,id (:ok ,matches)))))
    (error (c)
      (write-message stream
                     `(:return ,id
                       (:error ,(format nil "~A" c)))))))

(defun handle-arglist (id function-name package-name stream)
  "Handle an :arglist request."
  (let ((arglist (mine/runtime/introspect:function-arglist
                  function-name package-name)))
    (write-message stream
                   `(:return ,id (:ok ,arglist)))))

(defun handle-coalton-type-of (id symbol-name package-name stream)
  "Handle a :coalton-type-of request. Returns Coalton type or CL arglist."
  (handler-case
      (let* ((sym (%find-symbol-flexibly symbol-name package-name)))
        (cond
          ((null sym)
           (write-message stream
                          `(:return ,id
                            (:error ,(format nil "Symbol ~A not found"
                                            symbol-name)))))
          (t
           ;; Try Coalton type first
           (let ((coalton-type (ignore-errors
                                 (mine/runtime/introspect::%coalton-type sym))))
             (cond
               (coalton-type
                (write-message stream
                               `(:return ,id (:ok ,coalton-type))))
               ;; Fall back to CL arglist
               ((fboundp sym)
                (let ((arglist (ignore-errors
                                 (mine/runtime/introspect::%get-arglist sym))))
                  (write-message stream
                                 `(:return ,id
                                   (:ok ,(or arglist ""))))))
               (t
                (write-message stream
                               `(:return ,id
                                 (:error "No type info")))))))))
    (error (c)
      (write-message stream
                     `(:return ,id
                       (:error ,(format nil "~A" c)))))))

;;; Server lifecycle

(defvar *server-socket* nil
  "The listening socket for the protocol server.")

(defvar *server-streams* nil
  "Open client connection streams.")

(defvar *server-primary-stream* nil
  "The foreground client connection stream.")

(defvar *server-streams-lock*
  (mine/bindings/thread:make-mutex "mine-server-streams"))

(defvar *server-running* nil
  "Flag controlling the server loop.")

(defun %remember-server-stream (stream)
  (mine/bindings/thread:with-mutex (*server-streams-lock*)
    (unless *server-primary-stream*
      (setf *server-primary-stream* stream))
    (pushnew stream *server-streams* :test #'eq)))

(defun %forget-server-stream (stream)
  (mine/bindings/thread:with-mutex (*server-streams-lock*)
    (when (eq stream *server-primary-stream*)
      (setf *server-primary-stream* nil))
    (setf *server-streams* (remove stream *server-streams* :test #'eq))))

(defun %primary-server-stream-p (stream)
  (mine/bindings/thread:with-mutex (*server-streams-lock*)
    (eq stream *server-primary-stream*)))

(defun %close-server-streams ()
  (let ((streams nil))
    (mine/bindings/thread:with-mutex (*server-streams-lock*)
      (setf streams *server-streams*)
      (setf *server-streams* nil)
      (setf *server-primary-stream* nil))
    (dolist (stream streams)
      (ignore-errors (close stream)))))

(defun %close-server-socket ()
  (when *server-socket*
    (mine/bindings/socket:socket-close *server-socket*)
    (setf *server-socket* nil)))

(defun start-server (port)
  "Start the protocol server on PORT (0 = auto-assign).
Prints the actual port to *standard-output*, then enters the serve loop.
Blocks until the server is shut down."
  (let ((listen-socket (mine/bindings/socket:socket-listen port)))
    (setf *server-socket* listen-socket)
    (setf *server-running* t)
    (let ((actual-port (mine/bindings/socket:socket-local-port listen-socket)))
      ;; Print port so the parent process can read it
      (format t "~D~%" actual-port)
      (force-output *standard-output*)
      (format *error-output* ";; mine runtime server listening on port ~D~%"
              actual-port)
      (force-output *error-output*)
      (unwind-protect
           (mine/runtime/graphics:call-with-host (lambda () (serve-loop listen-socket)))
        (stop-server)))))

(defun %serve-connection (stream)
  "Process messages from one client connection until it closes or quits."
  (when (%primary-server-stream-p stream)
    (%send-background-output-to stream))
  (unwind-protect
       (loop :while *server-running*
             :do (let ((msg (read-message stream)))
                   (cond
                     ((null msg)
                      ;; EOF or read error -- this connection disconnected.
                      (when (%primary-server-stream-p stream)
                        (setf *server-running* nil)
                        (%close-server-socket))
                      (return))
                     (t
                      (let ((result (dispatch-message msg stream)))
                        (when (eq result ':quit)
                          (setf *server-running* nil)
                          (%close-server-socket)
                          (return)))))))
    (when (%primary-server-stream-p stream)
      ;; The runtime ends with its editor connection, however that ends;
      ;; until REPORT-UNHANDLED-ERROR, an error here exited the process.
      (setf *server-running* nil)
      (%close-server-socket)
      (%restore-runtime-output))
    (%forget-server-stream stream)
    (ignore-errors (close stream))))

(defun serve-loop (listen-socket)
  "Accept connections and process each one in its own thread."
  (loop :while *server-running*
        :do (handler-case
                (let ((stream (mine/bindings/socket:socket-accept listen-socket)))
                  (%remember-server-stream stream)
                  (mine/bindings/thread:make-thread
                   "mine-runtime-client"
                   (lambda () (%serve-connection stream))))
              (error ()
                (unless *server-running*
                  (return))))))

(defun stop-server ()
  "Stop the protocol server and close all connections."
  (setf *server-running* nil)
  (%close-server-streams)
  (%close-server-socket))
