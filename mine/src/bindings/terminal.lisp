;;;; terminal.lisp -- Terminal I/O bindings over miser-term.
;;;;
;;;; Thin wrapper over miser-term providing terminal lifecycle, raw input,
;;;; output, and size queries (including Windows pipe-mode size overrides
;;;; when running under the mine-app desktop wrapper).

(defpackage #:mine/bindings/terminal
  (:use #:cl)
  (:export
   #:terminal-enable-raw-mode
   #:terminal-disable-raw-mode
   #:terminal-get-size
   #:terminal-set-pipe-size
   #:terminal-read-bytes
   #:terminal-write-string
   #:terminal-flush
   #:terminal-reset-for-image-save))

(in-package #:mine/bindings/terminal)

(defconstant +read-buf-size+ 4096)

(defvar *read-buf* nil
  "Reusable raw byte buffer for MISER-TERM:READ-BYTES.")

(defvar *pipe-rows* nil
  "Pipe-mode terminal rows (set by CSI 8;rows;cols t under Windows mine-app).")

(defvar *pipe-cols* nil
  "Pipe-mode terminal cols (set by CSI 8;rows;cols t under Windows mine-app).")

(defun %ensure-read-buf ()
  (or *read-buf*
      (setf *read-buf*
            (make-array +read-buf-size+ :element-type '(unsigned-byte 8)))))

;;; Lifecycle

(defun terminal-enable-raw-mode ()
  "Enable raw terminal mode (no echo, no canonical processing, no signals)."
  (miser-term:enable-raw-mode)
  (values))

(defun terminal-disable-raw-mode ()
  "Restore the terminal to its original state."
  (miser-term:disable-raw-mode)
  (values))

;;; Size

(defun terminal-set-pipe-size (rows cols)
  "Set pipe-mode terminal size (used on Windows when running under mine-app)."
  (setf *pipe-rows* rows
        *pipe-cols* cols)
  (values))

(defun terminal-get-size ()
  "Return (VALUES rows cols).
Priority: pipe override > miser-term:terminal-size > COLUMNS/LINES env > 24x80."
  (when (and *pipe-rows* *pipe-cols*)
    (return-from terminal-get-size (values *pipe-rows* *pipe-cols*)))
  (multiple-value-bind (rows cols) (miser-term:terminal-size)
    (when (and rows cols)
      (return-from terminal-get-size (values (max 1 rows) (max 1 cols)))))
  (let ((env-cols (parse-integer (or (miser-sys:getenv "COLUMNS") "") :junk-allowed t))
        (env-lines (parse-integer (or (miser-sys:getenv "LINES") "") :junk-allowed t)))
    (when (and env-cols env-lines (plusp env-cols) (plusp env-lines))
      (return-from terminal-get-size (values env-lines env-cols))))
  (values 24 80))

;;; Input

(defun terminal-read-bytes (timeout-ms)
  "Read available bytes from stdin with TIMEOUT-MS millisecond wait.
If TIMEOUT-MS is NIL, wait indefinitely.
Returns (VALUES byte-vector count event) where EVENT is one of
:DATA, :RESIZE, :TIMEOUT, :EOF, or :INTERRUPTED."
  (let ((timeout-secs (cond
                        ((null timeout-ms) nil)
                        ((plusp timeout-ms) (/ timeout-ms 1000.0d0))
                        (t 0)))
        (buf (%ensure-read-buf)))
    (multiple-value-bind (count event)
        (miser-term:read-bytes buf :timeout timeout-secs)
      (cond
        ((and (eq event ':data) (plusp count))
         (let ((result (make-array count :element-type '(unsigned-byte 8))))
           (replace result buf :end2 count)
           (values result count ':data)))
        (t
         (values nil 0 event))))))

;;; Output

(defun terminal-write-string (s)
  "Write string S to the terminal."
  (write-string s *standard-output*)
  (values))

(defun terminal-flush ()
  "Flush terminal output."
  (force-output *standard-output*)
  (values))

;;; Image save

(defun terminal-reset-for-image-save ()
  "Reset transient terminal state before saving an executable image."
  (setf *read-buf* nil
        *pipe-rows* nil
        *pipe-cols* nil)
  (values))
