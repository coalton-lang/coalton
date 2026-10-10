;;;; entropy-portable.lisp
;;;;
;;;; Operating-system entropy for Lisps without a foreign-function
;;;; backend here. Reads /dev/urandom, so it works on Unix only. On
;;;; Linux, /dev/urandom can return bytes before the kernel's entropy
;;;; pool is first initialized early in boot.

(in-package #:coalton/internal/random)

(defun os-entropy-fill (octets)
  "Fill OCTETS with bytes from the operating system's cryptographically secure random number generator, and return OCTETS."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets))
  (unless (zerop (length octets))
    (handler-case
        (with-open-file (stream "/dev/urandom" :element-type '(unsigned-byte 8))
          (let ((end (read-sequence octets stream)))
            (unless (= end (length octets))
              (error 'coalton/classes:panic
                     :message "/dev/urandom returned fewer bytes than requested"))))
      ((or file-error stream-error) (condition)
        (error 'coalton/classes:panic
               :message (format nil "No operating-system entropy source is available: ~A"
                                condition)))))
  octets)
