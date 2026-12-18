;;;; entropy-miser.lisp
;;;;
;;;; Operating-system entropy on Miser through MISER-SYS:FILL-RANDOM-BYTES.

(in-package #:coalton/internal/random)

(defun os-entropy-fill (octets)
  "Fill OCTETS with bytes from the operating system's cryptographically secure random number generator, and return OCTETS."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets))
  (unless (zerop (length octets))
    (handler-case
        (miser-sys:fill-random-bytes octets)
      (error (condition)
        (error 'coalton/classes:panic
               :message (format nil "No operating-system entropy source is available: ~A"
                                condition)))))
  octets)
