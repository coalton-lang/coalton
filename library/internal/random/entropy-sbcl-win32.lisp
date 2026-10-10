;;;; entropy-sbcl-win32.lisp
;;;;
;;;; Operating-system entropy on Windows through BCryptGenRandom with
;;;; the system-preferred generator.

(in-package #:coalton/internal/random)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (sb-alien:load-shared-object "bcrypt.dll"))

(defconstant +bcrypt-use-system-preferred-rng+ 2)

(defconstant +bcrypt-request-limit+ #x40000000
  "The largest request made at once. BCryptGenRandom takes the length as a 32-bit ULONG.")

(defun os-entropy-fill (octets)
  "Fill OCTETS with bytes from the operating system's cryptographically secure random number generator, and return OCTETS."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets))
  (let ((length (length octets)))
    (sb-sys:with-pinned-objects (octets)
      (loop :with sap := (sb-sys:vector-sap octets)
            :for start :of-type fixnum :from 0 :below length :by +bcrypt-request-limit+
            :for count :of-type fixnum := (min +bcrypt-request-limit+ (- length start))
            :for status := (sb-alien:alien-funcall
                            (sb-alien:extern-alien
                             "BCryptGenRandom"
                             (function sb-alien:long
                                       sb-sys:system-area-pointer
                                       sb-sys:system-area-pointer
                                       sb-alien:unsigned-long
                                       sb-alien:unsigned-long))
                            (sb-sys:int-sap 0)
                            (sb-sys:sap+ sap start)
                            count
                            +bcrypt-use-system-preferred-rng+)
            :unless (zerop status)
              :do (error 'coalton/classes:panic
                         :message (format nil "BCryptGenRandom failed with status #x~8,'0X"
                                          (ldb (byte 32 0) status))))))
  octets)
