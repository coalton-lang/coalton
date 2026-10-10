;;;; entropy-sbcl-unix.lisp
;;;;
;;;; Operating-system entropy on Unix through getentropy(3), which
;;;; Linux (glibc 2.25 and later), macOS, and the BSDs provide. It
;;;; needs no file descriptor.

(in-package #:coalton/internal/random)

(defconstant +getentropy-limit+ 256
  "The largest request getentropy(3) accepts.")

(defun os-entropy-fill (octets)
  "Fill OCTETS with bytes from the operating system's cryptographically secure random number generator, and return OCTETS."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets))
  (let ((length (length octets)))
    (sb-sys:with-pinned-objects (octets)
      (loop :with sap := (sb-sys:vector-sap octets)
            :for start :of-type fixnum :from 0 :below length :by +getentropy-limit+
            :for count :of-type fixnum := (min +getentropy-limit+ (- length start))
            :unless (zerop (sb-alien:alien-funcall
                            (sb-alien:extern-alien
                             "getentropy"
                             (function sb-alien:int
                                       sb-sys:system-area-pointer
                                       sb-alien:unsigned-long))
                            (sb-sys:sap+ sap start)
                            count))
              :do (error 'coalton/classes:panic
                         :message (format nil "getentropy failed: ~A"
                                          (sb-int:strerror (sb-alien:get-errno)))))))
  octets)
