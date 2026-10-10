;;;; sbcl.lisp
;;;;
;;;; MULTIPLY-HIGH-64 for 64-bit SBCL, which compiles it to a single
;;;; instruction.

(in-package #:coalton/internal/random)

(declaim (inline multiply-high-64))

(defun multiply-high-64 (a b)
  "Return the high 64 bits of the 128-bit product of A and B."
  (declare (type (unsigned-byte 64) a b))
  (sb-kernel:%multiply-high a b))
