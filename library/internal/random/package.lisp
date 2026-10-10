;;;; package.lisp
;;;;
;;;; The parts of coalton/random that cannot be written in Coalton: a
;;;; 64-bit multiply-high instruction, and access to the operating
;;;; system's entropy source.

(defpackage #:coalton/internal/random
  (:use #:cl)
  (:export
   #:multiply-high-64
   #:os-entropy-fill))
