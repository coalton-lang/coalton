;;;; hash-defining-macros.lisp
;;;;
;;;; Ordinarily we would like to interleave these macros definitions
;;;; with LISP-TOPLEVEL in Coalton code. However, due to issue #1408,
;;;; nuances of when things get evaluated and whether they persist in
;;;; FASLs linger. In the mean time, we define the Lisp macros
;;;; separately before being used by Coalton.
;;;;
;;;; See also num-defining-macros.lisp
;;;;
;;;; NOTE: This package is not intended to be used by users.

(defpackage #:coalton/math/hash-defining-macros
  (:nicknames
   #:coalton-library/math/hash-defining-macros)
  (:use
   #:coalton
   #:coalton/classes)
  (:export
   #:define-sxhash-hasher))

(in-package #:coalton/math/hash-defining-macros)

(cl:defmacro define-sxhash-hasher (type cl:&aux
                                   (float-zero (cl:case type (F32 0.0f0) (F64 0.0d0)))
                                   (flushable (cl:and (cl:member type '(Boolean Char String Hash Integer
                                                                        Bit U8 U16 U32 U64 UFix
                                                                        I8 I16 I32 I64 IFix))
                                                      cl:t)))
  "Define a Hash instance using CL:SXHASH, treating signed float zeros alike."
  `(define-instance (Hash ,type)
     (inline)
     (define (hash item)
       (lisp (:clonable cl:t :flushable ,flushable) (-> Hash) (item)
         ;; EQL recognizes negative zero without an arithmetic comparison on NaNs.
         (cl:sxhash ,(cl:if float-zero
                            `(cl:if (cl:eql item ,(cl:- float-zero)) ,float-zero item)
                            'item))))))
