;;;; num-defining-macros.lisp
;;;;
;;;; Ordinarily we would like to interleave these macros definitions
;;;; with LISP-TOPLEVEL in Coalton code. However, due to issue #1408,
;;;; nuances of when things get evaluated and whether they persist in
;;;; FASLs linger. In the mean time, we define the Lisp macros
;;;; separately before being used by Coalton.
;;;;
;;;; See also hash-defining-macros.lisp
;;;;
;;;; NOTE: This package is not intended to be used by users.

(defpackage #:coalton/math/num-defining-macros
  (:nicknames
   #:coalton-library/math/num-defining-macros)
  (:use
   #:coalton
   #:coalton/builtin
   #:coalton/classes
   #:coalton/functions
   #:coalton/utils
   #:coalton/math/arith)
  (:local-nicknames
   (#:ff #:float-features)
   (#:bits #:coalton/bits))
  (:export
   #:+fixnum-bits+
   #:+unsigned-fixnum-bits+
   #:%wrap-signed
   #:define-eq
   #:define-ord
   #:define-float-ord
   #:define-num-checked
   #:%handle-8bit-overflow
   #:%handle-16bit-overflow
   #:%handle-32bit-overflow
   #:%handle-64bit-overflow
   #:%handle-fixnum-overflow
   #:define-num-wrapping
   #:define-num-float
   #:define-float-fraction-conversion
   #:define-reciprocable-float
   #:define-dividable-float
   #:define-bits-unbounded
   #:define-bits-unsigned
   #:define-bits-signed
   #:define-default-num))

(in-package #:coalton/math/num-defining-macros)

(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:defconstant +unsigned-fixnum-bits+
    (cl:integer-length cl:most-positive-fixnum))
  (cl:defconstant +fixnum-bits+
    (cl:1+ +unsigned-fixnum-bits+)))


;;; Utilities to define Eq types.
(cl:defmacro define-eq (type cl:&key floatp)
  `(define-instance (Eq ,type)
     (inline)
     (define (== a b)
       (coalton++:unsafe
         (lisp ,(coalton/math/arith::%native-real-options type) (-> Boolean) (a b)
           ;; Use cl:= so that (== 0.0 -0.0) => True
           (cl:and ,@(cl:when floatp
                       '((cl:not (ff:float-nan-p a)) (cl:not (ff:float-nan-p b))))
                   (cl:= a b)))))))


;;; Utilities to define Ord types.
(cl:defmacro define-float-ord (type)
  (cl:let ((less (coalton-impl/util:mksym cl:t type "-<")))
    `(progn
       (define-instance (Ord ,type)
         (inline)
         (define (<=> a b)
           (cond
             ((nan? a) (if (nan? b) EQ LT))
             ((nan? b) GT)
             (True
              (lisp (-> Ordering) (a b)
                (cl:cond ((cl:< a b) LT) ((cl:> a b) GT) (cl:t EQ)))))))

       ;; Guard both operands before CL:<, which can trap on NaN. Derive
       ;; the other operations from this order, choosing B on min/max ties.
       ,@(cl:loop :for (op result body) :in
                    `((< Boolean
                         (coalton++:unsafe
                           (lisp ,(coalton/math/arith::%native-real-options type) (-> Boolean) (a b)
                             (to-boolean (cl:and (cl:not (ff:float-nan-p b))
                                                 (cl:or (ff:float-nan-p a) (cl:< a b)))))))
                      (> Boolean (,less b a))
                      (<= Boolean (not (,less b a)))
                      (>= Boolean (not (,less a b)))
                      (min ,type (if (,less a b) a b))
                      (max ,type (if (,less b a) a b)))
                  :for spec := (coalton-impl/util:mksym cl:t type "-" op)
                  :append `((specialize ,op ,spec (,type * ,type -> ,result))
                            (inline)
                            (declare ,spec (,type * ,type -> ,result))
                            (define (,spec a b) ,body))))))

(cl:defmacro define-ord (type)
  (cl:let ((options (coalton/math/arith::%native-real-options type))
           (>-spec (coalton-impl/util:mksym cl:t type "->"))
           (>=-spec (coalton-impl/util:mksym cl:t type "->="))
           (<-spec (coalton-impl/util:mksym cl:t type "-<"))
           (<=-spec (coalton-impl/util:mksym cl:t type "-<="))
           (min-spec (coalton-impl/util:mksym cl:t type "-MIN"))
           (max-spec (coalton-impl/util:mksym cl:t type "-MAX")))

    ;; Generates the instance and specializations to use more direct
    ;; comparison functions when possible.

    `(progn
       (define-instance (Ord ,type)
         (inline)
         (define (<=> a b)
           (coalton++:unsafe
             (lisp ,options (-> Ordering) (a b)
               (cl:cond
                 ((cl:< a b)
                  LT)
                 ((cl:> a b)
                  GT)
                 (cl:t
                  EQ))))))

       (specialize > ,>-spec (,type * ,type -> Boolean))
       (inline)
       (declare ,>-spec (,type * ,type -> Boolean))
       (define (,>-spec a b)
         (coalton++:unsafe
           (lisp ,options (-> Boolean) (a b)
             (to-boolean (cl:> a b)))))

       (specialize >= ,>=-spec (,type * ,type -> Boolean))
       (inline)
       (declare ,>=-spec (,type * ,type -> Boolean))
       (define (,>=-spec a b)
         (coalton++:unsafe
           (lisp ,options (-> Boolean) (a b)
             (to-boolean (cl:>= a b)))))

       (specialize < ,<-spec (,type * ,type -> Boolean))
       (inline)
       (declare ,<-spec (,type * ,type -> Boolean))
       (define (,<-spec a b)
         (coalton++:unsafe
           (lisp ,options (-> Boolean) (a b)
             (to-boolean (cl:< a b)))))

       (specialize <= ,<=-spec (,type * ,type -> Boolean))
       (inline)
       (declare ,<=-spec (,type * ,type -> Boolean))
       (define (,<=-spec a b)
         (coalton++:unsafe
           (lisp ,options (-> Boolean) (a b)
             (to-boolean (cl:<= a b)))))

       (specialize min ,min-spec (,type * ,type -> ,type))
       (inline)
       (declare ,min-spec (,type * ,type -> ,type))
       (define (,min-spec a b)
         (coalton++:unsafe
           (lisp ,options (-> ,type) (a b)
             (cl:min a b))))

       (specialize max ,max-spec (,type * ,type -> ,type))
       (inline)
       (declare ,max-spec (,type * ,type -> ,type))
       (define (,max-spec a b)
         (coalton++:unsafe
           (lisp ,options (-> ,type) (a b)
             (cl:max a b)))))))


;;; Utilities to define integer overflow and wrapping Num instances.
(cl:declaim (cl:inline %unsigned->signed))
(cl:defun %unsigned->signed (bits x)
  ;; This is the two's complement conversion of X (interpreted as BITS
  ;; bits) to a signed integer (as a Lisp object).
  (cl:-
   (cl:ldb (cl:byte (cl:1- bits) 0) x)
   (cl:dpb 0 (cl:byte (cl:1- bits) 0) x)))

(cl:defmacro %define-overflow-handler (name bits)
  `(cl:progn
     (cl:declaim (cl:inline ,name))
     (cl:defun ,name (value)
       (cl:typecase value
         ((cl:signed-byte ,bits) value)
         (cl:otherwise
          (cl:cerror "Continue, wrapping around."
                     ,(cl:format cl:nil "Signed value overflowed ~D bits." bits))
          (%unsigned->signed ,bits (cl:mod value ,(cl:expt 2 bits))))))))


(%define-overflow-handler %handle-8bit-overflow 8)
(%define-overflow-handler %handle-16bit-overflow 16)
(%define-overflow-handler %handle-32bit-overflow 32)
(%define-overflow-handler %handle-64bit-overflow 64)
(%define-overflow-handler %handle-fixnum-overflow #.+fixnum-bits+)

(cl:defmacro define-num-checked (type overflow-handler cl:&aux
                                 (flushable (cl:and (cl:eq type 'Integer)
                                                    (cl:eq overflow-handler 'cl:identity))))
  "Define numeric operations and their class instances for TYPE, signaling on overflow."
  `(progn
     (define-instance (HasAdd ,type)
       (inline)
       (define (+ a b)
         (coalton++:unsafe
           (lisp (:clonable cl:t :flushable ,flushable) (-> ,type) (a b)
             (,overflow-handler (cl:+ a b))))))

     (define-instance (Additive ,type)
       (define zero
         (coalton++:unsafe
           (lisp (:clonable cl:t :flushable cl:t) (-> ,type) () 0))))

     (define-instance (AdditiveGroup ,type)
       (inline)
       (define (- a b)
         (coalton++:unsafe
           (lisp (:clonable cl:t :flushable ,flushable) (-> ,type) (a b)
             (,overflow-handler (cl:- a b)))))

       (inline)
       (define (neg a)
         (coalton++:unsafe
           (lisp (:clonable cl:t :flushable ,flushable) (-> ,type) (a)
             (,overflow-handler (cl:- a))))))

     (define-instance (HasMul ,type)
       (inline)
       (define (* a b)
         (coalton++:unsafe
           (lisp (:clonable cl:t :flushable ,flushable) (-> ,type) (a b)
             (,overflow-handler (cl:* a b))))))

     (define-instance (Multiplicative ,type)
       (define one
         (coalton++:unsafe
           (lisp (:clonable cl:t :flushable cl:t) (-> ,type) () 1))))

     (define-instance (Semiring ,type))

     (define-instance (Ring ,type)
       (inline)
       (define (from-int x)
         (coalton++:unsafe
           (lisp (:clonable cl:t :flushable ,flushable) (-> ,type) (x)
             (,overflow-handler x)))))

     (define-instance (CommutativeRing ,type))
     (define-instance (Num ,type))

     (define-instance (Scale ,type ,type)
       (inline)
       (define (scale a b) (* a b)))

     (define-instance (Module ,type ,type))

     (define-instance (ConjugateRing ,type)
       (inline)
       (define (conjugate x) x))))

(cl:defmacro define-num-wrapping (type bits)
  "Define numeric operations and their class instances for TYPE, wrapping on overflow."
  `(progn
     (define-instance (HasAdd ,type)
       (inline)
       (define (+ a b)
         (coalton++:unsafe
           (lisp (:clonable cl:t :flushable cl:t) (-> ,type) (a b)
             (cl:values (cl:mod (cl:+ a b) ,(cl:expt 2 bits)))))))

     (define-instance (Additive ,type)
       (define zero
         (coalton++:unsafe
           (lisp (:clonable cl:t :flushable cl:t) (-> ,type) () 0))))

     (define-instance (AdditiveGroup ,type)
       (inline)
       (define (- a b)
         (coalton++:unsafe
           (lisp (:clonable cl:t :flushable cl:t) (-> ,type) (a b)
             (cl:values (cl:mod (cl:- a b) ,(cl:expt 2 bits))))))

       (inline)
       (define (neg a)
         (coalton++:unsafe
           (lisp (:clonable cl:t :flushable cl:t) (-> ,type) (a)
             (cl:values (cl:mod (cl:- a) ,(cl:expt 2 bits)))))))

     (define-instance (HasMul ,type)
       (inline)
       (define (* a b)
         (coalton++:unsafe
           (lisp (:clonable cl:t :flushable cl:t) (-> ,type) (a b)
             (cl:values (cl:mod (cl:* a b) ,(cl:expt 2 bits)))))))

     (define-instance (Multiplicative ,type)
       (define one
         (coalton++:unsafe
           (lisp (:clonable cl:t :flushable cl:t) (-> ,type) () 1))))

     (define-instance (Semiring ,type))

     (define-instance (Ring ,type)
       (inline)
       (define (from-int x)
         (coalton++:unsafe
           (lisp (:clonable cl:t :flushable cl:t) (-> ,type) (x)
             (cl:values (cl:mod x ,(cl:expt 2 bits)))))))

     (define-instance (CommutativeRing ,type))
     (define-instance (Num ,type))

     (define-instance (Scale ,type ,type)
       (inline)
       (define (scale a b) (* a b)))

     (define-instance (Module ,type ,type))

     (define-instance (ConjugateRing ,type)
       (inline)
       (define (conjugate x) x))))


;;; Float Num instances.
(cl:defmacro define-num-float (type lisp-type plus-inf minus-inf)
  "Define the floating-point numeric operations and their class instances for TYPE."

  ;;
  ;; CCL has a tendency to re-enable float traps. The explicit float
  ;; trap masking keeps the test suite working during interactive
  ;; development.
  ;;
  ;; Allegro appears to have some checks that make some arithmetic
  ;; functions error on some inputs. The explicit checks in division
  ;; keep the behavior consistent with IEEE 754.
  ;;

  `(progn
     (define-instance (HasAdd ,type)
       (inline)
       (define (+ a b)
         (coalton++:unsafe
           (lisp (:clonable cl:t :flushable cl:t) (-> ,type) (a b)
             (#+(not ccl) cl:progn
                #+ccl ff:with-float-traps-masked #+ccl cl:t
                (cl:+ a b))))))

     (define-instance (Additive ,type)
       (define zero
         (coalton++:unsafe
           (lisp (:clonable cl:t :flushable cl:t) (-> ,type) () ,(cl:coerce 0 lisp-type)))))

     (define-instance (AdditiveGroup ,type)
       (inline)
       (define (- a b)
         (coalton++:unsafe
           (lisp (:clonable cl:t :flushable cl:t) (-> ,type) (a b)
             (#+(not ccl) cl:progn
                #+ccl ff:with-float-traps-masked #+ccl cl:t
                (cl:- a b)))))

       (inline)
       (define (neg a)
         (coalton++:unsafe
           (lisp (:clonable cl:t :flushable cl:t) (-> ,type) (a)
             (#+(not ccl) cl:progn
                #+ccl ff:with-float-traps-masked #+ccl cl:t
                (cl:- a))))))

     (define-instance (HasMul ,type)
       (inline)
       (define (* a b)
         (coalton++:unsafe
           (lisp (:clonable cl:t :flushable cl:t) (-> ,type) (a b)
             (#+(not ccl) cl:progn
                #+ccl ff:with-float-traps-masked #+ccl cl:t
                (cl:* a b))))))

     (define-instance (Multiplicative ,type)
       (define one
         (coalton++:unsafe
           (lisp (:clonable cl:t :flushable cl:t) (-> ,type) () ,(cl:coerce 1 lisp-type)))))

     (define-instance (Semiring ,type))

     (define-instance (Ring ,type)
       (inline)
       (define (from-int x)
         (lisp (:clonable cl:t :flushable cl:t) (-> ,type) (x)
           (cl:or (cl:ignore-errors (cl:coerce x ',lisp-type))
                  (cl:if (cl:< x 0)
                         ,minus-inf
                         ,plus-inf)))))

     (define-instance (CommutativeRing ,type))
     (define-instance (Num ,type))

     (define-instance (Scale ,type ,type)
       (inline)
       (define (scale a b) (* a b)))

     (define-instance (Module ,type ,type))

     (define-instance (ConjugateRing ,type)
       (inline)
       (define (conjugate x) x))))


;;; Utility to define type -> Fraction conversions.
(cl:defmacro define-float-fraction-conversion (type)
  `(define-instance (TryInto ,type Fraction)
     (inline)
     (define (try-into x)
       (if (finite? x)
           (Some (coalton++:unsafe
                   (lisp (:clonable cl:t :flushable cl:t) (-> Fraction) (x) (cl:rational x))))
           None))))


;;; Utility to define Reciprocable instances on floats.
(cl:defmacro define-reciprocable-float (type)
  `(progn
     (define-instance (Reciprocable ,type)
       (inline)
       (define (/ x y)
         (cond
           #+allegro
           ((or (nan? x)
                (nan? y))
            nan)

           #+allegro
           ((and (== x 0) (== y 0))
            nan)

           #+allegro
           ((and (positive? x) (== y 0))
            infinity)

           #+allegro
           ((and (negative? x) (== y 0))
           negative-infinity)

           (True
            (lisp (:clonable cl:t :flushable cl:t) (-> ,type) (x y)
              (#+(not ccl) cl:progn
                 #+ccl ff:with-float-traps-masked #+ccl cl:t
                 (cl:/ x y))))))

       (inline)
       (define (recip x)
         (cond
           #+allegro
           ((== x 0)
           infinity)

           (True
            (lisp (:clonable cl:t :flushable cl:t) (-> ,type) (x)
              (#+(not ccl) cl:progn
                 #+ccl ff:with-float-traps-masked #+ccl cl:t
                 (cl:/ x)))))))

     (define-instance (HermitianForm ,type ,type)
       (inline)
       (define (inner-product a b) (* a b)))))

(cl:defmacro define-dividable-float (type lisp-type)
  `(define-instance (Dividable Integer ,type)
     (inline)
       (define (general/ x y)
         (if (== y 0)
             (/ (from-int x) (from-int y))
           ;; The fallback compiles Coalton expressions in the enclosing compiler environment.
           (lisp (-> ,type) (x y)
             (cl:or (cl:ignore-errors (cl:coerce (cl:/ x y) ',lisp-type))
                    (cl:if (cl:eq (cl:< x 0) (cl:< y 0))
                           (coalton (the ,type infinity))
                           (coalton (the ,type negative-infinity)))))))))


;;; Utilities to define Bits instances. Each implements the semantics
;;; documented on the BITS class: compute on unbounded integers, then
;;; reduce modulo 2^WIDTH into the type.

(cl:defmacro define-bits-unbounded (type)
  "Define a `Bits` instance for TYPE, whose values are all the integers."
  `(define-instance (bits:Bits ,type)
     (inline)
     (define (bits:and a b)
       (coalton++:unsafe
         (lisp (:clonable cl:t :flushable cl:t) (-> ,type) (a b)
           (cl:logand a b))))

     (inline)
     (define (bits:or a b)
       (coalton++:unsafe
         (lisp (:clonable cl:t :flushable cl:t) (-> ,type) (a b)
           (cl:logior a b))))

     (inline)
     (define (bits:xor a b)
       (coalton++:unsafe
         (lisp (:clonable cl:t :flushable cl:t) (-> ,type) (a b)
           (cl:logxor a b))))

     (inline)
     (define (bits:not a)
       (coalton++:unsafe
         (lisp (:clonable cl:t :flushable cl:t) (-> ,type) (a)
           (cl:lognot a))))

     (inline)
     (define (bits:shift k a)
       (coalton++:unsafe
         (lisp (:clonable cl:t) (-> ,type) (k a)
           (cl:ash a k))))))

;;; The fixed-width bodies are written so that SBCL's modular arithmetic
;;; turns them into machine instructions, and the guards on the shift
;;; count fold away when the count is a constant. Below 64 bits, shifts
;;; clamp the count to the width instead of testing it, which keeps them
;;; free of branches: a shift by the width is still a single machine
;;; shift, and the mask then clears the result. At 64 bits that shift is
;;; not available, so counts of 64 or more are tested.

(cl:defmacro %wrap-signed (width form)
  "Reinterpret FORM, an integer in [0, 2^WIDTH), as a signed WIDTH-bit integer."
  #+sbcl
  `(sb-c::mask-signed-field ,width ,form)
  #-sbcl
  (cl:let ((value (cl:gensym "VALUE")))
    `(cl:let ((,value ,form))
       (cl:if (cl:logbitp ,(cl:1- width) ,value)
              (cl:- ,value ,(cl:ash 1 width))
              ,value))))

(cl:defmacro define-bits-unsigned (type width)
  "Define a total `Bits` instance for TYPE, the unsigned integers of WIDTH bits."
  (cl:let ((mask (cl:1- (cl:ash 1 width))))
    `(define-instance (bits:Bits ,type)
       (inline)
       (define (bits:and a b)
         (coalton++:unsafe
           (lisp (:clonable cl:t :flushable cl:t) (-> ,type) (a b)
             (cl:logand a b))))

       (inline)
       (define (bits:or a b)
         (coalton++:unsafe
           (lisp (:clonable cl:t :flushable cl:t) (-> ,type) (a b)
             (cl:logior a b))))

       (inline)
       (define (bits:xor a b)
         (coalton++:unsafe
           (lisp (:clonable cl:t :flushable cl:t) (-> ,type) (a b)
             (cl:logxor a b))))

       (inline)
       (define (bits:not a)
         (coalton++:unsafe
           (lisp (:clonable cl:t :flushable cl:t) (-> ,type) (a)
             (cl:logxor a ,mask))))

       (inline)
       (define (bits:shift k a)
         (coalton++:unsafe
           (lisp (:clonable cl:t :flushable cl:t) (-> ,type) (k a)
             ,(cl:if (cl:< width 64)
                     `(cl:if (cl:<= k 0)
                             (cl:ash a (cl:max k ,(cl:- width)))
                             (cl:logand (cl:ash a (cl:min k ,width)) ,mask))
                     `(cl:cond
                        ((cl:<= k 0) (cl:if (cl:> k ,(cl:- width)) (cl:ash a k) 0))
                        ((cl:< k ,width) (cl:logand (cl:ash a k) ,mask))
                        (cl:t 0)))))))))

(cl:defmacro define-bits-signed (type width)
  "Define a total `Bits` instance for TYPE, the two's-complement signed integers of WIDTH bits."
  (cl:let ((mask (cl:1- (cl:ash 1 width))))
    `(define-instance (bits:Bits ,type)
       (inline)
       (define (bits:and a b)
         (coalton++:unsafe
           (lisp (:clonable cl:t :flushable cl:t) (-> ,type) (a b)
             (cl:logand a b))))

       (inline)
       (define (bits:or a b)
         (coalton++:unsafe
           (lisp (:clonable cl:t :flushable cl:t) (-> ,type) (a b)
             (cl:logior a b))))

       (inline)
       (define (bits:xor a b)
         (coalton++:unsafe
           (lisp (:clonable cl:t :flushable cl:t) (-> ,type) (a b)
             (cl:logxor a b))))

       (inline)
       (define (bits:not a)
         (coalton++:unsafe
           (lisp (:clonable cl:t :flushable cl:t) (-> ,type) (a)
             (cl:lognot a))))

       ;; Left shifts are done on the unsigned bit pattern because SBCL
       ;; compiles a masked unsigned ASH to a single shift instruction,
       ;; whereas masking a signed ASH directly allocates a bignum.
       (inline)
       (define (bits:shift k a)
         (coalton++:unsafe
           (lisp (:clonable cl:t :flushable cl:t) (-> ,type) (k a)
             ,(cl:if (cl:< width 64)
                     `(cl:if (cl:<= k 0)
                             (cl:ash a (cl:max k ,(cl:- 1 width)))
                             (%wrap-signed ,width
                                           (cl:logand (cl:ash (cl:logand a ,mask) (cl:min k ,width))
                                                      ,mask)))
                     `(cl:cond
                        ((cl:<= k 0)
                         (cl:if (cl:> k ,(cl:- width)) (cl:ash a k) (cl:ash a ,(cl:- 1 width))))
                        ((cl:< k ,width)
                         (%wrap-signed ,width (cl:logand (cl:ash (cl:logand a ,mask) k) ,mask)))
                        (cl:t 0)))))))))

;;; Utility to define Default instances.
(cl:defmacro define-default-num (type)
  `(define-instance (Default ,type)
     (inline)
     (define (default) 0)))
