;;;; generate-ziggurat-tables.lisp
;;;;
;;;; Generate library/random/ziggurat-tables.ct, the layer tables for
;;;; the ziggurat samplers in coalton/random. Run `make ziggurat-tables`
;;;; from the repository root, or load coalton/xmath and then this file.
;;;;
;;;; A ziggurat with N layers covers the area under a decreasing
;;;; density f on [0, oo) with N regions of equal area V: a base strip
;;;; made of the rectangle [0, R] x [0, f(R)] plus the tail beyond R,
;;;; and N - 1 rectangles stacked above it. The layer edges satisfy
;;;;
;;;;     x[1] = R,   x[i+1] = f^-1(V / x[i] + f(x[i])),
;;;;
;;;; and R is the root that makes the topmost edge x[N] equal 0.
;;;;
;;;; Everything is computed with 256-bit BigFloat arithmetic from coalton/xmath and
;;;; rounded to double precision only when written out, so the tables
;;;; are exact to the last bit and do not depend on any Lisp's exp or
;;;; log.

(defpackage #:coalton/scripts/ziggurat
  (:use #:coalton #:coalton-prelude)
  (:local-nicknames
   (#:math #:coalton/math)
   (#:bf #:coalton/xmath/big-float)))

(in-package #:coalton/scripts/ziggurat)

(named-readtables:in-readtable coalton:coalton)

(coalton-toplevel
  (define-type-alias Big bf:BigFloat)

  (declare layers UFix)
  (define layers 256)

  (declare big (Integer -> Big))
  (define (big n) (into n))

  (declare half Big)
  (define half (math:/ (big 1) (big 2)))

  ;; A density, its inverse, and the area V of the base strip as a
  ;; function of R.
  (define-struct Density
    (f         (Big -> Big))
    (f-inverse (Big -> Big))
    (v         (Big -> Big)))

  (declare normal-tail (Big -> Big))
  (define (normal-tail r)
    "The integral from `r` to infinity of exp(-x^2/2), as sqrt(pi/2) minus exp(-r^2/2) times the series for the integral from 0 to `r` scaled by exp(r^2/2), whose terms r^(2n+1) / (1 * 3 * ... * (2n+1)) are all positive."
    (let r2 = (* r r))
    (let tiny = (math:/ (big 1) (big (math:^ 2 300))))
    (let series =
      (rec %sum ((term r) (n (big 1)) (total (big 0)))
        (if (< term (* tiny total))
            total
            (%sum (math:/ (* term r2) (+ n (big 2))) (+ n (big 2)) (+ total term)))))
    (- (math:sqrt (* half math:pi))
       (* (math:exp (math:negate (* half r2))) series)))

  (declare normal Density)
  (define normal
    (let ((f (fn (x) (math:exp (math:negate (* half (* x x)))))))
      (Density f
               (fn (y) (math:sqrt (* (big -2) (math:ln y))))
               (fn (r) (+ (* r (f r)) (normal-tail r))))))

  (declare exponential Density)
  (define exponential
    (let ((f (fn (x) (math:exp (math:negate x)))))
      (Density f
               (fn (y) (math:negate (math:ln y)))
               (fn (r) (* (+ r (big 1)) (f r))))))

  (declare next-edge (Density * Big * Big -> Big))
  (define (next-edge d v x)
    "The density value V / x + f(x) at the top of the layer whose lower edge is `x`."
    (+ (math:/ v x) ((.f d) x)))

  (declare residual (Density * Big -> Big))
  (define (residual d r)
    "One minus the density value at the top of the last layer implied by `r`: zero at the correct R, negative if `r` is too small, and positive if `r` is too large."
    (let v = ((.v d) r))
    (rec %walk ((i 1) (x r))
      (let y = (next-edge d v x))
      (cond
        ((== i (- layers 1)) (- (big 1) y))
        ((>= y (big 1)) (big -1))
        (True (%walk (+ i 1) ((.f-inverse d) y))))))

  (declare solve-r (Density * Big * Big -> Big))
  (define (solve-r d lo hi)
    "Find R in [`lo`, `hi`] by bisection to the working precision."
    (rec %bisect ((k (the UFix 0)) (lo lo) (hi hi))
      (let mid = (* half (+ lo hi)))
      (cond
        ((== k 260) mid)
        ((< (residual d mid) (big 0)) (%bisect (+ k 1) mid hi))
        (True (%bisect (+ k 1) lo mid)))))

  (declare tables (Density * Big * Big -> Tuple3 F64 (List F64) (List F64)))
  (define (tables d lo hi)
    "R, the layer edges, and the density at the edges, rounded to double precision."
    (bf:with-precision
     (fn ()
       (let r = (solve-r d lo hi))
       (let v = ((.v d) r))
       (let xs = (rec %edges ((i 1) (x r) (acc (the (List Big) [r (big 0)])))
                   ;; acc holds x[i], ..., x[1] and a placeholder for x[0].
                   (if (== i (- layers 1))
                       (reverse (Cons (big 0) acc))
                       (let ((next ((.f-inverse d) (next-edge d v x))))
                         (%edges (+ i 1) next (Cons next acc))))))
       (let xs* = (match xs
                    ((Cons _ rest) (Cons (math:/ v ((.f d) r)) rest))
                    ((Nil) Nil)))
       (let fs = (map (fn (x) (if (== x (big 0)) (big 1) ((.f d) x))) xs*))
       (Tuple3 (bf:round-to-f64 r)
               (map bf:round-to-f64 xs*)
               (map bf:round-to-f64 fs)))
     :precision 256)))

(cl:defun dyadic (x)
  "The exact representation of the double float X as #[m e], with X = m 2^e."
  (cl:multiple-value-bind (m e sign) (cl:integer-decode-float x)
    (cl:format cl:nil "#[~D ~D]" (cl:* sign m) e)))

(cl:defun write-table (stream name values cl:&key last)
  (cl:format stream "~%  (declare ~A (array:LispArray F64))~%  (define ~A~%    (%dyadic-table~%     [" name name)
  (cl:loop :for (value . rest) :on values
           :for i :from 1
           :do (cl:write-string (dyadic value) stream)
               (cl:when rest
                 (cl:if (cl:zerop (cl:mod i 3))
                        (cl:format stream "~%      ")
                        (cl:write-char #\Space stream))))
  (cl:format stream "]))~:[~;)~]~%" last))

(cl:defun table-parts (tuple)
  (cl:values (coalton (.first (lisp (-> (Tuple3 F64 (List F64) (List F64))) () tuple)))
             (coalton (.second (lisp (-> (Tuple3 F64 (List F64) (List F64))) () tuple)))
             (coalton (.third (lisp (-> (Tuple3 F64 (List F64) (List F64))) () tuple)))))

(cl:defun generate (pathname)
  (cl:let ((cl:*read-default-float-format* 'cl:single-float))
    (cl:multiple-value-bind (nr nx nf)
        (table-parts (coalton (tables normal (big 3) (big 4))))
      (cl:multiple-value-bind (er ex ef)
          (table-parts (coalton (tables exponential (big 6) (big 9))))
        (cl:with-open-file (s pathname :direction :output :if-exists :supersede)
          (cl:format s ";;;; ziggurat-tables.ct
;;;;
;;;; Generated by scripts/generate-ziggurat-tables.lisp. Do not edit.
;;;;
;;;; Layer edges X[0..256] and unnormalized densities F[i] = f(X[i]) of
;;;; 256-layer ziggurats for the standard normal density exp(-x^2/2)
;;;; and the standard exponential density exp(-x). X[0] is the width of
;;;; a rectangle with the area of the base strip, X[1] = R is where the
;;;; tail starts, and X[256] = 0.
;;;;
;;;; Each value is written exactly as #[m e], meaning m 2^e, because
;;;; not every Lisp reads decimal floats with correct rounding.

(in-package #:coalton/random)

#+coalton-release
(cl:declaim #.coalton-impl/settings:*coalton-optimize-library*)

(coalton-toplevel
  (declare %dyadic (#[Integer Integer] -> F64))
  (define (%dyadic pair)
    \"The float m 2^e for the pair #[m e], where |m| < 2^53. Both steps are exact.\"
    (match pair
      ((Tuple m e) (* (the F64 (from-int m)) (math:^^ 2d0 e)))))

  (declare %dyadic-table (List #[Integer Integer] -> array:LispArray F64))
  (define (%dyadic-table pairs)
    (into (map %dyadic pairs)))

  (declare %normal-r F64)
  (define %normal-r (%dyadic ~A))
" (dyadic nr))
          (write-table s "%normal-x" nx)
          (write-table s "%normal-f" nf)
          (cl:format s "~%  (declare %exponential-r F64)~%  (define %exponential-r (%dyadic ~A))~%" (dyadic er))
          (write-table s "%exponential-x" ex)
          (write-table s "%exponential-f" ef :last cl:t))
        (cl:format cl:t "normal R = ~S~%exponential R = ~S~%" nr er)))))

(generate (cl:merge-pathnames "library/random/ziggurat-tables.ct" (uiop:getcwd)))
