(cl:in-package #:coalton-native-tests)

(named-readtables:in-readtable coalton:coalton)

;;; Tests for coalton/random. Statistical tests use fixed seeds, so
;;; they are deterministic, and their thresholds are far enough out
;;; in the tails that a correct implementation passes them with any
;;; seed with overwhelming probability. Tests of exact behavior use a
;;; scripted source that produces given words.

(coalton-toplevel
  (declare random-test-float (UFix -> F64))
  (define (random-test-float n)
    (lisp (-> F64) (n) (cl:coerce n 'cl:double-float)))

  (declare random-test-u64-float (U64 -> F64))
  (define (random-test-u64-float n)
    (lisp (-> F64) (n) (cl:coerce n 'cl:double-float)))

  (declare random-test-seeded (U64 -> rand:Xoshiro256))
  (define (random-test-seeded seed)
    (rand:seed-from-u64 seed))

  (declare random-test-words (rand:RandomSource :src => :src * UFix -> List U64))
  (define (random-test-words src n)
    [(rand:draw-u64! src) :for _ :below n])

  (declare random-test-state (rand:Xoshiro256 -> List U64))
  (define (random-test-state gen)
    (match (rand:xoshiro256-state gen)
      ((Tuple4 s0 s1 s2 s3) [s0 s1 s2 s3])))

  (declare random-test-panics? ((Void -> :a) -> Boolean))
  (define (random-test-panics? thunk)
    (catch (progn (thunk) False)
      ((the Panic _) True)))

  (declare random-test-chi-squared (List UFix * F64 -> F64))
  (define (random-test-chi-squared counts expected)
    "The chi-squared statistic of observed `counts` that are each expected to be `expected`."
    (fold (fn (acc count)
            (let ((d (- (random-test-float count) expected)))
              (+ acc (math:/ (* d d) expected))))
          0
          counts))

  (declare random-test-counts (UFix * (Void -> UFix) * UFix -> List UFix))
  (define (random-test-counts bins draw n)
    "Count `n` values of `draw` into `bins` bins."
    (let counts = (the (array:LispArray UFix) (array:make bins 0)))
    (for ((i 0 (+ i 1)))
      :until (== i n)
      (let k = (draw))
      (array:set! counts k (+ 1 (array:aref counts k))))
    [(array:aref counts k) :for k :below bins])

  (declare random-test-moments ((Void -> F64) * UFix -> Tuple F64 F64))
  (define (random-test-moments draw n)
    "The sample mean and variance of `n` values of `draw`."
    (let sums = (for ((i 0 (+ i 1))
                      (s (Tuple 0d0 0d0)
                         (match s
                           ((Tuple s1 s2)
                            (let ((x (draw)))
                              (Tuple (+ s1 x) (+ s2 (* x x))))))))
                  :returns s
                  :until (== i n)))
    (match sums
      ((Tuple s1 s2)
       (let ((n* (random-test-float n)))
         (let ((mean (math:/ s1 n*)))
           (Tuple mean (- (math:/ s2 n*) (* mean mean))))))))

  (declare random-test-fraction ((Void -> F64) * (F64 -> Boolean) * UFix -> F64))
  (define (random-test-fraction draw pred n)
    "The fraction of `n` values of `draw` satisfying `pred`."
    (let hits = (for ((i 0 (+ i 1))
                      (hits (the UFix 0) (if (pred (draw)) (+ hits 1) hits)))
                  :returns hits
                  :until (== i n)))
    (math:/ (random-test-float hits) (random-test-float n)))

  (declare random-test-close? (F64 * F64 * F64 -> Boolean))
  (define (random-test-close? expected actual tolerance)
    ;; NaN orders before every number, so check for it explicitly.
    (and (not (math:nan? actual))
         (<= (math:abs (- expected actual)) tolerance)))

  ;; A degenerate source, for testing seeding.
  (define-type RandomTestZeroSource RandomTestZeroSource)

  (define-instance (rand:RandomSource RandomTestZeroSource)
    (define (rand:draw-u64! _) 0)
    (define (rand:fill-bytes! src octets)
      (rand:fill-bytes-from-words! src octets)))

  ;; A source that produces given words, and signals an error if they
  ;; run out, for testing exact behavior.
  (define-type RandomTestScript (RandomTestScript (Vector U64) (Cell UFix)))

  (declare random-test-script (List U64 -> RandomTestScript))
  (define (random-test-script words)
    (RandomTestScript (into words) (cell:new 0)))

  (declare random-test-used (RandomTestScript -> UFix))
  (define (random-test-used src)
    "The number of words drawn from `src`."
    (match src
      ((RandomTestScript _ position) (cell:read position))))

  (define-instance (rand:RandomSource RandomTestScript)
    (define (rand:draw-u64! src)
      (match src
        ((RandomTestScript words position)
         (let i = (cell:read position))
         (when (>= i (vector:length words))
           (error "The scripted words ran out."))
         (cell:write! position (+ i 1))
         (vector:index-unsafe i words))))
    (define (rand:fill-bytes! src octets)
      (rand:fill-bytes-from-words! src octets)))

  (declare random-test-secret (rand:CryptoSource :src => :src -> U64))
  (define (random-test-secret src)
    (rand:draw-u64! src)))

;;; Generators against the reference implementations

(define-test random-splitmix64-reference ()
  (is (== (random-test-words (the rand:SplitMix64 (rand:seed-from-u64 1234567)) 5)
          [6457827717110365317 3203168211198807973 9817491932198370423
           4593380528125082431 16408922859458223821])))

(define-test random-xoshiro256-reference ()
  (let ((g (random-test-seeded 42)))
    (is (== (random-test-state g)
            [13679457532755275413 2949826092126892291
             5139283748462763858 6349198060258255764]))
    (is (== (random-test-words g 5)
            [15021278609987233951 5881210131331364753 18149643915985481100
             12933668939759105464 14637574242682825331]))
    (rand:xoshiro256-jump! g)
    (is (== (random-test-words g 3)
            [2358633787429415496 13422591562835860256 7758334647821409849]))
    (rand:xoshiro256-long-jump! g)
    (is (== (random-test-words g 3)
            [15540016772609031963 8215033099465788964 3031881202895017917])))
  (let ((g (unwrap (rand:xoshiro256-from-state (Tuple4 1 2 3 4)))))
    (is (== (random-test-words g 5)
            [41943041 58720359 3588806011781223 3591011842654386
             9228616714210784205]))))

(define-test random-state-and-copy ()
  (is (none? (rand:xoshiro256-from-state (Tuple4 0 0 0 0))))
  (let ((g (random-test-seeded 99)))
    (random-test-words g 10)
    (let* ((saved (rand:xoshiro256-state g))
           (copy (rand:copy g))
           (expected (random-test-words g 5)))
      (is (== expected (random-test-words copy 5)))
      (is (== expected (random-test-words (unwrap (rand:xoshiro256-from-state saved)) 5)))))
  ;; Drawing from a copy leaves the original unchanged.
  (let* ((original (random-test-seeded 7))
         (copy (rand:copy original)))
    (random-test-words copy 3)
    (is (== (random-test-words original 3) (random-test-words (random-test-seeded 7) 3))))
  (let* ((original (the rand:SplitMix64 (rand:seed-from-u64 7)))
         (copy (rand:copy original)))
    (random-test-words copy 3)
    (is (== (random-test-words original 3)
            (random-test-words (the rand:SplitMix64 (rand:seed-from-u64 7)) 3)))))

;;; Seeding

(define-test random-seeding ()
  ;; A generator seeded from a source takes its whole state from it.
  (let ((words (random-test-words (random-test-seeded 5) 4))
        (g (the rand:Xoshiro256 (rand:seed-from-source! (random-test-seeded 5)))))
    (is (== words (random-test-state g))))
  (let ((g (the rand:SplitMix64 (rand:seed-from-source! (random-test-seeded 5)))))
    (is (== (random-test-words g 3)
            (random-test-words (the rand:SplitMix64
                                    (rand:seed-from-u64 (rand:draw-u64! (random-test-seeded 5))))
                               3))))
  ;; An all-zero state is replaced by the state for seed 0.
  (is (== (random-test-state (rand:seed-from-source! RandomTestZeroSource))
          (random-test-state (random-test-seeded 0))))
  ;; split! advances the parent by the words that seed the child.
  (let* ((parent (random-test-seeded 6))
         (reference (random-test-seeded 6))
         (child (rand:split! parent)))
    (is (== (random-test-state child) (random-test-words reference 4)))
    (is (== (random-test-words parent 3) (random-test-words reference 3))))
  ;; The documented case in which split! gives a generator its parent's state.
  (let* ((parent (the rand:SplitMix64 (rand:seed-from-u64 #x61C8864680B583EB)))
         (child (rand:split! parent)))
    (is (== (random-test-words parent 3) (random-test-words child 3))))
  (is (/= (random-test-words (the rand:Xoshiro256 (rand:seed-from-entropy)) 4)
          (random-test-words (the rand:Xoshiro256 (rand:seed-from-entropy)) 4))))

(define-test random-default-generator ()
  (is (/= (random-test-words (rand:make-default-generator) 4)
          (random-test-words (rand:make-default-generator) 4)))
  (let* ((g (the rand:DefaultGenerator (rand:seed-from-u64 3)))
         (copy (rand:copy g)))
    (is (== (random-test-words g 4)
            (random-test-words (the rand:DefaultGenerator (rand:seed-from-u64 3)) 4)))
    (is (== (random-test-words copy 4)
            (random-test-words (the rand:DefaultGenerator (rand:seed-from-u64 3)) 4)))))

(define-test random-fill-bytes ()
  ;; Bytes are the words in order, least significant byte first.
  (let ((octets (the (array:LispArray U8) (array:make 11 0))))
    (rand:fill-bytes! (random-test-seeded 42) octets)
    (is (== [(array:aref octets i) :for i :below 11]
            [159 104 118 68 79 77 118 208 145 55 111])))
  ;; The rest of the last word is discarded.
  (let ((octets (the (array:LispArray U8) (array:make 11 0)))
        (src (random-test-script [#x0807060504030201 #x100F0E0D0C0B0A09])))
    (rand:fill-bytes! src octets)
    (is (== [(array:aref octets i) :for i :below 11]
            [1 2 3 4 5 6 7 8 9 10 11]))
    (is (== 2 (random-test-used src)))))

(define-test random-os-entropy ()
  (let ((os (rand:make-os-entropy)))
    (is (/= (random-test-secret os) (random-test-secret os)))
    (let ((empty (the (array:LispArray U8) (array:make 0 0))))
      (rand:fill-bytes! os empty)
      (is (== 0 (array:length empty))))
    ;; Around and beyond the 256-byte limit of getentropy. A zero byte
    ;; in each of the last 32 positions has probability 2^-256.
    (iter:for-each!
     (fn (n)
       (let ((octets (the (array:LispArray U8) (array:make n 0))))
         (rand:fill-bytes! os octets)
         (is (any (fn (i) (/= 0 (array:aref octets i)))
                  (range (- n 32) (- n 1))))))
     (iter:into-iter (the (List UFix) [255 256 257 1000])))))

;;; Standard distributions

(define-test random-standard-integers ()
  ;; Values are the top bits of a word.
  (let ((word (rand:draw-u64! (random-test-seeded 5))))
    (let ((top (fn (k) (lisp (-> Integer) (word k) (cl:ash word (cl:- k 64)))))
          (signed-top (fn (k) (lisp (-> Integer) (word k)
                                (cl:let ((x (cl:ash word (cl:- k 64))))
                                  (cl:if (cl:logbitp (cl:1- k) x) (cl:- x (cl:ash 1 k)) x))))))
      (is (== (top 8) (into (the U8 (rand:draw! (random-test-seeded 5) rand:standard)))))
      (is (== (top 16) (into (the U16 (rand:draw! (random-test-seeded 5) rand:standard)))))
      (is (== (top 32) (into (the U32 (rand:draw! (random-test-seeded 5) rand:standard)))))
      (is (== (top 64) (into (the U64 (rand:draw! (random-test-seeded 5) rand:standard)))))
      (is (== (signed-top 8) (into (the I8 (rand:draw! (random-test-seeded 5) rand:standard)))))
      (is (== (signed-top 16) (into (the I16 (rand:draw! (random-test-seeded 5) rand:standard)))))
      (is (== (signed-top 32) (into (the I32 (rand:draw! (random-test-seeded 5) rand:standard)))))
      (is (== (signed-top 64) (into (the I64 (rand:draw! (random-test-seeded 5) rand:standard)))))
      (is (== (top 1) (into (the Bit (rand:draw! (random-test-seeded 5) rand:standard)))))))
  ;; Every value of a small type occurs, about equally often.
  (let ((g (random-test-seeded 6)))
    (let ((counts (random-test-counts 256 (fn () (let ((x (the U8 (rand:draw! g rand:standard))))
                                                   (into x)))
                                      256000)))
      (is (< (random-test-chi-squared counts 1000d0) 360d0)))))

(define-test random-standard-booleans-and-floats ()
  (let ((g (random-test-seeded 8)))
    (is (random-test-close? 0.5d0
                            (random-test-fraction (fn () (if (the Boolean (rand:draw! g rand:standard)) 1d0 0d0))
                                                  (fn (x) (== x 1d0))
                                                  100000)
                            0.01d0))
    (for ((i 0 (+ i 1)))
      :until (== i 10000)
      (let* ((x (the F64 (rand:draw! g rand:standard)))
             (y (the F32 (rand:draw! g rand:standard))))
        (is (and (<= 0 x) (< x 1)))
        (is (and (<= 0 y) (< y 1)))))
    (match (random-test-moments (fn () (rand:draw! g rand:standard)) 100000)
      ((Tuple mean variance)
       (is (random-test-close? 0.5d0 mean 0.005d0))
       (is (random-test-close? (math:/ 1d0 12d0) variance 0.002d0)))))
  ;; The extreme words give 0 and the largest value below 1.
  (is (== 0d0 (rand:draw! (random-test-script [0]) rand:standard)))
  (is (== (- 1 (math:^^ 2d0 -53)) (rand:draw! (random-test-script [18446744073709551615]) rand:standard))))

;;; Uniform distributions

(define-test random-integer-ranges ()
  (let ((g (random-test-seeded 10)))
    ;; The type of the drawn value determines the type of the interval.
    (is (== (the UFix 0) (* 0 (rand:draw! g (rand:uniform 0 10)))))
    ;; Every value of a small range occurs, about equally often.
    (let ((counts (random-test-counts 10 (fn () (rand:draw! g (rand:uniform 0 10))) 100000)))
      (is (< (random-test-chi-squared counts 10000d0) 30d0)))
    (let ((die (rand:uniform-inclusive (the I8 -3) 3)))
      (let ((counts (random-test-counts 7 (fn () (let ((x (rand:draw! g die)))
                                                   (lisp (-> UFix) (x) (cl:+ 3 x))))
                                        70000)))
        (is (< (random-test-chi-squared counts 10000d0) 25d0))))
    (let ((counts (random-test-counts 2 (fn () (into (the Bit (rand:draw! g (rand:uniform-inclusive 0 1)))))
                                      20000)))
      (is (< (random-test-chi-squared counts 10000d0) 15d0)))
    (is (== 0 (the Bit (rand:draw! g (rand:uniform 0 1)))))
    ;; Ranges at the edges of their types.
    (for ((i 0 (+ i 1)))
      :until (== i 1000)
      (let* ((a (the I8 (rand:draw! g (rand:uniform-inclusive -128 127))))
             (b (the I64 (rand:draw! g (rand:uniform -9223372036854775808 9223372036854775807))))
             (c (the U64 (rand:draw! g (rand:uniform-inclusive 18446744073709551614 18446744073709551615))))
             (d (the U8 (rand:draw! g (rand:uniform 254 255))))
             (e (the IFix (rand:draw! g (rand:uniform-inclusive -1 0)))))
        (is (and (<= -128 a) (<= a 127)))
        (is (< b 9223372036854775807))
        (is (<= 18446744073709551614 c))
        (is (== d 254))
        (is (or (== e -1) (== e 0)))))
    ;; The full range of a 64-bit type draws whole words.
    (is (== (the U64 (rand:draw! (random-test-seeded 3) (rand:uniform-inclusive 0 18446744073709551615)))
            (rand:draw-u64! (random-test-seeded 3))))
    (is (== 4 (the UFix (rand:draw! g (rand:uniform-inclusive 4 4)))))
    ;; Invalid parameters are reported when the distribution is made.
    (is (random-test-panics? (fn () (the (rand:Uniform U8) (rand:uniform 5 5)))))
    (is (random-test-panics? (fn () (the (rand:Uniform I32) (rand:uniform-inclusive 1 0)))))))

(define-test random-lemire-rejection ()
  ;; For the bound 2^63 + 1, the threshold is 2^63 - 1. The word 0 has
  ;; a low product word of 0 and is rejected; the word 2^64 - 1 has a
  ;; low product word of exactly the threshold and is accepted.
  (let ((src (random-test-script [0 18446744073709551615])))
    (is (== 9223372036854775808
            (the U64 (rand:draw! src (rand:uniform 0 9223372036854775809)))))
    (is (== 2 (random-test-used src))))
  ;; A word whose low product word is at least the bound is accepted
  ;; at once.
  (let ((src (random-test-script [9223372036854775809])))
    (is (== 5 (the U64 (rand:draw! src (rand:uniform 0 10)))))
    (is (== 1 (random-test-used src)))))

(define-test random-integer-bignum-ranges ()
  (let ((g (random-test-seeded 11))
        (lo (the Integer -100000000000000000000000000000))
        (hi (the Integer 100000000000000000000000000000))
        (two64 (the Integer 18446744073709551616)))
    (let ((wide (rand:uniform lo hi))
          (just-over (rand:uniform-inclusive 5 (+ 5 two64))))
      (for ((i 0 (+ i 1)))
        :until (== i 1000)
        (let* ((x (rand:draw! g wide))
               (y (rand:draw! g just-over)))
          (is (and (<= lo x) (< x hi)))
          (is (and (<= 5 y) (<= y (+ 5 two64)))))))
    (let ((counts (random-test-counts 6 (fn () (let ((x (the Integer (rand:draw! g (rand:uniform 0 6)))))
                                                 (lisp (-> UFix) (x) x)))
                                      60000)))
      (is (< (random-test-chi-squared counts 10000d0) 25d0)))
    (is (random-test-panics? (fn () (rand:uniform hi lo)))))
  ;; For 2^64 + 1 values, a candidate is 65 bits from two words. The
  ;; candidate 2^64 + 1 is rejected, and 2^64 is accepted.
  (let ((src (random-test-script [1 1 1 0])))
    (is (== 18446744073709551616
            (rand:draw! src (rand:uniform (the Integer 0) 18446744073709551617))))
    (is (== 4 (random-test-used src)))))

(define-test random-float-ranges ()
  (let ((g (random-test-seeded 12)))
    (let ((half-open (rand:uniform -2.5d0 7d0))
          (closed (rand:uniform-inclusive 1f0 2f0))
          (narrow (rand:uniform 1d0 (+ 1d0 2.220446049250313d-16))))
      (for ((i 0 (+ i 1)))
        :until (== i 10000)
        (let* ((x (rand:draw! g half-open))
               (y (rand:draw! g closed))
               (z (rand:draw! g narrow)))
          (is (and (<= -2.5d0 x) (< x 7d0)))
          (is (and (<= 1f0 y) (<= y 2f0)))
          (is (== z 1d0)))))
    (match (random-test-moments (fn () (rand:draw! g (rand:uniform -1d0 3d0))) 100000)
      ((Tuple mean variance)
       (is (random-test-close? 1d0 mean 0.02d0))
       (is (random-test-close? (math:/ 16d0 12d0) variance 0.02d0))))
    (is (== 3d0 (rand:draw! g (rand:uniform-inclusive 3d0 3d0))))
    (is (random-test-panics? (fn () (rand:uniform 1d0 1d0))))
    (is (random-test-panics? (fn () (rand:uniform 0d0 math:infinity))))
    (is (random-test-panics? (fn () (rand:uniform -1.7976931348623157d308 1.7976931348623157d308))))
    (is (random-test-panics? (fn () (rand:uniform-inclusive 0d0 math:nan))))
    (is (random-test-panics? (fn () (rand:uniform math:nan 0d0)))))
  ;; The closed interval includes its upper bound, from the largest of
  ;; the 2^53 + 1 grid points.
  (is (== 2d0 (rand:draw! (random-test-script [18446744073709551615])
                          (rand:uniform-inclusive 1d0 2d0)))))

;;; Bernoulli distributions

(define-test random-bernoulli ()
  (let ((g (random-test-seeded 13))
        (frequency (fn (p) (let ((dist (rand:bernoulli p)))
                             (random-test-fraction (fn () (if (rand:draw! g dist) 1d0 0d0))
                                                   (fn (x) (== x 1d0))
                                                   100000)))))
    (is (== 0d0 (frequency 0d0)))
    (is (== 1d0 (frequency 1d0)))
    (is (random-test-close? 0.3d0 (frequency 0.3d0) 0.006d0))
    (is (random-test-panics? (fn () (rand:bernoulli 1.5d0))))
    (is (random-test-panics? (fn () (rand:bernoulli -0.5d0))))
    (is (random-test-panics? (fn () (rand:bernoulli math:nan))))))

(define-test random-bernoulli-exact ()
  ;; p = 1/2 is True exactly for the words below 2^63.
  (let ((half (rand:bernoulli 0.5d0)))
    (is (rand:draw! (random-test-script [9223372036854775807]) half))
    (is (not (rand:draw! (random-test-script [9223372036854775808]) half))))
  ;; p = 2^-70 is 2^-17 times 2^-53: only the words whose top 53 bits
  ;; are 0 tie, and then the next word is below 2^47 with probability
  ;; 2^-17.
  (let ((tiny (rand:bernoulli 8.470329472543003d-22)))
    (is (not (rand:draw! (random-test-script [2048]) tiny)))
    (let ((src (random-test-script [2047 140737488355327])))
      (is (rand:draw! src tiny))
      (is (== 2 (random-test-used src))))
    (is (not (rand:draw! (random-test-script [0 140737488355328]) tiny))))
  ;; p = 1 and p = 0 decide with one word.
  (is (rand:draw! (random-test-script [18446744073709551615]) (rand:bernoulli 1d0)))
  (is (not (rand:draw! (random-test-script [0]) (rand:bernoulli 0d0)))))

;;; Normal and exponential distributions

(coalton-toplevel
  (declare random-test-check-ziggurat (array:LispArray F64 * array:LispArray F64 * F64 * (F64 -> F64) -> Boolean))
  (define (random-test-check-ziggurat xs fs r f)
    "Check that the layer edges `xs` decrease from `r` to 0, that `fs` are the density `f` at them, and that every layer has the area of the base strip."
    (let v = (* (array:aref xs 0) (array:aref fs 1)))
    (and (== r (array:aref xs 1))
         (== 0d0 (array:aref xs 256))
         (== 1d0 (array:aref fs 256))
         (for ((i 0 (+ i 1))
               (ok True (and ok
                             ;; Rounding x^2 and x before exp is amplified by
                             ;; up to x^2/2, about 8 for the widest layers.
                             (random-test-close? (f (array:aref xs i)) (array:aref fs i)
                                                 (* 1d-13 (array:aref fs i)))
                             (or (== i 0)
                                 (and (> (array:aref xs i) (array:aref xs (+ i 1)))
                                      (random-test-close? v
                                                          (* (array:aref xs i)
                                                             (- (array:aref fs (+ i 1)) (array:aref fs i)))
                                                          (* 1d-12 v)))))))
           :returns ok
           :until (== i 256)))))

(define-test random-ziggurat-tables ()
  (is (random-test-check-ziggurat coalton/random::%normal-x
                                  coalton/random::%normal-f
                                  coalton/random::%normal-r
                                  (fn (x) (math:exp (* -0.5d0 (* x x))))))
  (is (random-test-check-ziggurat coalton/random::%exponential-x
                                  coalton/random::%exponential-f
                                  coalton/random::%exponential-r
                                  (fn (x) (math:exp (math:negate x))))))

(define-test random-normal ()
  (let ((g (random-test-seeded 14))
        (standard-normal (rand:normal 0d0 1d0))
        (n 1000000))
    (match (random-test-moments (fn () (rand:draw! g standard-normal)) n)
      ((Tuple mean variance)
       (is (random-test-close? 0d0 mean 0.005d0))
       (is (random-test-close? 1d0 variance 0.005d0))))
    (let ((within (fn (k) (random-test-fraction (fn () (rand:draw! g standard-normal))
                                                (fn (x) (< (math:abs x) k))
                                                n))))
      (is (random-test-close? 0.682689492137086d0 (within 1d0) 0.002d0))
      (is (random-test-close? 0.954499736103642d0 (within 2d0) 0.001d0))
      (is (random-test-close? 0.997300203936740d0 (within 3d0) 0.0003d0))
      ;; The tail beyond the base strip, R = 3.654...
      (is (random-test-close? 0.999742d0 (within 3.6541528853610088d0) 0.00008d0)))
    (match (random-test-moments (fn () (rand:draw! g (rand:normal 10d0 3d0))) 100000)
      ((Tuple mean variance)
       (is (random-test-close? 10d0 mean 0.05d0))
       (is (random-test-close? 9d0 variance 0.15d0))))
    (is (== 5d0 (rand:draw! g (rand:normal 5d0 0d0))))
    (is (random-test-panics? (fn () (rand:normal 0d0 -1d0))))
    (is (random-test-panics? (fn () (rand:normal 0d0 math:nan))))
    (is (random-test-panics? (fn () (rand:normal math:infinity 1d0))))))

(define-test random-normal-exact ()
  ;; Layer 1 at the position 1/2 is R/2 on the fast path.
  (let ((r coalton/random::%normal-r))
    (is (== (* 0.5d0 r) (rand:draw! (random-test-script [#xC000000000000001]) (rand:normal 0d0 1d0))))
    (is (== (* -0.5d0 r) (rand:draw! (random-test-script [#x4000000000000001]) (rand:normal 0d0 1d0))))
    ;; Layer 0 at the edge of the base strip goes to the tail, which
    ;; draws two more words. Its value is beyond R.
    (let ((src (random-test-script [#xFFFFFFFFFFFFFF00 #x8000000000000000 0])))
      (let ((x (rand:draw! src (rand:normal 0d0 1d0))))
        (is (and (< r x) (< x (+ r 0.2d0))))
        (is (== 3 (random-test-used src))))))
  ;; mean + sd z is finite even when sd z overflows.
  (let ((largest 1.7976931348623157d308)
        (z (* 0.5d0 coalton/random::%normal-r)))
    (let ((x (rand:draw! (random-test-script [#xC000000000000001]) (rand:normal (math:negate largest) largest)))
          (y (rand:draw! (random-test-script [#x4000000000000001]) (rand:normal largest largest))))
      (is (random-test-close? (* largest (- z 1)) x (* 1d-15 largest)))
      (is (random-test-close? (* largest (- 1 z)) y (* 1d-15 largest))))))

(define-test random-exponential ()
  (let ((g (random-test-seeded 15))
        (standard-exponential (rand:exponential 1d0))
        (n 1000000))
    (match (random-test-moments (fn () (rand:draw! g standard-exponential)) n)
      ((Tuple mean variance)
       (is (random-test-close? 1d0 mean 0.005d0))
       (is (random-test-close? 1d0 variance 0.01d0))))
    (let ((above (fn (k) (random-test-fraction (fn () (rand:draw! g standard-exponential))
                                               (fn (x) (> x k))
                                               n))))
      (is (random-test-close? 0.36787944117144233d0 (above 1d0) 0.002d0))
      (is (random-test-close? 0.049787068367863944d0 (above 3d0) 0.001d0))
      ;; The tail beyond the base strip, R = 7.697...
      (is (random-test-close? 4.539992976248485d-4 (above 7.69711747013105d0) 0.0001d0)))
    (match (random-test-moments (fn () (rand:draw! g (rand:exponential 4d0))) 100000)
      ((Tuple mean _)
       (is (random-test-close? 0.25d0 mean 0.005d0))))
    (is (random-test-panics? (fn () (rand:exponential 0d0))))
    (is (random-test-panics? (fn () (rand:exponential (the F64 math:nan))))))
  ;; Layer 0 at the edge of the base strip is R plus a fresh value,
  ;; here 0 from layer 1 at position 0.
  (let ((src (random-test-script [#xFFFFFFFFFFFFFF00 1])))
    (is (== coalton/random::%exponential-r (rand:draw! src (rand:exponential 1d0))))
    (is (== 2 (random-test-used src)))))

(define-test random-single-floats ()
  (let ((g (random-test-seeded 16)))
    ;; The type of the drawn value determines the type of the parameters.
    (match (random-test-moments (fn () (into (the F32 (rand:draw! g (rand:normal 2 3))))) 100000)
      ((Tuple mean variance)
       (is (random-test-close? 2d0 mean 0.05d0))
       (is (random-test-close? 9d0 variance 0.15d0))))
    (match (random-test-moments (fn () (into (the F32 (rand:draw! g (rand:exponential 2))))) 100000)
      ((Tuple mean _)
       (is (random-test-close? 0.5d0 mean 0.01d0))))
    (is (random-test-panics? (fn () (rand:normal 0f0 -1f0))))
    (is (random-test-panics? (fn () (rand:exponential 0f0))))))

;;; Sequences

(define-test random-shuffle ()
  (let ((g (random-test-seeded 16))
        (v (the (Vector UFix) [i :for i :below 100])))
    (rand:shuffle! g v)
    (is (/= (iter:collect! (iter:into-iter v)) (range 0 99)))
    (is (== (list:sort (iter:collect! (iter:into-iter v))) (range 0 99)))
    ;; Every permutation of three elements is equally likely.
    (let ((a (the (array:LispArray UFix) (array:make 3 0))))
      (let ((counts (random-test-counts
                     6
                     (fn ()
                       (array:set! a 0 0)
                       (array:set! a 1 1)
                       (array:set! a 2 2)
                       (rand:shuffle! g a)
                       (+ (* 2 (array:aref a 0))
                          (if (< (array:aref a 1) (array:aref a 2)) 0 1)))
                     60000)))
        (is (< (random-test-chi-squared counts 10000d0) 25d0))))
    (let ((empty (the (Vector UFix) [])))
      (rand:shuffle! g empty)
      (is (== 0 (vector:length empty))))))

(define-test random-draw-element ()
  (let ((g (random-test-seeded 17))
        (v (the (Vector String) [])))
    (is (none? (rand:draw-element! g v)))
    (vector:push! "a" v)
    (vector:push! "b" v)
    (vector:push! "c" v)
    (let ((counts (random-test-counts
                   3
                   (fn ()
                     (match (rand:draw-element! g v)
                       ((Some "a") 0)
                       ((Some "b") 1)
                       (_ 2)))
                   30000)))
      (is (< (random-test-chi-squared counts 10000d0) 20d0)))))

;;; Values drawn from a seeded generator are stable across releases
;;; and platforms.

(define-test random-stability ()
  (let ((g (random-test-seeded 2026)))
    (is (== [(the UFix (rand:draw! g (rand:uniform 0 1000))) :for _ :below 8]
            [427 614 721 864 30 915 808 899]))
    (is (== [(the I32 (rand:draw! g (rand:uniform-inclusive -50 50))) :for _ :below 8]
            [33 -3 41 9 48 46 -5 -26]))
    (is (== [(rand:draw! g (rand:bernoulli 0.5d0)) :for _ :below 8]
            [False False True True True True False True]))
    (let ((v (the (Vector UFix) [i :for i :below 8])))
      (rand:shuffle! g v)
      (is (== (iter:collect! (iter:into-iter v))
              [0 1 5 3 2 6 4 7]))))
  (let ((g (random-test-seeded 2027))
        (close-lists? (fn (xs ys)
                        (and (== (length xs) (length ys))
                             (all id (zipWith (fn (x y) (random-test-close? x y 1d-12)) xs ys))))))
    ;; These use exp and log only in rare cases, so compare them with a
    ;; tolerance in case those differ in the last bit.
    (is (close-lists? [(rand:draw! g (rand:normal 0d0 1d0)) :for _ :below 4]
                      [-0.30756168064249995d0 2.5591722529525556d0
                       1.6648908499979747d0 0.9039131997820836d0]))
    (is (close-lists? [(rand:draw! g (rand:exponential 1d0)) :for _ :below 4]
                      [0.6103392379061062d0 0.3471809096040752d0
                       0.8302196173124499d0 1.3186658726399374d0]))
    ;; This uses only exact operations, and gives multiples of 2^-52.
    ;; They are written exactly, because not every Lisp reads decimal
    ;; floats with correct rounding.
    (is (== [(rand:draw! g (rand:uniform -1d0 1d0)) :for _ :below 4]
            (map (fn (n) (* (from-int n) (math:^^ 2d0 -52)))
                 [3249199533996451 1672842781564977 -1903405356350008 4475086583617294])))))

(cl:in-package #:coalton-tests)

(deftest random-64-bit-ifix-instances ()
  ;; Typecheck the generated instances without installing them on hosts
  ;; where IFix is narrower than 64 bits.
  (let ((*package* (find-package '#:coalton/random))
        (entry:*global-environment* entry:*global-environment*))
    (finishes (macroexpand '(coalton/random::define-random-integer coalton:IFix 64 t)))))
