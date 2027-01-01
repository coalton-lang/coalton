(in-package #:coalton-native-tests)

(coalton-toplevel
  (derive Eq)
  (define-type PatternNumber (PatternNumber Integer))
  (define-ring PatternNumber
    (define (+ (PatternNumber a) (PatternNumber b)) (PatternNumber (+ a b)))
    (define (- (PatternNumber a) (PatternNumber b)) (PatternNumber (- a b)))
    (define (* (PatternNumber a) (PatternNumber b)) (PatternNumber (* a b)))
    (define (from-int x) (PatternNumber x)))
  (declare numeric-one? ((Eq :a) (Ring :a) => :a -> Boolean))
  (define (numeric-one? x) (match x (1 True) (_ False)))
  (declare nested-numeric-one? ((Eq :a) (Ring :a) => Optional :a -> Boolean))
  (define (nested-numeric-one? x) (match x ((Some 1) True) (_ False)))
  (declare delayed-numeric-one? ((Eq :a) (Ring :a) => :a -> (Void -> Boolean)))
  (define (delayed-numeric-one? x) (fn () (match x (1 True) (_ False)))))

;; Functions form a ring pointwise, but function equality is not decidable.
(coalton-toplevel
  (define-type IntegerFunction (IntegerFunction (Integer -> Integer)))
  (define-ring IntegerFunction
    (define (+ (IntegerFunction f) (IntegerFunction g))
      (IntegerFunction (fn (x) (+ (f x) (g x)))))
    (define (- (IntegerFunction f) (IntegerFunction g))
      (IntegerFunction (fn (x) (- (f x) (g x)))))
    (define (* (IntegerFunction f) (IntegerFunction g))
      (IntegerFunction (fn (x) (* (f x) (g x)))))
    (define (from-int n) (IntegerFunction (fn (_) n))))
  (declare literal-polynomial (Ring :a => :a -> :a))
  (define (literal-polynomial x) (+ (* 3 x) -2))
  (monomorphize)
  (declare function-polynomial (IntegerFunction -> IntegerFunction))
  (define (function-polynomial x) (literal-polynomial x)))

(define-test test-integer-literals-need-no-equality ()
  (let (IntegerFunction f) = (literal-polynomial (IntegerFunction id)))
  (let (IntegerFunction g) = (function-polynomial (IntegerFunction id)))
  (is (== (f 5) 13))
  (is (== (g 5) 13)))

(define-test test-overloaded-integer-patterns ()
  (is (numeric-one? (the Integer 1)))
  (is (numeric-one? (the IFix 1)))
  (is (numeric-one? (the UFix 1)))
  (is (numeric-one? 1.0))
  (is (numeric-one? 1.0d0))
  (is (numeric-one? (the Fraction 1)))
  (is (numeric-one? (the big-float:BigFloat 1)))
  (is (numeric-one? (PatternNumber 1)))
  (is (not (numeric-one? 2.0d0)))
  (is (not (numeric-one? (PatternNumber 2))))
  (is (nested-numeric-one? (Some 1.0d0)))
  (is (nested-numeric-one? (Some (PatternNumber 1))))
  (is (not (nested-numeric-one? (Some (PatternNumber 2)))))
  (is (not (nested-numeric-one? (the (Optional Integer) None))))
  (is ((delayed-numeric-one? (PatternNumber 1))))
  (is (not ((delayed-numeric-one? (PatternNumber 2)))))
  (let calls = (cell:new 0))
  (is (match (progn (cell:write! calls (+ 1 (cell:read calls))) 2.0d0)
        (1 False) (2 True) (_ False)))
  (is (== 1 (cell:read calls)))
  (is (match (Some (PatternNumber 1)) ((Some 1) True) (_ False)))
  (is (match 1.0d0 (1 True) (_ False)))
  (let f = (fn (x) (match x ((Some 1) True) (_ False))))
  (is (f (Some 1.0d0))))

(coalton-toplevel 
  (repr :enum)
  (derive Eq)
  (define-type MyEnum
    Jalapeno
    Onion
    Lime))

(define-test test-match-on-enum ()
  (let ((declare f (MyEnum -> String))
        (f (fn (x)
             (match x
               ((Jalapeno) "jalapeno")
               ((Onion) "onion")
               (_ "lime?")))))
    (is (== (f Jalapeno)
            "jalapeno"))
    (is (== (f Onion)
            "onion"))
    (is (== (f Lime)
            "lime?")))

  (let ((declare f (MyEnum -> (Optional MyEnum)))
        (f (fn (x)
             (match x
               ((Jalapeno) None)
               ((Onion) None)
               (x (Some x))))))
    (is (== (f Jalapeno)
            None))
    (is (== (f Onion)
            None))
    (is (== (f Lime)
            (Some Lime))))

  (let ((declare f (Ordering -> String))
        (f (fn (x)
             (match x
               ((LT) "lt")
               ((EQ) "eq")
               ((GT) "gt")))))
    (is (== (f LT)
            "lt"))
    (is (== (f EQ)
            "eq"))
    (is (== (f GT)
            "gt"))))

(define-test test-match-on-boolean ()
  (let ((f (fn (x)
             (match x
               ((True) 1)
               ((False) 2)))))
    (is (== (f True)
            1))
    (is (== (f False)
            2)))

  (let ((f (fn (x)
             (match x
               ((True) True)
               (x x)))))
    (is (== (f True)
            True))
    (is (== (f False)
            False)))

  (let ((f (fn (x)
             (match x
               ((True) 1)
               (_ 2)))))
    (is (== (f True)
            1))
    (is (== (f False)
            2))))

(define-test test-match-on-ints ()
  (let ((f (fn (x)
             (match x
               (0 "zero")
               (1 "one")
               (2 "two")
               (_ "error")))))
    (is (== (f 0)
            "zero"))
    (is (== (f 1)
            "one"))
    (is (== (f 2)
            "two"))))

(define-test test-match-on-nums ()

  (let ((f (fn (x)
             (match x
               (0 "zero")
               (1 "one")
               (2 "two")
               (_ "other")))))
    (is (== (f (the IFix 0))
            "zero"))
    (is (== (f (the U8 1))
            "one"))
    (is (== (f (the I16 2))
            "two"))))

(define-test test-match-lists ()
  (let ((f (fn (xs)
             (match xs
               ((Nil) 0)
               ((Cons x xs) 1)))))
    (is (== (f Nil) 0))
    (is (== (f (make-list 1 2 3)) 1))))

(coalton-toplevel
  (define-type match-foo
    (MFoo Integer)
    (MBar (Tuple Integer Integer))))

(define-test test-match-constructors ()
  (let ((f (fn (x)
             (match x
               ((MFoo n) n)
               ((MBar t) (fst t))))))
    (is (== (f (MFoo 9)) 9))
    (is (== (f (MBar (Tuple 7 8))) 7))))

(define-test test-match-on-fractions ()
  (is (match 1/4
        (1/4 True)
        (_ False))))

(define-test test-match-on-single-floats ()
  (is (match 0.15f0
        (0.15f0 True)
        (_ False))))

(define-test test-match-on-double-floats ()
  (is (match 0.15d0
        (0.15d0 True)
        (_ False))))

(define-test test-match-on-strings ()
  (is (match "red"
        ("red" True)
        (_ False))))

(define-test test-match-on-chars ()
  (is (match #\c
        (#\c True)
        (_ False))))

(coalton-toplevel
 (declare prod-proj-1 (Tuple :a :b -> (Tuple :a (Tuple :a :b))))
 (define (prod-proj-1 (= tpl (Tuple a _))) (Tuple a tpl)))

(define-test test-match-bindings ()
  (let mb = (MBar (Tuple 10 20)))
  (let tpl = (match mb
               ((MFoo n)                   (Tuple n n))
               ((MBar (= tpl (Tuple _ _))) tpl)))
  (is (== tpl (Tuple 10 20)))

  (is (match mb
        ((Mbar (= tpl (Tuple (= a _) (= b _))))
         (== tpl (Tuple a b)))
        (_ False)))

  (is (match (make-list 1 2 3 4 5)
        ;; match cons with 2 in second position
        ;; but bind whole list and tail to vars
        ((= lst (Cons a (= tl (Cons 2 _))))
         (== lst (Cons a tl)))
        (_ False)))

  (let ((declare x (Tuple Integer Integer))
        (x (Tuple 1 2)))
    (is (== (Tuple 1 x) (prod-proj-1 x)))
    (let (Tuple first-value (= tpl (Tuple _ _))) = (prod-proj-1 x))
    (is (== first-value 1))
    (is (== x tpl))))

(coalton-toplevel
  (declare tuple-match-pair (Integer -> (Tuple Integer Integer)))
  (define (tuple-match-pair x)
    (Tuple x (1+ x)))

  (declare tuple-match-bind-var (Integer -> (Tuple Integer Integer)))
  (define (tuple-match-bind-var x)
    (match (tuple-match-pair x)
      (pair (Tuple (snd pair) (fst pair)))))

  (declare tuple-match-bind-constructor (Integer -> (Tuple Integer Integer)))
  (define (tuple-match-bind-constructor x)
    (match (tuple-match-pair x)
      ((Tuple a b) (Tuple b a))))

  (declare tuple-match-wildcard-eligible (Integer -> Integer))
  (define (tuple-match-wildcard-eligible x)
    (match (tuple-match-pair x)
      ((Tuple 0 b) b)
      (_ x))))

(define-test test-tuple-match-var ()
  (is (== (Tuple 11 10)
          (tuple-match-bind-var 10)))
  (is (== (tuple-match-bind-var 42)
          (tuple-match-bind-constructor 42))))

(define-test test-tuple-match-wildcard ()
  (is (== 1
          (tuple-match-wildcard-eligible 0)))
  (is (== 10
          (tuple-match-wildcard-eligible 10)))
  (is (== (tuple-match-wildcard-eligible 42)
          (fst (tuple-match-pair 42)))))

(cl:in-package #:coalton-tests)

(deftest test-superclass-fundep-concrete-instance-methods ()
  (check-coalton-types
   "(define-class (C :a :b (:a -> :b)))
    (define-instance (C Integer String))
    (define-class (C :a :b => D :a)
      (output (:a -> :b))
      (input (:b -> :a))
      (local-id (forall (:b) (:a * :b -> :b))))
    (define-instance (D Integer)
      (define (output _) \"hello\")
      (define (input text) (if (== text \"hello\") 1 0))
      (define (local-id _ value) value))"))

(deftest test-superclass-fundep-renamed-instance-methods ()
  (check-coalton-types
   "(define-class (C :a :b (:a -> :b))
      (base (:a -> :b)))
    (define-class (C :a :b => D :a)
      (output (:a -> :b))
      (same (Eq :b => :a * :b -> Boolean)))
    (define-instance (C (List :x) :y => D (List :x))
      (define (output xs) (base xs))
      (define (same xs value) (== (base xs) value)))"))

(deftest test-superclass-fundep-swapped-instance-methods ()
  (check-coalton-types
   "(define-class (C :a :b (:a -> :b)))
    (define-class (C :a :b => D :a)
      (output (:a -> :b))
      (same (Eq :b => :a * :b -> Boolean)))
    (define-instance (C (Tuple :b :c) :c => D (Tuple :b :c))
      (define (output (Tuple _ c)) c)
      (define (same (Tuple _ c) value) (== c value)))"))

(deftest test-instance-underapplied-value-warns-once ()
  (let ((warnings nil))
    (handler-bind ((source:source-warning
                    (lambda (condition)
                      (push (princ-to-string condition) warnings)
                      (muffle-warning condition))))
      (check-coalton-types
       "(define-class (C :a) (method (:a -> Integer)))
        (define-instance (C Integer)
          (define (method value)
            (fn (other) (+ value other))
            1))"))
    (is (= 1 (count-if (lambda (warning)
                        (search "Value may be underapplied" warning))
                      warnings)))))

(deftest test-runtime-repr-instance-exceptions-check-type-head ()
  (dolist (package-name '("COALTON/LISPARRAY" "COALTON/MATH/COMPLEX"))
    (let ((*package* (find-package package-name)))
      (flet ((check-instance (type)
               (coalton-impl/typechecker/define-instance::check-instance-valid
                (parse-form
                 (format nil "(define-instance (coalton/types:RuntimeRepr ~A))" type)
                 #'coalton-impl/parser/toplevel::parse-define-instance))))
        (is (null (check-instance (if (string= package-name "COALTON/LISPARRAY")
                                      "(LispArray Integer)"
                                      "(Complex Integer)"))))
        (dolist (type '("Integer" "(List Integer)" "(Tuple Integer String)" "(:f Integer)"))
          (signals tc:tc-error (check-instance type)))))))

(deftest gadt-matches-cannot-invent-equalities ()
  (dolist (definition
           '("(declare get-token (Token :a -> :a))
              (define (get-token w) (match w ((MkToken) \"not every type\")))"
             "(declare get-field (Payload -> :b))
              (define (get-field (MkPayload x)) x)"
             "(declare get-field (:a -> String))
              (define (get-field w) (match w ((MkPayload x) x)))"
             "(declare get-field ((Tuple :a Boolean) -> String))
              (define (get-field w) (match w ((Tuple (MkPayload x) _) x)))"))
    (signals tc:tc-error
      (check-coalton-types
       (format nil "(define-type (Token :a) (declare MkToken (Token :a)))
                    (define-type Payload (declare MkPayload (String -> Payload)))
                    ~A" definition)))))

(deftest gadt-existentials-are-distinct-and-scoped ()
  (dolist (definition
           '("(declare apply-packed (Packed -> String))
              (define (apply-packed p) (match p ((MkPacked x f) (f x))))"
             "(declare inspect-packed (Packed -> Boolean))
              (define (inspect-packed (MkPacked (Tuple _ _) _)) True)"
             "(declare use-outside (Packed * (:a -> String) -> String))
              (define (use-outside p f) (match p ((MkPacked x _) (f x))))"
             "(declare get-hidden (Packed -> :a))
              (define (get-hidden p) (match p ((MkPacked x _) (return x))))"
             "(declare get-hidden (Packed -> :a))
              (define (get-hidden p) (let (MkPacked x _) = p) (return x))"
             "(define-exception Trouble (GotPacked Packed))
              (declare recover ((Void -> :a) -> :a))
              (define (recover thunk) (catch (thunk) ((GotPacked (MkPacked x _)) x)))"))
    (signals tc:tc-error
      (check-coalton-types
       (format nil "(define-type Packed (declare MkPacked (:a * (:b -> String) -> Packed)))
                    ~A" definition)))))

(deftest standalone-pattern-analysis ()
  (with-codegen-test-environment
    (codegen-test-inspect
     "(define-type (Tag :a) (declare IsInt (Tag Integer)) (declare IsBool (Tag Boolean)))
      (define-type (Only :a) (declare JustInt (Integer -> Only Integer)))
      (declare wants-bool (Tag Boolean -> Boolean)) (define (wants-bool _) True)")
    (flet ((expand (text) (macroexpand-1 (list 'coalton:coalton (read-from-string text)))))
      (dolist (case '(("Incompatible match pattern"
                       "((fn (x) (Tuple (match x ((IsInt) 1)) (wants-bool x))) IsBool)")
                      ("Non-exhaustive match" "(the (Tag :a -> Integer) (fn ((IsInt)) 0))")
                      ("Non-exhaustive match" "(the (Tag :a -> Integer) (fn (x) (let (IsInt) = x) 0))")
                      ("Incompatible match pattern"
                       "(fn (x) (let y = ((fn ((JustInt n)) n) x)) (let _ = (the (Only Boolean) x)) y)")
                      ("Incompatible match pattern"
                       "(fn (x y) (Tuple (== y y) (Tuple (match x ((IsInt) True)) (wants-bool x))))")))
        (dolist (form (list (second case) (format nil "(coalton:type-of ~A)" (second case))))
          (is-tc-error ((first case)) (expand form))))
      (finishes (expand "(fn (x) (let y = ((fn ((JustInt n)) n) x)) (let _ = (the (Only Integer) x)) y)")))))

(deftest reflected-patterns-follow-enclosing-types ()
  (with-codegen-test-environment
    (codegen-test-inspect
     "(define-type (Tag :a) (declare IsInt (Tag Integer)) (declare IsBool (Tag Boolean)))")
    (flet ((inspect-at (index)
             (codegen-test-inspect
              (format nil "(define (inspect-tag x)
                             (let _ = (type-of (type-of (match x ((IsInt) 1)))))
                             (the (Tag ~A) x))" index))))
      (is-tc-error ("Incompatible match pattern") (inspect-at "Boolean"))
      (let ((warnings nil))
        (handler-bind ((source:source-warning
                         (lambda (c) (push (source:message c) warnings) (muffle-warning c))))
          (inspect-at "Integer")
          (codegen-test-inspect
           "(declare inspect-branch (Tag :a * Tag :a -> coalton/types:TypeScheme))
            (define (inspect-branch tag other)
              (match tag
                ((IsInt) (type-of (match other ((IsInt) 1))))
                ((IsBool) (type-of (match other ((IsBool) 2))))))"))
        (is (not (member "non-exhaustive match" warnings :test #'string=)))))))

(deftest gadt-binder-evidence-cannot-escape ()
  (dolist (body '("(let (Pack x) = p) x"
                  "(coalton/monad/identity:run-identity (do ((Pack x) <- (pure p)) (pure x)))"
                  "(coalton/monad/identity:run-identity (do (let (Pack x) = p) (pure x)))"))
    (signals tc:tc-error
      (check-coalton-types (format nil "(define-type Packed (declare Pack (:h -> Packed)))
                                        (declare leak (Packed -> :a))
                                        (define (leak p) ~A)" body)))))

(deftest gadt-ascription-must-not-invent-generality ()
  (signals tc:tc-error
    (check-coalton-types
     "(define-type (Witness :a) (declare W (Witness :a)))
      (declare bad (forall (:a) Witness :a -> :a))
      (define (bad w) (the :a (match w ((W) \"not every type\"))))"))
  (signals tc:tc-error
    (check-coalton-types
     "(define-type (Witness :a) (declare W (Witness :a)))
      (declare bad (Witness String -> String))
      (define (bad w) (the (forall (:a) :a) (match w ((W) \"not every type\"))))")))

(deftest gadt-constructor-must-have-a-representable-signature ()
  (dolist (signature '("(Void -> Wrap)" "(Integer -> Void)" "(Integer &key (:tag String) -> Wrap)"))
    (signals parser:parse-error
      (check-coalton-types (format nil "(define-type Wrap (declare MkWrap ~A))" signature)))))

(deftest gadt-givens-do-not-justify-unrelated-types ()
  (dolist (definition
           '("(declare eq-extra (Eq :c => Same :a :b * :a * :c -> Boolean))
              (define (eq-extra w x _) (match w ((Refl) (== x x))))"
             "(declare get-extra (Same :a :b * :a -> :c))
              (define (get-extra w x) (let z = (match w ((Refl) x))) z)"
             "(declare forged (Same :a :b * :a -> String))
              (define (forged w x) (let z = (match w ((Refl) x))) z)"))
    (signals tc:tc-error
      (check-coalton-types (format nil "(define-type (Same :a :b) (declare Refl (Same :x :x))) ~A" definition)))))

(deftest gadt-decomposition-keeps-ordinary-requirements ()
  (let ((witness "(define-type (Proof :p :q :r)
                    (declare Witness (Proof (Optional :x) :y :y)))"))
    ;; The proof establishes :p = Optional :b, not that :b itself is a pair.
    ;; Test both columns and keep the partial branch strictly compile-only.
    (dolist (row '("(match (Tuple w b) ((Tuple (Witness) (Tuple x _)) (if False x other)))"
                   "(match (Tuple b w) ((Tuple (Tuple x _) (Witness)) (if False x other)))"))
      (signals tc:tc-error
        (check-coalton-types
         (format nil "~A (declare bad (Proof :p (Optional :b) :p * :b * :r -> :r))
                      (define (bad w b other) ~A)" witness row))))
    (signals tc:tc-error
      (check-coalton-types
       (format nil "~A (declare bad (Proof :p (Optional :b) :p * :b -> Boolean))
                    (define (bad (Witness) (Tuple flag _)) (the Boolean flag))" witness)))
    (check-coalton-types
     (format nil "~A (declare good (Proof :p (Optional (Tuple :r Unit)) :p * Tuple :r Unit -> :r))
                  (define (good (Witness) (Tuple x (Unit))) x)" witness)))
  ;; The representative of an inner equality can come from an enclosing
  ;; constructor's decomposition, not just from the current constructor.
  (check-coalton-types
   "(define-type (Same :a :b) (declare Refl (Same :a :a)))
    (define-type (Outer :p :b) (declare Mk (Same :b :h * :h -> Outer (List :h) :b)))
    (define (first-value (Mk (Refl) (Tuple x _))) x)"
   '("first-value" . "(Outer :p (Tuple :a :b) -> :a)")))

(deftest gadt-local-results-retain-only-proven-types ()
  (let ((proof "(define-type (Same :a :b) (declare SameProof (Same :x :x)))"))
    (dolist (signature '("(Same :a :b * :a -> Optional :b)" "(Same :a :b * :b -> Optional :a)"))
      (check-coalton-types
       (format nil "~A (declare cast ~A)
                    (define (cast w x)
                      (let ((y (progn (match w ((SameProof) (Some x))))))
                        (let copy = y) copy))" proof signature)))
    ;; Generalizing the postponed component here would let each use of y
    ;; invent an independent result type.
    (signals tc:tc-error
      (check-coalton-types
       (format nil "~A (declare bad (Same :a :b * :a -> Tuple :b String))
                    (define (bad w x) (let ((y (match w ((SameProof) x)))) (Tuple y y)))" proof)))
    (dolist (result '(":c" ":unrelated"))
      (flet ((program ()
               (check-coalton-types
                (format nil "~A (declare compose-cast (Same :a :b * Same :b :c * :a -> ~A))
                             (define (compose-cast p q x)
                               (let y = (match p ((SameProof) (match q ((SameProof) x)))))
                               y)" proof result))))
        (if (string= result ":c") (program) (signals tc:tc-error (program)))))
    ;; Only the equality-dependent part stays monomorphic at a lexical let.
    (check-coalton-types
     (format nil "~A (declare cast (forall (:a :b) Same :a :b * :a -> :b))
                  (define (cast w x)
                    (let ((p (match w ((SameProof) (Tuple x None)))))
                      (let (Tuple y _) = (the (Tuple :b (Optional Boolean)) p))
                      (let _ = (the (Tuple :b (Optional String)) p)) y))" proof))
    (check-coalton-types
     (format nil "~A (define-struct Row (label String))
                  (declare label-of (Same :a :b -> String))
                  (define (label-of w)
                    (let row = (match w ((SameProof) (Row \"value\"))))
                    (let ((get (fn () (.label row)))) (get)))" proof)))
  (check-coalton-types
   "(define-type (Parts :a) (declare Pieces (Parts (Tuple Boolean :h))))
    (declare pass (Parts :a * :a -> Optional :a))
    (define (pass w x) (let p = (match w ((Pieces) (Some x)))) p)")
  (signals tc:tc-error
    (check-coalton-types
     "(define-type (Parts :a) (declare Pieces (:h -> Parts (Tuple Boolean :h))))
      (declare bad (Parts :a -> :a))
      (define (bad w) (let p = (match w ((Pieces h) h))) p)"))
  (let ((indexed "(define-type (Item :i)
                    (declare Flag (Boolean -> Item Boolean))
                    (declare Count (Integer -> Item Integer)))"))
    (check-coalton-types
     (format nil "~A (define (get-item item)
                       (let ((v (match item ((Flag b) b) ((Count n) n)))) v))" indexed)
     '("get-item" . "(Item :i -> :i)"))))

(deftest late-match-scrutinee-specialization ()
  (let ((items "(define-type (Item :a)
                  (declare Flag (Boolean -> Item Boolean))
                  (declare AnyItem (:a -> Item :a)))"))
    (signals tc:tc-error
      (check-coalton-types
       (format nil "~A (define (read-item p)
                         (let n = (match p ((Flag b) b) ((AnyItem _) False)))
                         (let _ = (the (Item String) p)) n)" items)))
    (check-coalton-types
     (format nil "~A (define (read-item p)
                       (let n = (match p ((Flag b) b) ((AnyItem _) False)))
                       (let _ = (the (Item Boolean) p)) n)" items)
     '("read-item" . "(Item Boolean -> Boolean)"))
    ;; Redundancy is a usefulness warning, not a type incompatibility.
    (handler-bind ((source:source-warning #'muffle-warning))
      (check-coalton-types
       (format nil "~A (define (read-item p)
                         (let n = (match p ((Flag b) b) ((Flag _) True) ((AnyItem _) False)))
                         (let _ = (the (Item Boolean) p)) n)" items)))
    (check-coalton-types
     (format nil "~A (define-type (Tag :a)
                       (declare FlagTag (Tag Boolean)) (declare CountTag (Tag Integer)))
                  (declare nested (Tag :a * Item :a -> :a))
                  (define (nested tag item)
                    (match tag
                      ((FlagTag) (match item ((Flag b) b) ((AnyItem b) (not b))))
                      ((CountTag) (match item ((AnyItem n) (1+ n))))))" items))))

(deftest gadt-constructor-constraint-diagnostics ()
  (dolist (case
            '(("Enum constructors cannot have typeclass constraints."
               "(package gadt-enum-constraint-test (import coalton-prelude))
                (repr :enum)
                (define-type (EqWitness :a) (declare HasEq (Eq :a => EqWitness :a)))")
              ("constructors of repr :transparent types cannot have typeclass constraints"
               "(package gadt-transparent-constraint-test (import coalton-prelude))
                (repr :transparent)
                (define-type (Box :a) (declare Pack (Eq :a => :a -> Box :a)))")
              ("constructors of repr :native types cannot have typeclass constraints"
               "(package gadt-native-constraint-test (import coalton-prelude))
                (repr :native cl:t)
                (define-type (Box :a) (declare Pack (Eq :a => :a -> Box :a)))")
              ("ambiguous"
               "(package gadt-ambiguous-constraint-test (import coalton-prelude))
                (define-type (Box :b) (declare Pack (Eq :a => Box :b)))")
              ("Cyclic type and class definitions"
               "(package gadt-cyclic-type-class-test (import coalton-prelude))
                (define-class (Cyc :a) (cyc-wrap (:a -> CycBox)))
                (define-type CycBox (declare PackCyc (Cyc :a => :a -> CycBox)))")
              ("type CYCTYPE and class CYCCLASS cannot be defined in a cycle"
               "(package gadt-cyclic-pruned-test (import coalton-prelude))
                (define-type (MutualA :a) (MkMutualA (MutualB :a) CycType))
                (define-type (MutualB :a) (MkMutualB (MutualA :a)))
                (define-type UnrelatedType (declare MkUnrelated (CycClass :a => :a -> UnrelatedType)))
                (define-class (InnocentClass :a) (innocent-m (:a -> CycType)))
                (define-type CycType (declare MkCyc (CycClass :a => :a -> CycType)))
                (define-class (CycClass :a) (cyc-m (:a -> CycType)))")
              ("type TYPEA and class CLSA cannot be defined in a cycle"
               "(package gadt-disjoint-cycles-test (import coalton-prelude))
                (define-type TypeA (declare MkTypeA (ClsA :a => :a -> TypeA)))
                (define-class (ClsB :a) (cls-b-m (:a -> TypeB)))
                (define-type TypeB (declare MkTypeB (ClsB :a => :a -> TypeB)))
                (define-class (ClsA :a) (cls-a-m (:a -> TypeA)))")
              ("Duplicate method definition"
               "(package gadt-dup-method-waves-test (import coalton-prelude))
                (define-class (FirstClass :a) (dup-m (:a -> Integer)))
                (define-type MiddleBox (declare MkMiddle (FirstClass :a => :a -> MiddleBox)))
                (define-class (SecondClass :a) (dup-m (:a -> MiddleBox)))")))
    (let ((diagnostic (collect-compiler-error (second case))))
      (is (and diagnostic (search (first case) diagnostic))))))

(deftest tuple-syntax-in-gadt-constructors ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (Witness :t)
        (declare AsPair (#[:a :b] -> Witness #[:a :b]))
        (declare AsFlag (Witness Boolean)))
      (declare unpack (Witness :t -> :t))
      (define (unpack w)
        (match w ((AsPair #[a b]) #[a b]) ((AsFlag) True)))")
    (is (codegen-test-eval "(== (noinline (unpack (AsPair (Tuple True \"word\")))) (Tuple True \"word\"))"))
    (is (codegen-test-eval "(unpack AsFlag)")))
  (let ((diagnostic (collect-compiler-error
                     "(package bad-tuple-constructor (import coalton-prelude))
                      (define-type Broken #[A B])")))
    (is (and diagnostic (search "tuple syntax `#[...]` cannot be used as a constructor definition" diagnostic)))))

(deftest gadt-coverage-still-finds-holes-in-seen-constructors ()
  (let ((diagnostic
          (collect-compiler-error
           "(package correlated-tag-test (import coalton-prelude))
            (define-type (Tag :a) (declare I (Boolean -> Tag Integer)) (declare S (Tag String)))
            (declare classify ((Tuple (Tag :a) (Tag :a)) -> Boolean))
            (define (classify p)
              (match p ((Tuple (I (True)) _) True) ((Tuple _ (S)) False)))")))
    (is (and diagnostic (search "missing case #[(I (FALSE)) (I _)]" diagnostic)))))

(deftest gadt-coverage-refutes-empty-fields ()
  (flet ((packet (field)
           (format nil
                   "(define-type (Same :a :b) (declare Refl (Same :x :x)))
                    (define-type Recursive (Roll Recursive))
                    (define-type Packet Here (Other ~A))
                    (declare get-packet (Packet -> Boolean))
                    (define (get-packet (Here)) True)" field)))
    (check-coalton-types (packet "(Tuple Boolean (Same Integer String))"))
    ;; A real witness, an opaque type, or an unresolved cycle cannot refute Other.
    (dolist (field '("(Tuple Boolean (Same Integer Integer))" "Integer" "Recursive"))
      (signals tc:tc-error (check-coalton-types (packet field))))))

(deftest gadt-coverage-refutes-empty-field-sums ()
  ;; Restricted needs an Envelope, and every Envelope alternative needs a
  ;; Proof, which exists only at Integer. The ordinary Wide fields before it
  ;; must not use up the search budget for that contradiction.
  (flet ((visit (index alternatives &optional (rest ""))
          (format nil
                  "(define-type (Proof :i) (declare Affirm (Proof Integer)))
                   (define-type Wide (W1 Integer) (W2 String) (W3 Boolean))
                   (define-type (Envelope :i) (Thin (Proof :i)) (Thick Wide (Proof :i)) ~A)
                   (define-type (Visit :i) Everywhere (Restricted Wide Wide Wide (Envelope :i)))
                   (define-type (Lane :i) (declare East (Lane String)) (declare West (Lane Integer)))
                   (define-type Route (declare Road (Visit :i * Lane :i -> Route)))
                   (declare examine (Visit ~A -> Boolean))
                   (define (examine (Everywhere)) True)
                   (declare route (Route -> Integer))
                   (define (route r)
                     (match r
                       ((Road (Everywhere) _) 1)~A))"
                  alternatives index rest)))
    (check-coalton-types (visit "String" ""))
    ;; A real Restricted value, or an Envelope cycle that the bounded search
    ;; leaves unresolved.
    (dolist (case '(("Integer" "") ("String" "(Extra Wide)") ("String" "(Wrapped (Envelope :i))")))
      (signals tc:tc-error (check-coalton-types (apply #'visit case))))
    ;; A Restricted visit exists only with a West lane.
    (multiple-value-bind (useless missing)
       (match-analysis-report (visit "String" "" "
                       ((Road _ (West)) 2)"))
      (is (null useless))
      (is (null missing)))
    (let ((program (visit "String" "" "
                        ((Road _ (West)) 2)
                        ((Road (Restricted _ _ _ _) (East)) 3)")))
      (multiple-value-bind (useless missing) (match-analysis-report program)
        (is (equal (arm-lines program "((Road (Restricted") useless))
        (is (null missing))))
    (let ((missing (nth-value 1 (match-analysis-report (visit "String" "")))))
      (is (= 1 (length missing)))
      (is (search "(RESTRICTED" (first missing)))
      (is (not (search "(EAST)" (first missing)))))))

(deftest gadt-coverage-keeps-independent-refutations ()
  ;; Exploring the trees in a Crate needs more than the search budget. That
  ;; must not hide the contradiction in an independent Proof field, nor in an
  ;; Envelope whose every alternative needs a Proof, in either field order.
  (flet ((visit (index field crate-first)
           (with-output-to-string (s)
             (write-line "(define-type (Proof :i) (declare Affirm (Proof Integer)))" s)
             (write-line "(define-type (Envelope :i) (Thin (Proof :i)) (Thick (Proof :i)))" s)
             (write-line "(define-type Tree0 Leaf Seed)" s)
             (loop :for i :from 1 :to 6
                   :do (format s "(define-type Tree~D (Bud~D Tree~D Tree~D) (Fork~D Tree~D Tree~D))~%"
                               i i (1- i) (1- i) i (1- i) (1- i)))
             (write-line "(define-type Crate (Boxed Tree6))" s)
             (format s "(define-type (Visit :i) Plain (Loaded ~:[~A Crate~;Crate ~A~]))~%" crate-first field)
             (format s "(declare plain-only (Visit ~A -> Boolean))~%(define (plain-only (Plain)) True)" index))))
    (dolist (field '("(Proof :i)" "(Envelope :i)"))
      (dolist (crate-first '(nil t))
        (check-coalton-types (visit "String" field crate-first))
        (signals tc:tc-error (check-coalton-types (visit "Integer" field crate-first)))))))

(defun match-analysis-report (program)
  "Compile PROGRAM, returning the source lines of the useless match cases and
the text of each non-exhaustive match warning."
  (let ((useless nil)
        (missing nil))
    (handler-bind ((source:source-warning
                     (lambda (condition)
                       (let ((text (princ-to-string condition)))
                         (cond
                           ((search "useless match case" text :test #'char-equal)
                            (let* ((arrow (search "-->" text))
                                   (start (1+ (position #\: text :start arrow))))
                              (push (parse-integer text :start start :junk-allowed t) useless)))
                           ((search "non-exhaustive match" text :test #'char-equal)
                            (push text missing))))
                       (muffle-warning condition))))
      (check-coalton-types program))
    (values (sort useless #'<) missing)))

(defun arm-lines (program &rest markers)
  "The source line of each MARKER in PROGRAM."
  (mapcar (lambda (marker)
            (1+ (count #\Newline program :end (search marker program))))
          markers))

(deftest mixed-literal-constructor-gadt-coverage ()
  ;; Literal and constructor patterns share a column when GADT evidence
  ;; from another column fixes its type differently in each row.
  (flet ((check (columns arms useless-markers &optional missing)
           (let ((program
                   (format nil "(define-type (Tag :a) (declare TextTag (Tag String)) (declare UnitTag (Tag Unit)))
(declare classify (~A -> Integer))
(define (classify p)
  (match p~{~%    ~A~}))" columns arms)))
             (multiple-value-bind (useless-lines warnings) (match-analysis-report program)
               (is (equal (apply #'arm-lines program useless-markers) useless-lines))
               (cond
                 (missing
                  (is (= 1 (length warnings)))
                  (is (search missing (first warnings))))
                 (t
                  (is (null warnings))))))))
    (check "(Tuple :a (Tag :a))"
           '("((Tuple \"\" (TextTag)) 1)" "((Tuple (Unit) (UnitTag)) 2)" "((Tuple _ (TextTag)) 3)")
           '())
    (check "(Tuple :a (Tag :a))"
           '("((Tuple (Unit) (UnitTag)) 1)" "((Tuple \"\" (TextTag)) 2)" "((Tuple _ (TextTag)) 3)")
           '())
    (check "(Tuple (Tag :a) :a)"
           '("((Tuple (TextTag) \"\") 1)" "((Tuple (UnitTag) (Unit)) 2)" "((Tuple (TextTag) _) 3)")
           '())
    (check "(Tuple :a (Tag :a))"
           '("((Tuple (Unit) (UnitTag)) 1)" "((Tuple _ (TextTag)) 2)" "((Tuple \"\" (TextTag)) 3)")
           '("((Tuple \"\" (TextTag)) 3)"))
    (check "(Tuple :a (Tag :a))"
           '("((Tuple \"\" (TextTag)) 1)" "((Tuple (Unit) (UnitTag)) 2)")
           '()
           "missing case #[_ (TEXTTAG)]")))

(deftest mixed-literal-constructor-overloaded-coverage ()
  ;; A literal of a type with constructors matches the values that a user
  ;; Eq instance relates to it, which the analysis cannot know. It may
  ;; report a row as useless only if the row is unreachable for every
  ;; such instance, and coverage never relies on a literal.
  (flet ((check (type arms useless-markers &optional missing)
           (let ((program
                   (format nil "(define-type Amount (Amount Integer) ZeroAmount)
(define-instance (Eq Amount)
  (define (== a b)
    (match (Tuple a b)
      ((Tuple (Amount x) (Amount y)) (== x y))
      ((Tuple (ZeroAmount) (ZeroAmount)) True)
      (_ False))))
(define-ring Amount
  (define (+ _a b) b) (define (- _a b) b) (define (* _a b) b)
  (define (from-int n) (Amount n)))
(declare classify (~A -> Integer))
(define (classify p)
  (match p~{~%    ~A~}))" type arms)))
             (multiple-value-bind (useless-lines warnings) (match-analysis-report program)
               (is (equal (apply #'arm-lines program useless-markers) useless-lines))
               (cond
                 (missing
                  (is (= 1 (length warnings)))
                  (is (search missing (first warnings))))
                 (t
                  (is (null warnings))))))))
    (check "Amount" '("(5 1)" "((Amount _) 2)" "((ZeroAmount) 3)") '())
    (check "Amount" '("((Amount _) 1)" "((ZeroAmount) 2)" "(5 3)") '("(5 3)"))
    (check "Amount" '("((Amount 5) 1)" "(5 2)" "(_ 3)") '())
    (check "Amount" '("(5 1)" "(5 2)" "((Amount _) 3)" "((ZeroAmount) 4)") '("(5 2)"))
    (check "Amount" '("(5 1)" "((Amount _) 2)") '() "missing case (ZEROAMOUNT)")
    (check "(Optional Amount)"
           '("((Some (Amount _)) 1)" "((Some (ZeroAmount)) 2)" "((Some 5) 3)" "((None) 4)")
           '("((Some 5) 3)"))
    (check "(Tuple Amount Boolean)"
           '("((Tuple 5 (True)) 1)" "((Tuple (Amount _) _) 2)" "((Tuple _ (False)) 3)" "((Tuple (ZeroAmount) _) 4)")
           '())
    (check "(Tuple Boolean Amount)"
           '("((Tuple _ (Amount _)) 1)" "((Tuple (True) (ZeroAmount)) 2)" "((Tuple (True) 5) 3)")
           '("((Tuple (True) 5) 3)")
           "missing case #[(FALSE) (ZEROAMOUNT)]")))

(deftest gadt-coverage-checks-unexpanded-fields ()
  ;; A Door's index is fixed only through its fields: Metered holds a Permit,
  ;; which exists only for Integer. With a Lane sharing the index, the only
  ;; values are Free/East, Free/West and Metered/West. Each sequence of rows,
  ;; in both field orders and with Door both as a GADT and as an ordinary
  ;; type, is checked against direct first-match enumeration of those values,
  ;; including the displayed missing case. The first two sequences once gave
  ;; a missing case that cannot be built and hid a row that only Metered
  ;; could reach; the rest cover each outcome: exhaustive with and without a
  ;; useless row, and a hole that needs or avoids the Permit field.
  (let* ((crossings '((free east) (free west) (metered west)))
         (sequences '(((free _) (_ west))
                      ((_ west) (metered _))
                      ((metered _) (_ west))
                      ((free _) (metered _))
                      ((_ east) (metered _))
                      ((_ west) (_ east))
                      ((free west) (_ east) (metered _))
                      ((_ west) (free _) (metered _))
                      ((free _) (_ west) (_ _))
                      ((_ _) (free _))
                      ((metered _))
                      ((_ east) (free west))))
         (door-patterns '((free . "(Free)") (metered . "(Metered _)") (_ . "_")))
         (lane-patterns '((east . "(East)") (west . "(West)") (_ . "_")))
         ;; Each displayable missing pattern, with the values it denotes.
         (door-witnesses '(("(FREE)" free) ("(METERED _)" metered)
                           ("(METERED (NUMPASS))" metered) ("_" free metered)))
         (lane-witnesses '(("(EAST)" east) ("(WEST)" west) ("_" east west))))
    (flet ((matches-p (row value)
             (every (lambda (pattern part) (or (eq pattern '_) (eq pattern part))) row value)))
      (dolist (door '("(declare Free (Door :i)) (declare Metered (Permit :i -> Door :i))"
                      "Free (Metered (Permit :i))"))
        (dolist (door-first '(t nil))
          (dolist (sequence sequences)
            (let* ((arms (loop :for (door-pattern lane-pattern) :in sequence
                               :for n :from 1
                               :for door-text := (cdr (assoc door-pattern door-patterns))
                               :for lane-text := (cdr (assoc lane-pattern lane-patterns))
                               :collect (if door-first
                                            (format nil "((Road ~A ~A) ~D)" door-text lane-text n)
                                            (format nil "((Road ~A ~A) ~D)" lane-text door-text n))))
                   (program
                     (format nil "(define-type (Lane :i) (declare East (Lane String)) (declare West (Lane Integer)))
(define-type (Permit :i) (declare NumPass (Permit Integer)))
(define-type (Door :i) ~A)
(define-type Crossing (declare Road (~A -> Crossing)))
(declare classify (Crossing -> Integer))
(define (classify c)
  (match c~{~%    ~A~}))"
                             door (if door-first "Door :i * Lane :i" "Lane :i * Door :i") arms))
                   (expected-useless
                     (loop :for row :in sequence
                           :for arm :in arms
                           :for k :from 0
                           :unless (some (lambda (value)
                                           (and (matches-p row value)
                                                (notany (lambda (earlier) (matches-p earlier value))
                                                        (subseq sequence 0 k))))
                                         crossings)
                             :collect arm))
                   (unmatched (remove-if (lambda (value)
                                           (some (lambda (row) (matches-p row value)) sequence))
                                         crossings)))
              (multiple-value-bind (useless-lines warnings) (match-analysis-report program)
                (is (equal (apply #'arm-lines program expected-useless) useless-lines)
                    "Useless rows ~S in ~S" useless-lines arms)
                (cond
                  ((null unmatched)
                   (is (null warnings) "Spurious missing case for ~S" arms))
                  (t
                   (is (= 1 (length warnings)) "No missing case for ~S" arms)
                   ;; The witness must denote some value that no row matches.
                   (is (loop :for (door-text . doors) :in door-witnesses
                             :thereis (loop :for (lane-text . lanes) :in lane-witnesses
                                            :thereis (and (search (if door-first
                                                                      (format nil "missing case (ROAD ~A ~A)" door-text lane-text)
                                                                      (format nil "missing case (ROAD ~A ~A)" lane-text door-text))
                                                                  (first warnings))
                                                          (some (lambda (value)
                                                                  (and (member (first value) doors)
                                                                       (member (second value) lanes)))
                                                                unmatched))))
                       "Missing case for ~S does not denote ~S: ~A" arms unmatched (first warnings))))))))))))

(deftest pattern-search-does-not-revisit-covered-cases ()
  (with-codegen-test-environment
    (codegen-test-inspect
     "(define-type (Tag :a) (declare LeftTag (Tag :a)) (declare RightTag (Tag :a)))")
    (flet ((within (fn limit thunk)
             (let ((original (symbol-function fn)) (calls 0))
               (unwind-protect
                    (progn
                      (setf (symbol-function fn)
                            (lambda (&rest args)
                              (when (> (incf calls) limit) (error "Exceeded ~D calls to ~S" limit fn))
                              (apply original args)))
                      (funcall thunk))
                 (setf (symbol-function fn) original)))))
      (let* ((env entry:*global-environment*)
             (tag (tc:apply-type-argument (tc:type-entry-type (tc:lookup-type env (intern "TAG")))
                                          (tc:make-variable)))
             (type (tc:qualify nil tag))
             (wild (tc:make-pattern-wildcard :type type))
             (left (tc:make-pattern-constructor :name (intern "LEFTTAG") :type type :patterns nil))
             (row (make-list 16 :initial-element wild))
             (matrix (list (cons left (rest row)) row)))
        (within 'coalton-impl/analysis/pattern-exhaustiveness::search-column-cases 16
                (lambda ()
                  (is (eq t (coalton-impl/analysis:find-non-matching-value
                             matrix (make-list 16 :initial-element tag) env)))
                  (is (not (coalton-impl/analysis:useful-pattern-p (list wild left) left env tag)))))
        (let* ((depth 48)
               (pat (parse-form (with-output-to-string (s)
                                  (dotimes (i depth) (write-string "(Some " s))
                                  (write-char #\_ s)
                                  (dotimes (i depth) (write-char #\) s)))
                                #'parser:parse-pattern)))
          (within 'tc:lookup-constructor (* 2 depth)
                  (lambda ()
                    (coalton-impl/typechecker/define::visit-pattern-queue
                     (list (list pat tag)) (tc:make-tc-env :env env) (constantly nil)
                     (lambda (item)
                       (when (typep (first item) 'parser:pattern-constructor)
                         (loop :for child :in (parser:pattern-constructor-patterns (first item))
                               :collect (list child tag))))))))))))

(deftest gadt-coverage-independent-column-growth-is-bounded ()
  ;; Proving a Metered door's Lane impossible must not make the unrelated
  ;; Selector columns before it retry their other constructors, which would
  ;; repeat the Door/Lane search once per combination of selectors. Measure
  ;; work rather than elapsed time, allowing linear growth instead of
  ;; requiring an exact traversal count.
  (let* ((searcher 'coalton-impl/analysis/pattern-exhaustiveness::search-column-cases)
         (original (symbol-function searcher))
         (lane-searches 0))
    (flet ((lane-searches (selectors)
             (setf lane-searches 0)
             (let ((warnings
                     (nth-value 1 (match-analysis-report
                                   (format nil "(define-type Selector Chosen LeftOver RightOver)
(define-type (Lane :i) (declare East (Lane String)) (declare West (Lane Integer)))
(define-type (Permit :i) (declare NumPass (Permit Integer)))
(define-type (Door :i) Free (Metered (Permit :i)))
(define-type Route (declare Road (~{~A * ~}Door :i * Lane :i -> Route)))
(declare classify (Route -> Integer))
(define (classify x)
  (match x~{~%    ((Road ~{~A ~}_ _) 1)~}
    ((Road ~{~A ~}(Free) _) 2)
    ((Road ~:*~{~A ~}_ (West)) 3)))"
                                           (make-list selectors :initial-element "Selector")
                                           (loop :for j :below selectors
                                                 :collect (loop :for k :below selectors
                                                                :collect (if (= j k) "(Chosen)" "_")))
                                           (make-list selectors :initial-element "_"))))))
               (is (null warnings))
               lane-searches)))
      (unwind-protect
           (progn
             (setf (symbol-function searcher)
                   (lambda (matrix column-types &rest args)
                     (let ((head (tc:base-type (first column-types))))
                       (when (and (tc:tycon-p head)
                                  (string= "LANE" (symbol-name (tc:tycon-name head))))
                         (incf lane-searches)))
                     (apply original matrix column-types args)))
             (let ((alone (lane-searches 0)))
               (is (plusp alone))
               (is (<= (lane-searches 4) (* 5 alone)))))
        (setf (symbol-function searcher) original)))))

(deftest test-deep-constructor-pattern-analysis ()
  (let* ((specializer 'coalton-impl/analysis/pattern-exhaustiveness::specialize-matrix)
         (original (symbol-function specializer))
         (specializations 0)
         (warnings nil))
    (flet ((nested (inner)
             (dotimes (depth 16 inner)
               (setf inner (format nil "(Layer ~A)" inner)))))
      (unwind-protect
           (progn
             ;; Bound work instead of using a machine-dependent wall-clock timeout.
             (setf (symbol-function specializer)
                   (lambda (matrix pattern)
                     (when (> (incf specializations) 2000)
                       (error "Repeated constructor specialization in pattern analysis"))
                     (funcall original matrix pattern)))
             (handler-bind ((source:source-warning
                             (lambda (condition)
                               (push (princ-to-string condition) warnings)
                               (muffle-warning condition))))
               (let ((type (format nil "(~A -> Integer)" (nested "(Tuple Boolean Boolean)"))))
                 (check-coalton-types
                  (format nil
                          "(define-type (Layer :a) (Layer :a))
                           (declare deep-match ~A)
                           (define (deep-match value)
                             (match value
                               (~A 0)
                               (~A 1)
                               (~A 2)
                               (~A 3)
                               (_ 4)))"
                          type
                          (nested "(Tuple (True) (True))")
                          (nested "(Tuple (True) (False))")
                          (nested "(Tuple (False) (True))")
                          (nested "(Tuple (False) (False))"))
                  (cons "deep-match" type))))
             (is (< specializations 2000))
             (is (= 1 (count-if (lambda (warning)
                                 (search "useless match case" warning))
                               warnings)))
             (is (notany (lambda (warning)
                           (search "non-exhaustive match" warning))
                         warnings)))
        (setf (symbol-function specializer) original)))))

(deftest test-tuple-syntax-independent-of-imports ()
  (let* ((pkg-name (symbol-name (gensym "TUPLE-SYNTAX-NO-IMPORTS-")))
         (program (format nil "(package ~A)
(declare f (#[coalton:Integer coalton:String] -> #[coalton:String coalton:Integer coalton:Boolean]))
(define (f #[a b])
  #[b a coalton:True])"
                          pkg-name)))
    (is (null (collect-compiler-error program)))))

(deftest test-tuple-syntax-non-exhaustive-and-pattern-printing ()
  (let ((warning-2 (collect-compiler-error
                    "(package coalton-unit-tests/prelude
                       (import coalton-prelude))
                     (define (f p)
                       (match p
                         (#[(True) (True)] 1)))"))
        (warning-nested (collect-compiler-error
                         "(package coalton-unit-tests/prelude
                            (import coalton-prelude))
                          (define (f opt)
                            (match opt
                              ((Some #[(True) (True)]) 1)
                              ((None) 0)))"))
        (warning-3 (collect-compiler-error
                    "(package coalton-unit-tests/prelude
                       (import coalton-prelude))
                     (define (f t)
                       (match t
                         (#[(True) (True) (True)] 1)))"))
        (warning-8 (collect-compiler-error
                    "(package coalton-unit-tests/prelude
                       (import coalton-prelude))
                     (define (f t)
                       (match t
                         (#[(True) _ _ _ _ _ _ _] 1)))"))
        (warning-nested-wildcard
          (collect-compiler-error
           "(package coalton-unit-tests/prelude
              (import coalton-prelude))
            (define (f p)
              (match p
                (#[(None) (True)] 1)
                (#[(None) (False)] 2)))")))
    (is (search "missing case #[(FALSE) _]" warning-2))
    (is (search "missing case (SOME #[(FALSE) _])" warning-nested))
    (is (search "missing case #[(FALSE) _ _]" warning-3))
    (is (search "missing case #[(FALSE) _ _ _ _ _ _ _]" warning-8))
    (is (search "missing case #[(SOME _) _]" warning-nested-wildcard)))

  ;; parser:pattern-constructor prints Tuple..Tuple8 using #[...].
  (let* ((*package* (find-package "COALTON-USER"))
         (source (source:make-source-string "#[a #[b _]]"))
         (pattern (with-open-stream (stream (source:source-stream source))
                    (parser:parse-pattern
                     (parser:with-coalton-reader-context stream
                       (nth-value 0 (parser:maybe-read-form stream source parser:*coalton-eclector-client*)))
                     source))))
    (is (string= "#[A #[B _]]" (princ-to-string pattern)))))
