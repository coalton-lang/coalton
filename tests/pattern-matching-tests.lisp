(in-package #:coalton-native-tests)

(coalton-toplevel
  (derive Eq)
  (define-type PatternNumber (PatternNumber Integer))
  (define-instance (Num PatternNumber)
    (define (+ (PatternNumber a) (PatternNumber b)) (PatternNumber (+ a b)))
    (define (- (PatternNumber a) (PatternNumber b)) (PatternNumber (- a b)))
    (define (* (PatternNumber a) (PatternNumber b)) (PatternNumber (* a b)))
    (define (fromInt x) (PatternNumber x)))
  (declare numeric-one? (Num :a => :a -> Boolean))
  (define (numeric-one? x) (match x (1 True) (_ False)))
  (declare nested-numeric-one? (Num :a => Optional :a -> Boolean))
  (define (nested-numeric-one? x) (match x ((Some 1) True) (_ False)))
  (declare delayed-numeric-one? (Num :a => :a -> (Void -> Boolean)))
  (define (delayed-numeric-one? x) (fn () (match x (1 True) (_ False)))))

(define-test test-overloaded-integer-patterns ()
  (is (numeric-one? (the Integer 1)))
  (is (numeric-one? (the IFix 1)))
  (is (numeric-one? (the UFix 1)))
  (is (numeric-one? 1.0))
  (is (numeric-one? 1.0d0))
  (is (numeric-one? (the Fraction 1)))
  (is (numeric-one? (the big-float:Big-Float 1)))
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

(deftest gadt-parameter-must-cover-the-incoming-type ()
  (signals tc:tc-error
    (check-coalton-types
     "(define-type (Tag :a) (declare TagInt (Tag Integer)) (declare TagStr (Tag String)))
      (declare int-only (Tag :a -> Boolean))
      (define (int-only (TagInt)) True)")))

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
          (handler-case
              (progn (expand form) (is nil "Accepted ~A" form))
            (tc:tc-error (c) (is (string= (first case) (source:message c)))))))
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
      (handler-case
          (progn (inspect-at "Boolean") (is nil "Accepted a reflected IsInt test on Tag Boolean"))
        (tc:tc-error (c) (is (string= "Incompatible match pattern" (source:message c)))))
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

(deftest reflected-gadt-results-own-their-constraints ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (Tag :a) (declare TInt (Tag Integer)) (declare TStr (Tag String)))
      (define-struct (Hint :a) (value :a))
      (declare numbers (Tag :a -> coalton/types:TypeScheme))
      (define (numbers _tag) (return (type-of (match _tag ((TInt) 1) ((TStr) 2)))))
      (declare conversions (Tag :a * :a -> coalton/types:TypeScheme))
      (define (conversions _tag _x) (type-of (match _tag ((TInt) (into _x)) ((TStr) (into _x)))))
      (declare supplied (Into :a :b => Tag :a * :a * Hint :b -> coalton/types:TypeScheme))
      (define (supplied _tag _x _hint)
        (type-of (let ((r (match _tag ((TInt) (into _x)) ((TStr) (into _x)))))
                   (if True r (.value _hint)))))
      (define-type (Packed :a :b) (declare Pack (:h -> Packed (List :h) (List :h))))
      (declare sample (Void -> Packed (List Integer) :b))
      (define (sample) (error \"evaluated a reflected operand\"))
      (define (items) (type-of (match (sample) ((Pack x) (Cons x Nil)))))
      (declare choose (Packed (List Integer) :b * Hint :b -> coalton/types:TypeScheme))
      (define (choose _packed _hint)
        (type-of (let ((v (match _packed ((Pack x) (Cons x Nil)))))
                   (if True v (.value _hint)))))")
    (dolist (case '(("(numbers TInt)" "(Num :r => :r)")
                    ("(conversions TStr \"x\")" "((Into Integer :r) (Into String :r) => :r)")
                    ("(supplied TStr \"x\" (Hint \"y\"))" ":r")
                    ("(items)" "(List Integer)")
                    ("(choose (Pack (the Integer 3)) (Hint (the (List Integer) Nil)))" ":r")))
      (let ((expected (tc:parse-ty-scheme (parse-form (second case) #'parser:parse-qualified-type)
                                          entry:*global-environment*)))
        (is (tc:ty-scheme= expected (codegen-test-eval (first case))) "Reflected scheme for ~A" (first case))))))

(deftest reflected-gadt-result-can-use-a-scoped-dictionary ()
  ;; The result of .value fixes which dictionary the inner match needs.
  ;; The dictionary and its hidden input type belong to the callback.
  (with-codegen-test-environment
    (codegen-test-inspect "(define-class (Project :h :r) (project (:h -> :r)))")
    (finishes
      (codegen-test-inspect
       "(define-type (Tag :a) (declare TInt (Tag Integer)) (declare TStr (Tag String)))
        (define-struct (Hint :r) (value :r))
        (define-type Packed
          (declare WithCallback
            (((forall (:i) (Project :h :r => Tag :i * :h * Hint :r -> coalton/types:TypeScheme))
              -> coalton/types:TypeScheme) -> Packed)))
        (declare inspect-packed (Packed -> coalton/types:TypeScheme))
        (define (inspect-packed p)
          (match p ((WithCallback k)
            (k (fn (_tag _x _hint)
                 (type-of (let ((v (match _tag ((TInt) (project _x)) ((TStr) (project _x)))))
                            (if True v (.value _hint)))))))))"))
    (handler-case
        (progn
          (codegen-test-inspect
           "(define-type Hidden (declare Hide (:h -> Hidden)))
            (define (missing _box) (type-of (match _box ((Hide x) (project x)))))")
          (is nil "A predicate on a freshly opened field escaped in the reflected result."))
      (tc:tc-error (c)
        (is (string= "Unsatisfied constraint on existential type" (source:message c)))))))

(deftest reflection-distinguishes-outer-and-inner-existentials ()
  (dolist (given '("" "Into :h String => "))
    (with-codegen-test-environment
      (codegen-test-compile
       (format nil
               "(define-type (Tag :i) (declare TInt (Tag Integer)) (declare TStr (Tag String)))
                (define-type Packed
                  (declare WithCallback
                    (((forall (:i) (~ATag :i * :h -> coalton/types:TypeScheme))
                      -> coalton/types:TypeScheme) -> Packed)))
                (declare reflect-packed (Packed -> coalton/types:TypeScheme))
                (define (reflect-packed p)
                  (match p ((WithCallback k)
                    (k (fn (_tag _x)
                         (type-of (match _tag ((TInt) (into _x)) ((TStr) (into _x)))))))))"
               given))
      (let* ((scheme (codegen-test-eval "(reflect-packed (WithCallback (fn (f) (f TInt \"x\"))))"))
             (qualified (tc:ty-scheme-type scheme))
             (preds (tc:qualified-ty-predicates qualified)))
        (is (= 1 (length (tc:ty-scheme-kinds scheme))))
        (is (equal '(coalton/classes:Into) (mapcar #'tc:ty-predicate-class preds)))
        (destructuring-bind (input output) (tc:ty-predicate-types (first preds))
          (is (and (tc:tyvar-p input) (tc:tyvar-existential-p input)))
          (is (and (tc:tgen-p output) (tc:ty= output (tc:qualified-ty-type qualified))))))
      (handler-case
          (progn
            (codegen-test-inspect
             "(define-type Hidden (declare Hide (:h -> Hidden)))
              (declare reflect-inner (Packed * Hidden -> coalton/types:TypeScheme))
              (define (reflect-inner p _box)
                (match p ((WithCallback k)
                  (k (fn (_tag _outer) (type-of (match _box ((Hide fresh) (into fresh)))))))))")
            (is nil "A predicate on a new opening escaped the reflected operand."))
        (tc:tc-error (c)
          (is (string= "Unsatisfied constraint on existential type" (source:message c))))))))

(deftest reflection-discharges-ordinary-and-deferred-predicates-alike ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (Tag :a) (declare L (Tag Integer)))
      (define-class (Mark :a) (marked (:a -> Boolean)))
      (define-class (Mark :a => View :a))
      (define-instance (Mark :a => Mark (Optional :a))
        (define (marked opt) (match opt ((Some x) (marked x)) ((None) False))))
      (declare reflect-outside (View :a => Tag :a * :a -> coalton/types:TypeScheme))
      (define (reflect-outside _tag _x) (type-of (match _tag ((L) (marked _x)))))
      (declare reflect-inside (View :a => Tag :a * :a -> List coalton/types:TypeScheme))
      (define (reflect-inside tag _x)
        (match tag ((L) [(type-of (marked _x)) (type-of (marked (Some _x)))])))
      (declare reflect-unrelated (Mark :b => Tag :a * :a * :b -> coalton/types:TypeScheme))
      (define (reflect-unrelated tag _x _other)
        (match tag ((L) (type-of (marked _x)))))")
    ;; No global Mark Integer instance was available when the schemes were captured.
    (codegen-test-compile
     "(define-instance (Mark Integer) (define (marked _) (error \"evaluated a reflected operand\")))
      (define-instance (View Integer))
      (define-instance (Mark String) (define (marked _) False))")
    (dolist (scheme (cons (codegen-test-eval "(reflect-outside L 1)")
                          (codegen-test-eval "(reflect-inside L 1)")))
      (is (tc:ty-scheme= (tc:to-scheme tc:*boolean-type*) scheme) "Unexpected reflected scheme: ~A" scheme))
    (let ((expected (tc:qualify (list (tc:make-ty-predicate :class (intern "MARK") :types (list tc:*integer-type*)))
                                tc:*boolean-type*)))
      (is (tc:ty-scheme= (tc:to-scheme expected) (codegen-test-eval "(reflect-unrelated L 1 \"x\")"))))))

(deftest reflection-improves-types-before-discharging-givens ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Keyed :k :v (:k -> :v))
        (key-agrees (:k * :v -> Boolean))
        (key-value (:k -> :v)))
      (declare describe-key (Keyed :k String => :k -> coalton/types:TypeScheme))
      (define (describe-key _k) (type-of (Tuple (key-agrees _k \"\") (key-value _k))))")
    (codegen-test-compile
     "(define-instance (Keyed Integer String)
        (define (key-agrees _ _) False)
        (define (key-value _) \"\"))")
    (let ((expected (tc:parse-ty-scheme (parse-form "(Tuple Boolean String)" #'parser:parse-qualified-type)
                                        entry:*global-environment*)))
      (is (tc:ty-scheme= expected (codegen-test-eval "(describe-key (the Integer 1))"))))))

(deftest reflection-improves-fresh-outputs-from-given-fundeps ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Keyed :k :v (:k -> :v))
        (key-value (:k -> :v))
        (key-agrees (:k * :v -> Boolean)))
      (define-class (Keyed :k :v => View :k :v))
      (define-class (Keyed :k :v => Hidden :k))
      (define-type (Tag :a) (declare L (Tag Integer)))
      (define-type (Key :k) (declare AnInt (Key Integer)) (declare AString (Key String)))
      (declare outside (Keyed Integer String => Tag :a * :a -> coalton/types:TypeScheme))
      (define (outside _tag _k) (type-of (match _tag ((L) (key-value _k)))))
      (declare inside (Keyed Integer String => Tag :a * :a -> coalton/types:TypeScheme))
      (define (inside tag _k) (match tag ((L) (type-of (key-value _k)))))
      (declare by-super (View :k String => :k -> coalton/types:TypeScheme))
      (define (by-super _k) (type-of (key-value _k)))
      (declare by-hidden (Hidden :k => :k -> coalton/types:TypeScheme))
      (define (by-hidden _k) (type-of (Tuple _k (key-value _k))))
      (declare correlated (Keyed :k :k => Key :k * :k -> coalton/types:TypeScheme))
      (define (correlated _tag _k)
        (type-of (Tuple _k (match _tag ((AnInt) (key-value _k)) ((AString) (key-value _k))))))
      (declare independent (Keyed Integer String => :x -> coalton/types:TypeScheme))
      (define (independent _x) (type-of (Tuple _x (key-value _x))))
      (declare fixed-output (Keyed Integer String => :v -> coalton/types:TypeScheme))
      (define (fixed-output _v) (type-of (key-agrees (the Integer 0) _v)))")
    ;; Compare schemes in the environment in which they were captured. The
    ;; concrete instances are needed only to call the functions.
    (let ((env entry:*global-environment*))
      (codegen-test-compile
       "(define-instance (Keyed Integer String)
          (define (key-value _) \"\") (define (key-agrees _ _) False))
        (define-instance (View Integer String))
        (define-instance (Hidden Integer))
        (define-instance (Keyed String String)
          (define (key-value x) x) (define (key-agrees _ _) False))")
      (dolist (case '(("(outside L 1)" "String")
                      ("(inside L 1)" "String")
                      ("(by-super (the Integer 1))" "String")
                      ("(by-hidden (the Integer 1))" "(Keyed :k :v => Tuple :k :v)")
                      ("(correlated AString \"x\")" "(Tuple :k :k)")
                      ("(independent True)" "(Keyed :k :v => Tuple :k :v)")
                      ("(fixed-output True)" "(Keyed Integer :v => Boolean)")))
        (let ((expected (tc:parse-ty-scheme (parse-form (second case) #'parser:parse-qualified-type) env))
              (got (codegen-test-eval (first case))))
          (is (tc:ty-scheme= expected got) "Reflected ~A as ~A, expected ~A" (first case) got expected))))))

(deftest reflected-fundep-and-accessor-chain ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Probes :k :p (:k -> :p)) (get-probe (:k -> :p)))
      (define-struct Probe (label String))
      (define-struct (Holder :k) (key :k))
      (define-type (Tag :a) (declare L (Tag Integer)))
      (declare inside (Probes Integer Probe => Tag :a * Holder :a -> coalton/types:TypeScheme))
      (define (inside tag _h)
        (match tag ((L) (type-of (.label (get-probe (.key _h)))))))")
    (codegen-test-compile
     "(define-instance (Probes Integer Probe) (define (get-probe _) (error \"evaluated a reflected operand\")))")
    (is (tc:ty-scheme= (tc:to-scheme tc:*string-type*) (codegen-test-eval "(inside L (Holder 1))")))))

(deftest reflected-global-and-lexical-fundeps-agree-across-arms ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type KI KI) (define-type KS KS)
      (define-class (ToKey :a :k (:a -> :k)) (to-key (:a -> :k)) (agrees (:a * :k -> Boolean)))
      (define-class (ReadKey :k :v (:k -> :v)) (read-key (:k -> :v)))
      (define-type (Which :a) (declare IsInt (Which Integer)) (declare IsStr (Which String)))")
    (let ((basis entry:*global-environment*)
          (int "((IsInt) (Tuple 1 (read-key (to-key (the Integer 1)))))")
          (str "((IsStr) (Tuple \"x\" (read-key (to-key \"x\"))))"))
      (codegen-test-compile
       "(define-instance (ToKey Integer KI) (define (to-key _) KI) (define (agrees _ _) False))
        (define-instance (ToKey String KS) (define (to-key _) KS) (define (agrees _ _) True))
        (declare fixed (:k -> coalton/types:TypeScheme))
        (define (fixed _k) (type-of (agrees (the Integer 1) _k)))")
      (signals tc:tc-error
        (codegen-test-eval "(type-of (Tuple (agrees (the Integer 1) KI) (agrees (the Integer 1) KS)))"))
      (dolist (order `(("forward" ,int ,str) ("backward" ,str ,int)))
        (destructuring-bind (name first second) order
          (codegen-test-compile
           (format nil "(declare ~A ((ReadKey KI Integer) (ReadKey KS String) => Which :a -> coalton/types:TypeScheme))
                        (define (~A _w) (type-of (match _w ~A ~A)))" name name first second))))
      (codegen-test-compile
       "(define-instance (ReadKey KI Integer) (define (read-key _) (error \"evaluated operand\")))
        (define-instance (ReadKey KS String) (define (read-key _) (error \"evaluated operand\")))")
      (dolist (case '(("(forward IsInt)" "(Tuple :a :a)") ("(backward IsStr)" "(Tuple :a :a)")
                      ("(fixed False)" "(ToKey Integer :k => Boolean)")))
        (let ((expected (tc:parse-ty-scheme (parse-form (second case) #'parser:parse-qualified-type) basis))
              (got (codegen-test-eval (first case))))
          (is (tc:ty-scheme= expected got) "Reflected ~A as ~A, expected ~A" (first case) got expected))))))

(deftest reflection-follows-instance-prerequisites ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (Wrap :a) (Wrap :a))
      (define-class (FirstStep :k :m (:k -> :m)) (first-step (:k -> :m)))
      (define-class (BaseStep :m :v (:m -> :v)) (finish (:m -> :v)))
      (define-class ((FirstStep :k (Wrap :m)) (BaseStep :m :v) => BigGiven :k :v (:k -> :v)))
      (define-class (NextStep :m :v (:m -> :v)))
      (define-instance (BaseStep :m :v => NextStep (Wrap :m) :v))
      (define-class (ViaField :k :v (:k -> :v)) (via-field (:k -> :v)))
      (define-instance ((FirstStep :k (Wrap :m)) (BaseStep :m :v) => ViaField (Wrap :k) :v)
        (define (via-field (Wrap k)) (let (Wrap m) = (first-step k)) (finish m)))
      (define-class (ViaInstance :k :v (:k -> :v)) (via-instance (:k -> :v)))
      (define-instance ((FirstStep :k :m) (NextStep :m :v) => ViaInstance (Wrap :k) :v)
        (define (via-instance _) (error \"evaluated operand\")))
      (declare hidden (BigGiven :k Integer => :k -> coalton/types:TypeScheme))
      (define (hidden _k) (type-of (via-field (Wrap _k))))
      (inline)
      (declare run-hidden (BigGiven :k Integer => :k -> Integer))
      (define (run-hidden k) (via-field (Wrap k)))
      (declare two-step ((FirstStep :k (Wrap :x)) (BaseStep :x String) => :k -> coalton/types:TypeScheme))
      (define (two-step _k) (type-of (via-instance (Wrap _k))))")
    (codegen-test-compile
     "(define-instance (FirstStep Integer (Wrap Boolean)) (define (first-step _) (Wrap True)))
      (define-instance (BaseStep Boolean Integer) (define (finish x) (if x 71 42)))
      (define-instance (BigGiven Integer Integer))
      (define-instance (FirstStep String (Wrap String)) (define (first-step x) (Wrap x)))
      (define-instance (BaseStep String String) (define (finish x) x))")
    (is (= 71 (codegen-test-eval "(run-hidden (the Integer 1))")))
    (dolist (case `(("(hidden (the Integer 1))" ,tc:*integer-type*) ("(two-step \"key\")" ,tc:*string-type*)))
      (let ((got (codegen-test-eval (first case))))
        (is (tc:ty-scheme= (tc:to-scheme (second case)) got)
            "Reflected ~A as ~A, expected ~A" (first case) got (second case))))))

(deftest new-instance-prerequisites-expose-superclass-fundeps ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (Wrap :a) (Wrap :a))
      (define-class (Base :k :v (:k -> :v)))
      (define-class (Base :k :v => Middle :k :v))
      (define-class (Middle :k :v => Child :k :v))
      (define-class (Via :w :v (:w -> :v)) (get-via (:w -> :v)))
      (define-instance (Child :k :v => Via (Wrap :k) :v)
        (define (get-via _) (error \"evaluated operand\")))
      (declare describe-child (Child :k String => :k -> coalton/types:TypeScheme))
      (define (describe-child _k) (type-of (get-via (Wrap _k))))
      (declare describe-base (Base :k String => :k -> coalton/types:TypeScheme))
      (define (describe-base _k) (type-of (Tuple _k (get-via (Wrap _k)))))")
    (codegen-test-compile
     "(define-instance (Base Integer String))
      (define-instance (Middle Integer String))
      (define-instance (Child Integer String))")
    (let ((got (codegen-test-eval "(describe-child (the Integer 1))")))
      (is (tc:ty-scheme= (tc:to-scheme tc:*string-type*) got) "Reflected inherited output as ~A, expected String" got))
    ;; Base fixes the output but cannot supply the subclass dictionary.
    (let ((got (codegen-test-eval "(describe-base (the Integer 1))"))
          (expected (tc:parse-ty-scheme (parse-form "(Via (Wrap :k) String => Tuple :k String)" #'parser:parse-qualified-type)
                                        entry:*global-environment*)))
      (is (tc:ty-scheme= expected got) "Reflected superclass alone as ~A, expected ~A" got expected))))

(deftest delayed-superclass-fundeps-survive-instance-reduction ()
  (with-codegen-test-environment
    ;; Store Delayed and Child as Via's parameters before either has a matching instance.
    (codegen-test-compile
     "(define-type (Wrap :a) (Wrap :a))
      (define-class (Step :k :m (:k -> :m)))
      (define-class (Delayed :k :m (:k -> :m)))
      (define-class (Base :m :v (:m -> :v)))
      (define-class (Base :m :v => Child :m :v))
      (define-class (Bridge :m :v (:m -> :v)))
      (define-class (Via :w :v (:w -> :v)) (get-via (:w * :k -> Tuple :k :v)))
      (define-instance ((Delayed :k :m) (Child :m :v) => Via (Wrap :k) :v)
        (define (get-via _ _) (error \"evaluated operand\")))
      (define-class (Direct :w :v (:w -> :v)) (get-direct (:w * :k -> Tuple :k :v)))
      (define-instance ((Base :m :v) (Delayed :k :m) => Direct (Wrap :k) :v)
        (define (get-direct _ _) (error \"evaluated operand\")))")
    (codegen-test-compile
     "(define-instance (Step :k :m => Delayed :k :m))
      (define-instance (Bridge :m :v => Base :m :v))
      (define-instance (Bridge :m :v => Child :m :v))
      (declare from-child ((Step :k Integer) (Child Integer String) => :k -> coalton/types:TypeScheme))
      (define (from-child _k) (type-of (get-via (Wrap _k) _k)))
      (declare from-direct ((Step :k Integer) (Base Integer String) => :k -> coalton/types:TypeScheme))
      (define (from-direct _k) (type-of (get-direct (Wrap _k) _k)))
      (declare from-base ((Step :k Integer) (Base Integer String) => :k -> coalton/types:TypeScheme))
      (define (from-base _k) (type-of (get-via (Wrap _k) _k)))")
    (let ((basis entry:*global-environment*))
      (codegen-test-compile "(define-instance (Step String Integer)) (define-instance (Bridge Integer String))")
      (dolist (case '(("from-child" "(Tuple :k String)")
                      ("from-direct" "(Tuple :k String)")
                      ("from-base" "(Via (Wrap :k) String => Tuple :k String)")))
        (let ((got (codegen-test-eval (format nil "(~A \"key\")" (first case))))
              (expected (tc:parse-ty-scheme (parse-form (second case) #'parser:parse-qualified-type) basis)))
          (is (tc:ty-scheme= expected got) "Reflected ~A as ~A, expected ~A" (first case) got expected))))))

(deftest initial-prerequisites-use-late-fd-evidence ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (Wrap :k) (Wrap :k))
      (define-class (Step :k :m (:k -> :m)) (step-key (:k -> :m)))
      (define-class (Delayed :k :m (:k -> :m)) (delayed-key (:k -> :m)))
      (define-class (Base :m :v (:m -> :v)))
      (define-class (Base :m :v => Child :m :v) (describe-key (:m -> String)))
      (define-class (Bridge :m :v (:m -> :v)) (bridge-text (:m -> String)))
      (define-class (Run :w) (run (:w -> String)))
      (define-instance ((Delayed :k :m) (Child :m :v) => Run (Wrap :k))
        (define (run (Wrap k)) (describe-key (delayed-key k))))")
    (codegen-test-compile
     "(define-instance (Step :k :m => Delayed :k :m) (define (delayed-key k) (step-key k)))
      (define-instance (Bridge :m :v => Base :m :v))
      (define-instance (Bridge :m :v => Child :m :v) (define (describe-key m) (bridge-text m)))
      (declare call-with-child ((Step :k Integer) (Child Integer String) => :k -> String))
      (define (call-with-child k) (run (Wrap k)))")
    (signals tc:tc-error
      (codegen-test-inspect
       "(declare missing-child ((Step :k Integer) (Base Integer String) => :k -> String))
        (define (missing-child k) (run (Wrap k)))"))
    (codegen-test-compile
     "(define-instance (Step Boolean Integer) (define (step-key x) (if x 17 42)))
      (define-instance (Bridge Integer String) (define (bridge-text n) (if (== n 42) \"right\" \"wrong\")))")
    (is (equal "right" (codegen-test-eval "(noinline (call-with-child False))")))))

(deftest late-givens-supersede-instance-prerequisites ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (Wrap :k) (Wrap :k))
      (define-class (Step :k :m (:k -> :m)) (step-key (:k -> :m)))
      (define-class (Delayed :k :m (:k -> :m)) (delayed-key (:k -> :m)))
      (define-class (Base :m :v (:m -> :v)) (base-value (:m -> :v)))
      (define-class (Gate :m) (allowed (:m -> Boolean)))
      (define-class (Bridge :m :v (:m -> :v)) (bridge-value (:m -> :v)))
      (define-type (Tag :i) (declare AtInt (Tag Integer)))
      (define-class (UseIt :w :v (:w -> :v)) (use-it (:w -> :v)))
      (define-instance ((Base :m :v) (Delayed :k :m) => UseIt (Wrap :k) :v)
        (define (use-it (Wrap k)) (base-value (delayed-key k))))
      (define-class (Render :w) (render (:w -> String)))
      (define-instance ((Delayed :k :m) (Base :m :v) => Render (Wrap :k))
        (define (render (Wrap k)) (let _value = (base-value (delayed-key k))) \"rendered\"))")
    (codegen-test-compile
     "(define-instance (Step :k :m => Delayed :k :m) (define (delayed-key k) (step-key k)))
      (define-instance ((Gate :m) (Bridge :m :v) => Base :m :v)
        (define (base-value m) (if (allowed m) (bridge-value m) (error \"closed\"))))
      (define-instance (Bridge Integer String) (define (bridge-value _) \"supplied\"))
      (declare caller ((Step :k :i) (Base :i :v) => Tag :i * :k -> :v))
      (define (caller tag k) (match tag ((AtInt) (use-it (Wrap k)))))
      (declare render-with ((Step :k :i) (Base :i :v) => Tag :i * :k -> String))
      (define (render-with tag k) (match tag ((AtInt) (render (Wrap k)))))
      (declare describe ((Step :k :i) (Base :i :v) => Tag :i * :k * :v -> coalton/types:TypeScheme))
      (define (describe tag _k _v) (match tag ((AtInt) (type-of (Tuple (use-it (Wrap _k)) _v)))))")
    ;; Gate is unnecessary for the supplied Base, but a separate use still needs its own proof.
    (signals tc:tc-error
      (codegen-test-inspect
       "(declare needs-gate ((Step :k :i) (Base :i :v) => Tag :i * :k -> Tuple :v Boolean))
        (define (needs-gate tag k) (match tag ((AtInt) (Tuple (use-it (Wrap k)) (allowed (the Integer 0))))))"))
    (codegen-test-compile
     "(define-instance (Step Boolean Integer) (define (step-key _) 42))
      (define-instance (Gate Integer) (define (allowed _) True))")
    (is (equal "supplied" (codegen-test-eval "(noinline (caller AtInt False))")))
    (is (equal "rendered" (codegen-test-eval "(noinline (render-with AtInt False))")))
    (let ((got (codegen-test-eval "(describe AtInt False \"x\")"))
          (expected (tc:parse-ty-scheme (parse-form "(Tuple :v :v)" #'parser:parse-qualified-type)
                                        entry:*global-environment*)))
      (is (tc:ty-scheme= expected got) "Reflected a late supplied dictionary as ~A, expected ~A" got expected))))

(deftest reflected-result-choices-share-obligations ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (Tag :a) (declare TInt (Tag Integer)) (declare TStr (Tag String)) (declare TBool (Tag Boolean)))
      (define-class (MakePair :a :b) (mk-pair (Tuple (Optional :a) :b)))
      (define-instance (MakePair Integer Integer) (define mk-pair (Tuple (Some 1) 2)))
      (define-class (Two :a :b) (two (Tuple (Optional :a) (Optional :b))))
      (define-instance (Two String Integer) (define two (Tuple None None)))")
    (dolist (case '(("(Tuple (Optional :a) :a)" "((TInt) mk-pair)" "((TStr) (Tuple (Some \"x\") \"y\"))" "((TBool) (Tuple None True))")
                    ("(Tuple (Optional String) (Optional :a))" "((TInt) two)" "((TStr) (Tuple (Some \"x\") None))" "((TBool) (Tuple None (Some True)))")))
      (let ((expected (tc:parse-ty-scheme (parse-form (first case) #'parser:parse-qualified-type) entry:*global-environment*)))
        (alexandria:map-permutations
         (lambda (order)
           (let ((name (symbol-name (gensym "PROBE"))))
             (codegen-test-compile
              (format nil "(declare ~A (Tag :a -> coalton/types:TypeScheme))
                           (define (~A _tag) (type-of (match _tag ~{~A~^ ~})))" name name order))
             (let ((got (codegen-test-eval (format nil "(~A TInt)" name))))
               (is (tc:ty-scheme= expected got) "Reflected ~{~A~^ ~} as ~A, expected ~A" order got expected))))
         (rest case))))))

(deftest joint-result-choices-use-lexical-type-variables ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (Tag :k :a)
        (declare TSame (Tag :x :x)) (declare TStr (Tag :k String)) (declare TBool (Tag :k Boolean)))
      (define-class (Two :a :b) (mk-two (Tuple (Optional :a) (Optional :b))))
      (define-class (Two String :k => Supplies :k))")
    (let ((probes nil)
          (expected (tc:parse-ty-scheme
                     (parse-form "(Tuple (Tag :k :a) (Tuple (Optional String) (Optional :a)))" #'parser:parse-qualified-type)
                     entry:*global-environment*)))
      (alexandria:map-permutations
       (lambda (order)
         (dolist (given '("Two String :k" "Supplies :k"))
           (let ((name (symbol-name (gensym "LEXICAL"))))
             (codegen-test-compile
              (format nil "(declare ~A (~A => Tag :k :a -> coalton/types:TypeScheme))
                           (define (~A _tag) (type-of (Tuple _tag (match _tag ~{~A~^ ~}))))" name given name order))
             (push (list name given (copy-list order)) probes))))
       '("((TSame) mk-two)" "((TStr) (Tuple (Some \"a\") None))" "((TBool) (Tuple None (Some True)))"))
      (codegen-test-compile
       "(define-instance (Two String Integer) (define mk-two (Tuple None None))) (define-instance (Supplies Integer))")
      (dolist (probe probes)
        (destructuring-bind (name given order) probe
          (let ((got (codegen-test-eval (format nil "(~A (the (Tag Integer Boolean) TBool))" name))))
            (is (tc:ty-scheme= expected got) "With ~A, reflected ~{~A~^ ~} as ~A, expected ~A" given order got expected)))))))

(deftest joint-result-choices-protect-caller-types ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (Tag :k :a)
        (declare TSame (Tag :x :x)) (declare TStr (Tag :k String)) (declare TBool (Tag :k Boolean)))
      (define-class (Two :x :y) (mk-two (Unit -> Tuple :x :y)))
      (define-instance (Two (Tuple :z (Optional String)) (Optional :z))
        (define (mk-two _) (error \"evaluated operand\")))")
    (let ((expected (tc:parse-ty-scheme
                     (parse-form "(Tuple (Tag :k :a) (Tuple (Tuple :k (Optional String)) (Optional :a)))"
                                 #'parser:parse-qualified-type)
                     entry:*global-environment*)))
      (alexandria:map-permutations
       (lambda (order)
         (let ((name (symbol-name (gensym "REPEATED"))))
           (codegen-test-compile
            (format nil "(declare ~A (Tag :k :a * :k -> coalton/types:TypeScheme))
                         (define (~A _tag _k) (type-of (Tuple _tag (match _tag ~{~A~^ ~}))))" name name order))
           (let ((got (codegen-test-eval (format nil "(~A TBool (the Integer 0))" name))))
             (is (tc:ty-scheme= expected got) "Reflected ~{~A~^ ~} as ~A, expected ~A" order got expected))))
       '("((TSame) (mk-two Unit))" "((TStr) (Tuple (Tuple _k (Some \"a\")) None))"
         "((TBool) (Tuple (Tuple _k None) (Some True)))")))))

(deftest reflection-shares-private-field-outputs ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Keyed :k :v (:k -> :v)) (key-value (:k -> :v)))
      (define-class (Keyed :k :v => Hidden :k))
      (define-type (Wrap :k) (Wrap :k))
      (define-class (Lifted :k :v (:k -> :v)) (lift-it (:k -> :v)))
      (define-instance (Keyed :k :v => Lifted (Wrap :k) (Optional :v))
        (define (lift-it (Wrap k)) (Some (key-value k))))")
    (let ((pairs nil))
      (dolist (body '("(Tuple (key-value _k) (key-value _k))"
                      "(Tuple (key-value _k) (lift-it (Wrap _k)))"
                      "(Tuple (lift-it (Wrap _k)) (key-value _k))"
                      "(Tuple (lift-it (Wrap _k)) (lift-it (Wrap _k)))"))
        (let ((names (loop :for context :in '("" "Hidden :k =>")
                           :for name := (symbol-name (gensym "FIELD"))
                           :do (codegen-test-compile
                                (format nil "(declare ~A (~A :k -> coalton/types:TypeScheme))
                                             (define (~A _k) (type-of ~A))" name context name body))
                           :collect name)))
          (push (cons body names) pairs)))
      (codegen-test-compile
       "(define-instance (Keyed Boolean String) (define (key-value _) \"text\"))
        (define-instance (Hidden Boolean))")
      (dolist (pair pairs)
        (destructuring-bind (body plain hidden) pair
          (let ((expected (codegen-test-eval (format nil "(~A True)" plain)))
                (got (codegen-test-eval (format nil "(~A True)" hidden))))
            (is (= 2 (length (tc:ty-scheme-kinds expected))))
            (is (tc:ty-scheme= expected got) "Reflected ~A with a hidden field as ~A, expected ~A" body got expected)))))))

(deftest reflection-discharges-discarded-private-outputs ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Dec :k :v (:k -> :v)) (read-v (:k -> :v)) (agrees (:k * :v -> Boolean)))
      (define-class (Uses :v) (use-v (:v -> Boolean)))
      (define-class (Dec :k :v => Hidden :k))
      (define-class ((Dec :k :v) (Uses :v) => Ready :k))
      (define-type (Tag :i) (declare I (Tag Integer)) (declare B (Tag Boolean)))
      (declare discarded (Hidden :k => :k -> coalton/types:TypeScheme))
      (define (discarded _k) (type-of (progn (read-v _k) Unit)))
      (declare supplied (Ready :k => :k -> coalton/types:TypeScheme))
      (define (supplied _k) (type-of (progn (use-v (read-v _k)) Unit)))
      (declare by-arm (Ready :k => Tag :k * :k -> coalton/types:TypeScheme))
      (define (by-arm _tag _k)
        (type-of (match _tag ((I) (progn (use-v (read-v _k)) Unit)) ((B) (progn (use-v (read-v _k)) Unit)))))
      (declare missing (Hidden :k => :k -> coalton/types:TypeScheme))
      (define (missing _k) (type-of (progn (use-v (read-v _k)) Unit)))
      (declare independent (Hidden :k => :k -> coalton/types:TypeScheme))
      (define (independent _k) (type-of (progn (read-v _k) (use-v _k) Unit)))
      (declare old-output (Hidden :k => :k * :v -> coalton/types:TypeScheme))
      (define (old-output _k _v) (type-of (agrees _k _v)))
      (declare keep (Hidden :k => :k -> coalton/types:TypeScheme))
      (define (keep _k) (type-of (Tuple (read-v _k) (progn (read-v _k) Unit))))
      (define (plain-missing _k) (type-of (progn (use-v (read-v _k)) Unit)))
      (define (plain-independent _k) (type-of (progn (use-v _k) Unit)))
      (define (plain-old _k _v) (type-of (agrees _k _v)))
      (define (plain-keep _k) (type-of (Tuple (read-v _k) Unit)))")
    ;; No instances are available while capturing the schemes.
    (codegen-test-compile
     "(define-instance (Dec Boolean String)
        (define (read-v _) (error \"evaluated operand\")) (define (agrees _ _) False))
      (define-instance (Uses String) (define (use-v _) False))
      (define-instance (Dec Integer String) (define (read-v _) (error \"evaluated operand\")) (define (agrees _ _) False))
      (define-instance (Ready Integer))
      (define-instance (Ready Boolean)) (define-instance (Hidden Boolean))")
    (dolist (case '(("(discarded True)" "(type-of Unit)")
                    ("(supplied True)" "(type-of Unit)")
                    ("(by-arm I (the Integer 0))" "(type-of Unit)")
                    ("(missing True)" "(plain-missing True)")
                    ("(independent True)" "(plain-independent True)")
                    ("(old-output True True)" "(plain-old True True)")
                    ("(keep True)" "(plain-keep True)")))
      (let ((got (codegen-test-eval (first case)))
            (expected (codegen-test-eval (second case))))
        (is (tc:ty-scheme= expected got) "Reflected ~A as ~A, expected ~A" (first case) got expected)))))

(deftest reflected-keyword-default-keeps-its-parameter-constraint ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Dec :k :v (:k -> :v)) (read-v (:k -> :v)) (agrees (:k * :v -> Boolean)))
      (define-class (Dec :k :v => Hidden :k))
      (define-type (Tag :i) (declare I (Tag Integer)))
      (declare describe-key (Hidden :k => :k -> coalton/types:TypeScheme))
      (define (describe-key _k) (type-of (fn ((I) &key (x (read-v _k))) (agrees _k x))))
      (declare describe-body (Hidden :k => :k -> coalton/types:TypeScheme))
      (define (describe-body _k) (type-of (fn (t &key (x (read-v _k))) (match t ((I) (agrees _k x))))))")
    (codegen-test-compile
     "(define-instance (Dec Boolean String)
        (define (read-v _) (error \"evaluated default\")) (define (agrees _ _) False))
      (define-instance (Hidden Boolean))")
    (let* ((expected (codegen-test-eval "(describe-body True)"))
           (got (codegen-test-eval "(describe-key True)"))
           (qual (tc:fresh-inst expected))
           (keyword (first (tc:function-ty-keyword-input-types (tc:qualified-ty-type qual))))
           (pred (first (tc:qualified-ty-predicates qual))))
      (is (eq (intern "DEC") (tc:ty-predicate-class pred)))
      (is (tc:ty= (tc:keyword-ty-entry-type keyword) (second (tc:ty-predicate-types pred))))
      (is (tc:ty-scheme= expected got) "Reflected keyword default as ~A, expected ~A" got expected))))

(deftest reflected-bindings-do-not-generalize-a-dictionary-output ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Pick :k :v (:k -> :v)) (pick (:k -> :v)))
      (define-type (Tag :a) (declare I (Tag Integer)))
      (declare *get* (Unit -> :c)) (define *get* (fn (_) (error \"unset\")))")
    (let ((rhs "(fn (_) (let ((v (match _tag ((I) (pick (the Integer 1)))))) v))"))
      (dolist (binding '("(let ((f ~A)) (Tuple (the Integer (f Unit)) (the String (f Unit))))"
                         "(let ((declare f (Unit -> :c)) (f ~A)) (f Unit))"
                         "(rec again ((declare f (Unit -> :c)) (f ~A)) (f Unit))"
                         "(dynamic-bind ((*get* ~A)) (*get* Unit))"))
        (signals tc:tc-error
          (codegen-test-inspect
           (format nil "(declare bad (Pick Integer :v => Tag :a -> coalton/types:TypeScheme))
                        (define (bad _tag) (type-of ~A))" (format nil binding rhs)))))
      (codegen-test-compile
       (format nil "(declare good (Pick Integer :v => Tag :a -> coalton/types:TypeScheme))
                    (define (good _tag) (type-of (let ((f ~A) (declare g (:c -> :c)) (g (fn (x) x)))
                      (Tuple (Tuple (f Unit) (f Unit)) (Tuple (g \"s\") (g True))))))" rhs)))
    (codegen-test-compile "(define-instance (Pick Integer String) (define (pick _) (error \"unevaluated\")))")
    (let ((got (codegen-test-eval "(good I)"))
          (expected (tc:parse-ty-scheme (parse-form "(Tuple (Tuple :v :v) (Tuple String Boolean))" #'parser:parse-qualified-type)
                                        entry:*global-environment*)))
      (is (tc:ty-scheme= expected got) "Expected one captured result type, got ~A" got))))

(deftest inherited-fd-facts-respect-possible-suppliers ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (Wrap :k) (Wrap :k))
      (define-type (Tag :i :k) (declare AtWrap (Tag (Wrap :k) :k)))
      (define-class (Pick :k :v (:k -> :v)))
      (define-class (Pick :k :v => View :k :v (:k -> :v)) (view (:k -> :v)))
      (define-instance (Pick (Wrap :k) :v => View (Wrap :k) :v) (define (view _) (error \"unevaluated\")))")
    (let ((basis entry:*global-environment*)
          (expected (tc:parse-ty-scheme
                     (parse-form "(View (Wrap :x) :r => :x -> Tuple :r :v)" #'parser:parse-qualified-type)
                     entry:*global-environment*)))
      (codegen-test-compile
       "(define-instance (Pick (Wrap :k) String))
        (declare describe (Pick :i :v => Tag :i :k * :v -> coalton/types:TypeScheme))
        (define (describe _tag _v)
          (match _tag ((AtWrap) (type-of (fn (x) (Tuple (view (Wrap x)) _v))))))
        (declare describe-outer (Pick :i :v => Tag :i :k * :v -> coalton/types:TypeScheme))
        (define (describe-outer _tag _v)
          (type-of (fn (x) (match _tag ((AtWrap) (Tuple (view (Wrap x)) _v))))))
        (declare describe-local (Pick :i :v => Tag :i :k * :v -> coalton/types:TypeScheme))
        (define (describe-local _tag _v)
          (type-of (let ((f (fn (x) (match _tag ((AtWrap) (Tuple (view (Wrap x)) _v)))))) f)))")
      (dolist (name '("describe" "describe-outer" "describe-local"))
        (let ((got (codegen-test-eval (format nil "(~A (the (Tag (Wrap Integer) Integer) AtWrap) \"outer\")" name))))
          (is (tc:ty-scheme= expected got) "A possible supplier has an unknown output in ~A; got ~A" name got)))
      (multiple-value-bind (source fasl)
          (compile-and-load-forms
           (list `(in-package ,(package-name *package*))
                 (read-from-string
                  "(coalton-toplevel
                     (declare applied (Pick :i :v => Tag :i :k * :k * :v -> coalton/types:TypeScheme))
                     (define (applied _tag _k _v)
                       (type-of (let ((f (fn (x) (match _tag ((AtWrap) (view (Wrap x)))))))
                                  (Tuple _v (Tuple (f _k) (f True)))))))")))
        (unwind-protect
             (let ((got (codegen-test-eval "(applied (the (Tag (Wrap Integer) Integer) AtWrap) (the Integer 0) \"outer\")"))
                   ;; Unlike a callable declaration, a reflected scheme may describe a predicate-only key.
                   (qual (tc:parse-qualified-type-info
                          (parse-form "(View (Wrap :k) :r => Tuple :v (Tuple :r String))" #'parser:parse-qualified-type)
                          basis nil nil)))
               (is (tc:ty-scheme= (tc:quantify (tc:type-variables qual) qual) got)
                   "An earlier arm is not evidence at the application site; got ~A" got))
          (delete-file source)
          (delete-file fasl))))
    (is (tc:ty-scheme= (codegen-test-eval "(type-of (fn (x) (view (Wrap x))))")
                       (codegen-test-eval "(type-of (fn (_) \"fallback\"))")))))

(deftest discarded-private-outputs-precede-static-evidence ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Fetch :k :v (:k -> :v)) (fetch (:k -> :v)))
      (define-class (Render :k :v) (render (:k * :v -> String)))
      (define-class ((Fetch :k :v) (Render :k :v) => Hidden :k))
      (define-class (Choose :a :b))
      (define-type (Tag :a) (declare I (Tag Integer)))
      (define-instance (Choose Integer Integer => Render Integer :v) (define (render _ _) \"fallback\"))")
    (codegen-test-compile
     "(overlap) (define-instance (Choose :a Integer))
      (overlap) (define-instance (Choose Integer :b))
      (declare outside (Hidden :k => Tag :k * :k -> coalton/types:TypeScheme))
      (define (outside _tag _k) (match _tag ((I) (type-of (progn (render _k (fetch _k)) Unit)))))
      (declare inside (Hidden :k => Tag :k * :k -> coalton/types:TypeScheme))
      (define (inside _tag _k) (type-of (match _tag ((I) (progn (render _k (fetch _k)) Unit)))))
      (declare local-text (Hidden :k => Tag :k * :k -> coalton/types:TypeScheme))
      (define (local-text _tag _k) (match _tag ((I) (type-of (let ((text (render _k (fetch _k)))) text)))))")
    (signals tc:ambiguous-instance-error
      (tc:entail entry:*global-environment* nil
                 (tc:make-ty-predicate :class (intern "RENDER") :types (list tc:*integer-type* tc:*string-type*))))
    (codegen-test-compile
     "(overlap) (define-instance (Choose Integer Integer))
      (define-instance (Fetch Integer String) (define (fetch _) (error \"unevaluated\")))
      (define-instance (Hidden Integer))")
    (dolist (call '("(outside I (the Integer 1))" "(inside I (the Integer 1))"))
      (let ((got (codegen-test-eval call)))
        (is (tc:ty-scheme= (tc:to-scheme tc:*unit-type*) got) "Reflected ~A as ~A" call got)))
    (is (tc:ty-scheme= (tc:to-scheme tc:*string-type*) (codegen-test-eval "(local-text I (the Integer 1))")))))

(deftest local-bindings-use-supplied-superclass-fields ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Fetch :k :v (:k -> :v)) (fetch (:k -> :v)))
      (define-class (Render :k :v) (render (:k * :v -> String)))
      (define-class ((Fetch :k :v) (Render :k :v) => Bundle :k))
      (define-class (Choose :a :b))
      (define-type (Tag :a) (declare I (Tag Integer)))
      (define *text* \"initial\")
      (overlap) (define-instance (Choose Integer Integer => Render Integer :v) (define (render _ _) \"fallback\"))")
    (codegen-test-compile
     "(overlap) (define-instance (Choose Integer :b))
      (overlap) (define-instance (Choose :a Integer))")
    (dolist (case '(("implicit" "(let ((text ~A)) text)")
                    ("declared" "(let ((declare text String) (text ~A)) text)")
                    ("dynamic" "(dynamic-bind ((*text* ~A)) *text*)")
                    ("initial" "(rec again ((text ~A)) text)")))
      (let ((body (format nil (second case) "(render k (fetch k))")))
        (codegen-test-compile
         (format nil "(declare reflect-~A (Bundle :k => Tag :k * :k -> coalton/types:TypeScheme))
                      (define (reflect-~A tag k) (type-of (match tag ((I) ~A))))
                      (declare run-~A (Bundle :k => Tag :k * :k -> String))
                      (define (run-~A tag k) (match tag ((I) ~A)))"
                 (first case) (first case) body (first case) (first case) body))))
    (handler-case
        (progn (codegen-test-inspect
                "(declare missing (Fetch :k :v => Tag :k * :k -> String))
                 (define (missing tag k) (match tag ((I) (let ((text (render k (fetch k)))) text))))")
               (is nil "Accepted an initializer without a Render dictionary"))
      (tc:tc-error (c)
        (is (string= "Explicit type is missing inferred predicate" (source:message c)))
        (is (search "Render Integer" (source:message (first (source:notes c)))))))
    (codegen-test-compile
     "(overlap) (define-instance (Render Integer String) (define (render _ v) v))
      (define-instance (Fetch Integer String) (define (fetch _) \"private\"))
      (define-instance (Bundle Integer))")
    (dolist (name '("implicit" "declared" "dynamic" "initial"))
      (is (tc:ty-scheme= (tc:to-scheme tc:*string-type*)
                         (codegen-test-eval (format nil "(reflect-~A I (the Integer 1))" name))))
      (is (equal "private" (codegen-test-eval (format nil "(noinline (run-~A I (the Integer 1)))" name)))))))

(deftest a-reflected-arm-does-not-choose-a-lambda-input ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Step :a :k (:a -> :k)) (need-step (:a * :k -> Unit)))
      (define-class (ReadKey :k :v (:k -> :v)) (read-key (:k -> :v)))
      (define-type (Tag :a) (declare IntTag (Tag Integer)) (declare OtherTag (Tag :a)))")
    (let ((basis entry:*global-environment*)
          (use "(progn (need-step _a k) (read-key k))"))
      (codegen-test-compile
       "(define-instance (Step Integer Integer) (define (need-step _ _) Unit))
        (define-instance (ReadKey Integer String) (define (read-key _) \"unused\"))
        (define-instance (ReadKey Boolean Integer) (define (read-key _) 99))")
      (dolist (init (list use (format nil "(let ((v ~A)) v)" use)))
        (let ((body (format nil "(match _tag ((IntTag) ~A) ((OtherTag) (read-key k)))" init)))
          (codegen-test-compile
           (format nil "(declare applied (Step :a Integer => Tag :a * :a -> coalton/types:TypeScheme))
                        (define (applied _tag _a) (type-of ((fn (k) ~A) True)))
                        (declare unapplied (Step :a Integer => Tag :a * :a -> coalton/types:TypeScheme))
                        (define (unapplied _tag _a) (type-of (fn (k) ~A)))" body body)))
        (dolist (case '(("applied" "(Step Integer Boolean => Integer)")
                        ("unapplied" "((Step Integer :k) (ReadKey :k :v) => :k -> :v)")))
          (let ((got (codegen-test-eval (format nil "(~A OtherTag (the Integer 1))" (first case))))
                (expected (tc:parse-ty-scheme (parse-form (second case) #'parser:parse-qualified-type) basis)))
            (is (tc:ty-scheme= expected got) "Reflected ~A with ~A as ~A, expected ~A" (first case) init got expected)))))))

(deftest local-fundeps-can-determine-an-enclosing-function-input ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Conv :a :b (:a -> :b)))
      (define-struct Point (px Integer))
      (define-instance (Conv Integer Point))
      (declare same-conv (Conv :a :b => :a * :b -> Unit))
      (define (same-conv _ _) Unit)
      (define-type (Tag :a) (declare I (Tag Integer)) (declare O (Tag :a)))
      (define (by-arm tag p) (match tag ((I) (let ((v (progn (same-conv (the Integer 1) p) (.px p)))) v)) ((O) 0)))
      (define *coordinate* (the Integer 0))")
    (is (= 5 (codegen-test-eval "(by-arm I (Point 5))")))
    (let ((expected (tc:parse-ty-scheme (parse-form "(Point -> Integer)" #'parser:parse-qualified-type)
                                        entry:*global-environment*)))
      (dolist (case '(("implicit" "(let ((v ~A)) v)") ("declared" "(let ((declare v Integer) (v ~A)) v)")
                      ("initial" "(rec again ((v ~A)) v)") ("dynamic" "(dynamic-bind ((*coordinate* ~A)) *coordinate*)")))
        (let ((fn (format nil "(fn (p) ~A)" (format nil (second case) "(progn (same-conv (the Integer 1) p) (.px p))"))))
          (codegen-test-compile (format nil "(declare ~A (Num :n => :n -> Integer))
                                             (define (~A _n) (~A (Point 5)))" (first case) (first case) fn))
          (is (= 5 (codegen-test-eval (format nil "(~A (the Integer 0))" (first case)))))
          (let ((got (codegen-test-eval (format nil "(type-of ~A)" fn))))
            (is (tc:ty-scheme= expected got) "Reflected ~A initializer as ~A" (first case) got)))))
    (signals tc:tc-error
      (codegen-test-inspect
       "(declare captured (:a -> coalton/types:TypeScheme))
        (define (captured _p) (type-of (let ((v (progn (same-conv (the Integer 1) _p) (.px _p)))) v)))"))))

(deftest a-local-declaration-supplies-its-own-superclasses ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Visit :a :b))
      (define-class (Visit Integer Boolean => Ready :v))
      (define-class (Mark :a))
      (declare visit (Visit Integer Boolean => Unit -> Unit))
      (define (visit _) Unit)")
    (codegen-test-compile
     "(overlap) (define-instance (Visit Integer :b))
      (overlap) (define-instance (Visit :a Boolean))")
    (codegen-test-compile
     "(declare outer (Mark :a => :a -> Unit))
      (define (outer _) (let ((declare _local (Ready :v => :v -> Unit)) (_local (fn (_) (visit Unit)))) Unit))
      (declare invoke ((forall (:q) (Eq :q => :q -> Unit)) -> Unit)) (define (invoke f) (f True))
      (declare outer-rank (Ready :v => :v -> Unit))
      (define (outer-rank _) (invoke (fn (_q) (visit Unit))))
      (define-instance (Mark Boolean))")
    (is (equal (codegen-test-eval "(outer True)") (codegen-test-eval "Unit")))
    (signals tc:ambiguous-instance-error
      (codegen-test-inspect
       "(declare missing (Mark :a => :a -> Unit))
        (define (missing _) (let ((declare _local (:v -> Unit)) (_local (fn (_) (visit Unit)))) Unit))"))
    (codegen-test-compile "(overlap) (define-instance (Visit Integer Boolean)) (define-instance (Ready String))")
    (is (equal (codegen-test-eval "(outer-rank \"v\")") (codegen-test-eval "Unit")))))

(deftest late-applications-cannot-use-a-past-arm-as-evidence ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (Tag :a) (declare B (Tag Boolean)) (declare O (Tag :a)))
      (define-class (ReadKey :k :v (:k -> :v)) (read-key (:k -> :v)))
      (define-class (Touch :a) (act (:a -> Unit)))")
    (let ((basis entry:*global-environment*)
          (fn "(fn (k) (match _tag ((B) (read-key k)) ((O) \"other\")))"))
      (codegen-test-compile
       (format nil "(declare late (ReadKey :a String => Tag :a -> coalton/types:TypeScheme))
                    (define (late _tag) (type-of (~A True)))
                    (declare within (ReadKey :a String => Tag :a -> coalton/types:TypeScheme))
                    (define (within _tag) (type-of (match _tag ((B) ((fn (k) (read-key k)) True)) ((O) \"other\"))))" fn))
      (handler-case
          (progn (codegen-test-inspect
                  (format nil "(declare ordinary (ReadKey :a String => Tag :a -> String))
                               (define (ordinary _tag) (~A True))" fn))
                 (is nil "Accepted a late application without the required ReadKey dictionary"))
        (tc:tc-error (c)
          (is (search "ReadKey Boolean String" (source:message (first (source:notes c)))))))
      (dolist (order '(("bo" "((B) (act x)) ((O) (act x))") ("ob" "((O) (act x)) ((B) (act x))")))
        (codegen-test-compile
         (format nil "(declare ~A (Touch :a => Tag :a -> coalton/types:TypeScheme))
                      (define (~A _tag) (type-of (let ((f (fn (x) (match _tag ~A)))) (f True))))"
                 (first order) (first order) (second order))))
      (codegen-test-compile
       "(define-instance (ReadKey Boolean Integer) (define (read-key _) (error \"unevaluated\")))
        (declare late-global (ReadKey :a :r => Tag :a -> coalton/types:TypeScheme))
        (define (late-global _tag) (type-of ((fn (k) (match _tag ((B) (read-key k)) ((O) 0))) True)))
        (declare independent (ReadKey :a :r => Tag :a -> coalton/types:TypeScheme))
        (define (independent _tag)
          (type-of (fn (y) ((fn (k) (match _tag ((B) (progn (act y) (read-key k))) ((O) 0))) True))))
        (define-instance (ReadKey Integer String) (define (read-key _) \"unused\"))
        (define-instance (Touch Integer) (define (act _) Unit))")
      (dolist (case '(("late" "(ReadKey Boolean String => String)") ("within" "String") ("late-global" "Integer")
                      ("independent" "(Touch :y => :y -> Integer)")
                      ("bo" "(Touch Boolean => Unit)") ("ob" "(Touch Boolean => Unit)")))
        (let ((got (codegen-test-eval (format nil "(~A (the (Tag Integer) O))" (first case))))
              (expected (tc:parse-ty-scheme (parse-form (second case) #'parser:parse-qualified-type) basis)))
          (is (tc:ty-scheme= expected got) "Reflected ~A as ~A, expected ~A" (first case) got expected))))))

(deftest a-local-scheme-instantiates-its-possible-suppliers ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (Wrap :k) (Wrap :k)) (define-type (Base :i) Base)
      (define-type (Tag :i :k :p) (declare P (Tag (Wrap (Tuple :k :p)) :k :p)))
      (declare attach (Base :i * :k * :p -> Tag :i :k :p))
      (define (attach _ _ _) (error \"unevaluated\"))
      (define-class (Pick :k :v (:k -> :v)))
      (define-class (Pick :k :v => View :k :v (:k -> :v)) (view (:k -> :v)))
      (define-instance (Pick (Wrap :k) :v => View (Wrap :k) :v) (define (view _) (error \"unevaluated\")))")
    (let ((basis entry:*global-environment*)
          (fn "(fn (p x) (match (attach _base _k p) ((P) (view (Wrap (Tuple x p))))))"))
      (codegen-test-compile "(define-instance (Pick (Wrap :k) String))")
      (dolist (args '(("typed" "(the Integer 1)" "(View (Wrap (Tuple :k Integer)) :r => Tuple :v (Tuple :r String))")
                      ("numeric" "1" "((Num :p) (Num :q) (View (Wrap (Tuple :k :p)) :r) => Tuple :v (Tuple :r String))")))
        (destructuring-bind (label arg signature) args
          (let* ((qual (tc:parse-qualified-type-info (parse-form signature #'parser:parse-qualified-type) basis nil nil))
                 (expected (tc:quantify (tc:type-variables qual) qual)))
            (dolist (case `(("inline" ,(format nil "(let ((a (~A ~A _k)) (b (~A ~A True))) (Tuple a b))" fn arg fn arg))
                            ("local" ,(format nil "(let ((f ~A)) (Tuple (f ~A _k) (f ~A True)))" fn arg arg))))
              (let ((name (format nil "~A-~A" (first case) label)))
                (codegen-test-compile
                 (format nil "(declare ~A (Pick :i :v => Base :i * :k * :v -> coalton/types:TypeScheme))
                              (define (~A _base _k _v) (type-of (Tuple _v ~A)))" name name (second case)))
                (let ((got (codegen-test-eval (format nil "(~A (the (Base (Wrap Boolean)) Base) (the Integer 1) \"s\")" name))))
                  (is (tc:ty-scheme= expected got) "Reflected ~A as ~A, expected ~A" name got expected))))))))))

(deftest reflected-inputs-survive-superclass-and-existential-reduction ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Field :a :h (:a -> :h)))
      (define-class (Field :a :h => Step :a :k (:a -> :k)) (step (:a * :k -> Unit)))
      (define-class (Via :h :a :k) (via (:h * :a * :k -> Unit)))
      (define-instance (Step :a :k => Via :h :a :k) (define (via _ a k) (step a k)))
      (define-class (ReadKey :k :v (:k -> :v)) (read-key (:k -> :v)))
      (define-type (Tag :a) (declare I (Tag Integer)) (declare O (Tag :a)))
      (define-type (Box :a) (declare Pack (:h -> Box Integer)) (declare Other (Box :a)))")
    (let ((expected (tc:parse-ty-scheme (parse-form "(Step Integer Boolean => Integer)" #'parser:parse-qualified-type)
                                        entry:*global-environment*)))
      (codegen-test-compile
       "(define-instance (Field Integer Integer))
        (define-instance (Step Integer Integer) (define (step _ _) Unit))
        (define-instance (ReadKey Integer String) (define (read-key _) \"s\"))
        (define-instance (ReadKey Boolean Integer) (define (read-key _) 99))
        (declare by-field (Tag :a * :a -> coalton/types:TypeScheme))
        (define (by-field _tag _a)
          (type-of (let ((f (fn (k) (let ((declare u Unit) (u (match _tag ((I) (step _a k)) ((O) Unit))))
                                      (progn u (read-key k)))))) (f True))))
        (declare by-instance (Box :a * :a -> coalton/types:TypeScheme))
        (define (by-instance _box _a)
          (type-of (let ((f (fn (k) (match _box ((Pack h) (progn (via h _a k) (read-key k)))
                                                ((Other) (read-key k)))))) (f True))))")
      (dolist (call '("(by-field O (the Integer 0))" "(by-instance Other (the Integer 0))"))
        (let ((got (codegen-test-eval call)))
          (is (tc:ty-scheme= expected got) "Reflected ~A as ~A, expected ~A" call got expected))))))

(deftest rank-checks-preserve-reflected-inputs ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Conv :a :b (:a -> :b)))
      (define-struct Point (px Integer))
      (declare same-conv (Conv :a :b => :a * :b -> Unit)) (define (same-conv _ _) Unit)
      (declare consume ((forall (:q) (:q -> Unit)) -> Unit)) (define (consume _) Unit)
      (define-class (Step :a :k (:a -> :k)) (step (:a * :k -> Unit)))
      (define-class (ReadKey :k :v (:k -> :v)) (read-key (:k -> :v)))
      (define-type (Tag :a) (declare I (Tag Integer)) (declare O (Tag :a)))")
    (let ((basis entry:*global-environment*))
      (codegen-test-compile
       "(define-instance (Conv Integer Point))
        (define-instance (Step Integer Integer) (define (step _ _) Unit))
        (define-instance (ReadKey Integer String) (define (read-key _) \"unused\"))
        (define-instance (ReadKey Boolean Integer) (define (read-key _) 99))
        (declare capture (:p -> coalton/types:TypeScheme))
        (define (capture _p) (type-of (consume (fn (_q) (same-conv (the Integer 1) _p)))))
        (declare rank-arm (Step :a Integer => Tag :a * :a -> coalton/types:TypeScheme))
        (define (rank-arm _tag _a)
          (type-of ((fn (k)
                      (let ((_id (the (forall (:s) (Eq :s => :s -> :s))
                                     (fn (s) (match _tag ((I) (progn (step _a k) s)) ((O) s))))))
                        (read-key k))) True)))")
      (dolist (case '(("(capture True)" "(Conv Integer :p => Unit)")
                      ("(rank-arm O (the Integer 0))" "(Step Integer Boolean => Integer)")))
        (let* ((qual (tc:parse-qualified-type-info (parse-form (second case) #'parser:parse-qualified-type) basis nil nil))
               (got (codegen-test-eval (first case))))
          (is (tc:ty-scheme= (tc:quantify (tc:type-variables qual) qual) got) "Reflected ~A as ~A" (first case) got))))))

(deftest public-wanted-fundeps-agree-across-reflected-arms ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Keyed :k :v (:k -> :v)) (get-val (:k -> :v)))
      (define-class (PairAt :k :v :w (:k -> :v :w)) (pair-at (:k -> Tuple :v :w)))
      (define-class (ToKey :a :k (:a -> :k)) (to-key (:a -> :k)))
      (define-instance (ToKey String Boolean) (define (to-key _) True))
      (define-struct Point (px Integer))
      (define-type (Tag :a) (declare I (Tag Integer)) (declare O (Tag :a)))")
    (dolist (shape '(("mixed" "(progn ~A (match _tag ((I) (progn ~A Unit)) ((O) Unit)))")
                     ("siblings" "(match _tag ((I) (progn ~A Unit)) ((O) (progn ~A Unit)))")))
      (handler-case
          (progn (codegen-test-inspect
                  (format nil "(declare bad (Tag :a -> coalton/types:TypeScheme))
                               (define (bad _tag) (type-of (fn (x) ~A)))"
                          (format nil (second shape) "(the Integer (get-val x))" "(the String (get-val x))")))
                 (is nil "Accepted conflicting outputs for the same key"))
        (tc:tc-error (c) (is (string= "Context conflicts with functional dependencies" (source:message c)))))
      (codegen-test-compile
       (format nil "(declare ~A (Tag :a -> coalton/types:TypeScheme))
                    (define (~A _tag) (type-of (fn (x) ~A)))" (first shape) (first shape)
               (format nil (second shape) "(the Point (get-val x))" "(.px (get-val x))")))
      (let ((got (codegen-test-eval (format nil "(~A I)" (first shape))))
            (expected (tc:parse-ty-scheme (parse-form "(Keyed :k Point => :k -> Unit)"
                                                      #'parser:parse-qualified-type) entry:*global-environment*)))
        (is (tc:ty-scheme= expected got) "A wanted field should determine its peer: ~A" got)))
    (flet ((repeated (second value)
             (format nil "(declare two (Tag :a * :p -> coalton/types:TypeScheme))
                          (define (two _tag _p) (type-of (fn (k)
                            (if True (pair-at k) (Tuple _p _p))
                            (match _tag ((I) (the (Tuple Integer ~A) (pair-at k)))
                                        ((O) (Tuple (the Integer 0) ~A))))))" second value)))
      (handler-case
          (progn (codegen-test-inspect (repeated "String" "\"s\""))
                 (is nil "One captured type cannot be both Integer and String"))
        (tc:tc-error (c) (is (string= "Context conflicts with functional dependencies" (source:message c)))))
      (codegen-test-compile (repeated "Integer" "(the Integer 0)"))
      (let* ((qual (tc:parse-qualified-type-info
                    (parse-form "((PairAt :k Integer Integer) (PairAt :k :p :p) => :k -> Tuple Integer Integer)"
                                #'parser:parse-qualified-type) entry:*global-environment* nil nil))
             (got (codegen-test-eval "(two I True)")))
        (is (tc:ty-scheme= (tc:quantify (tc:type-variables qual) qual) got) "Specialized the caller: ~A" got)))
    (codegen-test-compile
     "(declare delayed (Tag :a -> coalton/types:TypeScheme))
      (define (delayed _tag)
        (type-of (let ((v ((fn (x) (Tuple (the Point (get-val True))
                                     (match _tag ((I) (.px (get-val (to-key x)))) ((O) (the Integer 0))))) \"s\"))) v)))
      (declare shared (Tag :a -> coalton/types:TypeScheme))
      (define (shared _tag) (type-of (fn (k x) (the Integer (get-val k))
                                      (match _tag ((I) (progn (if True x (get-val k)) Unit)) ((O) Unit)))))
      (declare independent (Tag :a -> coalton/types:TypeScheme))
      (define (independent _tag) (type-of (fn (k j) (the Integer (get-val k))
                                          (match _tag ((I) (the String (get-val j))) ((O) \"s\")))))")
    (dolist (case '(("delayed" "(Keyed Boolean Point => Tuple Point Integer)")
                    ("shared" "(Keyed :k Integer => :k * Integer -> Unit)")
                    ("independent" "((Keyed :k Integer) (Keyed :j String) => :k * :j -> String)")))
      (let ((expected (tc:parse-ty-scheme (parse-form (second case) #'parser:parse-qualified-type) entry:*global-environment*))
            (got (codegen-test-eval (format nil "(~A I)" (first case)))))
        (is (tc:ty-scheme= expected got) "Reflected ~A as ~A" (first case) got)))))

(deftest refined-index-does-not-capture-an-operand-local-variable ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (Wrap :a) (Wrap :a)) (define-type (Base :i) Base)
      (define-type (Tag :i :k :p) (declare P (Tag (Wrap (Tuple :k :p)) :k :p)))
      (declare attach (Base :i * :k * :p -> Tag :i :k :p)) (define (attach _ _ _) (error \"unused\"))
      (define-class (Pick :k :r (:k -> :r)))
      (define-class (Pick :k :r => View :k :r (:k -> :r)) (view (:k -> :r)))
      (define-instance (Pick (Wrap :k) :r => View (Wrap :k) :r) (define (view _) (error \"unused\")))")
    (let ((basis entry:*global-environment*))
      (codegen-test-compile
       "(define-instance (Pick (Wrap :k) String))
        (declare partial (Pick :i :v => Base :i * :v -> coalton/types:TypeScheme))
        (define (partial _base _v)
          (type-of (let ((f (fn (p x) (match (attach _base True p) ((P) (view (Wrap (Tuple x p))))))))
                     (fn (q) (Tuple _v (f q True))))))
        (declare repeated (Pick :i :v => Base :i * :k * :v -> coalton/types:TypeScheme))
        (define (repeated _base _k _v)
          (type-of (let ((f (fn (p x) (match (attach _base _k p) ((P) (view (Wrap (Tuple x p))))))))
                     (let ((g (fn (p) (f p p)))) (Tuple _v (g _k))))))")
      (dolist (case '(("(partial (the (Base (Wrap Boolean)) Base) \"s\")" "(View (Wrap (Tuple Boolean :q)) :r => :q -> Tuple :v :r)")
                      ("(repeated (the (Base (Wrap Boolean)) Base) (the Integer 1) \"s\")" "(View (Wrap (Tuple :k :k)) :r => Tuple :v :r)")))
        (let* ((qual (tc:parse-qualified-type-info (parse-form (second case) #'parser:parse-qualified-type) basis nil nil))
               (got (codegen-test-eval (first case))))
          (is (tc:ty-scheme= (tc:quantify (tc:type-variables qual) qual) got) "Lost a possible supplier: ~A" got))))))

(deftest public-fundeps-require-one-consistent-assignment ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (Tag :a) (declare I (Tag Integer)) (declare O (Tag :a)))
      (define-class (PairAt :k :v :w (:k -> :v :w)) (pair-at (:k -> Tuple :v :w)))")
    (flet ((program (body)
             (format nil "(declare observe (Tag :a * :p * :q * :r -> coalton/types:TypeScheme))
                          (define (observe _tag _p _q _r) (type-of (fn (k) ~A)))" body)))
      (let ((a "(if True (pair-at k) (Tuple _p _p))")
            (b "(if True (pair-at k) (Tuple (the Integer 0) _q))")
            (c "(if True (pair-at k) (Tuple _r \"s\"))"))
        (dolist (body (list (format nil "(progn ~A ~A ~A Unit)" a b c)
                            (format nil "(progn ~A (match _tag ((I) (progn ~A Unit)) ((O) (progn ~A Unit))))" c a b)))
          (handler-case
              (progn (codegen-test-inspect (program body))
                     (is nil "Accepted three pairwise compatible but jointly inconsistent wanteds"))
            (tc:tc-error (e) (is (string= "Context conflicts with functional dependencies" (source:message e))))))
        (codegen-test-compile (program (format nil "(progn ~A ~A (if True (pair-at k) (Tuple _r (the Integer 0))) Unit)" a b)))
        (let* ((qual (tc:parse-qualified-type-info
                      (parse-form "((PairAt :k :p :p) (PairAt :k Integer :q) (PairAt :k :r Integer) => :k -> Unit)"
                                  #'parser:parse-qualified-type) entry:*global-environment* nil nil))
               (got (codegen-test-eval "(observe O True \"q\" #\\r)")))
          (is (tc:ty-scheme= (tc:quantify (tc:type-variables qual) qual) got) "Trial equations escaped: ~A" got))))))

(deftest hypothetical-keys-can-disprove-but-not-improve-a-context ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Force :a :b (:a -> :b)) (force-ty (:a * :b -> Unit)))
      (define-class (Keyed :k :v (:k -> :v)) (get-val (:k -> :v)))")
    (flet ((program (first second)
             (format nil "(declare observe (:p -> coalton/types:TypeScheme))
                          (define (observe _p) (type-of (fn (x)
                            (force-ty Unit _p) ~A (force-ty Unit (the Integer 0)) ~A Unit)))" first second)))
      (handler-case
          (progn (codegen-test-inspect (program "(the String (get-val _p))" "(the Boolean (get-val (the Integer 0)))"))
                 (is nil "The first dependency forces the other two keys to agree"))
        (tc:tc-error (e) (is (string= "Context conflicts with functional dependencies" (source:message e)))))
      (codegen-test-compile (program "(if True x (get-val _p))" "(the Boolean (get-val (the Integer 0)))"))
      (let* ((qual (tc:parse-qualified-type-info
                    (parse-form "((Force Unit :p) (Force Unit Integer) (Keyed :p :x) (Keyed Integer Boolean) => :x -> Unit)"
                                #'parser:parse-qualified-type) entry:*global-environment* nil nil))
             (got (codegen-test-eval "(observe True)")))
        (is (tc:ty-scheme= (tc:quantify (tc:type-variables qual) qual) got) "A hypothetical key chose x: ~A" got)))))

(deftest public-fundeps-improve-independent-output-components ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (Tag :a) (declare I (Tag Integer)) (declare O (Tag :a)))
      (define-struct Point (px Integer))
      (define-class (Keyed :k :v (:k -> :v)) (get-val (:k -> :v)))
      (declare field (Tag :a * :p -> coalton/types:TypeScheme))
      (define (field _tag _p)
        (type-of (fn (k x)
          (if True (get-val k) (Tuple _p x))
          (match _tag ((I) (the (Tuple Integer Point) (get-val k))) ((O) (Tuple (the Integer 0) (Point 1))))
          (.px x))))")
    (let* ((qual (tc:parse-qualified-type-info
                  (parse-form "((Keyed :k (Tuple :p Point)) (Keyed :k (Tuple Integer Point)) => :k * Point -> Integer)"
                              #'parser:parse-qualified-type) entry:*global-environment* nil nil))
           (got (codegen-test-eval "(field I True)")))
      (is (tc:ty-scheme= (tc:quantify (tc:type-variables qual) qual) got) "Expected just the receiver to improve: ~A" got))))

(deftest quantified-givens-do-not-choose-a-caller-type ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Conv :a :b (:a -> :b)))
      (declare accept (:p * (forall (:q) (Conv Integer :p => :q -> Unit)) -> Unit))
      (define (accept _ _) Unit)")
    (codegen-test-compile
     "(define-instance (Conv Integer String))
      (declare outside (:p -> coalton/types:TypeScheme))
      (define (outside _p) (type-of (accept _p (fn (_q) Unit))))")
    (is (tc:ty-scheme= (tc:to-scheme tc:*unit-type*) (codegen-test-eval "(outside True)")))
    (let ((expected (tc:parse-ty-scheme (parse-form "(:p -> Unit)" #'parser:parse-qualified-type) entry:*global-environment*)))
      (is (tc:ty-scheme= expected (codegen-test-eval "(type-of (fn (x) (accept x (fn (_q) Unit))))"))))))

(deftest evidence-only-fields-do-not-default-to-numbers ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Keyed :k :v (:k -> :v)) (get-val (:k -> :v)))
      (define-class (Keyed :k :v => HiddenKeyed :k))
      (define-type (Wrap :a) (Wrap :a))
      (define-class (Inspect :a) (inspect-key (:a -> Boolean)))
      (declare accept-q ((forall (:q) (HiddenKeyed :q => :q -> Boolean)) -> Boolean))
      (define (accept-q _) True)
      (define-instance (Keyed Integer String) (define (get-val _) \"text\"))
      (define-instance (HiddenKeyed Integer))")
    (dolist (template '("(declare bad (HiddenKeyed :k => :k -> Boolean)) (define (bad k) ~A)"
                        "(define (bad-local) (let ((declare f (HiddenKeyed :k => :k -> Boolean)) (f (fn (k) ~A)))
                                               (f (the Integer 0))))"
                        "(define-instance (HiddenKeyed :k => Inspect (Wrap :k))
                           (define (inspect-key (Wrap k)) ~A))"
                        "(define (bad-rank) (accept-q (fn (k) ~A)))"))
      (signals tc:tc-error (codegen-test-inspect (format nil template "(> (+ (get-val k) 1) 0)"))))))

(deftest private-rank-results-keep-their-determining-predicate ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Keyed :k :v (:k -> :v)) (get-val (:k -> :v)))
      (define-class (Keyed :k :v => HiddenKeyed :k))
      (define-class (UseVal :v) (use-val (:v -> Unit)))
      (define-class ((Keyed :k :v) (UseVal :v) => Ready :k))
      (declare consume ((forall (:q) (:q -> Unit)) -> Unit)) (define (consume f) (f Unit))
      (declare reflect-outer (HiddenKeyed :k => :k -> coalton/types:TypeScheme))
      (define (reflect-outer _k) (type-of (consume (fn (_q) (use-val (get-val _k))))))")
    (let* ((qual (tc:parse-qualified-type-info
                  (parse-form "((Keyed :k :v) (UseVal :v) => Unit)" #'parser:parse-qualified-type)
                  entry:*global-environment* nil nil))
           (expected (tc:quantify (tc:type-variables qual) qual)))
      (codegen-test-compile
       "(define-instance (Keyed Integer String) (define (get-val _) \"text\"))
        (define-instance (HiddenKeyed Integer))")
      (let ((got (codegen-test-eval "(reflect-outer (the Integer 1))")))
        (is (tc:ty-scheme= expected got) "Lost the link to the caller's dictionary: ~A" got)))
    (codegen-test-compile
     "(declare discard (Ready :k => :k -> Unit)) (define (discard k) (use-val (get-val k)))
      (define-class (RunReady :k) (run-ready (:k -> Unit)))
      (define-instance (Ready :k => RunReady :k) (define (run-ready k) (use-val (get-val k))))
      (define-instance (UseVal String) (define (use-val _) Unit))
      (define-instance (Ready Integer))")
    (dolist (name '("discard" "run-ready"))
      (is (equal (codegen-test-eval (format nil "(noinline (~A (the Integer 1)))" name)) (codegen-test-eval "Unit"))))))

(deftest rank-callback-initializers-see-supplied-field-equalities ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Point (px Integer))
      (define-class (Key :q :p (:q -> :p)))
      (define-class (GetR :h :r (:h -> :r)) (get-r (:h -> :r)))
      (define-class ((Key :q :h) (GetR :h Point) => Hide :q))
      (declare run-cb ((forall (:q :p) ((Hide :q) (Key :q :p) => :q * :p -> Integer)) -> Integer))
      (define (run-cb _) 5)
      (define (let-cb) (type-of (run-cb (fn (_q p) (let ((x (.px (get-r p)))) x)))))
      (declare read-field ((Hide :q) (Key :q :p) => :q * :p -> Integer))
      (define (read-field _q p) (let ((x (.px (get-r p)))) x))")
    (is (tc:ty-scheme= (tc:to-scheme tc:*integer-type*) (codegen-test-eval "(let-cb)")))
    (codegen-test-compile "(define-instance (Key Char Boolean))
                           (define-instance (GetR Boolean Point) (define (get-r _) (Point 7)))
                           (define-instance (Hide Char))")
    (is (= 7 (codegen-test-eval "(noinline (read-field #\\a True))")))))

(deftest deferred-fields-cannot-carry-a-quantified-result ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct (Holder :a) (held :a))
      (declare accept-poly ((forall (:q) (:q -> Optional :q)) -> Unit))
      (define (accept-poly _) Unit)
      (declare read-later ((forall (:q) (:q -> Integer)) -> Integer))
      (define (read-later f) (f True))")
    (dolist (body '("(type-of (fn (h) (accept-poly (fn (q) (if True (.held h) (Some q))))
                                      (match h ((Holder _) Unit))))"
                    "((fn (h) (accept-poly (fn (q) (if True (.held h) (Some q))))) (Holder None))"))
      (handler-case
          (progn (codegen-test-inspect (format nil "(define (bad) ~A)" body))
                 (is nil "A field of a captured receiver cannot depend on the callback binder"))
        (tc:tc-error (e) (is (string= "Ambiguous accessor" (source:message e))))))
    (codegen-test-compile
     "(define (good h)
        (let n = (read-later (fn (_q) (.held h))))
        (match h ((Holder _) n)))")
    (is (= 31 (codegen-test-eval "(good (Holder (the Integer 31)))")))))

(deftest instance-methods-keep-their-dictionary-parameter-names ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Point (px Integer))
      (define-class (Key :q :p (:q -> :p)))
      (define-class (GetR :h :r (:h -> :r)) (get-r (:h -> :r)))
      (define-class ((Key :q :h) (GetR :h Point) => Hide :q))")
    (dolist (entry '(("forward" "(Hide :q) (Key :q :p)") ("backward" "(Key :q :p) (Hide :q)")))
      (destructuring-bind (name context) entry
        (codegen-test-compile
         (format nil "(define-class (Runner-~A :k) (run-~A (:k -> Integer)))
                      (define-instance (~A => Runner-~A (Tuple :q :p))
                        (define (run-~A (Tuple _q p)) (.px (get-r p))))" name name context name name))))
    (codegen-test-compile
     "(define-class (GetR :p Point => WithField :q :p) (from-field (:q * :p -> Integer)))
      (define-instance ((Hide :q) (Key :q :p) => WithField :q :p)
        (define (from-field _q p) (.px (get-r p))))
      (define-class (Key :q :w => KeyOnly :q))
      (define-instance (Key :q :w => KeyOnly :q))
      (define-class (KeyOnly :q => Indirect :q :p) (from-indirect (:q * :p -> Integer)))
      (define-instance ((Hide :q) (Key :q :p) => Indirect :q :p)
        (define (from-indirect _q p) (.px (get-r p))))")
    (codegen-test-compile
     "(define-instance (Key Char Boolean))
      (define-instance (GetR Boolean Point) (define (get-r b) (Point (if b 37 19))))
      (define-instance (Hide Char))")
    (is (= 37 (codegen-test-eval "(noinline (run-forward (Tuple #\\a True)))")))
    (is (= 19 (codegen-test-eval "(noinline (run-backward (Tuple #\\b False)))")))
    (is (= 37 (codegen-test-eval "(noinline (from-field #\\a True))")))
    (is (= 19 (codegen-test-eval "(noinline (from-indirect #\\a False))")))))

(deftest method-results-name-their-hidden-superclass-type ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Lookup :q :h (:q -> :h)) (look (:q -> :h)))
      (define-class (Lookup :q :h => Via :q :h))
      (define-instance (Lookup :q :p => Via :q :p))
      (define-class (Via :q :h => Returns :q) (returned (:q -> :h))
        (returned-with (forall (:u) (:q * :u -> :h))))
      (define-class (Convert :h :r (:h -> :r)) (convert-val (:h -> :r)))
      (define-class ((Lookup :q :h) (Convert :h :r) => Chain :q) (chained (:q -> :r)))")
    (signals tc:tc-error
      (codegen-test-inspect "(declare unrelated (Returns :q => :q -> :answer)) (define (unrelated q) (returned q))"))
    (signals tc:tc-error
      (codegen-test-inspect "(define-instance (Lookup :q :p => Returns :q)
                               (define (returned q) (look q)) (define (returned-with _q _u) True))"))
    (codegen-test-compile
     "(define-instance (Lookup :q :p => Returns :q)
        (define (returned q) (look q)) (define (returned-with q _u) (look q)))
      (define-instance ((Lookup :q :p) (Convert :p :r) => Chain :q)
        (define (chained q) (convert-val (look q))))
      (define-instance (Lookup Char String) (define (look _) \"named\"))
      (define-instance (Convert String Integer) (define (convert-val s) (if (== s \"named\") 47 0)))
      (define-instance (Convert Boolean Char) (define (convert-val _) #\\x))")
    (is (string= "named" (codegen-test-eval "(the String (noinline (returned #\\a)))")))
    (is (string= "named" (codegen-test-eval "(the String (returned-with #\\a True))")))
    (is (= 47 (codegen-test-eval "(the Integer (noinline (chained #\\a)))")))
    (signals tc:tc-error (codegen-test-inspect "(define (wrong) (the Integer (returned #\\a)))"))
    (signals tc:tc-error (codegen-test-inspect "(define (wrong) (the Char (chained #\\a)))"))))

(deftest deep-superclasses-keep-the-supplied-private-witness ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Point (px Integer))
      (define-class (Lookup :q :h (:q -> :h)) (look (:q -> :h)))
      (define-class (GetR :h :r (:h -> :r)) (get-r (:h -> :r)))
      (define-class ((Lookup :q :h) (GetR :h Point) => Hide :q))
      (define-class (Lookup :q :h => Mid1 :q :h)) (define-instance (Lookup :q :h => Mid1 :q :h))
      (define-class (Mid1 :q :h => Mid2 :q :h)) (define-instance (Mid1 :q :h => Mid2 :q :h))
      (define-class (Mid2 :q :h => Returns2 :q) (ret2 (:q * :h -> Integer)))
      (define-instance (Hide :q => Returns2 :q) (define (ret2 _q h) (.px (get-r h))))")
    (codegen-test-compile
     "(define-instance (Lookup Char Boolean) (define (look _) True))
      (define-instance (GetR Boolean Point) (define (get-r b) (Point (if b 23 59))))
      (define-instance (Hide Char))")
    (is (= 23 (codegen-test-eval "(ret2 #\\a True)")))
    (is (= 59 (codegen-test-eval "(noinline (ret2 #\\a False))")))
    (signals tc:tc-error (codegen-test-inspect "(define (bad) (ret2 #\\a \"unrelated\"))"))))

(deftest rank-fields-and-dependencies-alternate-to-stability ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Point (px Integer)) (define-struct (Box :a) (value :a))
      (define-class (StepA :a :b (:a -> :b)) (step-a (:a -> :b)))
      (define-class (StepB :a :b (:a -> :b)) (step-b (:a -> :b)))
      (define-class (StepC :a :b (:a -> :b)) (step-c (:a -> :b)))
      (declare run-chain ((StepA :k (Box (List :k))) (StepB (List :k) (Box (Optional :k))) (StepC (Optional :k) Point)
                 => :k * (forall (:q) ((StepA :q (Box (List :q))) (StepB (List :q) (Box (Optional :q)))
                                       (StepC (Optional :q) Point) => :q -> Integer)) -> Integer))
      (define (run-chain k f) (f k))
      (declare chain ((StepA :k (Box (List :k))) (StepB (List :k) (Box (Optional :k))) (StepC (Optional :k) Point)
                      => :k -> Integer))
      (define (chain k) (run-chain k (fn (q) (.px (step-c (.value (step-b (.value (step-a q)))))))))
      (define (chain-let k)
        (run-chain k (fn (q) (let ((n (.px (step-c (.value (step-b (.value (step-a q)))))))) n))))")
    (signals tc:tc-error
      (codegen-test-inspect
       "(declare missing ((forall (:q) ((StepA :q (Box (List :q))) (StepB (List :q) (Box (Optional :q)))
                                         => :q -> Integer)) -> Integer))
        (define (missing _) 0)
        (define (bad) (missing (fn (q) (.px (step-c (.value (step-b (.value (step-a q)))))))))"))
    (codegen-test-compile
     "(define-instance (StepA Boolean (Box (List Boolean))) (define (step-a b) (Box [b])))
      (define-instance (StepB (List Boolean) (Box (Optional Boolean)))
        (define (step-b xs) (match xs ((Cons x _) (Box (Some x))) ((Nil) (Box None)))))
      (define-instance (StepC (Optional Boolean) Point)
        (define (step-c x) (match x ((Some (True)) (Point 31)) (_ (Point 17)))))")
    (is (= 31 (codegen-test-eval "(chain True)")))
    (is (= 17 (codegen-test-eval "(noinline (chain False))")))
    (is (= 31 (codegen-test-eval "(chain-let True)")))))

(deftest rank-builder-defaults-can-expose-a-field-determinant ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct (Wrapper :a) (inner :a))
      (define-class (Next :a :b (:a -> :b)) (next-val (:a -> :b)))
      (define-instance (Next (List :x) Integer) (define (next-val _) 42))
      (define-class (Sink :b) (sink (:b -> Integer))) (define-instance (Sink Integer) (define (sink x) x))
      (declare run-cb ((forall (:q) (:q -> Integer)) -> Integer)) (define (run-cb f) (f True))
      (define (fold-one)
        (run-cb (fn (q) (coalton/classes:fold (fn (acc w) (+ acc (sink (next-val (.inner w)))))
                                              0 [(Wrapper (Cons q Nil))]))))")
    (is (= 42 (codegen-test-eval "(fold-one)")))))

(deftest named-keys-precede-dependent-aliases-across-groups ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Point (px Integer)) (define-type OnlyI (declare OnlyI OnlyI))
      (define-class (Route :a :b (:a -> :b)) (route (:a * :b -> Unit)))")
    (let* ((qual (tc:parse-qualified-type-info
                  (parse-form "((Route :k Point) (Route :j Point) => Point * :j -> Integer)" #'parser:parse-qualified-type)
                  entry:*global-environment* nil nil))
           (expected (tc:quantify (tc:type-variables qual) qual)))
      (dolist (entry '(("together" "(route _k x) (route Unit d)
                                   (match OnlyI ((OnlyI) (route d x) (route _j (Point 1))))")
                       ("separate" "(route _k x) (match OnlyI ((OnlyI) (route Unit d)))
                                   (match OnlyI ((OnlyI) (route d x) (route _j (Point 1))))")
                       ("reordered" "(match OnlyI ((OnlyI) (route _j (Point 1)) (route d x)))
                                    (match OnlyI ((OnlyI) (route Unit d))) (route _k x)")))
        (codegen-test-compile
         (format nil "(declare ~A ((Route :k :p) (Route Unit :j) => :k * :p * :j -> coalton/types:TypeScheme))
                      (define (~A _k _p _j) (type-of (fn (x d) ~A (.px x))))" (first entry) (first entry) (second entry))))
      (codegen-test-compile
       "(define-instance (Route Char String) (define (route _ _) Unit))
        (define-instance (Route Unit Boolean) (define (route _ _) Unit))")
      (dolist (name '("together" "separate" "reordered"))
        (let ((got (codegen-test-eval (format nil "(~A #\\a \"s\" True)" name))))
          (is (tc:ty-scheme= expected got) "Reflected ~A as ~A" name got))))))

(deftest inner-givens-name-outer-private-fields-only-locally ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Point (px Integer))
      (define-class (Key :q :p (:q -> :p)))
      (define-class (GetR :h :r (:h -> :r)) (get-r (:h -> :r)))
      (define-class ((Key :q :h) (GetR :h Point) => Hide :q))
      (declare by-rank (forall (:q) (Hide :q => :q * ((forall (:p) (Key :q :p => :q * :p -> Integer)) -> Integer) -> Integer)))
      (define (by-rank _q run) (run (fn (_q p) (.px (get-r p)))))
      (declare by-local (forall (:q) (Hide :q => :q * ((forall (:p) (Key :q :p => :q * :p -> Integer)) -> Integer) -> Integer)))
      (define (by-local _q run)
        (let ((declare f (forall (:p) (Key :q :p => :q * :p -> Integer)))
              (f (fn (_q p) (let ((n (.px (get-r p)))) n))))
          (run f)))")
    (signals tc:tc-error
      (codegen-test-inspect
       "(declare leak (forall (:q :other) (Hide :q => :q * :other *
                         ((forall (:p) (Key :q :p => :q * :p -> Integer)) -> Integer) -> Integer)))
        (define (leak q other run) (by-rank q run) (.px (get-r other)))"))
    (signals tc:tc-error
      (codegen-test-inspect
       "(declare unrelated (forall (:q :r) (Hide :q => :q * :r *
                         ((forall (:p) (Key :r :p => :r * :p -> Integer)) -> Integer) -> Integer)))
        (define (unrelated _q _r run) (run (fn (_r p) (.px (get-r p)))))"))
    (codegen-test-compile
     "(define-instance (Key Char Boolean))
      (define-instance (GetR Boolean Point) (define (get-r b) (Point (if b 43 71))))
      (define-instance (Hide Char))")
    (is (= 43 (codegen-test-eval "(by-rank #\\a (fn (f) (f #\\a True)))")))
    (is (= 71 (codegen-test-eval "(noinline (by-local #\\a (fn (f) (f #\\a False))))")))))

(deftest nested-rank-givens-agree-without-assigning-skolems ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Key :k :v (:k -> :v)))
      (declare ignore-key ((forall (:v) (Key Unit :v => :v -> Integer)) -> Integer))
      (define (ignore-key _) 42)
      (define (nested) (ignore-key (fn (_) (ignore-key (fn (_) 13)))))
      (define keep (the (forall (:q :h) (Key :q :h => :q * :h *
                        ((forall (:p) (Key :q :p => :q * :p -> Integer)) -> Integer) -> Integer))
                     (fn (_q _h run) (run (fn (_q _p) 17)))))")
    (is (= 42 (codegen-test-eval "(nested)")))
    (codegen-test-compile "(define-instance (Key Char Boolean))")
    (is (= 17 (codegen-test-eval "(keep #\\a False (fn (f) (f #\\a True)))")))
    (signals tc:tc-error
      (codegen-test-inspect "(define (wrong)
                               (ignore-key (fn (v) (ignore-key (fn (_) (the Integer v))))))"))))

(deftest reflected-fundeps-preserve-an-open-existential ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (Tag :a) (declare I (Tag Integer)) (declare O (Tag :a)))
      (define-type Ex (declare MkEx (:e -> Ex)))
      (define-struct Point (px Integer))
      (define-class (Keyed :k :v (:k -> :v)) (get-val (:k -> :v)))
      (declare field (Tag :a * Ex -> coalton/types:TypeScheme))
      (define (field _tag ex)
        (match ex ((MkEx _p)
          (type-of (fn (k x)
            (if True (get-val k) (Tuple _p x))
            (match _tag ((I) (the (Tuple Integer Point) (get-val k)))
                        ((O) (Tuple (the Integer 0) (Point 1))))
            (.px x))))))")
    (let* ((qual (tc:ty-scheme-type (codegen-test-eval "(field I (MkEx \"not an integer\"))")))
           (preds (tc:qualified-ty-predicates qual))
           (point (tc:type-entry-type (tc:lookup-type entry:*global-environment* (intern "POINT")))))
      (is (tc:ty= point (second (tc:function-type-arguments (tc:qualified-ty-type qual)))))
      (is (= 2 (length preds)))
      (is (some #'tc:tyvar-rigid-p (tc:type-variables preds))))))

(deftest nested-evidence-uses-the-current-dictionary-views ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Point (px Integer))
      (define-type (Same :a :b) (declare Refl (Same :a :a)))
      (define-class (Key :q :p (:q -> :p)))
      (define-class (GetR :h :r (:h -> :r)) (get-r (:h -> :r)))
      (define-class ((Key :q :h) (GetR :h Point) => Hide :q))")
    (dolist (entry '(("rank" "(run (fn (_r p) (.px (get-r p))))")
                     ("local" "(let ((declare f (forall (:p) (Key :r :p => :r * :p -> Integer)))
                                     (f (fn (_r p) (.px (get-r p))))) (run f))")))
      (codegen-test-compile
       (format nil "(declare ~A (forall (:q :r :h) ((Key :q :h) (GetR :h Point)
                        => :q * :h * (Same :q :r) * ((forall (:p) (Key :r :p => :r * :p -> Integer)) -> Integer) -> Integer)))
                    (define (~A _q _h eq run) (match eq ((Refl) ~A)))" (first entry) (first entry) (second entry))))
    (codegen-test-compile
     "(declare named (forall (:q :h) ((Hide :q) (Key :q :h) => :q * :h *
                         ((forall (:p) (Key :q :p => :q * :p -> Integer)) -> Integer) -> Integer)))
      (define (named _q _h run) (run (fn (_q p) (.px (get-r p)))))
      (define-class (Path :a :b (:a -> :b)))
      (declare cascade (forall (:q :h :p :v :w)
        ((Key :q :h) (Path :h :v) (Path :p :w) (GetR :v Point) => :q * :h * :p * :v * :w *
          ((forall (:u) (Key :q :p => :q * :p * :u -> Integer)) -> Integer) -> Integer)))
      (define (cascade _q _h _p _v w run) (run (fn (_q _p _u) (.px (get-r w)))))")
    (signals tc:tc-error
      (codegen-test-inspect
       "(declare unrelated (forall (:q :r :h) ((Key :q :h) (GetR :h Point)
                       => :q * :h * :r * ((forall (:p) (Key :r :p => :r * :p -> Integer)) -> Integer) -> Integer)))
        (define (unrelated _q _h _r run) (run (fn (_r p) (.px (get-r p)))))"))
    (codegen-test-compile
     "(define-instance (Key Char Boolean))
      (define-instance (GetR Boolean Point) (define (get-r b) (Point (if b 23 61))))
      (define-instance (Path Boolean Boolean))
      (define-instance (Hide Char))")
    (is (= 23 (codegen-test-eval "(rank #\\a False Refl (fn (f) (f #\\a True)))")))
    (is (= 61 (codegen-test-eval "(noinline (local #\\a True Refl (fn (f) (f #\\a False))))")))
    (is (= 61 (codegen-test-eval "(named #\\a True (fn (f) (f #\\a False)))")))
    (is (= 23 (codegen-test-eval "(cascade #\\a False True False True (fn (f) (f #\\a False Unit)))")))))

(deftest cyclic-aliases-wait-for-an-independent-field-type ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Point (px Integer)) (define-type OnlyI (declare OnlyI OnlyI))
      (define-class (Route :a :b (:a -> :b)) (route (:a * :b -> Unit)))
      (define-class (Noise :a :b (:a -> :b)) (noise (:a * :b -> Unit)))")
    (let* ((qual (tc:parse-qualified-type-info
                  (parse-form "((Route :k Point) (Route :j Point) (Noise Point :j) => Point * :j -> Integer)"
                              #'parser:parse-qualified-type) entry:*global-environment* nil nil))
           (expected (tc:quantify (tc:type-variables qual) qual)))
      (dolist (entry '(("direct" "(route _k x) (route Unit d) (route d x) (route _j (Point 1)) (noise x d)")
                       ("reverse-order" "(noise x d) (route _j (Point 1)) (route d x) (route Unit d) (route _k x)")
                       ("separate" "(match OnlyI ((OnlyI) (route _k x))) (route Unit d)
                                    (match OnlyI ((OnlyI) (route d x) (route _j (Point 1)))) (noise x d)")))
        (codegen-test-compile
         (format nil "(declare ~A ((Route :k :p) (Route Unit :j) => :k * :p * :j -> coalton/types:TypeScheme))
                      (define (~A _k _p _j) (type-of (fn (x d) ~A (.px x))))" (first entry) (first entry) (second entry))))
      (codegen-test-compile
       "(define-instance (Route Char String) (define (route _ _) Unit))
        (define-instance (Route Unit Boolean) (define (route _ _) Unit))")
      (dolist (name '("direct" "reverse-order" "separate"))
        (let ((got (codegen-test-eval (format nil "(~A #\\a \"unrelated\" True)" name))))
          (is (tc:ty-scheme= expected got) "~A reflected ~A instead of ~A" name got expected))))))

(deftest cyclic-aliases-follow-intermediate-keys ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Point (px Integer)) (define-type OnlyI (declare OnlyI OnlyI))
      (define-class (Route :a :b (:a -> :b)) (route (:a * :b -> Unit)))
      (define-class (Noise :a :b (:a -> :b)) (noise (:a * :b -> Unit)))")
    (let* ((qual (tc:parse-qualified-type-info
                  (parse-form "((Route :k Point) (Route :j Boolean) (Route Boolean Point) (Noise Point :j)
                                  => Point * :j * Boolean -> Integer)" #'parser:parse-qualified-type)
                  entry:*global-environment* nil nil))
           (expected (tc:quantify (tc:type-variables qual) qual)))
      (dolist (entry '(("direct" "(route _k x) (route Unit d) (route d e) (route _j True)
                                  (route e x) (route True (Point 1)) (noise x d)")
                       ("split-chain" "(noise x d) (route e x) (route True (Point 1))
                                 (match OnlyI ((OnlyI) (route _j True) (route d e)))
                                 (route Unit d) (route _k x)")))
        (codegen-test-compile
         (format nil "(declare ~A ((Route :k :p) (Route Unit :j) => :k * :p * :j -> coalton/types:TypeScheme))
                      (define (~A _k _p _j) (type-of (fn (x d e) ~A (.px x))))" (first entry) (first entry) (second entry))))
      (codegen-test-compile
       "(define-instance (Route Char String) (define (route _ _) Unit))
        (define-instance (Route Unit Boolean) (define (route _ _) Unit))")
      (dolist (name '("direct" "split-chain"))
        (let ((got (codegen-test-eval (format nil "(~A #\\a \"unrelated\" True)" name))))
          (is (tc:ty-scheme= expected got) "~A reflected ~A instead of ~A" name got expected))))))

(deftest late-field-types-remain-owned-by-captured-bindings ()
  (with-codegen-test-environment
    (codegen-test-inspect
     "(define-struct (Bin :a) (item :a))
      (define (keep-integers x)
        (let ((f (fn (_) (fold (fn (acc row) (if True acc (.item row))) x [(Bin None)]))))
          (the (Optional Integer) (f Unit))))
      (define (keep-independent x)
        (let ((f (fn (y) (Tuple (fold (fn (acc row) (if True acc (.item row))) x [(Bin None)]) y))))
          (Tuple (f True) (f \"independent\"))))")
    (dolist (entry '(("KEEP-INTEGERS" "(Optional Integer -> Optional Integer)")
                     ("KEEP-INDEPENDENT" "(Optional :a -> Tuple (Tuple (Optional :a) Boolean) (Tuple (Optional :a) String))")))
      (let ((want (tc:parse-ty-scheme (parse-form (second entry) #'parser:parse-qualified-type) entry:*global-environment*))
            (got (tc:lookup-value-type entry:*global-environment* (intern (first entry)))))
        (is (tc:ty-scheme= want got) "~A inferred ~A instead of ~A" (first entry) got want)))
    (codegen-test-inspect "(declare *supply* (forall (:h) (Unit -> Optional :h))) (define *supply* (fn (_) None))")
    (handler-case
        (progn (codegen-test-inspect
                "(define (rebind x)
                   (dynamic-bind ((*supply* (fn (_) (fold (fn (acc row) (if True acc (.item row))) x [(Bin None)]))))
                     Unit))")
               (is nil "A captured element type is not universally quantified"))
      (tc:tc-error (e) (is (string= "Dynamic binding does not preserve variable type" (source:message e)))))))

(deftest defaulted-builders-keep-the-captured-element-type ()
  (with-codegen-test-environment
    (codegen-test-inspect
     "(define-struct Flag (keep Boolean))
      (define (add-captured x)
        (let ((f (fn (y) (Tuple (fold (fn (acc item) (if True acc item)) x [(Some y)]) y))))
          (match (fst (f (the Integer 0))) ((Some n) (+ n 1)) ((None) 0))))
      (define (nested-capture x)
        (let ((f (fn (y) (fold (fn (acc row) (if (.keep row) acc (fold (fn (a v) (if True a v)) acc [(Some y)])))
                                x [(Flag True)]))))
          (f True)))
      (define-class (ReadAt :k :v (:k -> :v)) (read-at (:k -> :v)))
      (define (ground-key x)
        (let ((f (fn (y) (Tuple y (read-at Unit))))) (Tuple x (Tuple (f True) (f #\\a)))))")
    (dolist (case '(("ADD-CAPTURED" "(Optional Integer -> Integer)")
                    ("NESTED-CAPTURE" "(Optional Boolean -> Optional Boolean)")
                    ("GROUND-KEY" "(ReadAt Unit :v => :x -> Tuple :x (Tuple (Tuple Boolean :v) (Tuple Char :v)))")))
      (let ((expected (tc:parse-ty-scheme (parse-form (second case) #'parser:parse-qualified-type) entry:*global-environment*))
            (actual (tc:lookup-value-type entry:*global-environment* (intern (first case)))))
        (is (tc:ty-scheme= expected actual) "~A inferred ~A instead of ~A" (first case) actual expected)))))

(deftest defaulting-cannot-separate-two-uses-of-a-capture ()
  (with-codegen-test-environment
    (codegen-test-inspect
     "(define-class (Extract :c :e (:c -> :e)) (extract-one (:c -> :e)))
      (define-instance (Extract (Optional :a) :a)
        (define (extract-one opt) (match opt ((Some a) a) ((None) (error \"empty\")))))
      (declare *supply* (forall (:h) (:h -> :h))) (define *supply* (fn (y) y))
      (define-class (Elem :c :e (:c -> :e)) (contains-item (:c * :e -> Boolean)))
      (define-instance (Eq :z => Elem (coalton/seq:Seq :z) :z)
        (define (contains-item c e) (fold (fn (acc z) (or acc (== z e))) False c)))")
    (signals tc:tc-error
      (codegen-test-inspect
       "(define (bad-rebind x)
          (dynamic-bind ((*supply* (fn (y) (extract-one (fold (fn (acc item) (if True acc item)) x [(Some y)])))))
            (+ (*supply* (the Integer 0)) 1)))"))
    (signals tc:tc-error
      (codegen-test-inspect
       "(define (mixed-uses x)
          (let ((f (fn (y) (contains-item [y] x)))) (Tuple (f (the Integer 1)) (f \"other\"))))"))))

(deftest conflicting-arm-aliases-remain-dependent-outputs ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Point (px Integer))
      (define-type (Tag :t) (declare IntTag (Tag Integer)) (declare StringTag (Tag String)))
      (define-class (FindKey :u :i (:u -> :i)) (find-at (:u * :i -> Unit)))
      (define-class (ReadKey :i :d (:i -> :d)) (read-at (:i * :d -> Unit)))
      (define-class (FirstKey :v :j (:v -> :j)) (first-at (:v -> :j)))
      (define-class (SecondKey :v :j (:v -> :j)) (second-at (:v -> :j)))
      (define-class (Noise :d :a (:d -> :a)) (noise (:d * :a -> Unit)))
      (declare agree (:x * :x -> Unit)) (define (agree _ _) Unit)
      (declare describe-arms ((FindKey :u :i) (ReadKey :i Point) (FirstKey :v :j1) (SecondKey :v :j2)
                              => :u * :i * :v * :j1 * :j2 -> coalton/types:TypeScheme))
      (define (describe-arms _u _i _v _j1 _j2)
        (type-of (fn (tag c a)
          (let ((d (match tag ((IntTag) (first-at c)) ((StringTag) (second-at c)))))
            (agree c _v) (find-at _u a) (read-at a d) (noise d a) (.px d)))))")
    (let* ((qual (tc:parse-qualified-type-info
                  (parse-form "((FirstKey :v Point) (SecondKey :v Point) (Noise Point :i) => Tag :t * :v * :i -> Integer)"
                              #'parser:parse-qualified-type) entry:*global-environment* nil nil))
           (expected (tc:quantify (tc:type-variables qual) qual)))
      (codegen-test-compile
       "(define-instance (FindKey Char Boolean) (define (find-at _ _) Unit))
        (define-instance (ReadKey Boolean Point) (define (read-at _ _) Unit))
        (define-instance (FirstKey Unit String) (define (first-at _) \"left\"))
        (define-instance (SecondKey Unit Char) (define (second-at _) #\\r))")
      (let ((actual (codegen-test-eval "(describe-arms #\\k True Unit \"left\" #\\r)")))
        (is (tc:ty-scheme= expected actual) "The independent Point must not discharge either arm: ~A" actual)))))

(deftest a-ready-cycle-releases-its-comparison-key-first ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Row (px Integer))
      (define-class (Route :a :b (:a -> :b)) (route (:a * :b -> Unit)))
      (declare cycle-of-three ((Route :u1 :j) (Route :u2 :q) (Route :u3 :p) => :u1 * :j * :u2 * :q * :u3 * :p -> coalton/types:TypeScheme))
      (define (cycle-of-three _u1 _j _u2 _q _u3 _p)
        (type-of (fn (d e x) (route _u1 d) (route _u2 e) (route _u3 x)
                  (route d e) (route _j True) (route e x) (route True (Row 1)) (route x d) (.px x))))")
    (let* ((qual (tc:parse-qualified-type-info
                  (parse-form "((Route :u2 Boolean) (Route :u3 Row) (Route :j Boolean) (Route Boolean Row) (Route Row :j)
                                 => :j * Boolean * Row -> Integer)" #'parser:parse-qualified-type)
                  entry:*global-environment* nil nil))
           (expected (tc:quantify (tc:type-variables qual) qual)))
      (codegen-test-compile
       "(define-instance (Route Unit Char) (define (route _ _) Unit))
        (define-instance (Route Char String) (define (route _ _) Unit))
        (define-instance (Route String Boolean) (define (route _ _) Unit))")
      (let ((actual (codegen-test-eval "(cycle-of-three Unit #\\j #\\a \"q\" \"k\" True)")))
        (is (tc:ty-scheme= expected actual) "Committed an output before its key: ~A" actual)))))

(deftest compound-builder-equations-can-determine-another-head ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct ARow (av Integer)) (define-struct BRow (bv Integer))
      (define-class (ChooseRows :a :c (:a -> :c)) (select-rows (:a * :c -> :c)))
      (define-instance (ChooseRows ARow (List BRow)) (define (select-rows _ c) c))
      (define-class (FirstElem :p :x (:p -> :x)) (check-first (:p * :x -> Unit)))
      (define-instance (FirstElem (Tuple :x :y) :x) (define (check-first _ _) Unit))
      (declare fold-first (Foldable :t => :t :a * (:b * :a -> :b) * :b -> :b))
      (define (fold-first xs f init) (fold f init xs))
      (define (tuple-rows e)
        (check-first e (ARow 1))
        (fold-first [e] (fn (n (Tuple a k))
          (+ n (+ (the Integer k) (fold-first (select-rows a [(BRow 5)]) (fn (m b) (+ m (.bv b))) (.av a))))) 0))")
    (is (= 15 (codegen-test-eval "(noinline (tuple-rows (Tuple (ARow 7) (the Integer 3))))")))))

(deftest builder-order-follows-selected-dictionary-prerequisites ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct ARow (av Integer)) (define-struct BRow (bv Integer))
      (define-class (ChooseRows :a :c (:a -> :c)) (select-rows (:a * :c -> :c)))
      (define-instance (ChooseRows ARow (List BRow)) (define (select-rows _ c) c))
      (define-class (PassRows :a :c) (pass-rows (:a * :c -> :c)))
      (define-instance (ChooseRows :a :c => PassRows :a :c) (define (pass-rows a c) (select-rows a c)))
      (declare supplied-rows (PassRows :k (coalton/seq:Seq Integer) => :k -> Integer))
      (define (supplied-rows k) (fold + 0 (pass-rows k [(the Integer 4)])))
      (declare fold-first (Foldable :t => :t :a * (:b * :a -> :b) * :b -> :b))
      (define (fold-first xs f init) (fold f init xs))
      (define (through-pass)
        (fold-first [(ARow 1)] (fn (n a)
          (+ n (fold-first (pass-rows a [(BRow 5)]) (fn (m b) (+ m (.bv b))) (.av a)))) 0))
      (define (pass-later k)
        (let ((n (fold (fn (m b) (+ m (.bv b))) (the Integer 0) (pass-rows k [(BRow 5)]))))
          (Tuple (the ARow k) n)))
      (define (rec-rows k)
        (let n = (rec again ((xs (pass-rows k [(BRow 8)]))) (fold (fn (m b) (+ m (.bv b))) (the Integer 0) xs)))
        (Tuple (the ARow k) n))")
    (codegen-test-compile "(define-instance (ChooseRows Unit (coalton/seq:Seq Integer)) (define (select-rows _ xs) xs))")
    (is (= 6 (codegen-test-eval "(through-pass)")))
    (is (= 5 (codegen-test-eval "(snd (noinline (pass-later (ARow 2))))")))
    (is (= 8 (codegen-test-eval "(snd (rec-rows (ARow 1)))")))
    (is (= 4 (codegen-test-eval "(supplied-rows Unit)")))))

(deftest a-later-builder-can-belong-to-the-caller ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Flag (keep Boolean))
      (define (prepend-zero x)
        (let ((f (fn (y) (fold (fn (acc item) (if True acc item)) x [(Some [y])]))))
          (match (f (the Integer 1)) ((Some xs) (Cons 0 xs)) ((None) Nil))))
      (define (after-field x)
        (let ((f (fn (y) (fold (fn (acc flag) (if (.keep flag) acc (fold (fn (a v) (if True a v)) acc [(Some [y])])))
                                x [(Flag True)]))))
          (the (Optional (List Integer)) (f (the Integer 3)))))")
    (dolist (case '(("PREPEND-ZERO" "(Optional (List Integer) -> List Integer)")
                    ("AFTER-FIELD" "(Optional (List Integer) -> Optional (List Integer))")))
      (let ((actual (tc:lookup-value-type entry:*global-environment* (intern (first case))))
            (expected (tc:parse-ty-scheme (parse-form (second case) #'parser:parse-qualified-type) entry:*global-environment*)))
        (is (tc:ty-scheme= expected actual) "The caller's list was defaulted or generalized: ~A" actual)))
    (is (codegen-test-eval "(== (Cons 0 (Cons 7 Nil)) (prepend-zero (Some (Cons (the Integer 7) Nil))))"))))

(deftest builders-can-determine-one-another-without-field-lookups ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Pick :k :c (:k -> :c)) (pick (:k * :c -> Boolean)))
      (define-instance (Pick Unit (List Boolean)) (define (pick _ c) (== c (Cons True Nil))))
      (declare fold-first (Foldable :t => :t :a * (:b * :a -> :b) * :b -> :b))
      (define (fold-first xs f init) (fold f init xs))
      (define (items-last b) (fold (fn (_ k) (pick k [b])) False [Unit]))
      (define (items-first b) (fold-first [Unit] (fn (_ k) (pick k [b])) False))")
    (let ((expected (tc:parse-ty-scheme (parse-form "(Boolean -> Boolean)" #'parser:parse-qualified-type) entry:*global-environment*)))
      (dolist (name '("ITEMS-LAST" "ITEMS-FIRST"))
        (is (tc:ty-scheme= expected (tc:lookup-value-type entry:*global-environment* (intern name))))))
    (is (codegen-test-eval "(items-last True)"))
    (is (not (codegen-test-eval "(noinline (items-first False))")))
    (let ((source (source:make-source-string "(fold (fn (_ k) (pick k [True])) False [Unit])")))
      (with-open-stream (stream (source:source-stream source))
        (is (eval (entry:expression-entry-point (parser:with-reader-context stream (parser:read-expression stream source)))))))))

(deftest selected-inputs-can-defer-a-field-without-a-literal ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Row (px Integer))
      (define-class (Key :k :v (:k -> :v) (:v -> :k)) (get-row (:k -> :v)))
      (define-instance (Key Unit Row) (define (get-row _) (Row 17)))
      (define-class (Via :k :v (:v -> :k)) (via (:k -> :v)))
      (define-instance (Key :k :v => Via :k :v) (define (via k) (get-row k)))
      (define-class (Relay :k :v) (relay-row (:k -> :v)))
      (define-instance (Via :k :v => Relay :k :v) (define (relay-row k) (via k)))
      (define (plain k) (let ((n (.px (via k)))) (the Unit k) n))
      (define (via-relay k) (let ((declare n Integer) (n (.px (relay-row k)))) (the Unit k) n))")
    (is (= 17 (codegen-test-eval "(noinline (plain Unit))")))
    (is (= 17 (codegen-test-eval "(via-relay Unit)")))
    (signals tc:tc-error
      (codegen-test-inspect "(declare not-a-row (Relay :k :v => :k * :v -> Integer))
                             (define (not-a-row k v) (.px (if True v (relay-row k))))"))))

(deftest rec-initializer-inputs-can-determine-a-body-literal ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct ARow (av Integer)) (define-struct BRow (bv Integer))
      (define-class (ChooseRows :a :c (:a -> :c)) (select-rows (:a * :c -> :c)) (make-rows (:a -> :c)))
      (define-instance (ChooseRows ARow (List BRow))
        (define (select-rows _ c) c) (define (make-rows _) (Cons (BRow 11) Nil)))
      (define-class (PassRows :a :c) (pass-rows (:a * :c -> :c)) (initial-rows (:a -> :c)))
      (define-instance (ChooseRows :a :c => PassRows :a :c)
        (define (pass-rows a c) (select-rows a c)) (define (initial-rows a) (make-rows a)))
      (define (loop-rows flag k)
        (let n = (rec again ((xs (initial-rows k)))
                   (fold (fn (m b) (+ m (.bv b))) (the Integer 0) (if flag xs [(BRow 8)]))))
        (Tuple (the ARow k) n))
      (define (count-rows flag k)
        (let n = (rec again ((xs (initial-rows k)))
                   (fold (fn (m _) (+ m 1)) (the Integer 0) (if flag xs [(BRow 8) (BRow 9)]))))
        (Tuple (the ARow k) n))")
    (is (= 11 (codegen-test-eval "(snd (loop-rows True (ARow 1)))")))
    (is (= 8 (codegen-test-eval "(snd (noinline (loop-rows False (ARow 1))))")))
    (is (= 1 (codegen-test-eval "(snd (count-rows True (ARow 1)))")))
    (is (= 2 (codegen-test-eval "(snd (count-rows False (ARow 1)))")))))

(deftest cyclic-comparisons-wait-for-the-whole-key ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Row (px Integer))
      (define-class (Route :a :b (:a -> :b)) (route (:a * :b -> Unit)))
      (declare inspect-keys ((Route Unit :j) (Route Char :q) (Route String :p) => :j * :q * :p -> coalton/types:TypeScheme))
      (define (inspect-keys _j _q _p)
        (type-of (fn (d e x) (route Unit d) (route #\\c e) (route \"\" x) (route d e) (route _j True)
                    (route e x) (route True (Row 1)) (route x d)
                    (route (Tuple e x) e) (route (Tuple _q _p) True) (.px x))))")
    (let* ((qual (tc:parse-qualified-type-info
                  (parse-form "((Route Char Boolean) (Route String Row) (Route :j Boolean) (Route Boolean Row)
                                (Route Row :j) (Route (Tuple Boolean Row) Boolean) (Route (Tuple :q :p) Boolean)
                                => :j * Boolean * Row -> Integer)" #'parser:parse-qualified-type) entry:*global-environment* nil nil))
           (expected (tc:quantify (tc:type-variables qual) qual)))
      (codegen-test-compile "(define-instance (Route Unit Char) (define (route _ _) Unit))
                             (define-instance (Route Char String) (define (route _ _) Unit))
                             (define-instance (Route String Integer) (define (route _ _) Unit))")
      (let ((got (codegen-test-eval "(inspect-keys #\\j \"q\" (the Integer 0))")))
        (is (tc:ty-scheme= expected got) "A partially known compound key changed the public scheme: ~A" got)))))

(deftest a-shared-builder-head-fixes-all-its-elements ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Row (px Integer))
      (define-type (Tag :a) (declare MkTag (Tag Integer)))
      (declare *read* (Unit -> Integer)) (define *read* (fn (_) 0))
      (declare keep-first (:f :a * :f :b -> :f :a)) (define (keep-first xs _) xs)
      (declare keep-second (:f :a * :f :b -> :f :b)) (define (keep-second _ ys) ys)")
    (dolist (case '(("row-last" "(keep-second [True] [(Row 42)])")
                    ("row-first" "(keep-first [(Row 42)] [True])")))
      (destructuring-bind (name collections) case
        (codegen-test-compile
         (format nil "(declare ~A (Eq :z => Tag Integer * :z -> Integer))
                      (define (~A tag z)
                        (if (== z z)
                            ((fn (x) (match tag ((MkTag)
                               (let ((_u (fold (fn (acc item) (if True acc item)) x ~A)))
                                 (dynamic-bind ((*read* (fn (_) (.px x)))) (*read* Unit))))))
                             (Row 42))
                            0))" name name collections))
        (is (= 42 (codegen-test-eval (format nil "(noinline (~A MkTag True))" name))))))))

(deftest a-builder-can-enable-a-comparison-between-lookups ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Route :k :v (:k -> :v)) (route (:k * :v -> Boolean)))
      (define (backward x) (route (coalton/seq:singleton Unit) [x]) (route [Unit] (Cons x Nil)))
      (define (forward x) (route [Unit] (Cons x Nil)) (route (coalton/seq:singleton Unit) [x]))
      (define (paired x) (route (Tuple [Unit] [True]) (Cons x Nil))
                         (route (Tuple (coalton/seq:singleton Unit) (coalton/seq:singleton True)) [x]))")
    (dolist (case '(("FORWARD" "(coalton/seq:Seq Unit)") ("BACKWARD" "(coalton/seq:Seq Unit)")
                    ("PAIRED" "(Tuple (coalton/seq:Seq Unit) (coalton/seq:Seq Boolean))")))
      (let ((expected (tc:parse-ty-scheme
                       (parse-form (format nil "(Route ~A (List :a) => :a -> Boolean)" (second case)) #'parser:parse-qualified-type)
                       entry:*global-environment*)))
        (is (tc:ty-scheme= expected (tc:lookup-value-type entry:*global-environment* (intern (first case)))))))
    (codegen-test-compile
     "(define-instance (Route (coalton/seq:Seq Unit) (List Integer))
        (define (route _ xs) (== xs (Cons 37 Nil))))")
    (is (codegen-test-eval "(noinline (forward (the Integer 37)))"))
    (is (not (codegen-test-eval "(backward (the Integer 0))")))))

(deftest one-builder-default-can-rule-out-a-competing-one ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct (Phantom :a) (n Integer))
      (define-instance (FromItemizedCollection (Phantom Integer) String (List String))
        (define (begin-collection-builder _ _) Nil)
        (define (adjoin-to-collection-builder _ acc _ s) (Cons s acc))
        (define (finalize-collection-builder _ _) (Phantom 9)))
      (declare second-of (:f :a * :g :a * :a -> :g :a)) (define (second-of _ ys _) ys)
      (declare first-of (:g :a * :f :a * :a -> :g :a)) (define (first-of ys _ _) ys)
      (define-class (Route :k :v (:k -> :v)) (route (:k * :v -> Integer)))")
    (dolist (case '(("left-first" "(second-of [(the Integer 17)] [\"s\"] x)")
                    ("right-first" "(first-of [\"s\"] [(the Integer 17)] x)")))
      (codegen-test-compile
       (format nil "(define (~A x k) (route (Tuple x k) (Phantom 13)) (route (Tuple (the Integer 37) k) ~A))"
               (first case) (second case))))
    (codegen-test-compile "(define-instance (Route (Tuple Integer Char) (Phantom Integer)) (define (route _ v) (.n v)))")
    (is (= 9 (codegen-test-eval "(left-first (the Integer 1) #\\c)")))
    (is (= 9 (codegen-test-eval "(noinline (right-first (the Integer 1) #\\c))")))))

(deftest an-association-default-can-wait-for-a-joint-key ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Route :a :b :v (:a :b -> :v)) (route (:a * :b * :v -> Boolean)))
      (declare pick (:f :a * :g :a * :a -> :g :a)) (define (pick _ ys _) ys)
      (define (backward x m) (route \"\" (coalton/seq:singleton True) (pick [\"\"] [True => \"built\"] x)) (route x [True] m))
      (define (forward x m) (route x [True] m) (route \"\" (coalton/seq:singleton True) (pick [\"\"] [True => \"built\"] x)))")
    (let ((want (tc:parse-ty-scheme
                 (parse-form "((Route String (coalton/seq:Seq Boolean) (:g String))
                               (FromItemizedAssociation (:g String) Boolean String :s) => String * :g String -> Boolean)"
                             #'parser:parse-qualified-type) entry:*global-environment*)))
      (dolist (name '("FORWARD" "BACKWARD"))
        (let ((got (tc:lookup-value-type entry:*global-environment* (intern name))))
          (is (tc:ty-scheme= want got) "The association type belongs to the caller: ~A" got))))
    (codegen-test-compile
     "(define-struct (Index :a) (value :a))
      (define-instance (FromItemizedAssociation (Index String) Boolean String String)
        (define (begin-association-builder _ _) \"\")
        (define (adjoin-to-association-builder _ _ _ _ s) s)
        (define (finalize-association-builder _ s) (Index s)))
      (define-instance (Route String (coalton/seq:Seq Boolean) (Index String))
        (define (route _ _ ix) (== (.value ix) \"built\")))")
    (is (codegen-test-eval "(noinline (forward \"key\" (Index \"caller\")))"))
    (is (not (codegen-test-eval "(backward \"key\" (Index \"caller\"))")))))

(deftest a-compound-key-can-exclude-a-conflicting-builder ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct (Phantom :a) (n Integer))
      (define-instance (FromItemizedCollection (Phantom Integer) String (List String))
        (define (begin-collection-builder _ _) Nil)
        (define (adjoin-to-collection-builder _ acc _ s) (Cons s acc))
        (define (finalize-collection-builder _ _) (Phantom 9)))
      (define-class (Route :k :v (:k -> :v)) (route (:k * :v -> Integer)))
      (declare hold (:f :a * :a -> Unit)) (define (hold _ _) Unit)
      (declare tie (:g :a * :a -> :g :a)) (define (tie xs _) xs)
      (declare second-of (:f :a * :g :a * :a -> :g :a)) (define (second-of _ ys _) ys)")
    (dolist (case '(("(define (two-elements x y k)
                       (hold [(the Integer 17)] x) (hold [\"str\"] y)
                       (route (Tuple (the Integer 37) (Tuple \"q\" k)) (tie [\"s\"] x))
                       (route (Tuple x (Tuple y k)) (Phantom 13)))"
                    "TWO-ELEMENTS" "(Route (Tuple Integer (Tuple String :k)) (Phantom Integer) => Integer * String * :k -> Integer)")
                   ("(define (element-and-head x k)
                       (route (Tuple (Tuple x [True]) k) (Phantom 13))
                       (route (Tuple (Tuple (the Integer 37) (coalton/seq:singleton True)) k) (second-of [(the Integer 17)] [\"s\"] x)))"
                    "ELEMENT-AND-HEAD" "(Route (Tuple (Tuple Integer (coalton/seq:Seq Boolean)) :k) (Phantom Integer) => Integer * :k -> Integer)")))
      (destructuring-bind (definition name scheme) case
        (codegen-test-compile definition)
        (let ((got (tc:lookup-value-type entry:*global-environment* (intern name)))
              (want (tc:parse-ty-scheme (parse-form scheme #'parser:parse-qualified-type) entry:*global-environment*)))
          (is (tc:ty-scheme= want got) "Wrong compound key in ~A: ~A" name got))))
    (codegen-test-compile
     "(define-instance (Route (Tuple Integer (Tuple String Char)) (Phantom Integer)) (define (route _ v) (.n v)))
      (define-instance (Route (Tuple (Tuple Integer (coalton/seq:Seq Boolean)) Char) (Phantom Integer)) (define (route _ v) (.n v)))")
    (is (= 13 (codegen-test-eval "(two-elements 1 \"s\" #\\c)")))
    (is (= 9 (codegen-test-eval "(noinline (element-and-head 1 #\\c))")))))

(deftest a-builder-key-follows-element-equations-in-both-directions ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(declare tag-with (:f :a * :a -> :f :a)) (define (tag-with c _) c)
      (define-class (Route :k :v (:k -> :v)) (route (:k * :v -> Boolean)))
      (define (via-element x y v k)
        (tag-with [y] v) (tag-with [v] (the Integer 0))
        (route (Tuple y k) (Cons x Nil)) (route (Tuple (the Integer 0) k) [x]))")
    (let ((want (tc:parse-ty-scheme
                 (parse-form "(Route (Tuple Integer :k) (List :a) => :a * Integer * Integer * :k -> Boolean)"
                             #'parser:parse-qualified-type) entry:*global-environment*)))
      (is (tc:ty-scheme= want (tc:lookup-value-type entry:*global-environment* (intern "VIA-ELEMENT")))))
    (codegen-test-compile "(define-instance (Route (Tuple Integer Char) (List String)) (define (route _ xs) (== xs [\"a\"])))")
    (is (codegen-test-eval "(noinline (via-element \"a\" 1 2 #\\k))"))
    (is (not (codegen-test-eval "(via-element \"b\" 1 2 #\\k)")))))

(deftest a-bidirectional-dependency-defaults-the-comparison-key-first ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Bi :k :v (:k -> :v) (:v -> :k)) (rel (:k * :v -> Boolean)))
      (define (forward a b) (rel [a] [b]) (rel (coalton/seq:singleton a) (Cons b Nil)))
      (define (backward a b) (rel (coalton/seq:singleton a) (Cons b Nil)) (rel [a] [b]))")
    (let ((want (tc:parse-ty-scheme (parse-form "(Bi (coalton/seq:Seq :a) (List :b) => :a * :b -> Boolean)"
                                                #'parser:parse-qualified-type) entry:*global-environment*)))
      (dolist (name '("FORWARD" "BACKWARD"))
        (is (tc:ty-scheme= want (tc:lookup-value-type entry:*global-environment* (intern name))))))
    (codegen-test-compile
     "(define-instance (Bi (coalton/seq:Seq Integer) (List String)) (define (rel ks vs) (and (== ks [7]) (== vs [\"yes\"]))))")
    (is (codegen-test-eval "(forward (the Integer 7) \"yes\")"))
    (is (not (codegen-test-eval "(noinline (backward (the Integer 0) \"yes\"))")))))

(deftest an-intermediate-comparison-orders-a-cycle-of-builders ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (ReadKey :k :m (:k -> :m)) (read-key (:k * :m -> Unit)))
      (define-class (Next :m :v (:m -> :v)) (next (:m * :v -> Unit)))
      (define-class (Back :v :k (:v -> :k)) (back (:v * :k -> Boolean)))
      (declare follow ((ReadKey :k :m) (Next :m :v) (Back :v :k) => :k * :m * :v -> Boolean))
      (define (follow k m v) (read-key k m) (next m v) (back v k))
      (declare flipped ((ReadKey :k :m) (Next :m :v) (Back :v :k) => :v * :m * :k -> Boolean))
      (define (flipped v m k) (follow k m v))")
    (dolist (case '(("forward" "(follow [a] m [b])") ("reverse-args" "(flipped [b] m [a])")))
      (codegen-test-compile
       (format nil "(define (~A a b m) (read-key (coalton/seq:singleton a) True) (next True (Cons b Nil)) ~A)"
               (first case) (second case))))
    (codegen-test-compile
     "(define-instance (ReadKey (coalton/seq:Seq Integer) Boolean) (define (read-key _ _) Unit))
      (define-instance (Next Boolean (List String)) (define (next _ _) Unit))
      (define-instance (Back (List String) (coalton/seq:Seq Integer)) (define (back vs ks) (and (== vs [\"yes\"]) (== ks [7]))))")
    (is (codegen-test-eval "(forward (the Integer 7) \"yes\" False)"))
    (is (not (codegen-test-eval "(noinline (reverse-args (the Integer 1) \"yes\" True))")))))

(deftest a-supplied-dictionary-orders-a-builder-cycle ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Row (px Integer))
      (define-class (Bi :k :v (:k -> :v) (:v -> :k)) (rel (:k * :v -> Boolean)))
      (define-class (Bi (coalton/seq:Seq :a) (List :b) => Shapes :a :b))
      (define-instance (Bi (coalton/seq:Seq :a) (List :b) => Shapes :a :b))
      (define-class (View :v :r (:v -> :r)) (view (:v -> :r)))
      (define-instance (View (List :v) Row) (define (view _) (Row 19)))
      (declare both ((Bi :k :v) (View :v :r) => :k * :v -> :r))
      (define (both ks vs) (rel ks vs) (view vs))
      (declare run ((forall (:q) (:q -> Integer)) -> Integer)) (define (run f) (f True))
      (declare plain (Bi (coalton/seq:Seq :a) (List :b) => :a * :b -> Boolean))
      (define (plain a b) (rel [a] [b]))
      (declare ranked (Shapes :a :b => :a * :b -> Integer))
      (define (ranked a b) (run (fn (_) (.px (both [a] [b])))))")
    (signals tc:tc-error
      (codegen-test-inspect
       "(declare unrelated (forall (:x :a :b) (Shapes :x :b => :x * :a * :b -> Integer)))
        (define (unrelated _x a b) (run (fn (_) (.px (both [a] [b])))))"))
    (codegen-test-compile
     "(define-instance (Bi (coalton/seq:Seq Integer) (List String)) (define (rel ks vs) (and (== ks [7]) (== vs [\"ok\"]))))")
    (is (codegen-test-eval "(plain 7 \"ok\")"))
    (is (not (codegen-test-eval "(plain 8 \"ok\")")))
    (is (= 19 (codegen-test-eval "(noinline (ranked 7 \"ok\"))")))))

(deftest a-compound-builder-output-remains-a-lookup-key ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (ReadKey :k :w (:k -> :w)) (read-key (:k * :w -> Unit)))
      (define-class (Next :w :v (:w -> :v)) (next (:w * :v -> Unit)))
      (define-class (Back :v :k (:v -> :k)) (back (:v * :k -> Boolean)))
      (define-instance (ReadKey (coalton/seq:Seq (Tuple Integer Boolean)) (Tuple Integer Boolean))
        (define (read-key _ _) Unit))
      (define-instance (Next (Tuple Integer Boolean) (List String)) (define (next _ _) Unit))
      (define-instance (Back (List String) (coalton/seq:Seq (Tuple Integer Boolean)))
        (define (back vs ks) (and (== vs [\"ok\"]) (== ks [(Tuple 1 True)]))))
      (declare tag-with (:f :x * :x -> :f :x)) (define (tag-with xs _) xs)
      (declare follow ((ReadKey :k :w) (Next :w :v) (Back :v :k) => :k * :w * :v -> Boolean))
      (define (follow k w v) (read-key k w) (next w v) (back v k))
      (define (forward a b e w)
        (read-key (coalton/seq:singleton (Tuple a b)) (Tuple (the Integer 1) True))
        (next (Tuple (the Integer 1) True) (Cons e Nil))
        (follow (tag-with [(Tuple a b)] w) w [e]))")
    (let ((want (tc:parse-ty-scheme (parse-form "(Integer * Boolean * String * Tuple Integer Boolean -> Boolean)"
                                                #'parser:parse-qualified-type) entry:*global-environment*)))
      (is (tc:ty-scheme= want (tc:lookup-value-type entry:*global-environment* (intern "FORWARD")))))
    (is (codegen-test-eval "(noinline (forward 1 True \"ok\" (Tuple 0 False)))"))
    (is (not (codegen-test-eval "(forward 1 True \"no\" (Tuple 0 False))")))))

(deftest a-lookup-can-determine-an-association-literals-element ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Rel :k :v (:k -> :v)) (relate (:k * :v -> Unit)))
      (declare tie (:f :a * :a -> :f :a)) (define (tie c _) c)
      (define (build y k)
        (relate (Tuple [Unit] k) y)
        (relate (Tuple (coalton/seq:singleton Unit) k) True)
        (tie [\"k\" => True] y))")
    (let ((want (tc:parse-ty-scheme
                 (parse-form "((Rel (Tuple (coalton/seq:Seq Unit) :k) Boolean)
                               (FromItemizedAssociation (:f Boolean) String Boolean :s) => Boolean * :k -> :f Boolean)"
                             #'parser:parse-qualified-type) entry:*global-environment*)))
      (is (tc:ty-scheme= want (tc:lookup-value-type entry:*global-environment* (intern "BUILD")))))
    (codegen-test-compile
     "(define-struct (Slot :a) (item :a))
      (define-instance (FromItemizedAssociation (Slot Boolean) String Boolean Boolean)
        (define (begin-association-builder _ _) False)
        (define (adjoin-to-association-builder _ _ _ k b) (and (== k \"k\") b))
        (define (finalize-association-builder _ b) (Slot b)))
      (define-instance (Rel (Tuple (coalton/seq:Seq Unit) Char) Boolean) (define (relate _ _) Unit))")
    (is (codegen-test-eval "(.item (the (Slot Boolean) (noinline (build False #\\c))))"))))

(deftest repeated-bidirectional-calls-keep-the-same-collection-types ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Bi :k :v (:k -> :v) (:v -> :k)) (rel (:k * :v -> Boolean)))
      (define (twice a b) (rel [a] [b]) (rel [a] [b]) (rel (coalton/seq:singleton a) (Cons b Nil)))
      (declare supplied (Bi (coalton/seq:Seq :a) (List :b) => :a * :b -> Boolean))
      (define (supplied a b) (rel [a] [b]) (rel [a] [b]))")
    (let ((want (tc:parse-ty-scheme (parse-form "(Bi (coalton/seq:Seq :a) (List :b) => :a * :b -> Boolean)"
                                                #'parser:parse-qualified-type) entry:*global-environment*)))
      (dolist (name '("TWICE" "SUPPLIED"))
        (is (tc:ty-scheme= want (tc:lookup-value-type entry:*global-environment* (intern name))))))
    (codegen-test-compile
     "(define calls (coalton/cell:new (the Integer 0)))
      (define-instance (Bi (coalton/seq:Seq Integer) (List String))
        (define (rel ks vs) (coalton/cell:increment! calls) (and (== ks [7]) (== vs [\"ok\"]))))")
    (is (codegen-test-eval "(twice (the Integer 7) \"ok\")"))
    (is (= 3 (codegen-test-eval "(coalton/cell:read calls)")))
    (is (not (codegen-test-eval "(noinline (supplied (the Integer 7) \"no\"))")))
    (is (= 5 (codegen-test-eval "(coalton/cell:read calls)")))))

(deftest repeated-bidirectional-calls-can-have-joint-keys ()
  (check-coalton-types
   "(define-class (Joint :a :b :v (:a :b -> :v) (:v -> :a :b)) (rel (:a * :b * :v -> Boolean)))
    (define (repeated a b v)
      (rel [a] [b] [v]) (rel [a] [b] [v]) (rel [a] [b] [v])
      (rel (coalton/seq:singleton a) (coalton/seq:singleton b) (Cons v Nil)))"
   '("repeated" . "(Joint (coalton/seq:Seq :a) (coalton/seq:Seq :b) (List :v) => :a * :b * :v -> Boolean)")))

(deftest a-builder-key-with-conflicting-outputs-does-not-break-a-tie ()
  (check-coalton-types
   "(define-class (Rel :k :v (:k -> :v)) (rel (:k * :v -> Unit)))
    (define (choose a)
      (rel (coalton/seq:singleton a) (Cons a Nil))
      (rel (Tuple (coalton/seq:singleton a) (coalton/seq:singleton a)) (Cons a Nil))
      ((fn (z y x) (rel x (Some (Tuple y z))) (rel (Tuple y z) x)) [a] [a] [a]))"
   '("choose" . "((Rel (coalton/seq:Seq :a) (List :a))
                  (Rel (List :a) (Optional (Tuple (coalton/seq:Seq :a) (coalton/seq:Seq :a))))
                  (Rel (Tuple (coalton/seq:Seq :a) (coalton/seq:Seq :a)) (List :a)) => :a -> Unit)")))

(deftest a-longer-builder-key-can-determine-a-shorter-one ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (PairAt :p :q :z (:p :q -> :z) (:z -> :p :q)) (pair-at (:p * :q * :z -> Unit)))
      (define-class (Link :z :x (:z -> :x) (:x -> :z)) (link (:z * :x -> Unit)))
      (define-instance (Link (List :a) (List :a)) (define (link _ _) Unit))
      (define-instance (Link (coalton/seq:Seq :a) (coalton/seq:Seq :a)) (define (link _ _) Unit))
      (define-class (ReadAt :x :y (:x -> :y) (:y -> :x)) (read-at (:x * :y -> Boolean)))
      (define (read-through p q z x y)
        (pair-at (coalton/seq:singleton p) (coalton/seq:singleton q) (Cons z Nil))
        (read-at (coalton/seq:singleton x) (Cons y Nil))
        ((fn (xs ys ps qs zs) (pair-at ps qs zs) (link zs xs) (read-at xs ys)) [x] [y] [p] [q] [z]))")
    (let ((want (tc:parse-ty-scheme
                 (parse-form "((PairAt (coalton/seq:Seq :p) (coalton/seq:Seq :q) (List :z))
                               (ReadAt (coalton/seq:Seq :z) (List :y)) (ReadAt (List :z) (coalton/seq:Seq :y))
                               => :p * :q * :z * :z * :y -> Boolean)" #'parser:parse-qualified-type) entry:*global-environment*)))
      (is (tc:ty-scheme= want (tc:lookup-value-type entry:*global-environment* (intern "READ-THROUGH")))))
    (codegen-test-compile
     "(define-instance (PairAt (coalton/seq:Seq Integer) (coalton/seq:Seq Boolean) (List String)) (define (pair-at _ _ _) Unit))
      (define-instance (ReadAt (coalton/seq:Seq String) (List Char)) (define (read-at _ _) False))
      (define-instance (ReadAt (List String) (coalton/seq:Seq Char)) (define (read-at xs ys) (and (== xs [\"ok\"]) (== ys [#\\y]))))")
    (is (codegen-test-eval "(noinline (read-through (the Integer 1) True \"z\" \"ok\" #\\y))"))
    (is (not (codegen-test-eval "(read-through (the Integer 1) True \"z\" \"no\" #\\y)")))))

(deftest an-element-renaming-does-not-delay-a-builder-key ()
  (check-coalton-types
   "(declare tag-with (:f :a * :a -> :f :a)) (define (tag-with xs _) xs)
    (define-class (Select :n :t (:n -> :t)) (select (:n * :t -> Unit)))
    (define-class (Lookup :c :n (:c -> :n)) (lookup-at (:c * :n -> Unit)))
    (define (choose n t y)
      (select (coalton/seq:singleton n) True) (lookup-at (coalton/seq:singleton y) (Cons n Nil))
      ((fn (ls ns) (select ns t) (lookup-at ls ns)) (tag-with [y] t) [n]))"
   '("choose" . "((Select (coalton/seq:Seq :n) Boolean) (Select (List :n) :y)
                  (Lookup (coalton/seq:Seq :y) (List :n)) => :n * :y * :y -> Unit)")))

(deftest an-intermediate-literal-head-can-determine-an-association-element ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Rel :k :m (:k -> :m)) (relate (:k * :m -> Unit)))
      (define-class (Step :m :y (:m -> :y)) (step (:m * :y -> Unit)))
      (define-instance (Step (List Boolean) Boolean) (define (step _ _) Unit))
      (declare relay ((Rel :k :m) (Step :m :y) => :k * :m * :y -> Unit))
      (define (relay k m y) (relate k m) (step m y))
      (declare tie (:f :a * :a -> :f :a)) (define (tie c _) c)
      (define (build y k) (relay (Tuple [Unit] k) [True] y)
        (relate (Tuple (coalton/seq:singleton Unit) k) (Cons True Nil))
        (tie [\"k\" => True] y))")
    (let ((want (tc:parse-ty-scheme
                 (parse-form "((Rel (Tuple (coalton/seq:Seq Unit) :k) (List Boolean))
                               (FromItemizedAssociation (:f Boolean) String Boolean :s) => Boolean * :k -> :f Boolean)"
                             #'parser:parse-qualified-type) entry:*global-environment*)))
      (is (tc:ty-scheme= want (tc:lookup-value-type entry:*global-environment* (intern "BUILD")))))
    (codegen-test-compile
     "(define-struct (Slot :a) (item :a))
      (define-instance (FromItemizedAssociation (Slot Boolean) String Boolean Boolean)
        (define (begin-association-builder _ _) False)
        (define (adjoin-to-association-builder _ _ _ k b) (and (== k \"k\") b))
        (define (finalize-association-builder _ b) (Slot b)))
      (define-instance (Rel (Tuple (coalton/seq:Seq Unit) Char) (List Boolean)) (define (relate _ _) Unit))")
    (is (codegen-test-eval "(.item (the (Slot Boolean) (noinline (build False #\\r))))"))))

(deftest builder-outputs-can-agree-through-another-literals-element ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Bi :k :v (:k -> :v) (:v -> :k)) (rel (:k * :v -> Boolean)))
      (define-class (Sink :v :w (:v -> :w)) (sink (:v * :w -> Unit)))
      (declare tie (:f :e * :e -> :f :e)) (define (tie xs _) xs)
      (define (chained a b y z)
        (sink y (tie [a] z)) (rel [b] (Tuple [a] [a])) (rel [b] (Tuple (tie [z] y) [a]))
        (rel (Cons b Nil) (Tuple (coalton/seq:singleton a) (coalton/seq:singleton a))))")
    (let ((want (tc:parse-ty-scheme
                 (parse-form "((Sink :a (coalton/seq:Seq :a)) (Bi (List :b) (Tuple (coalton/seq:Seq :a) (coalton/seq:Seq :a)))
                               => :a * :b * :a * :a -> Boolean)" #'parser:parse-qualified-type) entry:*global-environment*)))
      (is (tc:ty-scheme= want (tc:lookup-value-type entry:*global-environment* (intern "CHAINED")))))
    (codegen-test-compile
     "(define calls (coalton/cell:new (the Integer 0)))
      (define-instance (Sink Integer (coalton/seq:Seq Integer)) (define (sink _ _) Unit))
      (define-instance (Bi (List String) (Tuple (coalton/seq:Seq Integer) (coalton/seq:Seq Integer)))
        (define (rel xs _) (coalton/cell:increment! calls) (== xs [\"ok\"])))")
    (is (codegen-test-eval "(noinline (chained (the Integer 1) \"ok\" 2 3))"))
    (is (= 3 (codegen-test-eval "(coalton/cell:read calls)")))))

(deftest a-pending-literal-can-complete-a-downstream-key ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Lookup :k :v (:k -> :v)) (lookup-at (:k * :v -> Unit)))
      (define-class (Joint :o :b :e (:o :b -> :e)) (joint (:o * :b * :e -> Unit)))
      (define-instance (Joint Boolean (coalton/seq:Seq Unit) Boolean) (define (joint _ _ _) Unit))
      (declare tie (:f :a * :a -> :f :a)) (define (tie c _) c)
      (declare last-of (Unit * Unit * :a -> :a)) (define (last-of _ _ x) x)
      (define (build o e k)
        (last-of (progn (lookup-at (Tuple [Unit] k) o) (lookup-at (Tuple (coalton/seq:singleton Unit) k) True))
                 (joint o [Unit] e) (tie [\"k\" => True] e)))")
    (let ((want (tc:parse-ty-scheme
                 (parse-form "((Lookup (Tuple (coalton/seq:Seq Unit) :k) Boolean)
                               (FromItemizedAssociation (:f Boolean) String Boolean :s)
                               => Boolean * Boolean * :k -> :f Boolean)" #'parser:parse-qualified-type) entry:*global-environment*)))
      (is (tc:ty-scheme= want (tc:lookup-value-type entry:*global-environment* (intern "BUILD")))))
    (codegen-test-compile
     "(define-struct (Slot :a) (item :a))
      (define-instance (FromItemizedAssociation (Slot Boolean) String Boolean Boolean)
        (define (begin-association-builder _ _) False)
        (define (adjoin-to-association-builder _ _ _ k b) (and (== k \"k\") b))
        (define (finalize-association-builder _ b) (Slot b)))
      (define-instance (Lookup (Tuple (coalton/seq:Seq Unit) Char) Boolean) (define (lookup-at _ _) Unit))")
    (is (codegen-test-eval "(.item (the (Slot Boolean) (noinline (build False False #\\a))))"))))

(deftest an-unchanged-component-can-complete-a-downstream-key ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (PairAt :p :q :z (:p :q -> :z) (:z -> :p :q)) (pair-at (:p * :q * :z -> Unit)))
      (define-class (Link :z :x (:z -> :x) (:x -> :z)) (link (:z * :x -> Unit)))
      (define-instance (Link (Tuple (List Unit) :a) (List :a)) (define (link _ _) Unit))
      (define-instance (Link (Tuple (coalton/seq:Seq Unit) :a) (coalton/seq:Seq :a)) (define (link _ _) Unit))
      (define-class (ReadAt :x :y (:x -> :y) (:y -> :x)) (read-at (:x * :y -> Boolean)))
      (define (read-through p q z x y)
        (pair-at (coalton/seq:singleton p) (coalton/seq:singleton q) (Tuple (Cons Unit Nil) z))
        (read-at (coalton/seq:singleton x) (Cons y Nil))
        ((fn (xs ys ps qs zs) (pair-at ps qs (Tuple zs z)) (link (Tuple zs z) xs) (read-at xs ys))
         [x] [y] [p] [q] [Unit]))")
    (let ((want (tc:parse-ty-scheme
                 (parse-form "((PairAt (coalton/seq:Seq :p) (coalton/seq:Seq :q) (Tuple (List Unit) :z))
                               (ReadAt (coalton/seq:Seq :z) (List :y)) (ReadAt (List :z) (coalton/seq:Seq :y))
                               => :p * :q * :z * :z * :y -> Boolean)" #'parser:parse-qualified-type) entry:*global-environment*)))
      (is (tc:ty-scheme= want (tc:lookup-value-type entry:*global-environment* (intern "READ-THROUGH")))))
    (codegen-test-compile
     "(define-instance (PairAt (coalton/seq:Seq Integer) (coalton/seq:Seq Boolean) (Tuple (List Unit) String))
        (define (pair-at _ _ _) Unit))
      (define-instance (ReadAt (coalton/seq:Seq String) (List Char)) (define (read-at _ _) False))
      (define-instance (ReadAt (List String) (coalton/seq:Seq Char))
        (define (read-at xs ys) (and (== xs [\"ok\"]) (== ys [#\\y]))))")
    (is (codegen-test-eval "(read-through (the Integer 1) True \"z\" \"ok\" #\\y)"))
    (is (not (codegen-test-eval "(noinline (read-through (the Integer 1) True \"ok\" \"z\" #\\y))")))))

(deftest a-literal-cannot-identify-two-separately-determined-elements ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (LeftAt :k :v (:k -> :v)) (left-at (:k * :v -> Unit)))
      (define-class (RightAt :k :v (:k -> :v)) (right-at (:k * :v -> Unit)))
      (declare tie (:f :a * :a -> :f :a)) (define (tie c _) c)
      (define (build y t k1 k2)
        (left-at (Tuple [Unit] k1) t) (left-at (Tuple (coalton/seq:singleton Unit) k1) True)
        (right-at (Tuple [Unit] k2) y) (right-at (Tuple (coalton/seq:singleton Unit) k2) \"ok\")
        (tie [y] t))")
    (let ((want (tc:parse-ty-scheme
                 (parse-form "((LeftAt (Tuple (coalton/seq:Seq Unit) :k1) Boolean) (RightAt (Tuple (coalton/seq:Seq Unit) :k2) String)
                               (FromItemizedCollection (:f Boolean) String :s) => String * Boolean * :k1 * :k2 -> :f Boolean)"
                             #'parser:parse-qualified-type) entry:*global-environment*)))
      (is (tc:ty-scheme= want (tc:lookup-value-type entry:*global-environment* (intern "BUILD")))))
    (codegen-test-compile
     "(define-struct (Seen :a) (value :a))
      (define-instance (FromItemizedCollection (Seen Boolean) String Boolean)
        (define (begin-collection-builder _ _) False)
        (define (adjoin-to-collection-builder _ _ _ s) (== s \"ok\"))
        (define (finalize-collection-builder _ b) (Seen b)))
      (define-instance (LeftAt (Tuple (coalton/seq:Seq Unit) Char) Boolean) (define (left-at _ _) Unit))
      (define-instance (RightAt (Tuple (coalton/seq:Seq Unit) Unit) String) (define (right-at _ _) Unit))")
    (is (codegen-test-eval "(.value (the (Seen Boolean) (noinline (build \"ok\" False #\\a Unit))))"))
    (is (not (codegen-test-eval "(.value (the (Seen Boolean) (build \"no\" True #\\a Unit)))")))))

(deftest a-default-must-satisfy-comparisons-from-different-classes-together ()
  (check-coalton-types
   "(define-class (Rel :k :v (:k -> :v)) (rel (:k * :v -> Unit)))
    (define-class (Other :k :v (:k -> :v)) (other-at (:k * :v -> Unit)))
    (define (choose a v)
      (rel (coalton/seq:singleton a) (Cons a Nil))
      (rel (Tuple (coalton/seq:singleton a) (coalton/seq:singleton a)) (Cons a Nil))
      ((fn (z y x) (other-at (coalton/seq:singleton a) (Some (Tuple y z)))
         (rel x v) (other-at x v) (rel (Tuple y z) x)) [a] [a] [a]))"
   '("choose" . "((Rel (coalton/seq:Seq :a) (List :a)) (Rel (Tuple (coalton/seq:Seq :a) (coalton/seq:Seq :a)) (List :a))
                  (Other (coalton/seq:Seq :a) (Optional (Tuple (coalton/seq:Seq :a) (coalton/seq:Seq :a))))
                  (Rel (List :a) :v) (Other (List :a) :v) => :a * :v -> Unit)")))

(deftest either-side-of-a-bidirectional-lookup-can-determine-a-literal ()
  (check-coalton-types
   "(define-class (ByPair :c :e (:c -> :e) (:e -> :c)) (by-pair (:c * :e -> Unit)))
    (define-instance (ByPair (List Unit) (Tuple String Boolean)) (define (by-pair _ _) Unit))
    (define-class (BySeq :c :e (:c -> :e) (:e -> :c)) (by-seq (:c * :e -> Unit)))
    (define-instance (BySeq (coalton/seq:Seq Unit) Boolean) (define (by-seq _ _) Unit))
    (declare tie (:f :a * :a -> :f :a)) (define (tie c _) c)
    (declare keep (Unit * :a -> :a)) (define (keep _ x) x)
    (define (from-pair e) (tie [\"k\" => True] e) (by-pair [Unit] e))
    (define (from-seq e) (keep (by-seq [Unit] e) (tie [\"k\" => True] e)))"
   '("from-pair" . "(Tuple String Boolean -> Unit)")
   '("from-seq" . "(FromItemizedAssociation (:f Boolean) String Boolean :s => Boolean -> :f Boolean)")))

(deftest element-producers-take-priority-inside-a-lookup-cycle ()
  (check-coalton-types
   "(define-class (LeftAt :k :v (:k -> :v) (:v -> :k)) (left-at (:k * :v -> Unit)))
    (define-class (RightAt :k :v (:k -> :v) (:v -> :k)) (right-at (:k * :v -> Unit)))
    (define-class (Peek :k :v (:k -> :v)) (peek (:k * :v -> Unit)))
    (declare tie (:f :a * :a -> :f :a)) (define (tie c _) c)
    (declare last-of (Unit * Unit * :a -> :a)) (define (last-of _ _ x) x)
    (define (build y t k1 k2 k3)
      (last-of (progn (left-at (Tuple [Unit] k1) t) (left-at (Tuple (coalton/seq:singleton Unit) k1) True))
               (progn (right-at (Tuple [Unit] k2) y) (right-at (Tuple (coalton/seq:singleton Unit) k2) \"ok\"))
               ((fn (c) (peek (Tuple c k3) y) (peek (Tuple (coalton/seq:singleton y) k3) \"ok\") c) (tie [y] t))))"
   '("build" . "((LeftAt (Tuple (coalton/seq:Seq Unit) :k1) Boolean) (RightAt (Tuple (coalton/seq:Seq Unit) :k2) String)
                 (FromItemizedCollection (:f Boolean) String :s) (Peek (Tuple (:f Boolean) :k3) String)
                 (Peek (Tuple (coalton/seq:Seq String) :k3) String) => String * Boolean * :k1 * :k2 * :k3 -> :f Boolean)")))

(deftest a-bystander-literal-does-not-determine-its-own-element ()
  (check-coalton-types
   "(define-class (Lookup :k :v (:k -> :v)) (lookup-at (:k * :v -> Unit)))
    (define-class (Joint :o :a :b (:o :a -> :b)) (joint (:o * :a * :b -> Unit)))
    (define-instance (Joint :o (Tuple String Boolean) (Tuple String Boolean)) (define (joint _ _ _) Unit))
    (define-class (Pick :e :d (:e -> :d)) (pick (:e * :d -> Unit)))
    (define-instance (Pick (Tuple String Boolean) (List Boolean)) (define (pick _ _) Unit))
    (define-class (UseIt :o :s (:o -> :s)) (use-it (:o * :s -> Unit)))
    (declare tie (:f :a * :a -> :f :a)) (define (tie c _) c)
    (declare keep (Unit * Unit * Unit * Unit * :a -> :a)) (define (keep _ _ _ _ x) x)
    (define (build o e k)
      ((fn (xs) (keep (progn (lookup-at (Tuple xs k) o) (lookup-at (Tuple (coalton/seq:singleton True) k) True))
                      (joint o e e) (pick e xs) (use-it o [e]) (tie [\"k\" => True] e))) [True]))"
   '("build" . "((Lookup (Tuple (List Boolean) :k) :o) (Lookup (Tuple (coalton/seq:Seq Boolean) :k) Boolean)
                 (UseIt :o (coalton/seq:Seq (Tuple String Boolean)))
                 => :o * Tuple String Boolean * :k -> coalton/seq:Seq (Tuple String Boolean))")))

(deftest a-literal-and-a-lookup-can-determine-separate-elements ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Look :k :v (:k -> :v)) (lookup-at (:k * :v -> Unit)))
      (declare tie (:f :a * :a -> :f :a)) (define (tie c _) c)
      (define (build v y k) (lookup-at (Tuple [Unit] k) v) (lookup-at (Tuple (coalton/seq:singleton Unit) k) True)
        (Tuple (tie [\"k\" => True] y) (tie [v] y)))
      (define (build-first v y k)
        ((fn (p _ _) p) (Tuple (tie [\"k\" => True] y) (tie [v] y))
         (lookup-at (Tuple [Unit] k) v) (lookup-at (Tuple (coalton/seq:singleton Unit) k) True)))")
    (let ((want (tc:parse-ty-scheme
                 (parse-form "((Look (Tuple (coalton/seq:Seq Unit) :k) Boolean)
                               (FromItemizedCollection (:f (Tuple String Boolean)) Boolean :s)
                               => Boolean * Tuple String Boolean * :k -> Tuple (coalton/seq:Seq (Tuple String Boolean)) (:f (Tuple String Boolean)))"
                             #'parser:parse-qualified-type) entry:*global-environment*)))
      (dolist (name '("BUILD" "BUILD-FIRST"))
        (is (tc:ty-scheme= want (tc:lookup-value-type entry:*global-environment* (intern name))))))
    (codegen-test-compile
     "(define-struct (Seen :a) (item :a))
      (define-instance (FromItemizedCollection (Seen (Tuple String Boolean)) Boolean Boolean)
        (define (begin-collection-builder _ _) False)
        (define (adjoin-to-collection-builder _ _ _ v) v)
        (define (finalize-collection-builder _ b) (Seen (Tuple \"seen\" b))))
      (define-instance (Look (Tuple (coalton/seq:Seq Unit) Unit) Boolean) (define (lookup-at _ _) Unit))
      (define (check v) (match (build v (Tuple \"x\" True) Unit)
        ((Tuple xs (Seen item)) (and (== xs [(Tuple \"k\" True)]) (== item (Tuple \"seen\" True))))))")
    (is (codegen-test-eval "(check True)"))
    (is (not (codegen-test-eval "(noinline (check False))")))))

(deftest an-instance-head-can-conflict-with-another-lookups-output ()
  (check-coalton-types
   "(define-class (Rel :k :v (:k -> :v)) (rel (:k * :v -> Unit)))
    (define-class (Other :k :v (:k -> :v)) (other-at (:k * :v -> Unit)))
    (define-instance (Rel (coalton/seq:Seq :a) (List :a)) (define (rel _ _) Unit))
    (define (choose a v)
      (rel (Tuple (coalton/seq:singleton a) (coalton/seq:singleton a)) (Cons a Nil))
      ((fn (z y x) (other-at (coalton/seq:singleton a) (Some (Tuple y z)))
                    (rel x v) (other-at x v) (rel (Tuple y z) x)) [a] [a] [a]))"
   '("choose" . "((Rel (Tuple (coalton/seq:Seq :a) (coalton/seq:Seq :a)) (List :a))
                  (Other (coalton/seq:Seq :a) (Optional (Tuple (coalton/seq:Seq :a) (coalton/seq:Seq :a))))
                  (Rel (List :a) :v) (Other (List :a) :v) => :a * :v -> Unit)")))

(deftest a-joint-builder-priority-outlives-the-last-field ()
  (check-coalton-types
   "(define-struct Tag (n Integer)) (define-class (Look :k :v (:k -> :v)) (lookup-at (:k * :v -> Unit)))
    (declare tie (:f :a * :a -> :f :a)) (define (tie c _) c)
    (define (build v y k)
      ((fn (p _ _ _) p) (Tuple (tie [\"k\" => True] y) (tie [v] y)) (.n v)
       (lookup-at (Tuple [Unit] k) v) (lookup-at (Tuple (coalton/seq:singleton Unit) k) (Tag 1))))"
   '("build" . "((Look (Tuple (coalton/seq:Seq Unit) :k) Tag) (FromItemizedCollection (:f (Tuple String Boolean)) Tag :s)
                 => Tag * Tuple String Boolean * :k -> Tuple (coalton/seq:Seq (Tuple String Boolean)) (:f (Tuple String Boolean)))")))

(deftest a-different-dictionary-tag-cannot-guard-a-builder-lookup ()
  (check-coalton-types
   "(define-class (Swap :k :v (:k -> :v)) (swap-at (:k * :v -> Unit)))
    (define-instance (Swap (coalton/seq:Seq :a) (List :a)) (define (swap-at _ _) Unit))
    (define-instance (Swap (List :a) (coalton/seq:Seq :a)) (define (swap-at _ _) Unit))
    (define-class (Pick :tag :k :v (:k -> :v)) (pick-at (:tag * :k * :v -> Unit)))
    (define-instance (Pick Unit (coalton/seq:Seq :a) (List :a)) (define (pick-at _ _ _) Unit))
    (define-instance (Pick Unit (List :a) Boolean) (define (pick-at _ _ _) Unit))
    (declare guarded (Pick String (coalton/seq:Seq :g) (List :g) => :g * :a -> Tuple (List :a) (coalton/seq:Seq :a)))
    (define (guarded _ a)
      (let ((f (fn (b) ((fn (y x) (swap-at x y) (swap-at y x) (pick-at Unit x True) (Tuple x y)) [b] [b]))))
        (f a)))"
   '("guarded" . "(Pick String (coalton/seq:Seq :g) (List :g) => :g * :a -> Tuple (List :a) (coalton/seq:Seq :a))")))

(deftest a-possible-outer-supplier-can-agree-on-an-element-shape ()
  (check-coalton-types
   "(define-struct (Bag :a) (items (List :a)))
    (define-class (BySeq :c :e (:c -> :e) (:e -> :c)) (by-seq (:c * :e -> Unit)))
    (define-instance (Eq :a => BySeq (coalton/seq:Seq :a) (Optional :a)) (define (by-seq _ _) Unit))
    (define-instance (FromItemizedAssociation (Bag (Optional :a)) String Boolean Unit)
      (define (begin-association-builder _ _) Unit) (define (adjoin-to-association-builder _ _ _ _ _) Unit)
      (define (finalize-association-builder _ _) (Bag Nil)))
    (declare tie (:f :a * :a -> :f :a)) (define (tie c _) c)
    (declare keep (Unit * :a -> :a)) (define (keep _ x) x)
    (declare guarded (BySeq (coalton/seq:Seq :b) (Optional :b) => :b -> Bag (Optional Unit)))
    (define (guarded _)
      (let ((from-seq (fn (u e) (keep (by-seq [u] e) (tie [\"k\" => True] e)))))
        (from-seq Unit (Some Unit))))"
   '("guarded" . "(BySeq (coalton/seq:Seq :b) (Optional :b) => :b -> Bag (Optional Unit))")))

(deftest a-possible-superclass-field-cannot-hide-a-joint-output-conflict ()
  (check-coalton-types
   "(define-class (Rel :k :v (:k -> :v)) (rel (:k * :v -> Unit)))
    (define-class (Other :k :v (:k -> :v)) (other-at (:k * :v -> Unit)))
    (define-class (Fwd :k :v (:k -> :v)) (fwd (:k * :v -> Unit)))
    (define-class (Rev :k :v (:k -> :v)) (rev-at (:k * :v -> Unit)))
    (define-instance (Rel (coalton/seq:Seq :a) (List :a)) (define (rel _ _) Unit))
    (define-instance (Rel (List :a) Integer) (define (rel _ _) Unit))
    (define-instance (Other (coalton/seq:Seq :a) (Optional :a)) (define (other-at _ _) Unit))
    (define-instance (Other (List :a) Integer) (define (other-at _ _) Unit))
    (define-instance (Fwd (coalton/seq:Seq :a) (List :a)) (define (fwd _ _) Unit))
    (define-instance (Fwd (List :a) (coalton/seq:Seq :a)) (define (fwd _ _) Unit))
    (define-instance (Rev (coalton/seq:Seq :a) (List :a)) (define (rev-at _ _) Unit))
    (define-instance (Rev (List :a) (coalton/seq:Seq :a)) (define (rev-at _ _) Unit))
    (define-class (Rel (coalton/seq:Seq :b) (List :b) => HasSeqRel :b))
    (declare guarded (HasSeqRel :b => :b -> Unit))
    (define (guarded _)
      (let ((choose (fn (a v) (fwd (coalton/seq:singleton a) (Cons a Nil)) (rev-at (coalton/seq:singleton a) (Cons a Nil))
                      ((fn (y x) (other-at (coalton/seq:singleton a) (Some a))
                                 (rel x v) (other-at x v) (fwd x y) (rev-at y x)) [a] [a]))))
        (choose True 42)))"
   '("guarded" . "(HasSeqRel :b => :b -> Unit)")))

(deftest a-builder-equation-can-restrict-a-component-inside-a-field ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct (Wrap :a) (item :a) (n Integer))
      (define-class (Look :k :v (:k -> :v)) (lookup-at (:k * :v -> Unit)))
      (declare tie (:f :a * :a -> :f :a)) (define (tie c _) c)
      (define (build v y k)
        ((fn (p _ _ _) p) (Tuple (tie [\"k\" => True] y) (tie [v] (Wrap y 0))) (.n v)
         (lookup-at (Tuple [Unit] k) v) (lookup-at (Tuple (coalton/seq:singleton Unit) k) (Wrap True 1))))")
    (let ((expected (tc:parse-ty-scheme
                     (parse-form "((Look (Tuple (coalton/seq:Seq Unit) :k) (Wrap Boolean))
                       (FromItemizedCollection (:f (Wrap (Tuple String Boolean))) (Wrap Boolean) :s) =>
                       Wrap Boolean * Tuple String Boolean * :k -> Tuple (coalton/seq:Seq (Tuple String Boolean)) (:f (Wrap (Tuple String Boolean))))"
                                 #'parser:parse-qualified-type) entry:*global-environment*)))
      (is (tc:ty-scheme= expected (tc:lookup-value-type entry:*global-environment* (intern "BUILD")))))
    (codegen-test-compile
     "(define-struct (Box :a) (value :a))
      (define-instance (FromItemizedCollection (Box (Wrap (Tuple String Boolean))) (Wrap Boolean) Boolean)
        (define (begin-collection-builder _ _) False) (define (adjoin-to-collection-builder _ _ _ w) (.item w))
        (define (finalize-collection-builder _ b) (Box (Wrap (Tuple \"seen\" b) 7))))
      (define-instance (Look (Tuple (coalton/seq:Seq Unit) Unit) (Wrap Boolean)) (define (lookup-at _ _) Unit))
      (define (check b) (match (build (Wrap b 1) (Tuple \"x\" False) Unit)
        ((Tuple xs (Box w)) (and (== xs [(Tuple \"k\" True)]) (== (.item w) (Tuple \"seen\" True))))))")
    (is (codegen-test-eval "(check True)"))
    (is (not (codegen-test-eval "(noinline (check False))")))))

(deftest rec-initializers-and-bodies-forward-unfinished-builder-choices ()
  (let ((body "((fn (p _ _ _) p) (Tuple (tie [\"k\" => True] y) (tie [v] y)) (.n v)
                (lookup-at (Tuple [Unit] k) v) (lookup-at (Tuple (coalton/seq:singleton Unit) k) (Tag 1)))")
        (signature "((Look (Tuple (coalton/seq:Seq Unit) :k) Tag) (FromItemizedCollection (:f (Tuple String Boolean)) Tag :s)
                     => Tag * Tuple String Boolean * :k -> Tuple (coalton/seq:Seq (Tuple String Boolean)) (:f (Tuple String Boolean)))"))
    (check-coalton-types
     (format nil "(define-struct Tag (n Integer)) (define-class (Look :k :v (:k -> :v)) (lookup-at (:k * :v -> Unit)))
                  (declare tie (:f :a * :a -> :f :a)) (define (tie c _) c)
                  (define (from-init v y k) (rec go ((r ~A)) r))
                  (define (from-body v y k) (rec go ((again True)) (if again (go False) ~A)))" body body)
     (cons "from-init" signature) (cons "from-body" signature))))

(deftest matching-a-builder-dictionary-cannot-specialize-its-caller ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Swap :k :v (:k -> :v)) (swap-at (:k * :v -> Unit)))
      (define-instance (Swap (coalton/seq:Seq :a) (List :a)) (define (swap-at _ _) Unit))
      (define-instance (Swap (List :a) (coalton/seq:Seq :a)) (define (swap-at _ _) Unit))
      (define-class (Pick :t1 :t2 :k :v (:t1 :k -> :v)) (pick-at (:t1 * :t2 * :k * :v -> Unit)))
      (define-instance (Pick Unit :t2 (coalton/seq:Seq :a) (List :a)) (define (pick-at _ _ _ _) Unit))
      (define-instance (Pick Unit :t2 (List :a) Boolean) (define (pick-at _ _ _ _) Unit))
      (declare guarded (Pick :t Unit (coalton/seq:Seq :g) Boolean => :t * :g * :a -> Tuple (List :a) (coalton/seq:Seq :a)))
      (define (guarded t _ a)
        (let ((f (fn (b) ((fn (y x) (swap-at x y) (swap-at y x) (pick-at Unit t x True) (Tuple x y)) [b] [b]))))
          (f a)))")
    (codegen-test-compile
     "(define-type Caller Caller)
      (define-instance (Pick Caller Unit (coalton/seq:Seq :g) Boolean) (define (pick-at _ _ _ _) Unit))")
    (is (codegen-test-eval "(== (noinline (guarded Caller True \"ok\")) (Tuple (Cons \"ok\" Nil) (coalton/seq:singleton \"ok\")))"))))

(deftest a-saved-arm-dictionary-cannot-specialize-a-reflected-caller ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (Same :a :b) (declare Refl (Same :a :a)) (declare Nope (Same :a :b)))
      (define-class (Swap :k :v (:k -> :v)) (swap-at (:k * :v -> Unit)))
      (define-instance (Swap (coalton/seq:Seq :a) (List :a)) (define (swap-at _ _) Unit))
      (define-instance (Swap (List :a) (coalton/seq:Seq :a)) (define (swap-at _ _) Unit))
      (define-class (Pick :p :k :v (:p :k -> :v)) (pick-at (:p * :k * :v -> Unit)))
      (define-instance (Pick (Tuple Unit :a) (coalton/seq:Seq :b) (List :b)) (define (pick-at _ _ _) Unit))
      (define-instance (Pick (Tuple Unit :a) (List :b) Boolean) (define (pick-at _ _ _) Unit))
      (define-class (Pick2 :k :v (:k -> :v)) (pick2 (:k * :v -> Unit)))
      (define-instance (Pick2 (Tuple :a (coalton/seq:Seq :b)) Unit) (define (pick2 _ _) Unit))
      (define-instance (Pick2 (Tuple :a (List :b)) :a) (define (pick2 _ _) Unit))
      (declare probe (Pick :m (coalton/seq:Seq :g) Boolean => Same :m (Tuple :t Unit) * :t * :g -> coalton/types:TypeScheme))
      (define (probe tag t _)
        (type-of (the (Tuple (List String) (coalton/seq:Seq String))
          (let ((f (fn (b) ((fn (y x) (swap-at x y) (swap-at y x)
                              (match tag ((Refl) (pick-at (Tuple Unit t) x True)) ((Nope) Unit))
                              (Tuple x y)) [b] [b]))))
            (f \"ok\")))))
      (declare wanted-only (Pick :m (coalton/seq:Seq :g) Boolean => Same :m (Tuple Unit :u) * :t * :g -> coalton/types:TypeScheme))
      (define (wanted-only tag t _)
        (type-of (the (Tuple (List String) (coalton/seq:Seq String))
          (let ((f (fn (b) ((fn (y x) (swap-at x y) (swap-at y x)
                              (match tag ((Refl) (pick-at (Tuple Unit t) x True)) ((Nope) Unit))
                              (Tuple x y)) [b] [b]))))
            (f \"ok\")))))
      (declare no-given (:t -> coalton/types:TypeScheme))
      (define (no-given t)
        (type-of (the (Tuple (List String) (coalton/seq:Seq String))
          (let ((f (fn (b) ((fn (y x) (swap-at x y) (swap-at y x) (pick2 (Tuple t x) t) (Tuple x y)) [b] [b]))))
            (f \"ok\")))))")
    (codegen-test-compile
     "(define-type Caller Caller)
      (define-instance (Pick (Tuple Caller Unit) (coalton/seq:Seq Boolean) Boolean) (define (pick-at _ _ _) Unit))
      (define-instance (Pick String (coalton/seq:Seq Boolean) Boolean) (define (pick-at _ _ _) Unit))
      (define-class (UseCaller :t) (use-caller (:t -> Tuple (List String) (coalton/seq:Seq String))))
      (define-instance (UseCaller :t)
        (define (use-caller t)
          (let ((f (fn (b) ((fn (y x) (swap-at x y) (swap-at y x) (pick2 (Tuple t x) t) (Tuple x y)) [b] [b]))))
            (f \"ok\"))))")
    (let ((expected (tc:parse-ty-scheme (parse-form "(Tuple (List String) (coalton/seq:Seq String))" #'parser:parse-qualified-type)
                                        entry:*global-environment*)))
      (is (tc:ty-scheme= expected (codegen-test-eval "(noinline (probe Refl Caller True))")))
      (is (tc:ty-scheme= expected (codegen-test-eval "(probe (the (Same String (Tuple Caller Unit)) Nope) Caller False)")))
      (is (tc:ty-scheme= expected (codegen-test-eval "(wanted-only (the (Same String (Tuple Unit Char)) Nope) Caller False)")))
      (is (tc:ty-scheme= expected (codegen-test-eval "(no-given Caller)")))
      (is (codegen-test-eval "(== (noinline (use-caller Caller)) (Tuple (Cons \"ok\" Nil) (coalton/seq:singleton \"ok\")))")))))

(deftest reflected-local-declarations-keep-their-own-caller-types ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (Same :a :b) (declare Refl (Same :a :a)) (declare Nope (Same :a :b)))
      (define-class (Pick :p :v (:p -> :v)) (pick-val (:p -> :v)))
      (define-instance (Pick (Tuple :a Unit) Boolean) (define (pick-val _) True))
      (define-class (UseV :v) (use-v (:v -> Boolean)))
      (define-instance (UseV Boolean) (define (use-v b) b))
      (define (inside)
        (type-of
          (let ((declare helper (Pick :m :g => Same :m (Tuple :t Unit) * :t * :u * :g -> Boolean))
                (helper (fn (tag _t u _g)
                          (let ((run (fn (x) (match tag ((Refl) (use-v (pick-val (Tuple x Unit)))) ((Nope) False)))))
                            (run u)))))
            helper)))")
    (let ((want (tc:parse-ty-scheme
                 (parse-form "(Pick :m :g => Same :m (Tuple :t Unit) * :t * :u * :g -> Boolean)" #'parser:parse-qualified-type)
                 entry:*global-environment*)))
      (is (tc:ty-scheme= want (codegen-test-eval "(inside)"))))))

(deftest builder-choices-retain-a-shared-function-interface ()
  (check-coalton-types
   "(define-type (Bag :a) Bag)
    (define-class (BySeq :c :e (:c -> :e) (:e -> :c)) (by-seq (:c * :e -> Unit)))
    (define-class (BySeq (coalton/seq:Seq :b) (:b -> :r) => Has :b))
    (define-instance (Eq :a => BySeq (coalton/seq:Seq :a) (:a -> Boolean)) (define (by-seq _ _) Unit))
    (define-instance (FromItemizedAssociation (Bag (:a -> Boolean)) String Boolean Unit)
      (define (begin-association-builder _ _) Unit) (define (adjoin-to-association-builder _ _ _ _ _) Unit)
      (define (finalize-association-builder _ _) Bag))
    (declare tie (:f :a * :a -> :f :a)) (define (tie c _) c)
    (declare guarded (Has :b => :b -> Bag (Unit -> Boolean)))
    (define (guarded _)
      (let ((f (fn (u e) (by-seq [u] e) (tie [\"k\" => True] e))))
        (f Unit (fn (_) True))))"
   '("guarded" . "(Has :b => :b -> Bag (Unit -> Boolean))")))

(deftest rec-defaulting-sees-all-initializers-the-body-and-enclosing-arguments ()
  (let ((pair "(Tuple (tie [\"k\" => True] y) (tie [v] y))")
        (lookups "(lookup-at (Tuple [Unit] k) v) (lookup-at (Tuple (coalton/seq:singleton Unit) k) (Tag 1))")
        (sig "((Look (Tuple (coalton/seq:Seq Unit) :k) Tag) (FromItemizedCollection (:f (Tuple String Boolean)) Tag :s)
               => Tag * Tuple String Boolean * :k -> Tuple (coalton/seq:Seq (Tuple String Boolean)) (:f (Tuple String Boolean)))"))
    (check-coalton-types
     (format nil "(define-struct Tag (n Integer)) (define-class (Look :k :v (:k -> :v)) (lookup-at (:k * :v -> Unit)))
                  (declare tie (:f :a * :a -> :f :a)) (define (tie c _) c)
                  (define (in-body v y k) (rec go ((r ~A)) ~A (.n v) r))
                  (define (in-sibling v y k)
                    (rec go ((r ((fn (p _ _ _) p) (tie [\"k\" => True] y) (.n v) ~A)) (xs (tie [v] y)))
                      (Tuple r xs)))
                  (define (in-argument v y k)
                    ((fn (out) (rec go ((_u ((fn (_ _ _ _) Unit) (if True out ~A) (.n v) ~A))) out))
                     (error \"not evaluated\")))" pair lookups lookups pair lookups)
     (cons "in-body" sig) (cons "in-sibling" sig) (cons "in-argument" sig))))

(deftest dependent-rec-initializers-respect-the-expected-loop-result ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Tag (n Integer)) (define-struct (Bag :a) (items (List :a)))
      (define-class (Look :k :v (:k -> :v)) (lookup-at (:k * :v -> Unit)))
      (declare tie (:f :a * :a -> :f :a)) (define (tie c _) c)
      (define-instance (FromItemizedAssociation (Bag (Tuple String Boolean)) String Boolean (List (Tuple String Boolean)))
        (define (begin-association-builder _ _) Nil)
        (define (adjoin-to-association-builder _ xs _ k b) (Cons (Tuple k b) xs))
        (define (finalize-association-builder _ xs) (Bag xs)))
      (define-instance (FromItemizedCollection (Bag (Tuple String Boolean)) Tag (List (Tuple String Boolean)))
        (define (begin-collection-builder _ _) Nil)
        (define (adjoin-to-collection-builder _ xs _ v) (Cons (Tuple \"tag\" (== (.n v) 7)) xs))
        (define (finalize-collection-builder _ xs) (Bag xs)))
      (define (build v y k)
        (the (Tuple (Bag (Tuple String Boolean)) (Bag (Tuple String Boolean)))
          (rec go ((step (the Integer 1))
                   (r ((fn (p _ _ _ _) p) (Tuple (tie [\"k\" => True] y) (tie [v] y)) step (.n v)
                       (lookup-at (Tuple [Unit] k) v) (lookup-at (Tuple (coalton/seq:singleton Unit) k) (Tag 1)))))
            r)))")
    (codegen-test-compile
     "(define-instance (Look (Tuple (coalton/seq:Seq Unit) Unit) Tag) (define (lookup-at _ _) Unit))
      (define (check n) (match (build (Tag n) (Tuple \"unused\" False) Unit)
        ((Tuple (Bag xs) (Bag ys)) (and (== xs [(Tuple \"k\" True)]) (== ys [(Tuple \"tag\" True)])))))")
    (is (codegen-test-eval "(check 7)"))
    (is (not (codegen-test-eval "(noinline (check 8))")))))

(deftest a-selected-prerequisite-keeps-a-literal-with-its-captured-key ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Key :k :v (:k -> :v)) (get-val (:k -> :v)))
      (define-instance (Key Unit (List Integer)) (define (get-val _) [17]))
      (define-class (Relay :k :v) (relay-val (:k -> :v)))
      (define-instance (Key :k :v => Relay :k :v) (define (relay-val k) (get-val k)))
      (define-class (Use :v) (use (:v -> Integer)))
      (define-instance (Use (List Integer)) (define (use xs) (fold + 0 xs)))
      (declare *read* (Unit -> Integer)) (define *read* (fn (_) 0))
      (define (local-choice k b)
        (let ((g (fn (_) (use (if b (relay-val k) [(the Integer 1)]))))) (the Unit k) (g Unit)))
      (define (declared-choice k b)
        (let ((declare g (Unit -> Integer)) (g (fn (_) (use (if b (relay-val k) [(the Integer 1)])))))
          (the Unit k) (g Unit)))
      (define (dynamic-choice k b)
        (dynamic-bind ((*read* (fn (_) (use (if b (relay-val k) [(the Integer 1)]))))) (the Unit k) (*read* Unit)))
      (define (plain k) (let ((g (fn (_) (use (relay-val k))))) (the Unit k) (g Unit)))")
    (dolist (name '("local-choice" "declared-choice" "dynamic-choice"))
      (is (= 17 (codegen-test-eval (format nil "(~A Unit True)" name))))
      (is (= 1 (codegen-test-eval (format nil "(noinline (~A Unit False))" name)))))
    (is (= 17 (codegen-test-eval "(plain Unit)")))))

(deftest a-compound-comparison-does-not-block-a-ready-key-cycle ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Row (px Integer)) (define-type KeyF KeyF)
      (define-class (Route :a :b (:a -> :b)) (route (:a * :b -> Unit)))
      (define-class (Cyc :a :b (:a -> :b)) (cyc (:a * :b -> Unit)))
      (define-class (Side :a :b (:a -> :b)) (side (:a * :b -> Unit)))
      (declare inspect-cycle ((Route Unit :j) (Route KeyF :i) (Route Char :q) (Route String :p)
                              => :j * :i * :q * :p -> coalton/types:TypeScheme))
      (define (inspect-cycle _j _i _q _p)
        (type-of (fn (k f e x y1 y2 y3)
          (route Unit k) (route KeyF f) (route #\\c e) (route \"\" x)
          (cyc k f) (cyc f e) (route e x) (cyc x k)
          (side k (Tuple f y1)) (side _j (Tuple _i False)) (cyc y1 f)
          (side f (Tuple k y2)) (side _i (Tuple _j Unit)) (cyc y2 k)
          (side (Tuple k x) (Tuple f y3)) (side (Tuple _j _p) (Tuple _i False)) (cyc y3 f)
          (route k e) (route _j True) (route True (Row 1)) (.px x))))")
    (let* ((qual (tc:parse-qualified-type-info
                  (parse-form "((Route Char Boolean) (Route String Row) (Route Boolean Row) (Route :j Boolean)
                                (Cyc :j :i) (Cyc :i Boolean) (Cyc Row :j) (Cyc Boolean :i) (Cyc Unit :j) (Cyc :y :i)
                                (Side :j (Tuple :i Boolean)) (Side :i (Tuple :j Unit))
                                (Side (Tuple :j Row) (Tuple :i :y)) (Side (Tuple :j :p) (Tuple :i Boolean))
                                => :j * :i * Boolean * Row * Boolean * Unit * :y -> Integer)" #'parser:parse-qualified-type)
                  entry:*global-environment* nil nil))
           (expected (tc:quantify (tc:type-variables qual) qual)))
      (codegen-test-compile "(define-instance (Route Unit Char) (define (route _ _) Unit))
                             (define-instance (Route KeyF Unit) (define (route _ _) Unit))
                             (define-instance (Route Char String) (define (route _ _) Unit))
                             (define-instance (Route String Integer) (define (route _ _) Unit))")
      (let ((got (codegen-test-eval "(inspect-cycle #\\j Unit \"q\" (the Integer 0))")))
        (is (tc:ty-scheme= expected got) "A partial key displaced an enabled comparison: ~A" got)))))

(deftest a-redundant-comparison-key-does-not-choose-an-extra-alias ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct (Box :a) (v :a))
      (define-class (Route :a :b (:a -> :b)) (route (:a * :b -> Unit)))")
    (dolist (case '(("probe" "") ("supplied" "(Route :j (Box :j))")))
      (codegen-test-compile
       (format nil "(declare ~A ((Route Unit :j) (Route String :p) ~A => :j * :p -> coalton/types:TypeScheme))
                    (define (~A _j _p) (type-of (fn (d x)
                      (route Unit d) (route \"\" x) (route d x) (route _j (Box d))
                      (route (Tuple d x) x) (route (Tuple _j _p) (Box d)) (.v x))))"
               (first case) (second case) (first case))))
    (codegen-test-compile "(define-instance (Route Unit Char) (define (route _ _) Unit))
                           (define-instance (Route Char (Box Char)) (define (route _ _) Unit))
                           (define-instance (Route String Integer) (define (route _ _) Unit))")
    ;; An unproved comparison exposes the box but cannot assign its field
    ;; to the protected caller type. A supplied dictionary can name it.
    (dolist (case '(("probe" ":v" "(Route :j (Box :v)) (Route :j (Box :j))")
                    ("supplied" ":j" "")))
      (destructuring-bind (name field extra) case
        (let* ((qual (tc:parse-qualified-type-info
                      (parse-form (format nil "((Route String (Box ~A)) ~A (Route (Tuple :j (Box ~A)) (Box ~A))
                                               (Route (Tuple :j :p) (Box :j)) => :j * Box ~A -> ~A)"
                                          field extra field field field field) #'parser:parse-qualified-type)
                      entry:*global-environment* nil nil))
               (got (codegen-test-eval (format nil "(~A #\\j (the Integer 2))" name))))
          (is (tc:ty-scheme= (tc:quantify (tc:type-variables qual) qual) got) "Wrong retained box field in ~A: ~A" name got))))))

(deftest unchanged-output-components-do-not-order-aliases ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Point (px Integer))
      (define-class (Route :a :b (:a -> :b)) (route (:a * :b -> Unit)))
      (define-class (Link :a :b (:a -> :b)) (link-at (:a * :b -> Unit)))
      (declare poly-consumer (forall (:d :u) (:d * :u -> ((forall (:q) (:q -> Tuple :d :u)) -> Unit))))
      (define (poly-consumer _ _) (fn (_) Unit))")
    (let ((cases '(("describe-links" "Tuple" "(Tuple :j ~A)")
                   ("describe-callbacks" "poly-consumer" "((forall (:q) (:q -> Tuple :j ~A)) -> Unit)"))))
      (loop :for (name make-type) :in cases :do
        (codegen-test-compile
         (format nil "(declare ~A ((Route :k :p) (Route Unit :j) => :k * :p * :j -> coalton/types:TypeScheme))
                      (define (~A _k _p _j) (type-of (fn (x d u) (route _k x) (route Unit d) (route d x) (route _j (Point 1))
                          (link-at x (~A d u)) (link-at _p (~A d True)) (.px x))))" name name make-type make-type)))
      (codegen-test-compile "(define-instance (Route Char String) (define (route _ _) Unit))
                             (define-instance (Route Unit Boolean) (define (route _ _) Unit))")
      (loop :for (name nil type) :in cases :do
        (let* ((expected (format nil "((Route :k Point) (Route :j Point) (Link Point ~A) (Link :p ~A) => Point * :j * :u -> Integer)"
                                 (format nil type ":u") (format nil type "Boolean")))
               (qual (tc:parse-qualified-type-info (parse-form expected #'parser:parse-qualified-type) entry:*global-environment* nil nil))
               (got (codegen-test-eval (format nil "(~A #\\a \"unrelated\" True)" name))))
          (is (tc:ty-scheme= (tc:quantify (tc:type-variables qual) qual) got) "Lost a component or a residual lookup: ~A" got))))))

(deftest enabled-comparisons-wait-for-upstream-keys ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Point (px Integer))
      (define-class (Alternate :a :b (:a -> :b)) (alternate-at (:a * :b -> Unit)))
      (define-class (Start :a :b (:a -> :b)) (start-at (:a * :b -> Unit)))
      (define-class (NextKey :a :b (:a -> :b)) (next-at (:a * :b -> Unit)))
      (define-class (Route :a :b (:a -> :b)) (route (:a * :b -> Unit)))
      (declare describe-path ((Start :u :i) (NextKey :i Char) (Alternate :v :j) (Route :k :p)
                               => :u * :i * :v * :j * :k * :p -> coalton/types:TypeScheme))
      (define (describe-path _u _i _v _j _k _p)
        (type-of (fn (a d e x w) (start-at _u a) (next-at a d) (alternate-at _v d)
                    (route _j w) (route d e) (route e x) (route #\\c True) (route True (Point 1)) (route _k x) (.px x))))")
    (let* ((qual (tc:parse-qualified-type-info
                  (parse-form "((Alternate :v Char) (Route :j :w) (Route Char Boolean) (Route Boolean Point) (Route :k Point)
                                => :i * Char * Boolean * Point * :w -> Integer)" #'parser:parse-qualified-type)
                  entry:*global-environment* nil nil))
           (expected (tc:quantify (tc:type-variables qual) qual)))
      (codegen-test-compile "(define-instance (Start Char Boolean) (define (start-at _ _) Unit))
                             (define-instance (NextKey Boolean Char) (define (next-at _ _) Unit))
                             (define-instance (Alternate Char String) (define (alternate-at _ _) Unit))
                             (define-instance (Route Unit String) (define (route _ _) Unit))")
      (let ((got (codegen-test-eval "(describe-path #\\u True #\\v \"j\" Unit \"p\")")))
        (is (tc:ty-scheme= expected got) "Reflected the downstream name too early: ~A" got)))))

(deftest supplied-fields-can-break-an-alias-cycle ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Point (px Integer))
      (define-class (FindKey :u :i (:u -> :i)) (find-at (:u * :i -> Unit)))
      (define-class (ReadKey :i :d (:i -> :d)) (read-at (:i * :d -> Unit)))
      (define-class (OtherKey :v :j (:v -> :j)) (other-at (:v * :j -> Unit)))
      (define-class (Noise :d :a (:d -> :a)) (noise (:d * :a -> Unit)))
      (declare supplied ((FindKey :u :i) (ReadKey :i Point) (OtherKey :v :j) => :u * :i * :v * :j -> coalton/types:TypeScheme))
      (define (supplied _u _i _v _j)
        (type-of (fn (a d) (find-at _u a) (read-at a d) (other-at _v d) (noise d a) (.px d))))")
    (let* ((qual (tc:parse-qualified-type-info
                  (parse-form "((OtherKey :v Point) (Noise Point :i) => :i * Point -> Integer)" #'parser:parse-qualified-type)
                  entry:*global-environment* nil nil))
           (expected (tc:quantify (tc:type-variables qual) qual)))
      (codegen-test-compile "(define-instance (FindKey Char Boolean) (define (find-at _ _) Unit))
                             (define-instance (ReadKey Boolean Point) (define (read-at _ _) Unit))
                             (define-instance (OtherKey Char String) (define (other-at _ _) Unit))")
      (let ((got (codegen-test-eval "(supplied #\\u True #\\v \"other\")")))
        (is (tc:ty-scheme= expected got) "Lost an unproved requirement: ~A" got)))))

(deftest builder-defaults-respect-dependencies-between-receivers ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct ARow (av Integer))
      (define-struct BRow (bv Integer))
      (define-class (ChooseRows :a :c (:a -> :c)) (select-rows (:a * :c -> :c)))
      (define-instance (ChooseRows ARow (List BRow)) (define (select-rows _ c) c))
      (declare fold-first (Foldable :t => :t :a * (:b * :a -> :b) * :b -> :b))
      (define (fold-first xs f init) (fold f init xs))
      (define (rows-first)
        (fold-first [(ARow 1)] (fn (n a) (+ n (fold-first (select-rows a [(BRow 5)])
                                                   (fn (m b) (+ m (.bv b))) (.av a)))) 0))
      (define (rows-last)
        (fold (fn (n a) (+ n (fold (fn (m b) (+ m (.bv b))) (.av a) (select-rows a [(BRow 5)])))) 0 [(ARow 1)]))")
    (is (= 6 (codegen-test-eval "(rows-first)")))
    (is (= 6 (codegen-test-eval "(noinline (rows-last))")))))

(deftest field-results-determine-nested-builder-representations ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Row (items (List Boolean)))
      (define (total b)
        (fold (fn (n row) (fold (fn (i x) (if x (+ i 1) i)) n (if b (.items row) [True True])))
              (the Integer 0) [(Row [True False])]))
      (declare run ((forall (:q) (:q -> Integer)) -> Integer))
      (define (run f) (f Unit))
      (define (by-rank b)
        (run (fn (_q)
               (fold (fn (n row) (fold (fn (i x) (if x (+ i 1) i)) n (if b [True True] (.items row))))
                     0 [(Row [True False])]))))")
    (is (= 1 (codegen-test-eval "(total True)")))
    (is (= 2 (codegen-test-eval "(total False)")))
    (is (= 2 (codegen-test-eval "(by-rank True)")))
    (is (= 1 (codegen-test-eval "(noinline (by-rank False))")))
    (let ((source (source:make-source-string
                   "(fold (fn (n row) (fold (fn (i x) (if x (+ i 1) i)) n (if False (.items row) [True True])))
                          (the Integer 0) [(Row Nil)])")))
      (with-open-stream (stream (source:source-stream source))
        (is (= 2 (eval (entry:expression-entry-point
                        (parser:with-reader-context stream (parser:read-expression stream source))))))))))

(deftest a-captured-key-keeps-its-builder-representation ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct (Wrap :a) (inner :a))
      (define-class (Pick :k :c (:k -> :c)) (pick (:k * :c -> :c)))
      (define-instance (Pick Char (coalton/vector:Vector (Wrap Integer))) (define (pick _ c) c))
      (define-instance (Pick Boolean (List (Wrap Integer))) (define (pick _ _) [(Wrap 17)]))")
    (dolist (entry '(("vector-total" "" "Char") ("list-total" "(declare n Integer)" "Boolean")))
      (destructuring-bind (name decl key-type) entry
        (codegen-test-compile
         (format nil "(define (~A key)
                        (let (~A (n (fold (fn (acc w) (+ acc (.inner w))) 0 (pick key [(Wrap 1) (Wrap 2)]))))
                          (Tuple n (the ~A key))))" name decl key-type))))
    (is (codegen-test-eval "(== (Tuple 3 #\\c) (vector-total #\\c))"))
    (is (codegen-test-eval "(== (Tuple 17 True) (noinline (list-total True)))"))
    (codegen-test-compile
     "(declare generic-total (forall (:k :f :s)
        ((Pick :k (:f (Wrap Integer))) (Foldable :f) (FromItemizedCollection (:f (Wrap Integer)) (Wrap Integer) :s)
         => :k -> Integer)))
      (define (generic-total k) (fold (fn (n w) (+ n (.inner w))) 0 (pick k [(Wrap (the Integer 3))])))")
    (is (= 3 (codegen-test-eval "(generic-total #\\c)")))
    (is (= 17 (codegen-test-eval "(noinline (generic-total True))")))))

(deftest local-builder-defaults-can-settle-pending-fields ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct (Wrapper :a) (inner :a))
      (define-class (Next :a :b (:a -> :b)) (next-val (:a -> :b)))
      (define-instance (Next (List :x) Integer) (define (next-val _) 42))
      (define-class (Sink :b) (sink (:b -> Integer))) (define-instance (Sink Integer) (define (sink x) x))
      (declare run-cb ((forall (:q) (:q -> Integer)) -> Integer)) (define (run-cb f) (f True))")
    (let ((fold "(coalton/classes:fold (fn (acc w) (+ acc (sink (next-val (.inner w))))) 0 [(Wrapper (Cons q Nil))])"))
      (dolist (entry '(("implicit" "") ("explicit" "(declare n Integer)")))
        (codegen-test-compile
         (format nil "(define (~A) (run-cb (fn (q) (let (~A (n ~A)) n))))" (first entry) (second entry) fold))
        (is (= 42 (codegen-test-eval (format nil "(~A)" (first entry)))))))))

(deftest supplied-output-aliases-wait-for-independent-wanteds ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Point (px Integer))
      (define-type (Tag :a) (declare I (Tag Integer)) (declare O (Tag :a)))
      (define-class (Route :a :b (:a -> :b)) (route (:a * :b -> Unit)))")
    (let* ((qual (tc:parse-qualified-type-info
                  (parse-form "((Route :k Point) (Route Boolean Point) => Point * Boolean -> Integer)"
                              #'parser:parse-qualified-type) entry:*global-environment* nil nil))
           (expected (tc:quantify (tc:type-variables qual) qual)))
      (codegen-test-compile
       "(declare multi-hop ((Route :k :p) (Route Unit Boolean) => :k * :p -> coalton/types:TypeScheme))
        (define (multi-hop _k _p)
          (type-of (fn (x d) (route _k x) (route Unit d) (route d x) (route True (Point 1)) (.px x))))
        (declare by-arm ((Route :k :p) (Route Unit Boolean) => Tag :a * :k * :p -> coalton/types:TypeScheme))
        (define (by-arm _tag _k _p)
          (type-of (fn (x d)
            (let ((u (route _k x))) u) (route Unit d)
            (match _tag ((I) (progn (route d x) (route True (Point 1)))) ((O) Unit))
            (.px x))))
        (declare named-key ((Route :k :p) (Route Unit :j) => :k * :p * :j -> coalton/types:TypeScheme))
        (define (named-key _k _p _j)
          (type-of (fn (x d) (route _k x) (route Unit d) (route d x) (route _j (Point 1)) (.px x))))
        (declare alias-only (Route :k :p => :k * :p -> coalton/types:TypeScheme))
        (define (alias-only _k _p) (type-of (fn (x) (route _k x) x)))")
      (codegen-test-compile
       "(define-instance (Route Char String) (define (route _ _) Unit))
        (define-instance (Route Unit Boolean) (define (route _ _) Unit))")
      (dolist (call '("(multi-hop #\\a \"p\")" "(by-arm I #\\a \"p\")"))
        (let ((got (codegen-test-eval call)))
          (is (tc:ty-scheme= expected got) "Expected the independent Point receiver in ~A: ~A" call got)))
      (let* ((qual (tc:parse-qualified-type-info
                    (parse-form "((Route :k Point) (Route :j Point) => Point * :j -> Integer)" #'parser:parse-qualified-type)
                    entry:*global-environment* nil nil))
             (got (codegen-test-eval "(named-key #\\a \"p\" True)")))
        (is (tc:ty-scheme= (tc:quantify (tc:type-variables qual) qual) got) "The key alias should expose Point: ~A" got))
      (is (tc:ty-scheme= (tc:parse-ty-scheme (parse-form "(:p -> :p)" #'parser:parse-qualified-type) entry:*global-environment*)
                         (codegen-test-eval "(alias-only #\\a \"p\")"))))))

(deftest declared-fields-agree-with-enclosing-dictionaries ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Point (px Integer))
      (define-class (Key :q :p (:q -> :p)))
      (define-class (GetR :h :r (:h -> :r)) (get-r (:h -> :r)))
      (define-class ((Key :q :h) (GetR :h Point) => Hide :q))
      (define-class (Ident :a :j (:a -> :j)))
      (define-type (Link :a :b) (declare Same (Link :i :i)) (declare Apart (Link :a :b)))
      (declare accept-hide (forall (:q) (:q * (forall (:u) (Hide :q => :q * :u -> Integer)) -> Integer)))
      (define (accept-hide _ _) 5)")
    (dolist (body '(("callback" "(accept-hide q (fn (_q _u) (.px (get-r p))))")
                    ("local" "(let ((declare inner (forall (:u) (Hide :q => :q * :u -> Integer)))
                                    (inner (fn (_q _u) (let ((x (.px (get-r p)))) x))))
                                (accept-hide q inner))")))
      (codegen-test-compile (format nil "(declare ~A (forall (:q :p) (Key :q :p => :q * :p -> Integer)))
                                         (define (~A q p) ~A)" (first body) (first body) (second body))))
    (signals tc:tc-error (codegen-test-inspect
                          "(declare missing (:q * :p -> Integer))
                           (define (missing q p) (accept-hide q (fn (_q _u) (.px (get-r p)))))"))
    (flet ((crossed (name pattern)
             (format nil "(declare ~A ((Ident :a :j) (Ident :b :k) (Key :j :p) => Link :a :b * :k * :p -> Integer))
                          (define (~A proof k p)
                            (match proof (~A (accept-hide k (fn (_k _u) (.px (get-r p))))) (_ 0)))" name name pattern)))
      (codegen-test-compile (crossed "by-pattern" "(Same)"))
      (signals tc:tc-error (codegen-test-inspect (crossed "not-equal" "(Apart)"))))
    (codegen-test-compile "(define-instance (Ident Char Char)) (define-instance (Key Char Boolean))")
    (is (= 5 (codegen-test-eval "(callback #\\a True)")))
    (is (= 5 (codegen-test-eval "(noinline (local #\\a False))")))
    (is (= 5 (codegen-test-eval "(by-pattern (the (Link Char Char) Same) #\\a True)")))))

(deftest scoped-fundeps-do-not-depend-on-occurrence-order ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Point (px Integer)) (define-type (Wrap :a) (Wrap :a))
      (define-class (Keyed :k :v (:k -> :v)) (get-val (:k -> :v)))
      (define-class (Sup :k :v (:k -> :v)) (supply (:k -> :v)))
      (define-instance (Sup Boolean Point) (define (supply _) (Point 1)))")
    (let* ((qual (tc:parse-qualified-type-info
                  (parse-form "((Keyed :k :p) (Keyed :k Point) => :k * Point -> Integer)" #'parser:parse-qualified-type)
                  entry:*global-environment* nil nil))
           (expected (tc:quantify (tc:type-variables qual) qual))
           (i 0))
      (alexandria:map-permutations
       (lambda (uses)
         (let ((name (format nil "field~D" (incf i))))
           (codegen-test-compile (format nil "(declare ~A (:p -> coalton/types:TypeScheme))
                                 (define (~A _p) (type-of (fn (k x) ~{~A ~} (.px x))))" name name uses))
           (let ((got (codegen-test-eval (format nil "(~A True)" name))))
             (is (tc:ty-scheme= expected got) "Order ~S gave ~A" uses got))))
       '("(if True (get-val k) _p)" "(if True (get-val k) x)" "(the Point (get-val k))")))
    (dolist (entry '(("late" "(let ((f (fn (k x) (if True (get-val k) x) (if True (get-val k) _p)
                                      (the Integer (get-val k)) x))) (f True (the Integer 0)))"
                      "((Keyed Boolean :p) (Keyed Boolean Integer) => Integer)")
                     ("wrapped" "(let ((f (fn (k x) (if True (get-val k) x) (if True (get-val k) (Wrap _p)) x)))
                                   (f True (Wrap (Point 1))))"
                      "((Keyed Boolean (Wrap :p)) (Keyed Boolean (Wrap Point)) => Wrap Point)")
                     ("sibling" "(fn (x) (if True (get-val True) x) (if True (get-val True) _p)
                                    (if True (supply True) x) (.px x))"
                      "((Keyed Boolean :p) (Keyed Boolean Point) => Point -> Integer)")))
      (destructuring-bind (name body signature) entry
        (codegen-test-compile (format nil "(declare ~A (:p -> coalton/types:TypeScheme)) (define (~A _p) (type-of ~A))"
                                      name name body))
        (let* ((qual (tc:parse-qualified-type-info (parse-form signature #'parser:parse-qualified-type)
                                                   entry:*global-environment* nil nil))
               (got (codegen-test-eval (format nil "(~A \"opaque\")" name))))
          (is (tc:ty-scheme= (tc:quantify (tc:type-variables qual) qual) got) "Reflected ~A as ~A" name got))))))

(deftest protected-result-trials-respect-value-arity ()
  (with-codegen-test-environment
    (codegen-test-compile "(define-class (Two :k :a :b (:k -> :a :b)) (use-two (:k * :a * :b -> Unit)))")
    (let ((given "(use-two Unit _f _f)")
          (other "(use-two Unit (fn () x) (fn () (values)))"))
      (dolist (uses (list (list given other) (list other given)))
        (handler-case
            (progn (codegen-test-inspect
                    (format nil "(declare bad (forall ((:r Values)) ((Void -> :r) -> coalton/types:TypeScheme)))
                                 (define (bad _f) (type-of (fn (x) ~{~A~^ ~})))" uses))
                   (is nil "Accepted one value and zero values for the same result in ~S" uses))
          (tc:tc-error (e) (is (string= "Context conflicts with functional dependencies" (source:message e)))))))))

(deftest supplied-fundeps-improve-independent-output-components ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Point (px Integer))
      (define-class (Keyed :k :v (:k -> :v)) (get-val (:k -> :v)))
      (declare given-field (Keyed :k (Tuple Integer Point) => :k * :p -> coalton/types:TypeScheme))
      (define (given-field _k _p) (type-of (fn (x) (if True (get-val _k) (Tuple _p x)) (.px x))))")
    (let* ((qual (tc:parse-qualified-type-info
                  (parse-form "(Keyed :k (Tuple :p Point) => Point -> Integer)" #'parser:parse-qualified-type)
                  entry:*global-environment* nil nil))
           (want (tc:quantify (tc:type-variables qual) qual)))
      (codegen-test-compile "(define-instance (Keyed Boolean (Tuple Integer Point))
                               (define (get-val _) (Tuple 0 (Point 1))))")
      (let ((got (codegen-test-eval "(given-field True \"p\")")))
        (is (tc:ty-scheme= want got) "Lost the independent field or specialized the caller: ~A" got)))))

(deftest indexed-accessors-can-wait-without-an-enclosing-dictionary ()
  (with-codegen-test-environment
    (codegen-test-compile "(define-type (Tag :a) (declare I (Tag Integer)) (declare O (Tag :a)))
                           (define-struct Point (px Integer))")
    (dolist (entry '(("block" "(let ((v (.px p))) v)") ("sequential" "(let* ((v (.px p))) v)")
                     ("declared" "(let ((declare v Integer) (v (.px p))) v)")
                     ("loop-init" "(rec again ((v (.px p))) v)") ("loop-body" "(rec again ((v p)) (.px v))")
                     ("declared-init" "(rec again ((declare v Integer) (v (.px p))) v)")
                     ("dependent" "(rec again ((v (.px p)) (w v)) w)")))
      (destructuring-bind (name body) entry
        (codegen-test-compile (format nil "(declare ~A (Tag :a -> Integer))
                               (define (~A tag) ((fn (p) (match tag ((I) ~A) ((O) 0))) (Point 5)))" name name body))
        (is (= 5 (codegen-test-eval (format nil "(~A I)" name))))
        (is (= 0 (codegen-test-eval (format nil "(noinline (~A O))" name))))))
    (handler-case
        (progn (codegen-test-inspect
                "(declare bad (Tag :a -> Integer))
                 (define (bad tag) (match tag ((I) (rec again ((f (fn (u) (.px u)))) (f (Point 5)))) ((O) 0)))")
               (is nil "A parameter introduced by the initializer is not a captured receiver"))
      (tc:tc-error (e) (is (string= "Ambiguous accessor" (source:message e)))))))

(deftest evidence-free-handler-patterns-do-not-freeze-inputs ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Conv :a :b (:a -> :b)))
      (define-struct Point (px Integer))
      (define-instance (Conv Integer Point))
      (declare same-conv (Conv :a :b => :a * :b -> Unit)) (define (same-conv _ _) Unit)
      (define-type Marker (declare Mark Marker) (declare Hidden (:h -> Marker)))
      (define-exception Notice (Notified Marker))
      (define-resumption (Retry Marker))")
    (let ((expected (tc:parse-ty-scheme (parse-form "(Point -> Integer)" #'parser:parse-qualified-type) entry:*global-environment*)))
      (dolist (handler '(("catch" "Notified") ("resumable" "Retry")))
        (destructuring-bind (op ctor) handler
          (let ((got (codegen-test-eval
                      (format nil "(type-of (fn (p) (~A 0 ((~A (Hidden _)) 0)
                                      ((~A (Mark)) (let ((v (progn (same-conv (the Integer 1) p) (.px p)))) v)))))" op ctor ctor))))
            (is (tc:ty-scheme= expected got) "Evidence in another handler froze p: ~A" got)))))))

(deftest an-unrelated-dictionary-does-not-block-an-indexed-initializer ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (Tag :a) (declare I (Tag Integer)) (declare O (Tag :a)))
      (define-struct Point (px Integer))
      (define-struct Box (pt Point))
      (define-class (Conv :a :b (:a -> :b)))
      (define-instance (Conv Integer Box))
      (declare same-conv (Conv :a :b => :a * :b -> Unit)) (define (same-conv _ _) Unit)")
    (flet ((program (name body)
             (format nil "(declare ~A (Eq :x => Tag :a * :x -> Integer))
                          (define (~A tag _x) ((fn (p) (match tag ((I) ~A) ((O) 0))) (Box (Point 5))))"
                     name name body)))
      (dolist (entry '(("coord" "") ("declared" "(declare v Integer)")))
        (codegen-test-compile
         (program (first entry) (format nil "(let (~A (v (progn (same-conv (the Integer 1) p) (.px (.pt p))))) v)"
                                        (second entry))))
        (is (= 5 (codegen-test-eval (format nil "(~A I True)" (first entry)))))
        (is (= 0 (codegen-test-eval (format nil "(noinline (~A O True))" (first entry))))))
      (signals tc:tc-error (codegen-test-inspect (program "bad" "(let ((v (.px (.pt p)))) (the String v) (the Integer v))")))
      (handler-case
          (progn (codegen-test-inspect (program "bad" "(let ((f (fn (u) (.px u)))) (f (Point 1)))"))
                 (is nil "Generalized a field on an unknown local receiver"))
        (tc:tc-error (e) (is (string= "Ambiguous accessor" (source:message e))))))))

(deftest a-refined-index-is-not-a-caller-substitution ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (Base :i) Base)
      (define-type (Tag :i :a :p) (declare P (Tag (Tuple :a :p) Boolean :p)) (declare O (Tag :i :a :p)))
      (declare attach (Base :i * :a * :p -> Tag :i :a :p)) (define (attach _ _ _) (error \"unused\"))
      (define-class (Step :a :p (:a -> :p)) (step (:a * :p -> Unit)))
      (define-class (ReadKey :p :r (:p -> :r)) (read-key (:p -> :r)))")
    (let ((expected (tc:parse-ty-scheme (parse-form "(Step Boolean Boolean => Integer)" #'parser:parse-qualified-type)
                                        entry:*global-environment*)))
      (codegen-test-compile
       "(define-instance (Step Boolean Integer) (define (step _ _) Unit))
        (define-instance (ReadKey Integer String) (define (read-key _) \"unused\"))
        (define-instance (ReadKey Boolean Integer) (define (read-key _) 99))
        (declare late (Base :i * :a -> coalton/types:TypeScheme))
        (define (late _base _a)
          (type-of (let ((f (fn (q) (match (attach _base _a q)
                                      ((P) (progn (step _a q) (read-key q))) ((O) (read-key q)))))) (f True))))")
      (let ((got (codegen-test-eval "(late (the (Base String) Base) False)")))
        (is (tc:ty-scheme= expected got) "The index mentions q only inside P; got ~A" got)))))

(deftest reflected-suppliers-follow-intermediate-outputs ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (Wrap :k) (Wrap :k)) (define-type (Mid :m) (Mid :m))
      (define-type (Tag :i :j :k :m) (declare AtWrap (Tag (Wrap :k) (Mid :m) :k :m)))
      (define-class (Step1 :k :m (:k -> :m)) (step1 (:k -> :m)))
      (define-class (Pick2 :m :v (:m -> :v)))
      (define-class (Pick2 :m :v => Step2 :m :v (:m -> :v)) (step2 (:m -> :v)))
      (define-instance (Pick2 (Mid :m) :v => Step2 (Mid :m) :v) (define (step2 _) (error \"unevaluated\")))")
    (let ((expected (tc:parse-ty-scheme
                     (parse-form "((Step1 (Wrap :x) :m) (Step2 (Mid :m) :r) => :x -> Tuple :r :v)"
                                 #'parser:parse-qualified-type) entry:*global-environment*)))
      (codegen-test-compile
       "(define-instance (Step1 (Wrap :k) Integer) (define (step1 _) 0))
        (define-instance (Pick2 (Mid :m) String))
        (declare inside ((Step1 :i :m) (Pick2 :j :v) => Tag :i :j :k :m * :v -> coalton/types:TypeScheme))
        (define (inside _tag _v)
          (match _tag ((AtWrap) (type-of (fn (x) (Tuple (step2 (Mid (step1 (Wrap x)))) _v))))))
        (declare outside ((Step1 :i :m) (Pick2 :j :v) => Tag :i :j :k :m * :v -> coalton/types:TypeScheme))
        (define (outside _tag _v)
          (type-of (fn (x) (match _tag ((AtWrap) (Tuple (step2 (Mid (step1 (Wrap x)))) _v))))))
        (declare nested ((Step1 :i :m) (Pick2 :j :v) => Tag :i :j :k :m * :v -> coalton/types:TypeScheme))
        (define (nested _tag _v)
          (type-of (fn (x) (match _tag
            ((AtWrap) (Tuple (step2 (Mid (match _tag ((AtWrap) (step1 (Wrap x)))))) _v))))))
        (declare fixed ((Step1 :i :m) (Pick2 :j :v) => Tag :i :j :k Integer * :m * :v -> coalton/types:TypeScheme))
        (define (fixed _tag _m _v)
          (type-of (fn (x)
            (let (Tuple i r) = (match _tag ((AtWrap) (let m = (step1 (Wrap x))) (Tuple m (step2 (Mid m))))))
            (the Integer i) (Tuple r _v))))")
      (dolist (name '("inside" "outside" "nested"))
        (let ((got (codegen-test-eval (format nil "(~A (the (Tag (Wrap Integer) (Mid Integer) Integer Integer) AtWrap) \"v\")" name))))
          (is (tc:ty-scheme= expected got) "Lost the second possible supplier in ~A: ~A" name got)))
      (let ((got (codegen-test-eval "(fixed (the (Tag (Wrap Integer) (Mid Integer) Integer Integer) AtWrap) (the Integer 1) \"v\")"))
            (expected (tc:parse-ty-scheme (parse-form "(:x -> Tuple String :v)" #'parser:parse-qualified-type)
                                          entry:*global-environment*)))
        (is (tc:ty-scheme= expected got) "A fixed intermediate no longer depends on x: ~A" got)))))

(deftest local-instantiations-do-not-share-private-superclass-types ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Pick :k :v (:k -> :v))) (define-class (Use :v :r (:v -> :r)))
      (define-class ((Pick :k :v) (Use :v :r) => Bundle :k :r (:k -> :r)) (bundle (:k -> :r)))
      (define-type (Tag :a) (declare I (Tag Integer)) (declare O (Tag :a)))
      (define-instance (Pick Integer String)) (define-instance (Use String Boolean))
      (define-instance (Pick Boolean Integer)) (define-instance (Use Integer Char))")
    (codegen-test-compile
     "(declare describe (Tag :a -> coalton/types:TypeScheme))
      (define (describe _tag)
        (type-of
          (let ((f (fn (k) (fn (r)
                     (let ((declare u Unit) (u (match _tag ((I) (progn (if True r (bundle k)) Unit)) ((O) Unit))))
                       r)))))
            (the (forall (:s) (Eq :s => :s -> Tuple (Boolean -> Boolean) (Char -> Char)))
                 (fn (_s) (Tuple (f (the Integer 1)) (f True)))))))")
    (let* ((qual (tc:parse-qualified-type-info
                  (parse-form "((Eq :s) (Bundle Integer Boolean) (Bundle Boolean Char)
                                => :s -> Tuple (Boolean -> Boolean) (Char -> Char))" #'parser:parse-qualified-type)
                  entry:*global-environment* nil nil))
           (got (codegen-test-eval "(describe I)")))
      (is (tc:ty-scheme= (tc:quantify (tc:type-variables qual) qual) got) "Reflected independent calls as ~A" got))))

(deftest reflected-accessors-use-the-common-output-constructor ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct (Box :a) (amount Integer) (payload :a))
      (define-type (Wrap :k) (Wrap :k))
      (define-type (Tag :i :k) (declare AtWrap (Tag (Wrap :k) :k)))
      (define-class (Pick :k :v (:k -> :v)))
      (define-class (Fetch :k :v (:k -> :v)) (fetch (:k -> :v)))
      (define-instance (Pick :k :v => Fetch (Wrap :k) :v) (define (fetch _) (error \"unevaluated\")))")
    (let ((expected (tc:parse-ty-scheme
                     (parse-form "(Fetch (Wrap (Wrap :k)) (Box :a) => :k -> Tuple Integer :a)"
                                 #'parser:parse-qualified-type)
                     entry:*global-environment*)))
      (codegen-test-compile
       "(define-instance (Pick (Wrap :k) (Box Boolean)))
        (declare describe (Pick :i (Box :a) => Tag :i :k * :a -> coalton/types:TypeScheme))
        (define (describe _tag _a)
          (match _tag ((AtWrap) (type-of (fn (x) (let b = (fetch (Wrap (Wrap x))))
                                                 (Tuple (.amount b) (.payload b)))))))")
      (let ((got (codegen-test-eval "(describe (the (Tag (Wrap Integer) Integer) AtWrap) False)")))
        (is (tc:ty-scheme= expected got) "Reflected the two fields as ~A, expected ~A" got expected)))))

(deftest missing-pattern-prerequisite-reports-the-constrained-use ()
  (with-codegen-test-environment
    (codegen-test-inspect
     "(define-class (Convert :a :b (:a -> :b)) (convert-value (:a -> :b)))
      (define-class (Conv :a :e :b (:a -> :b)) (conv (:a * :e -> :b)))
      (define-instance (Convert :a :b => Conv :a :e :b) (define (conv a _) (convert-value a)))
      (define-type Box (declare MkBox (:e -> Box)))")
    (handler-case
        (progn
          (codegen-test-inspect
           "(declare f (Box -> Integer))
            (define (f bx) (match bx ((MkBox e) (conv (the Integer 1) e))))")
          (is nil "Accepted an unavailable Convert dictionary"))
      (tc:tc-error (c)
        (let* ((note (first (source:notes c))) (location (source:location note)))
          (is (string= "Unknown instance" (source:message c)))
          (is (search "Convert Integer Integer" (source:message note)))
          (is (search "conv" (source:extract-source-text (source:location-source location)
                                                         (source:location-span location)))))))))

(deftest reflection-names-proved-private-fields ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (Wrap :a) (Wrap :a))
      (define-class (Parent :k :v (:k -> :v)) (get-it (:k -> :v)))
      (define-class (Parent :k (List :h) => HiddenList :k))
      (define-class (Parent :k :p => Visible :k :p))
      (define-class (Lifted :k :p (:k -> :p)) (lift-it (:k -> :p)))
      (define-instance (Parent :k :p => Lifted (Wrap :k) (Optional :p))
        (define (lift-it (Wrap k)) (Some (get-it k))))
      (define-type (Same :a :b) (declare Refl (Same :i :i)))")
    (dolist (case '(("names-first" "(Visible :b :r) (HiddenList :a)")
                    ("hidden-first" "(HiddenList :a) (Visible :b :r)")))
      (codegen-test-compile
       (format nil "(declare ~A (~A => Same :a :b * :a * :r -> coalton/types:TypeScheme))
                    (define (~A p _k _r) (match p ((Refl) (type-of (Tuple (lift-it (Wrap _k)) _r)))))"
               (first case) (second case) (first case))))
    (codegen-test-compile
     "(define-instance (Parent Integer (List String)) (define (get-it _) []))
      (define-instance (HiddenList Integer)) (define-instance (Visible Integer (List String)))")
    (let ((expected (tc:parse-ty-scheme (parse-form "(Tuple (Optional :r) :r)" #'parser:parse-qualified-type)
                                        entry:*global-environment*)))
      (dolist (name '("names-first" "hidden-first"))
        (let ((got (codegen-test-eval (format nil "(~A Refl (the Integer 1) (the (List String) Nil))" name))))
          (is (tc:ty-scheme= expected got) "Reflected ~A as ~A, expected ~A" name got expected))))))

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
                   (format nil "(define-type Amount (Amount Integer) Zero)
(define-instance (Eq Amount)
  (define (== a b)
    (match (Tuple a b)
      ((Tuple (Amount x) (Amount y)) (== x y))
      ((Tuple (Zero) (Zero)) True)
      (_ False))))
(define-instance (Num Amount)
  (define (+ _a b) b) (define (- _a b) b) (define (* _a b) b)
  (define (fromInt n) (Amount n)))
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
    (check "Amount" '("(5 1)" "((Amount _) 2)" "((Zero) 3)") '())
    (check "Amount" '("((Amount _) 1)" "((Zero) 2)" "(5 3)") '("(5 3)"))
    (check "Amount" '("((Amount 5) 1)" "(5 2)" "(_ 3)") '())
    (check "Amount" '("(5 1)" "(5 2)" "((Amount _) 3)" "((Zero) 4)") '("(5 2)"))
    (check "Amount" '("(5 1)" "((Amount _) 2)") '() "missing case (ZERO)")
    (check "(Optional Amount)"
           '("((Some (Amount _)) 1)" "((Some (Zero)) 2)" "((Some 5) 3)" "((None) 4)")
           '("((Some 5) 3)"))
    (check "(Tuple Amount Boolean)"
           '("((Tuple 5 (True)) 1)" "((Tuple (Amount _) _) 2)" "((Tuple _ (False)) 3)" "((Tuple (Zero) _) 4)")
           '())
    (check "(Tuple Boolean Amount)"
           '("((Tuple _ (Amount _)) 1)" "((Tuple (True) (Zero)) 2)" "((Tuple (True) 5) 3)")
           '("((Tuple (True) 5) 3)")
           "missing case #[(FALSE) (ZERO)]")))

(deftest gadt-coverage-checks-unexpanded-fields ()
  ;; A Door's index is fixed only through its fields: Metered holds a Permit,
  ;; which exists only for Integer. With a Lane sharing the index, the only
  ;; values are Free/East, Free/West and Metered/West. Every sequence of up
  ;; to three distinct rows, in both field orders and with Door both as a
  ;; GADT and as an ordinary type, is checked against direct first-match
  ;; enumeration of those values, including the displayed missing case.
  (let* ((crossings '((free east) (free west) (metered west)))
         (rows '((free _) (_ west) (metered _) (_ east) (free west) (_ _)))
         (door-patterns '((free . "(Free)") (metered . "(Metered _)") (_ . "_")))
         (lane-patterns '((east . "(East)") (west . "(West)") (_ . "_")))
         ;; Each displayable missing pattern, with the values it denotes.
         (door-witnesses '(("(FREE)" free) ("(METERED _)" metered)
                           ("(METERED (NUMPASS))" metered) ("_" free metered)))
         (lane-witnesses '(("(EAST)" east) ("(WEST)" west) ("_" east west)))
         (sequences nil))
    (labels ((matches-p (row value)
               (every (lambda (pattern part) (or (eq pattern '_) (eq pattern part))) row value))
             (selections (pool n)
               (if (zerop n)
                   (list nil)
                   (loop :for row :in pool
                         :append (mapcar (lambda (rest) (cons row rest))
                                         (selections (remove row pool) (1- n)))))))
      (dotimes (n 3)
        (setf sequences (append sequences (selections rows (1+ n)))))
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
