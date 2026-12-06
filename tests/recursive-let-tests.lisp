(in-package #:coalton-tests)

(uiop:define-package #:coalton-tests/recursive-let-tests
  (:use #:coalton #:coalton/classes)
  (:export #:MyList #:mylist-zero-circle #:mylist-circle?

           #:list-zero-circle))

(deftest recursively-construct-mylist ()
  "Test that it's possible to recursively construct a pure-Coalton definition of a classic linked list."
  (with-coalton-compilation (:package #:coalton-tests/recursive-let-tests)
    (coalton-toplevel
      (repr :lisp)
      (define-type MyList
        MyNil
        (MyCons IFix MyList))
      (define (mylist-zero-circle)
        (let ((lst (MyCons 0 lst)))
          lst))
      (define (mylist-circle? lst)
        (match lst
          ((MyNil) False)
          ((MyCons _ tail) (coalton/functions:unsafe-pointer-eq? lst tail))))))
  ;; hacky eval of quoted form to only compile this code after compiling the previous
  ;; `with-coalton-compilation' form.
  (is (eval '(coalton:coalton (coalton-tests/recursive-let-tests:mylist-circle?
                               (coalton-tests/recursive-let-tests:mylist-zero-circle))))))

(deftest recursively-construct-list ()
  (with-coalton-compilation (:package #:coalton-tests/recursive-let-tests)
    (coalton-toplevel
      (define (list-zero-circle)
        (let ((lst (Cons 0 lst)))
          lst))))
  (let* ((list (eval '(coalton:coalton (coalton-tests/recursive-let-tests:list-zero-circle)))))
    (is list)
    (is (eq list (cdr list)))))

(deftest recursive-let-the ()
  "Test that recusive `let`-bindings whose initforms are `the` are accepted as long as the inner initform is acceptable."
  (check-coalton-types
   "(define foo
      (let ((circle (the (List Integer)
                         (Cons 0 circle))))
        circle))"
   '("foo" . "(List Integer)"))

  (check-coalton-types
   "(define foo
      (let ((loop-times (the (UFix -> Void)
                             (fn (n)
                               (unless (== n 0)
                                 (loop-times (- n 1)))))))
        (loop-times 100)))"
   '("foo" . "Void")))

(deftest rec-does-not-capture-return ()
  (with-coalton-compilation (:package #:coalton-tests/recursive-let-tests)
    (coalton-toplevel
      (declare rec-return-regression (UFix -> UFix))
      (define (rec-return-regression n)
        (+ 100
           (rec go ((i 0))
             (if (>= i n)
                 (return i)
                 (go (+ i 1))))))))
  (is (= 5
         (eval '(coalton:coalton
                 (coalton-tests/recursive-let-tests::rec-return-regression 5))))))

(deftest rec-short-circuit-tail-calls-are-allowed ()
  (with-coalton-compilation (:package #:coalton-tests/recursive-let-tests)
    (coalton-toplevel
      (declare rec-tail-under-and (UFix -> Boolean))
      (define (rec-tail-under-and n)
        (rec go ((i 0))
          (if (>= i n)
              True
              (and True
                   (go (+ i 1))))))

      (declare rec-tail-under-or (UFix -> Boolean))
      (define (rec-tail-under-or n)
        (rec go ((i 0))
          (if (>= i n)
              True
              (or False
                  (go (+ i 1))))))))
  (is (eval '(coalton:coalton
              (coalton-tests/recursive-let-tests::rec-tail-under-and 5))))
  (is (eval '(coalton:coalton
              (coalton-tests/recursive-let-tests::rec-tail-under-or 5)))))

(deftest rec-catch-tail-calls-are-allowed ()
  ;; CATCH runs a branch after unwinding, so a recursive call in a branch
  ;; is a tail call and the loop runs in constant stack space.
  (with-coalton-compilation (:package #:coalton-tests/recursive-let-tests)
    (coalton-toplevel
      (define-exception RecStep
        (RecStep UFix))

      (declare rec-tail-under-catch (UFix -> UFix * UFix))
      (define (rec-tail-under-catch n)
        (rec go ((i 0))
          (catch (if (>= i n)
                     (values i (* i i))
                     (throw (RecStep i)))
            ((RecStep j) (go (+ j 1))))))))
  (is (equal '(5 25)
             (multiple-value-list
              (eval '(coalton:coalton
                      (coalton-tests/recursive-let-tests::rec-tail-under-catch 5))))))
  (is (equal '(100000 10000000000)
             (multiple-value-list
              (eval '(coalton:coalton
                      (coalton-tests/recursive-let-tests::rec-tail-under-catch 100000)))))))

(defun rec-test-local-function-arities (name)
  "Return the arities of local functions in NAME's generated IR."
  (let ((arities nil))
    (traverse:traverse
     (ast:node-abstraction-subexpr
      (tc:lookup-code entry:*global-environment* (intern name)))
     (list
      (traverse:action (:after ast:node-abstraction node)
        (push (length (ast:node-abstraction-vars node)) arities)
        (values))))
    (sort arities #'<)))

(deftest rec-reduces-concrete-dictionaries ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(declare accumulate (UFix * F64 -> F64))
      (define (accumulate count increment)
        (rec next ((i 0) (total 0.0d0))
          (if (< i count)
              (next (+ i 1) (+ total increment))
              total)))
      (declare from-result (UFix -> F64))
      (define (from-result count)
        (rec next ((i count) (total 0))
          (if (== i 0)
              total
              (next (- i 1) (+ total 1)))))
      (define-class (Scalar :a :b (:a -> :b)) (scalar-value (:a -> :b)))
      (define-instance (Scalar UFix F64) (define (scalar-value _) 0.5d0))
      (define (from-fundep count)
        (rec next ((i (the UFix count)) (total 0))
          (if (== i 0)
              total
              (next (- i 1) (+ total (scalar-value i))))))")
    (is (= 2.5d0 (codegen-test-eval "(accumulate 5 0.5d0)")))
    (is (= 5.0d0 (codegen-test-eval "(from-result 5)")))
    (is (= 2.5d0 (codegen-test-eval "(from-fundep 5)")))
    ;; Only the two source parameters should remain, including when the
    ;; enclosing declaration or a fundep makes the accumulator concrete.
    (is (equal '(2) (rec-test-local-function-arities "ACCUMULATE")))
    (is (equal '(2) (rec-test-local-function-arities "FROM-RESULT")))
    (is (equal '(2) (rec-test-local-function-arities "FROM-FUNDEP")))))

(deftest rec-retains-polymorphic-dictionaries ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(declare accumulate (Num :a => UFix * :a -> :a))
      (define (accumulate count initial)
        (rec next ((i count) (total initial))
          (if (== i 0)
              total
              (next (- i 1)
                    (if (== total initial)
                        (+ initial total)
                        (+ total initial))))))
      (declare mixed (Num :a => UFix * :a -> F64 * :a))
      (define (mixed count initial)
        (rec next ((i count) (counter 0) (total initial))
          (if (== i 0)
              (values counter total)
              (next (- i 1) (+ counter 1) (+ total initial)))))")
    (is (= 12 (codegen-test-eval "(accumulate 3 (the Integer 3))")))
    (is (= 2.0d0 (codegen-test-eval "(accumulate 3 0.5d0)")))
    ;; The concrete counter's dictionaries disappear, while unresolved Num
    ;; and Eq evidence retains its original order and multiplicity.
    (is (equal '(5) (rec-test-local-function-arities "ACCUMULATE")))
    ;; The result declaration fixes COUNTER only after local inference, so
    ;; final reduction must drop its dictionary and retain Num for TOTAL.
    (is (equal '(3.0d0 12)
               (multiple-value-list (codegen-test-eval "(mixed 3 (the Integer 3))"))))
    (is (equal '(3.0d0 2.0d0)
               (multiple-value-list (codegen-test-eval "(mixed 3 0.5d0)"))))
    (is (equal '(4) (rec-test-local-function-arities "MIXED")))))

(deftest rec-reduction-preserves-nested-and-dependent-recursion ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(declare nested (UFix -> F64))
      (define (nested count)
        (rec outer ((i count) (total 0.0d0))
          (if (== i 0)
              total
              (outer (- i 1)
                     (rec inner ((j i) (subtotal total))
                       (if (== j 0)
                           subtotal
                           (inner (- j 1) (+ subtotal 0.5d0))))))))
      (declare dependent (Num :a => UFix * :a -> :a))
      (define (dependent count initial)
        (rec next ((i count) (x y) (y initial))
          (if (== i 0)
              x
              (next (- i 1) (+ x y) y))))")
    (is (= 5.0d0 (codegen-test-eval "(nested 4)")))
    (is (equal '(2 2) (rec-test-local-function-arities "NESTED")))
    ;; X is a forward reference to the same initial Y, not a new instantiation.
    (is (= 12 (codegen-test-eval "(dependent 3 (the Integer 3))")))
    (is (= 2.0d0 (codegen-test-eval "(dependent 3 0.5d0)")))))

(deftest rec-initializers-share-types-without-losing-explicit-generality ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define (declared _)
        (rec go ((a (f True)) (declare f (forall (:a) (:a -> :a))) (f (fn (v) v)) (b (f Unit)))
          (Tuple a b)))")
    (is (codegen-test-eval "(fst (declared Unit))"))
    (signals tc:tc-error
      (codegen-test-inspect "(define (undeclared _)
                               (rec go ((a (f True)) (f (fn (v) v)) (b (f Unit))) (Tuple a b)))"))))

(deftest rec-reflects-the-type-of-a-forward-reference ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Row (flag Boolean))
      (define-class (ReadAt :k :v (:k -> :v)) (fetch-at (:k -> :v)))
      (define-instance (ReadAt Unit Row) (define (fetch-at _) (Row True)))
      (define (forward) (rec go ((s (type-of y)) (y True)) s))
      (define (chain) (rec go ((s (type-of xs)) (xs (Cons y Nil)) (y True)) s))
      (define (from-field) (rec go ((s (type-of v)) (v (.flag (fetch-at Unit)))) s))
      (define (from-cycle)
        (rec go ((s (type-of f)) (f (fn (b) (if b (g False) True))) (g (fn (b) (if b (f False) False)))) s))")
    (dolist (case '(("forward" "Boolean") ("chain" "(List Boolean)") ("from-field" "Boolean") ("from-cycle" "(Boolean -> Boolean)")))
      (let ((want (tc:parse-ty-scheme (parse-form (second case) #'parser:parse-qualified-type) entry:*global-environment*))
            (got (codegen-test-eval (format nil "(~A)" (first case)))))
        (is (tc:ty-scheme= want got) "~A reflected ~A instead of ~A" (first case) got want)))))

(deftest recursive-type-observers-share-monotypes-not-arm-evidence ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (Tag :a) (declare Exact (Tag Boolean)) (declare AnyTag (Tag :a)))
      (declare observe-arm (Tag :a * :a -> coalton/types:TypeScheme))
      (define (observe-arm tag x)
        (rec go ((f (fn (_) (match tag ((Exact) (type-of (g Unit))) ((AnyTag) (type-of (g Unit))))))
                 (g (fn (_) (f Unit) x))) (f Unit)))
      (define-struct (Box :a) (item :a))
      (define (observe-field x)
        (rec go ((f (fn (_) (type-of (the Boolean (.item (.item (g Unit)))))))
                 (g (fn (_) (f Unit) (Box (Box x))))) (f Unit)))")
    (dolist (case '(("(observe-arm Exact True)" "Boolean") ("(observe-arm AnyTag \"x\")" ":a")
                    ("(observe-field True)" "Boolean")))
      (let ((want (tc:parse-ty-scheme (parse-form (second case) #'parser:parse-qualified-type) entry:*global-environment*)))
        (is (tc:ty-scheme= want (codegen-test-eval (first case))))))
    (signals tc:tc-error (codegen-test-inspect "(define (bad) (observe-field \"not a Boolean\"))"))))

(deftest a-rec-body-can-determine-a-field-read-in-an-initializer ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Row (value Integer))
      (define-class (ReadAt :tag :k :v (:k -> :v)) (fetch-at (:tag * :k -> :v)) (expect-at (:tag * :k * :v -> Unit)))
      (define (read-row t) (rec go ((x (.value (fetch-at t [Unit])))) (expect-at t (coalton/seq:singleton Unit) (Row 1)) x))
      (define (reflect-row t)
        (rec go ((s (type-of x)) (x (.value (fetch-at t Unit)))) (expect-at t Unit (Row 2)) s))
      (define (read-callback t) (rec go ((f (fn (_) (.value (fetch-at t Unit))))) (expect-at t Unit (Row 2)) (f Unit)))")
    (codegen-test-compile
     "(define-instance (ReadAt Unit (coalton/seq:Seq Unit) Row) (define (fetch-at _ _) (Row 7)) (define (expect-at _ _ _) Unit))
      (define-instance (ReadAt Unit Unit Row) (define (fetch-at _ _) (Row 9)) (define (expect-at _ _ _) Unit))")
    (is (= 7 (codegen-test-eval "(read-row Unit)")))
    (is (tc:ty-scheme= (tc:to-scheme tc:*integer-type*) (codegen-test-eval "(reflect-row Unit)")))
    (is (= 9 (codegen-test-eval "(noinline (read-callback Unit))")))))

(deftest a-nested-rec-can-discover-an-outer-type-dependency ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define (late-link)
        (rec outer ((a None)
                    (s (rec middle ((b None)
                                    (t0 (rec inner ((c None) (t1 (type-of c))) (let _ = (if True b c)) t1)))
                         (let _ = (if True a b)) t0)))
          (let _ = (the (Optional Boolean) a))
          s))
      (define (nested-functions)
        (rec outer ((s (fn (_) (rec inner ((q (fn (_) (type-of (h Unit))))
                                           (h (fn (_) (if False (progn (q Unit) (g Unit)) (g Unit)))))
                                 (q Unit))))
                    (g (fn (_) (if False (progn (s Unit) True) True))))
          (s Unit)))")
    (is (tc:ty-scheme= (tc:to-scheme (tc:apply-type-argument tc:*optional-type* tc:*boolean-type*))
                       (codegen-test-eval "(late-link)")))
    (is (tc:ty-scheme= (tc:to-scheme tc:*boolean-type*) (codegen-test-eval "(nested-functions)")))))

(deftest rec-reflects-fields-in-their-own-pattern-and-rank-scopes ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct OnlyBox (only-val Integer))
      (define-type (OnlyTag :a) (declare IsOnlyBox (OnlyTag OnlyBox)) (declare AnyBox (OnlyTag :a)))
      (declare tag-field (OnlyTag :a * :a -> coalton/types:TypeScheme))
      (define (tag-field tag x)
        (rec go ((f (fn (_) (match tag ((IsOnlyBox) (type-of (.only-val (g Unit)))) ((AnyBox) (type-of (g Unit))))))
                 (g (fn (_) (f Unit) x))) (f Unit)))
      (define-struct (Box :a) (item :a))
      (define-type (Tag :a) (declare IsBool (Tag Boolean)) (declare AnyTag (Tag :a)))
      (declare link-tag (Tag :a * :a -> Unit)) (define (link-tag _ _) Unit)
      (define (rec-linked tag x)
        (link-tag tag x)
        (Tuple (rec go ((f (fn (_) (match tag ((IsBool) (type-of (not (.item (g Unit))))) ((AnyTag) (type-of (g Unit))))))
                        (g (fn (_) (f Unit) (Box x)))) (f Unit)) x))
      (define (inside-operand tag x)
        (link-tag tag x)
        (rec go ((f (fn (_) (type-of (match tag ((IsBool) (not (.item (g Unit)))) ((AnyTag) False)))))
                 (g (fn (_) (f Unit) (Box x)))) (f Unit)))
      (declare same-arg (:a * :a -> :a)) (define (same-arg x _) x)")
    (is (tc:ty-scheme= (tc:to-scheme tc:*integer-type*) (codegen-test-eval "(tag-field IsOnlyBox (OnlyBox 7))")))
    (is (tc:ty-scheme= (tc:to-scheme tc:*boolean-type*) (codegen-test-eval "(fst (rec-linked IsBool True))")))
    (is (equal "word" (codegen-test-eval "(snd (rec-linked AnyTag \"word\"))")))
    (is (tc:ty-scheme= (tc:to-scheme tc:*boolean-type*) (codegen-test-eval "(inside-operand AnyTag \"word\")")))
    (signals tc:tc-error
      (codegen-test-inspect
       "(define (bad x)
          (rec go ((f (fn (_) (let ((declare use (forall (:r) (:r -> coalton/types:TypeScheme)))
                                    (use (fn (w) (type-of (same-arg w (.item (g Unit))))))) (use Unit))))
                   (g (fn (_) (f Unit) (Box x)))) (f Unit)))"))))

(deftest rec-reflects-the-completed-keyword-row ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define (both a &key (x False) (y \"\")) (and a (or x (== y \"\"))))
      (define (observe-keys f)
        (let _ = (the Boolean (f True :x True)))
        (rec go ((g f) (s (type-of g))) (let _ = (the Boolean (g True :y \"\"))) (Tuple s (type-of g))))")
    (let* ((early (codegen-test-eval "(fst (observe-keys both))"))
           (late (codegen-test-eval "(snd (observe-keys both))"))
           (row (tc:qualified-ty-type (tc:ty-scheme-type early)))
           (keys (tc:function-ty-keyword-input-types row)))
      (is (tc:ty-scheme= early late))
      (is (tc:function-ty-keyword-open-p row))
      (is (equal '(:x :y) (mapcar #'tc:keyword-ty-entry-keyword keys)))
      (is (every #'tc:ty= (list tc:*boolean-type* tc:*string-type*) (mapcar #'tc:keyword-ty-entry-type keys))))))

(deftest a-reflected-rec-initializer-can-share-its-field-receiver ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Row (flag Boolean))
      (define (probe)
        (type-of (fn () (rec go ((a None) (f (fn (b) (map .flag (if True b a)))))
                          (f (the (Optional Row) a))))))")
    (let ((expected (tc:parse-ty-scheme (parse-form "(Void -> Optional Boolean)" #'parser:parse-qualified-type) entry:*global-environment*)))
      (is (tc:ty-scheme= expected (codegen-test-eval "(probe)"))))
    (signals tc:tc-error
      (codegen-test-inspect "(define (private-field) (type-of (rec go ((f (fn (b) (.flag b)))) (f (Row True)))))"))))

(deftest deferred-selectors-preserve-established-field-types ()
  (with-codegen-test-environment
    (codegen-test-compile "(define-struct Poly (fun (forall (:a) (:a -> :a))))
                           (define-struct Row (flag Boolean))")
    ;; Check idempotence directly so a fresh-renaming regression fails instead
    ;; of hanging the test runner in the recursive fixed point.
    (let* ((a (tc:make-variable)) (fn (tc:make-function-type a a))
           (poly (tc:type-entry-type (tc:lookup-type entry:*global-environment* (intern "POLY"))))
           (field (tc:make-accessor :from poly :to fn :field "FUN"
                                    :location (source:make-location (source:make-source-string ".fun") '(0 . 4)))))
      (multiple-value-bind (remaining subs) (tc:solve-accessors (list field) entry:*global-environment*)
        (is (null remaining))
        (let ((stable (tc:ty= fn (tc:apply-substitution subs fn))))
          (is stable)
          (when stable
            (codegen-test-compile "(define (observe-poly x row)
                        (rec go ((p row) (y x) (s (type-of (if True y (.fun p))))) (let _ = (the Poly p)) s))")
            (let ((want (tc:quantify (list a) (tc:qualify nil fn))))
              (is (tc:ty-scheme= want (codegen-test-eval "(observe-poly (fn (x) x) (Poly (fn (x) x)))"))))))))
    (signals tc:tc-error
      (codegen-test-inspect "(define (bad x row)
         (rec go ((p row) (s (type-of (if True x (.flag p)))))
           (let _ = (the Row p)) (let _ = (the String x)) s))"))))

(deftest implicit-helpers-cannot-generalize-a-deferred-field ()
  (with-codegen-test-environment
    (codegen-test-compile "(define-struct (Box :a) (item :a))
                           (declare same-arg (:a * :a -> :a)) (define (same-arg a _) a)")
    (signals tc:tc-error
      (codegen-test-inspect "(define (bad)
        (rec go ((f (fn (_) (let ((use (fn (w) (type-of (same-arg w (.item (g Unit)))))))
                              (Tuple (use True) (use 42)))))
                 (g (fn (_) (f Unit) (Box \"text\")))) (f Unit)))"))
    (codegen-test-compile "(define (good x)
        (rec go ((f (fn (_) (let ((use (fn (w y) (Tuple (type-of (same-arg w (.item (g Unit)))) y))))
                              (Tuple (use x True) (use x Unit)))))
                 (g (fn (_) (f Unit) (Box x)))) (f Unit)))")
    (is (codegen-test-eval "(snd (fst (good \"word\")))"))
    (is (equal (codegen-test-eval "Unit") (codegen-test-eval "(snd (snd (good \"word\")))")))))

(deftest deferred-selectors-cannot-expose-inner-pattern-witnesses ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct (Box :a) (item :a))
      (define-type Packed (declare Pack (:e -> Packed)))
      (define-exception Notice (Notified Packed)) (define-resumption (Retry Packed))
      (define-type (Same :a :b) (declare Refl (Same :a :a)) (declare Nope (Same :a :b)))
      (declare mk-nope (:a * :b -> Same :a :b)) (define (mk-nope _ _) Nope)")
    (dolist (outer '("(match ex ((Pack e) ~A))" "(catch Nil ((Notified (Pack e)) ~A))" "(resumable Nil ((Retry (Pack e)) ~A))"))
      (let ((body (format nil outer "(match (mk-nope (Cons e Nil) a) ((Refl) (.item (g Unit))) ((Nope) Nil))")))
        (handler-case
            (progn (codegen-test-inspect (format nil "(define (bad ex a) (let _ = (the Packed ex))
                    (rec go ((f (fn (_) (type-of ~A))) (g (fn (_) (f Unit) (Box a)))) (f Unit)))" body))
                   (is nil "An existential opened inside the operand escaped via a delayed field"))
          (tc:tc-error (err) (is (string= "Untouchable existential type escapes GADT pattern scope" (source:message err)))))))))

(deftest a-rec-observation-chooses-its-gadt-result-after-field-improvement ()
  (with-codegen-test-environment
    (codegen-test-compile "(define-struct (Box :a) (item :a))
      (define-type (Tag :a) (declare IsBool (Tag Boolean)) (declare AnyTag (Tag :a)))
      (declare link-tag (Tag :a * :a -> Unit)) (define (link-tag _ _) Unit)")
    (flet ((program (name field)
             (format nil "(define (~A tag x w) (link-tag tag x)
                  (rec go ((f (fn (_) (type-of (match tag ((IsBool) True) ((AnyTag) (.item (g Unit)))))))
                           (g (fn (_) (f Unit) (Box ~A)))) (f Unit)))" name field)))
      (codegen-test-compile (program "observe" "x"))
      (let ((a (tc:make-variable)))
        (is (tc:ty-scheme= (tc:quantify (list a) (tc:qualify nil a)) (codegen-test-eval "(observe AnyTag \"text\" Unit)"))))
      (signals tc:tc-error
        (codegen-test-inspect (concatenate 'string "(declare bad (Tag :i * :i * :w -> coalton/types:TypeScheme))"
                                           (program "bad" "w")))))
    ;; Boolean and String are local spellings; the index is the only
    ;; shared spelling for the result of the two reads.
    (codegen-test-compile "(define-type (Other :i) (declare IsStr (Other String)) (declare OtherTag (Other :i)))
      (declare link-other (Other :i * :i -> Unit)) (define (link-other _ _) Unit)
      (define (joint tag alt x w) (link-tag tag x) (link-other alt x)
        (rec go ((f (fn (_) (type-of (match tag ((IsBool) True) ((AnyTag) (.item (g Unit)))))))
                 (h (fn (_) (type-of (match alt ((IsStr) \"value\") ((OtherTag) (.item (g Unit)))))))
                 (g (fn (_) (f Unit) (h Unit) (Box w)))) (Tuple (f Unit) (h Unit))))")
    (let ((want (tc:parse-ty-scheme (parse-form "(Tag :i * Other :i * :i * :i -> Tuple coalton/types:TypeScheme coalton/types:TypeScheme)"
                                                #'parser:parse-qualified-type) entry:*global-environment*)))
      (is (tc:ty-scheme= want (tc:lookup-value-type entry:*global-environment* (intern "JOINT")))))))

(deftest private-superclass-types-stay-with-their-local-declaration ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct (Box :a) (item :a))
      (define-class (Keyed :k :v (:k -> :v)) (stored (:k -> :v)))
      (define-class (Keyed :k :v => HasStored :k))
      (define-instance (Keyed Boolean Char) (define (stored _) #\\a))
      (define-instance (HasStored Boolean))
      (declare same-arg (:a * :a -> :a)) (define (same-arg a _) a)")
    (handler-case
        (progn (codegen-test-inspect "(define (bad x)
                 (rec go ((f (fn (_) (let ((declare use (HasStored :k => :k -> coalton/types:TypeScheme))
                                           (use (fn (k) (let v = (stored k)) (type-of (same-arg v (.item (g Unit)))))))
                                      (use True))))
                          (g (fn (_) (f Unit) (Box x)))) (f Unit)))")
               (is nil "A private dictionary field became the type of an outer argument"))
      (tc:tc-error (err) (is (string= "Type variable escape" (source:message err)))))))

(deftest rec-reduction-preserves-method-and-argument-effects ()
  (with-codegen-test-environment
    (codegen-test-event-recorder)
    (codegen-test-compile
     "(define-class (Step :a) (step (:a -> :a)))
      (define-instance (Step Integer)
        (define (step x) (observe (+ x 10))))
      (declare run (Integer -> Integer))
      (define (run count)
        (rec next ((i (observe count)) (total (observe 0)))
          (observe i)
          (if (== i 0)
              total
              (next (observe (- i 1)) (step total)))))")
    (is (= 20 (codegen-test-eval "(run 2)")))
    (is (equal '(2 0 2 1 10 1 0 20 0) (reverse *codegen-events*)))))

(deftest rec-reduction-retains-contextual-value-dictionaries ()
  (with-codegen-test-environment
    (codegen-test-event-recorder)
    (codegen-test-compile
     "(define-class (LoopValue :a) (loop-value :a))
      (define-instance (LoopValue Integer) (define loop-value 0))
      (define-instance (LoopValue :a => LoopValue (List :a))
        (define loop-value (progn (observe 9) Nil)))
      (declare run (UFix -> List Integer))
      (define (run count)
        (rec next ((i count) (x Nil))
          (if (== i 0) x (next (- i 1) loop-value))))")
    ;; A contextual value method must not be moved into the recursive body.
    ;; In the existing dictionary path it is not evaluated by these calls.
    (dolist (count '(0 1 3))
      (setf *codegen-events* nil)
      (codegen-test-eval (format nil "(run ~D)" count))
      (is (null *codegen-events*)))
    ;; Keep its dictionary even after the enclosing declaration fixes :a.
    (is (equal '(3) (rec-test-local-function-arities "RUN")))))

(deftest rec-reduction-preserves-overlapping-instance-selection ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Pick :a) (pick (:a -> Integer)))
      (overlap) (define-instance (Pick :a) (define (pick _) 1))
      (declare run (Pick :a => UFix * :a -> Integer))
      (define (run count value)
        (rec next ((i count) (total 0))
          (if (== i 0)
              total
              (next (- i 1) (+ total (pick value))))))")
    ;; A blanket overlap instance is not a stable choice for a type variable.
    (codegen-test-compile
     "(overlap) (define-instance (Pick Integer) (define (pick _) 2))")
    (is (= 6 (codegen-test-eval "(run 3 (the Integer 0))")))
    (is (= 3 (codegen-test-eval "(run 3 True)"))))
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Pick :a) (pick (:a -> Integer)))
      (overlap) (define-instance (Pick :a) (define (pick _) 1))
      (declare run (UFix -> Integer))
      (define (run count)
        (rec next ((i count) (total 0))
          (if (== i 0)
              total
              (next (- i 1) (+ total (pick (the Integer 0)))))))")
    ;; A concrete choice is recorded, so changing its selected instance is
    ;; rejected just as it is for an ordinary function body.
    (signals tc:stale-instance-selection-error
      (codegen-test-compile
       "(overlap) (define-instance (Pick Integer) (define (pick _) 2))"))
    (is (= 3 (codegen-test-eval "(run 3)")))))

(deftest rec-reduction-preserves-development-method-redefinition ()
  (unless (coalton-impl/settings:coalton-release-p)
    (with-codegen-test-environment
      (codegen-test-compile
       "(define-class (Step :a) (step (:a -> :a)))
        (define-instance (Step Integer) (define (step x) (+ x 1)))
        (declare run (UFix -> Integer))
        (define (run count)
          (rec next ((i count) (total 0))
            (if (== i 0)
                total
                (next (- i 1) (step total)))))")
      (is (equal '(2) (rec-test-local-function-arities "RUN")))
      (let ((caller (fdefinition (intern "RUN"))))
        (is (= 4 (funcall caller 4)))
        (codegen-test-compile
         "(define-instance (Step Integer) (define (step x) (+ x 2)))")
        (is (eq caller (fdefinition (intern "RUN"))))
        (is (= 8 (funcall caller 4)))))))

(deftest recursive-let-constant-propagation ()
  "Test that constant let bindings are propagated to the other bindings. See GitHub issue #1442."
  (check-coalton-types
   "(define x
      (let ((p (the UFix 3))
            (q (1+ p)))
        q))"
   '("x" . "UFix"))

  (check-coalton-types
   "(define x
      (let ((q (1+ p))
            (p (the UFix 3)))
        q))"
   '("x" . "UFix"))

  (is (= 3 (coalton:coalton (coalton:let ((a b) (b c) (c d) (d 3)) a))))

  (is (= 3 (coalton:coalton (coalton:let ((a (coalton:let ((b c) (c d)) d)) (d 3)) a))))

  (let* ((start (/ (get-internal-real-time) internal-time-units-per-second))
         (value (eval (read-from-string "(coalton:coalton (coalton:make-list 1 2 3 4 5 6 7 8 9 0 1 2 3 4 5 6 7 8 9 0))")))
         (end (/ (get-internal-real-time) internal-time-units-per-second)))

    (is (< (- end start) 1))
    (is (equalp value '(1 2 3 4 5 6 7 8 9 0 1 2 3 4 5 6 7 8 9 0)))))

(deftest sequential-let-star-bindings ()
  (is (= 1
         (coalton:coalton
          (coalton:let* ((a 1)
                         (b a))
            b)))))

(deftest sequential-let-star-bindings-are-non-recursive ()
  (check-coalton-types
   "(define foo
      (let ((declare x UFix)
            (x 1))
        (let* ((declare x UFix)
               (x (1+ x)))
          x)))"
   '("foo" . "UFix")))

(deftest sequential-let-star-binding-declare-mismatch ()
  (signals coalton-impl/typechecker:tc-error
    (check-coalton-types
     "(define bad
        (let* ((declare y String)
               (x 1)
               (y x))
          y))")))

(deftest sequential-let-star-self-reference-without-outer-binding-is-unbound ()
  (let ((msg (collect-compiler-error
              "(package coalton-test-let-star-errors
  (import coalton-prelude))

(define bad
  (let* ((x (1+ x)))
    x))")))
    (is (search "Unknown variable" msg))
    (is (search "(let* ((x (1+ x)))" msg))))
