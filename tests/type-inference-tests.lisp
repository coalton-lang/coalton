;;;; type-inference-tests.lisp

(in-package #:coalton-tests)

(deftest test-predicate-accumulation-preserves-child-types ()
  (let ((expression (parse-form
                     "(coalton:values coalton-prelude:+
                                      (coalton-prelude:== 1 2)
                                      coalton-prelude:<)"
                     #'parser:parse-expression))
        (env (coalton-impl/typechecker/tc-env:make-tc-env :env entry:*global-environment*)))
    (multiple-value-bind (type preds accessors node)
        (coalton-impl/typechecker/define:infer-expression-type
         expression (tc:make-variable :allow-result-p t) nil env)
      (declare (ignore type accessors))
      (is (equal (mapcar #'tc:ty-predicate-class preds)
                 '(coalton/classes:Num coalton/classes:Eq coalton/classes:Num
                   coalton/classes:Num coalton/classes:Ord)))
      (destructuring-bind (add comparison less-than)
          (coalton-impl/typechecker/expression:node-values-nodes node)
        (flet ((classes (node)
                 (mapcar #'tc:ty-predicate-class
                         (tc:qualified-ty-predicates
                          (coalton-impl/typechecker/expression:node-type node)))))
          (is (equal (classes add) '(coalton/classes:Num)))
          (is (equal (classes (coalton-impl/typechecker/expression:node-application-rator comparison))
                     '(coalton/classes:Eq)))
          (is (equal (classes less-than) '(coalton/classes:Ord))))))))

(deftest test-quantification-preserves-binders ()
  (let* ((a (tc:make-variable :source-name :a))
         (f (tc:make-variable :source-name :f
                              :kind (tc:make-kfun :from tc:+kstar+ :to tc:+kstar+)))
         (r (tc:make-variable :source-name :r :allow-result-p t))
         (outer (tc:make-variable))
         (unused (tc:make-variable))
         (type (tc:qualify
                (list (tc:make-ty-predicate :class 'coalton/classes:Eq :types (list a)))
                (tc:make-function-ty
                 :positional-input-types (list (tc:make-tapp :from f :to a) outer)
                 :keyword-input-types (list (tc:make-keyword-ty-entry :keyword :x :type a))
                 :output-types (list r)))))
    ;; Implicit quantification follows occurrence order; explicit quantification
    ;; follows binder order. Neither captures outer variables or adds unused ones.
    (dolist (explicit-p '(nil t))
      (let* ((scheme (if explicit-p
                         (tc:quantify-using-tvar-order (list r f unused a) type t)
                         (tc:quantify (list r f unused a) type)))
             (ordered-vars (if explicit-p (list r f a) (list f a r)))
             (fresh-vars (tc:ty-scheme-instantiation-types scheme)))
        (is (eq explicit-p (tc:ty-scheme-explicit-p scheme)))
        (is (= 3 (length fresh-vars)))
        (is (equal (mapcar #'tc:tyvar-source-name fresh-vars)
                   (if explicit-p '(:r :f :a) '(:f :a :r))))
        (is (equal (mapcar #'tc:tyvar-allow-result-p fresh-vars)
                   (if explicit-p '(t nil nil) '(nil nil t))))
        (is (equalp (mapcar #'tc:kind-of fresh-vars)
                    (mapcar #'tc:kind-of ordered-vars)))
        (is (equalp (list outer) (tc:type-variables scheme)))
        (is (tc:qualified-ty= type (tc:instantiate ordered-vars (tc:ty-scheme-type scheme))))))))

(deftest test-forall-kind-annotations ()
  (check-coalton-types
   "(declare annotated-id (forall ((:a Type)) (:a -> :a)))
    (define (annotated-id x) x)
    (declare unary (forall ((:f (Type -> Type)) :a) ((:f :a) -> (:f :a))))
    (define (unary x) x)
    (declare binary (forall ((:f (Type -> Type -> Type)))
                      ((:f Integer String) -> (:f Integer String))))
    (define (binary x) x)
    (declare higher (forall ((:h ((Type -> Type) -> Type)) (:f (Type -> Type)))
                      ((:h :f) -> (:h :f))))
    (define (higher x) x)"
   '("annotated-id" . "(:a -> :a)")
   '("unary" . "((:f :a) -> (:f :a))")
   '("binary" . "((:f Integer String) -> (:f Integer String))")
   '("higher" . "(forall ((:h ((Type -> Type) -> Type)) (:f (Type -> Type)))
                    ((:h :f) -> (:h :f)))"))
  ;; Bare binders still infer higher kinds. An explicit Type fixes the kind.
  (check-coalton-types
   "(declare keep (forall (:f :a) ((:f :a) -> (:f :a))))
    (define (keep x) x)")
  (dolist (declaration
            '("(forall ((:f Type) :a) ((:f :a) -> (:f :a)))"
              "(forall ((:a (Type -> Type))) (:a -> :a))"
              "(forall ((:f (Type -> Type -> Type))) ((:f Integer) -> (:f Integer)))"))
    (signals tc:tc-error
      (check-coalton-types
       (format nil "(declare bad ~A) (define (bad x) x)" declaration)))))

(deftest test-forall-kind-syntax-errors ()
  (dolist (binder '("(:a)" "(:a Type Type)" "(:a . Type)" "(a Type)"
                    "(:a :kind)" "(:a Integer)" "(:a (Type Type))"
                    "(:a (Type ->))" "(:a (-> Type))" "(:a ())"
                    "(:a (Type . Type))" "(:a (Type -> :kind))"
                    "(:a (Type -> Values))" "(:a (Values -> Type))"
                    "(:a ((Type -> Values) -> Type))"))
    (signals parser:parse-error
      (check-coalton-types
       (format nil "(declare bad (forall (~A) (:a -> :a)))
                    (define (bad x) x)" binder)))))

(deftest test-ordinary-binders-reject-result-packs ()
  (dolist (declaration '("((Void -> :r) -> :r)"
                         "(forall (:r) ((Void -> :r) -> :r))"
                         "(forall ((:r Type)) ((Void -> :r) -> :r))"))
    (check-coalton-types
     (format nil "(declare call-one ~A)
                  (define (call-one f) (f))
                  (define (good) (call-one (fn () (the Integer 42))))"
             declaration)
     '("good" . "(Void -> Integer)"))
    (dolist (result '("(values)" "(values 1 True)"))
      (signals tc:tc-error
        (check-coalton-types
         (format nil "(declare call-one ~A)
                      (define (call-one f) (f))
                      (define (bad) (call-one (fn () ~A)))"
                 declaration result)))))
  ;; A fresh type variable in a Lisp annotation also defaults to one value.
  (signals tc:tc-error
    (check-coalton-types
     "(declare bad (Void -> Void))
      (define (bad) (lisp (-> :r) () (cl:values)))")))

(deftest test-values-binder-positions ()
  (dolist (declaration
            '("(forall ((:r Values)) (:r -> :r))"
              "(forall ((:r Values)) (&key (:x :r) -> :r))"
              "(forall ((:r Values)) (Void -> List :r))"
              "(forall ((:r Values)) (Void -> :r Integer))"
              "(forall ((:r Values)) (Void -> Integer * :r))"
              "(forall ((:r Values)) (Eq :r => Void -> :r))"
              "(forall ((:r Values)) :r)"))
    (signals tc:tc-error
      (check-coalton-types
       (format nil "(declare bad ~A) (define (bad) (values))" declaration))))
  ;; Using a result sequence as one value must not silently narrow a binder.
  (signals tc:tc-error
    (check-coalton-types
     "(declare bad (forall ((:r Values)) ((Void -> :r) -> :r)))
      (define (bad f) (id (f)))")))

(deftest test-scoped-kind-annotations ()
  (check-coalton-types
   "(declare scoped (forall ((:r Values)) ((Void -> :r) -> :r)))
    (define (scoped f)
      (let ((declare forward (Void -> :r))
            (forward (fn () ((the (Void -> :r) f)))))
        (forward)))
    (declare shadowed (forall ((:r Values)) ((Void -> :r) -> :r)))
    (define (shadowed f)
      (let ((declare identity (forall ((:r Type)) (:r -> :r)))
            (identity (fn (x) (the :r x))))
        (identity 1)
        (f)))
    (declare nested (forall ((:a Type)) (forall ((:r Values)) ((:a -> :r) * :a -> :r))))
    (define (nested f x) (f x))"
   '("scoped" . "(forall ((:r Values)) ((Void -> :r) -> :r))")
   '("shadowed" . "(forall ((:r Values)) ((Void -> :r) -> :r))")
   '("nested" . "(forall (:a (:r Values)) ((:a -> :r) * :a -> :r))"))
  (signals tc:tc-error
    (check-coalton-types
     "(declare bad (forall ((:r Values)) ((Void -> :r) -> :r)))
      (define (bad f)
        (let ((declare inner (:r -> :r)) (inner (fn (x) x)))
          (f)))"))
  (signals tc:tc-error
    (check-coalton-types
     "(declare bad (forall (:r (:r Values)) ((Void -> :r) -> :r)))
      (define (bad f) (f))")))

(deftest test-class-method-kind-annotations ()
  (check-coalton-types
   "(define-class (Call :a)
      (call (forall ((:r Values)) (:a * (Void -> :r) -> :r))))
    (define-instance (Call Integer)
      (define (call _ f)
        (lisp (-> :r) (f) (coalton:call-coalton-function f))))
    (declare pair (Void -> Integer * String))
    (define (pair) (call (the Integer 1) (fn () (values 2 \"two\"))))"
   '("pair" . "(Void -> Integer * String)"))
  (check-coalton-types
   "(define-type (Wrap :f :a) (Wrap (:f :a)))
    (define-class (Keep :wrapper)
      (keep (forall ((:f (Type -> Type))) ((:wrapper :f Integer) -> (:wrapper :f Integer)))))
    (define-instance (Keep Wrap)
      (define (keep x) (the (Wrap :f Integer) x)))"))

(deftest test-whole-result-polymorphism ()
  (check-coalton-types
   "(define (forward-direct f) (f))
    (define (forward-through-id f) (id (f)))"
   '("forward-direct" . "(forall ((:r Values)) ((Void -> :r) -> :r))")
   '("forward-through-id" . "((Void -> :a) -> :a)"))
  (check-coalton-types
   "(declare forward-results (forall ((:a Values)) ((Void -> :a) -> :a)))
    (define (forward-results f) (f))
    (declare two-results (Void -> Integer * String))
    (define (two-results) (values 1 \"x\"))
    (define (forwarded-results) (forward-results two-results))"
   '("forwarded-results" . "(Void -> Integer * String)"))
  (let* ((a (tc:make-variable :allow-result-p t))
         (poly (tc:make-function-ty :output-types (list a)))
         (ordinary (tc:make-function-ty :output-types (list (tc:make-variable)))))
    (dolist (outputs (list nil (list tc:*integer-type*)
                          (list tc:*integer-type* tc:*string-type*)))
      (let ((concrete (tc:make-function-ty :output-types outputs)))
        (dolist (pair (list (cons poly concrete) (cons concrete poly)))
          (let ((subs (tc:unify nil (car pair) (cdr pair))))
            (is (tc:ty= (tc:apply-substitution subs poly) concrete))))
        (is (tc:ty= (tc:apply-substitution (tc:match poly concrete) poly) concrete))
        (unless (= 1 (length outputs))
          (signals tc:coalton-internal-type-error (tc:unify nil ordinary concrete))
          (signals tc:coalton-internal-type-error (tc:match ordinary concrete)))))))

(deftest test-invalid-accessors-report-type-errors ()
  (dolist (source '("(define invalid-field (.field (fn (x) x)))"
                    "(define invalid-field (.field (the Integer 1)))"
                    "(define (ambiguous-field x) (.field x))"))
    (signals tc:tc-error (check-coalton-types source))))

(deftest test-integer-patterns-retain-numeric-constraints ()
  (check-coalton-types
   "(define (one? x) (match x (1 True) (_ False)))
    (define (nested-one? x) (match x ((Some 1) True) (_ False)))"
   '("one?" . "(Num :a => :a -> Boolean)")
   '("nested-one?" . "(Num :a => Optional :a -> Boolean)"))
  (signals tc:tc-error
    (check-coalton-types
     "(declare one? (String -> Boolean))
      (define (one? x) (match x (1 True) (_ False)))")))

(deftest test-numeric-defaulting-preserves-predicate-structure ()
  (check-coalton-types
   "(define-class (C :a) (consume-c (:a -> Unit)))
    (define-instance (C (List Integer)) (define (consume-c _) Unit))
    (define defaulted-result (consume-c (make-list 1)))"
   '("defaulted-result" . "Unit"))
  (check-coalton-types
   "(define-class (C :a :b) (consume-c (:a * :b -> Unit)))
    (define-instance (C (List Integer) String) (define (consume-c _ _) Unit))
    (define defaulted-result (consume-c (make-list 1) \"x\"))"
   '("defaulted-result" . "Unit"))
  (check-coalton-types
   "(define-class (C :a :b) (consume-c (:a * :b -> Unit)))
    (define-instance (C Integer Integer) (define (consume-c _ _) Unit))
    (define defaulted-result (let ((n 1)) (consume-c n n)))"
   '("defaulted-result" . "Unit"))
  (signals tc:tc-error
    (check-coalton-types
     "(define-class (C :a) (consume-c (:a -> Unit)))
      (define-instance (C (List String)) (define (consume-c _) Unit))
      (define invalid-result (consume-c (make-list 1)))")))

(deftest test-kind-unification-consistency ()
  (let* ((a (tc:make-kvariable))
         (b (tc:make-kvariable))
         (left (tc:make-kfun :from a :to a))
         (right (tc:make-kfun :from b :to tc:+kstar+))
         (subs (tc:kmgu left right)))
    (is (equalp (tc:apply-ksubstitution subs left) (tc:apply-ksubstitution subs right)))
    (is (null (tc:kmgu a a)))
    (signals tc:coalton-internal-type-error (tc:kmgu a left))
    (signals tc:coalton-internal-type-error (tc:kmgu left a))
    (signals tc:coalton-internal-type-error
      (tc:kmgu left (tc:make-kfun :from tc:+kstar+
                                  :to (tc:make-kfun :from tc:+kstar+ :to tc:+kstar+)))))
  (signals tc:tc-error
    (check-coalton-types "(define-type (Bad :f) (Bad (:f :f)))")))

(deftest test-function-initializers-preserve-ascriptions ()
  (signals tc:tc-error
    (check-coalton-types "(define annotated (the (:a -> Integer) (fn (x) x)))"))
  (signals tc:tc-error
    (check-coalton-types
     "(define-class (C :a) (method-c (:a -> :a)))
      (define-instance (C String)
        (define method-c (the (Integer -> Integer) (fn (x) x))))"))
  (check-coalton-types
   "(define annotated (the (Integer -> Integer) (fn (x) x)))"
   '("annotated" . "(Integer -> Integer)")))

(deftest test-branch-results-use-enclosing-expectation ()
  (dolist (wrapper '("(match b ((True) ~A) ((False) None))"
                     "(cond (b ~A) (True None))"
                     "(if b ~A None)"
                     "(catch ~A (_ None))"
                     "(catch None (_ ~A))"
                     "(handle ~A (_ None))"
                     "(handle None (_ ~A))"
                     "(protect ~A (values))"
                     "(resumable ~A ((Again) None))"
                     "(resumable None ((Again) ~A))"))
    (check-coalton-types
     (format nil
             "(define-type (Same :a :b) (declare Refl (Same :x :x)))
              (define-resumption (Again))
              (declare pass (Boolean * Same :a :b -> Optional (Same :a :b)))
              (define (pass b w) ~A)"
             (format nil wrapper "(match w ((Refl) (Some Refl)))"))
     '("pass" . "(Boolean * Same :a :b -> Optional (Same :a :b))")))
  (check-coalton-types
   "(define-type (Same :a :b) (declare Refl (Same :x :x)))
    (declare pass (Optional (Same :a :b) -> Optional (Same :a :b)))
    (define (pass o)
      (match o ((Some w) (match w ((Refl) (Some Refl)))) ((None) None)))"
   '("pass" . "(Optional (Same :a :b) -> Optional (Same :a :b))")))

(deftest test-branch-results-do-not-invent-evidence ()
  (dolist (wrapper '("(match b ((True) ~A) ((False) None))"
                     "(cond (b ~A) (True None))"
                     "(if b ~A None)"
                     "(catch ~A (_ None))"
                     "(catch None (_ ~A))"
                     "(handle ~A (_ None))"
                     "(handle None (_ ~A))"
                     "(protect ~A (values))"
                     "(resumable ~A ((Again) None))"
                     "(resumable None ((Again) ~A))"))
    (signals tc:tc-error
      (check-coalton-types
       (format nil
               "(define-type (Same :a :b) (declare Refl (Same :x :x)))
                (define-resumption (Again))
                (declare bad (Boolean * Same :a :b -> Optional (Same :a :c)))
                (define (bad b w) ~A)"
               (format nil wrapper "(match w ((Refl) (Some Refl)))"))))
    (signals tc:tc-error
      (check-coalton-types
       (format nil
               "(define-type Hidden (declare Wrap (:a -> Hidden)))
                (define-resumption (Again))
                (define (bad b h) ~A)"
               (format nil wrapper "(match h ((Wrap x) (Some x)))")))))
  (signals tc:tc-error
    (check-coalton-types
     "(define-type (Same :a :b) (declare Refl (Same :x :x)))
      (declare bad (Boolean * Same :a :b * :a -> :b))
      (define (bad b w x)
        (cond (b (match w ((Refl) x))) (True x)))"))
  ;; A result chosen without a declaration stays monomorphic when let-bound.
  (signals tc:tc-error
    (check-coalton-types
     "(define-type (Tag :a) (declare IntTag (Tag Integer)) (declare StrTag (Tag String)))
      (define (bad b tag)
        (let value = (cond (b (match tag ((IntTag) 1) ((StrTag) \"s\")))
                          (True (match tag ((IntTag) 2) ((StrTag) \"t\")))))
        (the Integer value)
        (the String value))")))

(deftest test-branch-results-preserve-inference-and-result-packs ()
  (dolist (wrapper '("(match b ((True) ~A) ((False) ~A))"
                     "(cond (b ~A) (True ~A))"
                     "(if b ~A ~A)"
                     "(catch ~A (_ ~A))"
                     "(protect ~A ~A)"))
    (check-coalton-types
     (format nil
             "(define-resumption (Again))
              (define (keep b x) (the Boolean b) ~A)
              (define (pair b x) (the Boolean b) ~A)
              (define (finish-zero b) (the Boolean b) ~A)"
             (format nil wrapper "x" "x")
             (format nil wrapper "(values x x)" "(values x x)")
             (format nil wrapper "(values)" "(values)"))
     '("keep" . "(Boolean * :a -> :a)")
     '("pair" . "(Boolean * :a -> :a * :a)")
     '("finish-zero" . "(Boolean -> Void)"))))

(deftest test-nested-branch-results-preserve-packs-and-inferred-indices ()
  (dolist (wrapper '("(match b ((True) ~A) ((False) ~A))"
                     "(cond (b ~A) (True ~A))"
                     "(if b ~A ~A)"
                     "(catch ~A (_ ~A))"
                     "(protect ~A ~A)"))
    (check-coalton-types
     (format nil
             "(define-type (Same :a :b) (declare Refl (Same :x :x)))
              (define-resumption (Again))
              (define (keep b w y) (the Boolean b) ~A)
              (declare pair (Boolean * Same :a :b * :a -> Same :a :b * :b))
              (define (pair b w x) ~A)
              (declare finish-zero (Boolean * Same :a :b -> Void))
              (define (finish-zero b w) ~A)"
             (format nil wrapper "(match w ((Refl) y))" "y")
             (format nil wrapper
                     "(match w ((Refl) (values Refl x)))"
                     "(match w ((Refl) (values Refl x)))")
             (format nil wrapper "(match w ((Refl) (values)))" "(values)"))
     '("keep" . "(Boolean * Same :a :b * :c -> :c)")
     '("pair" . "(Boolean * Same :a :b * :a -> Same :a :b * :b)")
     '("finish-zero" . "(Boolean * Same :a :b -> Void)"))))

(deftest test-resumable-retains-single-value-contract ()
  (check-coalton-types
   "(define-resumption (Again))
    (define (keep b x)
      (the Boolean b)
      (resumable x ((Again) x)))"
   '("keep" . "(Boolean * :a -> :a)"))
  (dolist (result '("(values)" "(values 1 True)"))
    (dolist (declaration '("" "(declare bad (Void -> Void))"
                          "(declare bad (Void -> Integer * Boolean))"))
      (signals tc:tc-error
        (check-coalton-types
         (format nil
                 "(define-resumption (Again))
                  ~A
                  (define (bad) (resumable ~A ((Again) ~A)))"
                 declaration result result))))))

(deftest test-return-results-use-target-expectation ()
  (check-coalton-types
   "(define-type (Same :a :b) (declare Refl (Same :x :x)))
    (declare early (Boolean * Same :a :b -> Optional (Same :a :b)))
    (define (early b w)
      (when b (return (match w ((Refl) (Some Refl)))))
      None)
    (declare wrapped (Boolean * Same :a :b -> Optional (Same :a :b)))
    (define (wrapped b w)
      (when b (return (Some (match w ((Refl) Refl)))))
      None)
    (declare other-target (forall (:a :b) (Boolean * Same :a :b -> Integer)))
    (define (other-target b w)
      (let inner = (the (Void -> Optional (Same :a :b))
                       (fn ()
                         (when b (return (match w ((Refl) (Some Refl)))))
                         None)))
      (match (inner) ((Some (Refl)) 1) ((None) 0)))
    (declare pair (Boolean * Same :a :b * :a -> Same :a :b * :b))
    (define (pair b w x)
      (when b (return (match w ((Refl) (values Refl x)))))
      (match w ((Refl) (values Refl x))))
    (declare finish-zero (Boolean * Same :a :b -> Void))
    (define (finish-zero b w)
      (when b (return (match w ((Refl) (values)))))
      (values))
    (define (keep b x) (when b (return x)) x)"
   '("early" . "(Boolean * Same :a :b -> Optional (Same :a :b))")
   '("wrapped" . "(Boolean * Same :a :b -> Optional (Same :a :b))")
   '("other-target" . "(Boolean * Same :a :b -> Integer)")
   '("pair" . "(Boolean * Same :a :b * :a -> Same :a :b * :b)")
   '("finish-zero" . "(Boolean * Same :a :b -> Void)")
   '("keep" . "(Boolean * :a -> :a)")))

(deftest test-return-results-do-not-export-local-evidence ()
  (dolist (program
            '("(define-type (Same :a :b) (declare Refl (Same :x :x)))
               (declare bad (Boolean * Same :a :b -> Optional (Same :a :c)))
               (define (bad b w)
                 (when b (return (match w ((Refl) (Some Refl)))))
                 None)"
              "(define-type (Same :a :b) (declare Refl (Same :x :x)))
               (declare bad (Boolean * Same :a :b * :c -> Optional (Same :a :b)))
               (define (bad b w x) (when b (return (Some x))) None)"
              "(define-type Hidden (declare Wrap (:a -> Hidden)))
               (declare bad (Boolean * Hidden -> Optional :r))
               (define (bad b h)
                 (when b (return (match h ((Wrap x) (Some x)))))
                 None)"
              "(define-type (Same :a :b) (declare Refl (Same :x :x)))
               (declare bad (Boolean * Same :a :b * :a -> :b))
               (define (bad b w x)
                 (when b (return (match w ((Refl) x))))
                 x)"
              "(define-type (Same :a :b) (declare Refl (Same :x :x)))
               (declare bad (forall (:a :b) (Boolean * Same :a :b -> Optional (Same :a :b))))
               (define (bad b w)
                 (let fixed = (the (Same :a :a -> Same :a :a) id))
                 (when b (return (Some (fixed (match w ((Refl) Refl))))))
                 None)"))
    (signals tc:tc-error (check-coalton-types program))))

(deftest test-return-results-preserve-diagnostic-origins ()
  (dolist (case '(("" "\"first\"" "Unit" "String" "Unit")
                 ("(declare mismatch (Boolean -> String))"
                  "\"first\"" "Unit" "String" "Unit")
                 ("(declare mismatch (Boolean -> Optional String))"
                  "(Some \"first\")" "(Some Unit)" "Optional String" "Optional Unit")))
    (destructuring-bind (declaration first-value second-value first-type second-type) case
      (handler-case
          (progn
            (check-coalton-types
             (format nil "~A (define (mismatch b)
                              (when b (return ~A)) (return ~A))"
                     declaration first-value second-value))
            (is nil "Incompatible returns must be rejected."))
        (tc:tc-error (condition)
          (is (string= "Return type mismatch" (source:message condition)))
          (is (= 2 (length (source:notes condition))))
          (loop :for note :in (source:notes condition)
                :for prefix :in '("First" "Second")
                :for type :in (list first-type second-type)
                :for value :in (list first-value second-value)
                :for location := (source:location note)
                :do (is (string= (format nil "~A return is of type '~A'" prefix type)
                                 (source:message note)))
                    (is (string= (format nil "(return ~A)" value)
                                 (source:extract-source-text (source:location-source location)
                                                             (source:location-span location))))))))))

(deftest test-gadt-result-predicates-use-refined-givens ()
  (dolist (fundep '("" "(:a -> :b)" "(:b -> :a)"))
    (dolist (instances
              '(""
                "(define-instance (Convert Integer String)
                   (define (convert-value x) (into x)))
                 (define-instance (Convert String Integer)
                   (define (convert-value x) (into (coalton/string:length x))))"))
      (check-coalton-types
       (format nil
               "(define-type (Tag :a) (declare Whole (Tag Integer)) (declare Text (Tag String)))
                (define-type (Same :a :b) (declare Refl (Same :x :x)))
                (define-class (Convert :a :b ~A) (convert-value (:a -> :b)))
                ~A
                (declare direct (Convert :a :b => Tag :a * :a -> :b))
                (define (direct _ x) (convert-value x))
                (declare tagged (Convert :a :b => Tag :a * :a -> :b))
                (define (tagged tag x)
                  (match tag ((Whole) (convert-value x)) ((Text) (convert-value x))))
                (declare named (Convert :a :b => Tag :a * :a -> :b))
                (define (named tag x)
                  (let ((result (match tag ((Whole) (convert-value x)) ((Text) (convert-value x)))))
                    result))
                (declare closure (Convert :a :b => Tag :a * :a -> :b))
                (define (closure tag x)
                  (let ((result (fn (_)
                                  (let ((r (match tag ((Whole) (convert-value x)) ((Text) (convert-value x)))))
                                    r))))
                    (result Unit)))
                (declare independent
                         (Convert :a :b => Tag :a * :a ->
                           Tuple (Tuple :b (Optional String)) (Tuple :b (Optional Integer))))
                (define (independent tag x)
                  (let ((result (match tag
                                  ((Whole) (Tuple (convert-value x) None))
                                  ((Text) (Tuple (convert-value x) None)))))
                    (Tuple result result)))
                (declare reversed (Convert :a :b => Tag :a * :a -> :b))
                (define (reversed tag x)
                  (match tag ((Text) (convert-value x)) ((Whole) (convert-value x))))
                (declare left-to-right (Convert :a :b => Same :a :c * :c -> :b))
                (define (left-to-right w x) (match w ((Refl) (convert-value x))))
                (declare right-to-left (Convert :c :b => Same :a :c * :a -> :b))
                (define (right-to-left w x) (match w ((Refl) (convert-value x))))
                (declare named-left-to-right (Convert :a :b => Same :a :c * :c -> :b))
                (define (named-left-to-right w x)
                  (let ((result (match w ((Refl) (convert-value x))))) result))
                (declare named-right-to-left (Convert :c :b => Same :a :c * :a -> :b))
                (define (named-right-to-left w x)
                  (let ((result (match w ((Refl) (convert-value x))))) result))
                (declare parameter-pattern (Convert :c :b => Same :a :c * :a -> :b))
                (define (parameter-pattern (Refl) x) (convert-value x))
                (define-class (Convert :a :b => Via :a :b))
                (declare via-superclass (Via :a :b => Tag :a * :a -> :b))
                (define (via-superclass tag x)
                  (match tag ((Whole) (convert-value x)) ((Text) (convert-value x))))"
               fundep instances)
       '("tagged" . "(Convert :a :b => Tag :a * :a -> :b)")
       '("named" . "(Convert :a :b => Tag :a * :a -> :b)")
       '("reversed" . "(Convert :a :b => Tag :a * :a -> :b)")
       '("left-to-right" . "(Convert :a :b => Same :a :c * :c -> :b)")
       '("right-to-left" . "(Convert :c :b => Same :a :c * :a -> :b)"))))
  (check-coalton-types
   "(define-type (Same :a :b) (declare Refl (Same :x :x)))
    (define-class (Convert :a :b) (convert-value (:a -> :b)))
    (define (keep w x) (match w ((Refl) (convert-value x))))"
   '("keep" . "(Convert :a :b => Same :c :d * :a -> :b)"))
  (check-coalton-types
   "(define-type (Tag :a) (declare Whole (Tag Integer)) (declare Text (Tag String)))
    (define-class (Convert :a :b) (convert-value (:a -> :b)))
    (define-instance (Convert Integer Integer) (define (convert-value x) x))
    (define-instance (Convert String Integer)
      (define (convert-value x) (into (coalton/string:length x))))
    (declare concrete (Convert :a :b => Tag :a * :a * :b -> Integer))
    (define (concrete tag x _)
      (let ((result (match tag ((Whole) (convert-value x)) ((Text) (convert-value x)))))
        (+ 1 (the Integer result))))"))

(deftest test-gadt-result-predicates-do-not-invent-evidence ()
  (dolist (fundep '("" "(:a -> :b)" "(:b -> :a)"))
    (dolist (program
              '("(declare bad (Convert :a :b => Tag :a * :a -> :c))
                 (define (bad tag x)
                   (match tag ((Whole) (convert-value x)) ((Text) (convert-value x))))"
                "(declare bad (Tag :a * :a -> :b))
                 (define (bad tag x)
                   (match tag ((Whole) (convert-value x)) ((Text) (convert-value x))))"
                "(declare bad (Convert :a :b => Same :a :c * :c * :d -> :b))
                 (define (bad w x y) (match w ((Refl) (convert-value y))))"
                "(declare bad (Convert :a :b => Same :a :c * :c -> :b))
                 (define (bad w x)
                   (match w ((Refl) (convert-value x)))
                   (convert-value x))"
                "(define-type Hidden (declare Pack (:x -> Hidden)))
                 (declare bad (Convert :a :b => Hidden -> :b))
                 (define (bad h) (match h ((Pack x) (convert-value x))))"
                "(declare bad (Convert :a :b => Tag :a * :a * :b -> Tuple String Integer))
                 (define (bad tag x _)
                   (let ((result (match tag ((Whole) (convert-value x)) ((Text) (convert-value x)))))
                     (Tuple (the String result) (the Integer result))))"
                "(declare bad (Convert :a :b => Tag :a * :a -> Tuple :b (Tuple String Integer)))
                 (define (bad tag x)
                   (let ((result (match tag ((Whole) (convert-value x)) ((Text) (convert-value x)))))
                     (Tuple result (Tuple (the String result) (the Integer result)))))"
                "(declare bad (Convert :a :b => Tag :a * :a -> Tuple :b (Tuple String Integer)))
                 (define (bad tag x)
                   (let ((result (fn (_)
                                   (match tag ((Whole) (convert-value x)) ((Text) (convert-value x))))))
                     (Tuple (result Unit)
                            (Tuple (the String (result Unit)) (the Integer (result Unit))))))"
                "(declare bad (Convert :a :b => Tag :a * :a * :b -> Tuple String Integer))
                 (define (bad tag x _)
                   (let ((result (fn (_)
                                   (let ((r (match tag ((Whole) (convert-value x)) ((Text) (convert-value x)))))
                                     r))))
                     (Tuple (the String (result Unit)) (the Integer (result Unit)))))"))
      (signals tc:tc-error
        (check-coalton-types
         (format nil
                 "(define-type (Tag :a) (declare Whole (Tag Integer)) (declare Text (Tag String)))
                  (define-type (Same :a :b) (declare Refl (Same :x :x)))
                  (define-class (Convert :a :b ~A) (convert-value (:a -> :b)))
                  ~A" fundep program)))))
  (signals tc:tc-error
    (check-coalton-types
     "(define-type (Tag :a) (declare Whole (Tag Integer)) (declare Text (Tag String)))
      (define-class (Convert :a :b) (convert-value (:a -> :b)))
      (declare ambiguous ((Convert :a :b) (Convert :a :c) => Tag :a * :a * :c -> String))
      (define (ambiguous tag x _)
        (let ((result (match tag ((Whole) (convert-value x)) ((Text) (convert-value x)))))
          result))"))
  (check-coalton-types
   "(define-type (Tag :a) (declare Whole (Tag Integer)) (declare Text (Tag String)))
    (define-class (Convert :a :b) (convert-value (:a -> :b)))
    (declare selected (forall (:a :b :c)
                        ((Convert :a :b) (Convert :a :c) => Tag :a * :a * :c -> :b)))
    (define (selected tag x _)
      (let ((result (match tag
                      ((Whole) (the :b (convert-value x)))
                      ((Text) (the :b (convert-value x))))))
        result))"))

(deftest test-gadt-result-predicates-retain-enclosing-existential-scopes ()
  (dolist (fundep '("" "(:a -> :b)"))
    (dolist (body '("(progn
                      (coalton/list:length
                       [(match tag ((Whole) (convert-value x)) ((Text) (convert-value x))) y])
                      (values))"
                    "(let ((r (match tag ((Whole) (convert-value x)) ((Text) (convert-value x)))))
                       (progn (coalton/list:length [r y]) (values)))"
                    "(progn
                       (Cons (match tag ((Whole) (convert-value x)) ((Text) (convert-value x)))
                             (Cons y Nil))
                       (values))"
                    "(let ((r (match tag ((Whole) (convert-value x)) ((Text) (convert-value x)))))
                       (progn (Cons r (Cons y Nil)) (values)))"))
      (dolist (definition
                '("(define (bad tag x _b h) (match h ((Pack y) ~A)))"
                  "(define (bad tag x _b (Pack y)) ~A)"))
        (handler-case
            (progn
              (check-coalton-types
               (format nil
                       "(define-type (Tag :a) (declare Whole (Tag Integer)) (declare Text (Tag String)))
                        (define-type Hidden (declare Pack (:x -> Hidden)))
                        (define-class (Convert :a :b ~A) (convert-value (:a -> :b)))
                        (define-instance (Convert Integer Integer) (define (convert-value x) x))
                        (define-instance (Convert String Integer)
                          (define (convert-value x) (into (coalton/string:length x))))
                        (declare bad (Convert :a :b => Tag :a * :a * :b * Hidden -> Void))
                        ~A" fundep (format nil definition body)))
              (is nil "A retained predicate must not escape an enclosing existential scope."))
          (tc:tc-error (condition)
            (is (member (source:message condition)
                        '("Existential type escapes GADT pattern scope"
                          "Unsatisfied constraint on existential type"
                          "Type mismatch")
                        :test #'string=))))))))

(deftest gadt-equality-combines-partial-superclass-evidence ()
  (with-codegen-test-environment
    ;; Compile the consumers before installing any instances: the superclass
    ;; dictionary must come from the two givens, not from a concrete key.
    (codegen-test-compile
     "(define-class (Fields :k :x :y (:k -> :x :y)) (fields (:k -> Tuple :x :y)))
      (define-class (Fields :k :x :y => FirstView :k :x))
      (define-class (Fields :k :x :y => SecondView :k :y))
      (define-type (SameKey :q :k) (declare KeysMatch (SameKey :i :i)))
      (declare by-match ((FirstView :k :x) (SecondView :k :y) => SameKey :q :k * :q -> Tuple :x :y))
      (define (by-match w value) (match w ((KeysMatch) (fields value))))
      (declare by-views ((FirstView :q :x) (SecondView :k :y) (FirstView :k :z)
                         => SameKey :q :k * :q * :z -> Tuple :x :y))
      (define (by-views w v _z) (match w ((KeysMatch) (fields v))))
      (declare by-saved-views ((FirstView :q :x) (SecondView :k :y) (FirstView :k :z)
                               => SameKey :q :k * :q * :z -> Tuple :x :y))
      (define (by-saved-views w v _z) (let ((r (match w ((KeysMatch) (fields v))))) r))
      (declare by-crossed-views ((FirstView :q :x) (SecondView :k :y) (FirstView :k :z) (SecondView :q :w)
                                 => SameKey :q :k * :q * :z * :w -> Tuple :x :y))
      (define (by-crossed-views proof v _z _w) (match proof ((KeysMatch) (fields v))))
      (declare apply-reader ((FirstView :k :x) (SecondView :k :y)
                  => :k * (forall (:a :b :x :y) ((SecondView :b :y) (FirstView :a :x)
                           => SameKey :a :b * :a -> Tuple :x :y)) -> Tuple :x :y))
      (define (apply-reader value f) (f KeysMatch value))
      (declare by-reader ((FirstView :k :x) (SecondView :k :y) => :k -> Tuple :x :y))
      (define (by-reader value)
        (apply-reader value (fn ((KeysMatch) k) (let ((pair (fields k))) pair))))")
    (signals tc:tc-error
      (codegen-test-compile
       "(declare missing (FirstView :k :x => SameKey :q :k * :q -> Tuple :x :y))
        (define (missing w v) (match w ((KeysMatch) (fields v))))"))
    (signals tc:tc-error
      (codegen-test-compile
       "(declare conflated ((FirstView :k :x) (SecondView :k :y) => SameKey :q :k * :q * :y -> Tuple :x :x))
        (define (conflated w v _y) (match w ((KeysMatch) (fields v))))"))
    (signals tc:tc-error
      (codegen-test-compile
       "(define-type (Link :a :b) (declare Yes (Link :i :i)) (declare Unknown (Link :a :b)))
        (declare leak ((FirstView :q :x) (SecondView :k :y) => Link :q :k * :q -> Tuple :x :y))
        (define (leak w v) (match w ((Yes) (fields v)) ((Unknown) (fields v))))"))
    (codegen-test-compile
     "(define-type BlueKey Blue) (define-type GreenKey Green)
      (define-instance (Fields BlueKey Integer Integer) (define (fields _) (Tuple 11 13)))
      (define-instance (FirstView BlueKey Integer)) (define-instance (SecondView BlueKey Integer))
      (define-instance (Fields GreenKey Integer Integer) (define (fields _) (Tuple 31 37)))
      (define-instance (FirstView GreenKey Integer)) (define-instance (SecondView GreenKey Integer))")
    (is (codegen-test-eval "(== (noinline (by-match KeysMatch Blue)) (Tuple 11 13))"))
    (is (codegen-test-eval "(== (noinline (by-views KeysMatch Blue (the Integer 0))) (Tuple 11 13))"))
    (is (codegen-test-eval "(== (noinline (by-saved-views KeysMatch Blue (the Integer 0))) (Tuple 11 13))"))
    (is (codegen-test-eval "(== (noinline (by-crossed-views KeysMatch Green 0 0)) (Tuple 31 37))"))
    (is (codegen-test-eval "(== (noinline (by-reader Green)) (Tuple 31 37))"))))

(deftest gadt-equality-uses-visible-fundeps ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Keyed :k :v (:k -> :v)))
      (define-class (Keyed :k :v => View :k :v))
      (define-class (View :k :v => DeepView :k :v))
      (define-class (Other :x) (other-op (:x -> String)))
      (define-type (Link :a :b) (declare Refl (Link :i :i)) (declare Unknown (Link :a :b)))
      (declare direct ((Keyed :a :x) (Keyed :b :y) (Other :y) => Link :a :b * :x -> String))
      (define (direct s x) (match s ((Refl) (other-op x)) ((Unknown) \"unknown\")))
      (declare inherited ((DeepView :a :x) (DeepView :b :y) (Other :y) => Link :a :b * :x -> String))
      (define (inherited s x) (match s ((Refl) (other-op x)) ((Unknown) \"unknown\")))")
    (signals tc:tc-error
      (codegen-test-inspect
       "(declare leak ((View :a :x) (View :b :y) (Other :y) => Link :a :b * :x -> String))
        (define (leak s x) (match s ((Refl) \"matched\") ((Unknown) (other-op x))))"))
    (codegen-test-compile
     "(define-instance (Keyed Integer String))
      (define-instance (View Integer String))
      (define-instance (DeepView Integer String))
      (define-instance (Other String) (define (other-op x) x))")
    (is (equal "direct" (codegen-test-eval "(noinline (direct (the (Link Integer Integer) Refl) \"direct\"))")))
    (is (equal "inherited" (codegen-test-eval "(noinline (inherited (the (Link Integer Integer) Refl) \"inherited\"))")))))

(deftest gadt-equality-determines-instance-parameters ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Step :k :m (:k -> :m)) (step (:k -> :m)))
      (define-class (Finish :m :r (:m -> :r)) (finish (:m -> :r)))
      (define-class (Both :k :r) (run-both (:k -> :r)))
      (define-instance ((Step :k :m) (Finish :m :r) => Both :k :r)
        (define (run-both k) (finish (step k))))
      (define-instance (Finish Integer String)
        (define (finish n) (if (== n 42) \"right\" \"wrong\")))
      (define-type (Link :a :b) (declare Refl (Link :i :i)) (declare Unknown (Link :a :b)))")
    (codegen-test-compile
     "(declare follow ((Step :a :x) (Step :b Integer) => Link :a :b * :a -> String))
      (define (follow s a) (match s ((Refl) (run-both a)) ((Unknown) \"unrelated\")))
      (declare reflect ((Step :b Integer) (Step :a :x) => Link :a :b * :a -> coalton/types:TypeScheme))
      (define (reflect s _a) (match s ((Refl) (type-of (run-both _a))) ((Unknown) (type-of \"unrelated\"))))")
    (signals tc:tc-error
      (codegen-test-inspect
       "(declare leak ((Step :a :x) (Step :b Integer) => Link :a :b * :a -> String))
        (define (leak s a) (match s ((Refl) \"matched\") ((Unknown) (run-both a))))"))
    (codegen-test-compile "(define-instance (Step Integer Integer) (define (step n) (1+ n)))")
    (is (equal "right" (codegen-test-eval "(noinline (follow Refl (the Integer 41)))")))
    (is (tc:ty-scheme= (tc:to-scheme tc:*string-type*) (codegen-test-eval "(reflect Refl (the Integer 41))")))))

(deftest test-gadt-result-proofs-specialize-the-elaborated-arm ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(repr :transparent)
      (define-type (Sentinel :kind) (Sentinel Integer))
      (define-type (Tag :a)
        (declare TI (Tag (Sentinel Integer))) (declare TS (Tag (Sentinel String))))
      (define-class (Def :a) (def :a))
      (define-instance (Def (Sentinel Integer)) (define def (Sentinel 42)))
      (define-instance (Def (Sentinel Boolean)) (define def (Sentinel 99)))
      (define-instance (Eq (Sentinel :kind))
        (define (== (Sentinel a) (Sentinel b)) (== a b)))
      (define-instance (Num (Sentinel Integer))
        (define (+ (Sentinel a) (Sentinel b)) (Sentinel (+ a b)))
        (define (- (Sentinel a) (Sentinel b)) (Sentinel (- a b)))
        (define (* (Sentinel a) (Sentinel b)) (Sentinel (* a b)))
        (define (fromInt n) (Sentinel n)))
      (define-instance (Num (Sentinel Boolean))
        (define (+ (Sentinel a) (Sentinel b)) (Sentinel (+ 1000 (+ a b))))
        (define (- (Sentinel a) (Sentinel b)) (Sentinel (- a b)))
        (define (* (Sentinel a) (Sentinel b)) (Sentinel (* a b)))
        (define (fromInt n) (Sentinel (+ 100 n))))
      (declare sentinel-value (Sentinel :kind -> Integer))
      (define (sentinel-value (Sentinel n)) n)
      (declare default-result (Def :b => Tag :a * :b * :a -> Optional :a))
      (define (default-result tag _b x)
        (let r = (match tag ((TI) (Some def)) ((TS) (Some x))))
        r)
      (declare numeric-result (Num :b => Tag :a * :b * :a -> :a))
      (define (numeric-result tag _b x)
        (let r = (match tag ((TI) (let ((g (fn (_) (+ (fromInt 2) 3)))) (g Unit)))
                           ((TS) x)))
        r)")
    ;; An unrelated supplied dictionary must not replace the concrete
    ;; instance justified by TI, including inside a generalized closure.
    ;; All sentinels erase to Integer, so wrong dispatch fails safely.
    (is (eql 42 (codegen-test-eval
                 "(match (default-result TI (the (Sentinel Boolean) (Sentinel 0)) (Sentinel 0))
                    ((Some (Sentinel n)) n) ((None) -1))")))
    (is (eql 71 (codegen-test-eval
                 "(match (default-result TS (the (Sentinel Boolean) (Sentinel 0)) (Sentinel 71))
                    ((Some (Sentinel n)) n) ((None) -1))")))
    (is (eql 5 (codegen-test-eval
                "(sentinel-value
                   (numeric-result TI (the (Sentinel Boolean) (Sentinel 0)) (Sentinel 0)))")))
    (is (eql 73 (codegen-test-eval
                 "(sentinel-value
                    (numeric-result TS (the (Sentinel Boolean) (Sentinel 0)) (Sentinel 73)))")))))

(deftest test-gadt-result-proofs-ignore-diagnostic-location-identity ()
  (with-codegen-test-environment
    (let ((source
            (source:make-source-string
             "(repr :transparent)
              (define-type (Sentinel :kind) (Sentinel Integer))
              (define-type (Tag :a)
                (declare TI (Tag (Sentinel Integer))) (declare TS (Tag (Sentinel String))))
              (define-class (Def :a) (def :a))
              (define-instance (Def (Sentinel Integer)) (define def (Sentinel 42)))
              (define-instance (Def (Sentinel String)) (define def (Sentinel 17)))
              (define-instance (Def (Sentinel Boolean)) (define def (Sentinel 99)))
              (declare sentinel-value (Sentinel :kind -> Integer))
              (define (sentinel-value (Sentinel n)) n)
              (declare f (Def :b => Tag :a * :b -> :a))
              (define (f tag _b)
                (let ((r (match tag ((TI) def) ((TS) def)))) r))")))
      (with-open-stream (stream (source:source-stream source))
        (let* ((program (parser:with-reader-context stream (parser:read-program stream source)))
               (f (find (intern "F") (parser:program-defines program)
                        :key (lambda (d) (parser:node-variable-name (parser:toplevel-define-name d)))))
               (binding (first (parser:node-let-bindings (parser:binding-last-node f))))
               (branches (parser:node-match-branches (parser:binding-value binding)))
               (location (source:location (first branches))))
          ;; Macro-generated branches can share a source location. Alter
          ;; only that input metadata; assert results, not branch IDs or IR.
          (setf (second branches)
                (parser:make-node-match-branch
                 :pattern (parser:node-match-branch-pattern (second branches))
                 :body (parser:node-match-branch-body (second branches))
                 :location location))
          (eval (entry:compile-coalton-toplevel program)))))
    (is (eql 42 (codegen-test-eval
                 "(sentinel-value (f TI (the (Sentinel Boolean) (Sentinel 0))))")))
    (is (eql 17 (codegen-test-eval
                 "(sentinel-value (f TS (the (Sentinel Boolean) (Sentinel 0))))")))))

(deftest test-gadt-result-proofs-use-genuine-supplied-dictionaries ()
  (with-codegen-test-environment
    ;; No global Chosen instances exist while these functions are compiled.
    ;; Both ordinary and higher-rank arms must use the caller's dictionary.
    (codegen-test-compile
     "(define-type (Tag :a) (declare TI (Tag Integer)) (declare TS (Tag String)))
      (define-class (Chosen :a) (chosen :a))
      (declare supplied (Chosen :a => Tag :a -> :a))
      (define (supplied tag)
        (let r = (match tag ((TI) chosen) ((TS) chosen)))
        r)
      (declare apply-supplied
               (Chosen :a => Tag :a * (forall (:b) (Chosen :b => Tag :b -> :b)) -> :a))
      (define (apply-supplied tag f) (f tag))
      (declare rank-supplied (Chosen :a => Tag :a -> :a))
      (define (rank-supplied tag)
        (apply-supplied tag
         (fn (tag) (let r = (match tag ((TI) chosen) ((TS) chosen))) r)))")
    (codegen-test-compile
     "(define-instance (Chosen Integer) (define chosen 37))
      (define-instance (Chosen String) (define chosen \"supplied\"))")
    (is (eql 37 (codegen-test-eval "(supplied TI)")))
    (is (string= "supplied" (codegen-test-eval "(supplied TS)")))
    (is (codegen-test-eval
         "(== (Tuple (rank-supplied TI) (rank-supplied TS)) (Tuple 37 \"supplied\"))"))))

(deftest test-gadt-constructor-constraints ()
  (with-codegen-test-environment
    ;; Compile generic producers and consumers before any concrete instances exist.
    ;; All PhantomInt variants erase to Integer at runtime, so selecting the
    ;; unrelated caller dictionary in scope fails visibly by returning 999.
    (codegen-test-compile
     "(repr :transparent)
      (define-type (PhantomInt :tag) (PhantomInt Integer))
      (define-class (Badge :a) (badge (:a -> Integer)))
      (define-class (Scale :a) (scale (:a -> Integer)))
      (define-class (Badge :a => SuperBadge :a))
      (define-class (ChainFD :a :b (:a -> :b)) (step-fd (:a -> :b)))

      (define-type SomeEqPair
        (declare PackEqPair (Eq :a => :a * :a -> SomeEqPair)))

      (declare pack-pair (Eq :a => :a * :a -> SomeEqPair))
      (define (pack-pair x y) (PackEqPair x y))

      (declare same-elements (SomeEqPair -> Boolean))
      (define (same-elements p)
        (match p
          ((PackEqPair x y) (== x y))))

      (define-type (EqWitness :a)
        (declare HasEq (Eq :a => EqWitness :a)))

      (declare eq-with (EqWitness :a * :a * :a -> Boolean))
      (define (eq-with w x y)
        (match w
          ((HasEq) (== x y))))

      (define-type SomeBadgedPair
        (declare PackBadgedPair (forall (:a) ((Badge :a) (Scale :a) => :a * :a -> SomeBadgedPair))))

      (declare pack-badged (forall (:a) ((Badge :a) (Scale :a) => :a * :a -> SomeBadgedPair)))
      (define (pack-badged x y) (PackBadgedPair x y))

      (declare pack-badged-higher-order (forall (:a) ((Badge :a) (Scale :a) => :a * :a -> SomeBadgedPair)))
      (define (pack-badged-higher-order x y)
        (let ((ctor PackBadgedPair))
          (ctor x y)))

      (declare eval-badged-pair (Badge :b => SomeBadgedPair * :b -> Integer))
      (define (eval-badged-pair pair _unrelated)
        (match pair
          ((= _whole (PackBadgedPair x y))
           (let ((combine (fn (z) (+ (badge x) (scale z)))))
             (combine y)))))

      (define-type (BadgeWitness :a)
        (declare HasBadge (Badge :a => BadgeWitness :a)))

      (define-type (SuperBadgeWitness :a)
        (declare HasSuperBadge (SuperBadge :a => SuperBadgeWitness :a)))

      (declare make-badge-witness (Badge :a => Void -> BadgeWitness :a))
      (define (make-badge-witness) HasBadge)

      (declare eval-badge-witness (Badge :b => BadgeWitness :a * :a * :b -> Integer))
      (define (eval-badge-witness w x _unrelated)
        (match w
          ((HasBadge) (badge x))))

      (declare eval-super-badge-witness (Badge :b => SuperBadgeWitness :a * :a * :b -> Integer))
      (define (eval-super-badge-witness w x _unrelated)
        (match w
          ((HasSuperBadge) (badge x))))

      (declare eval-badge-witness-param (Badge :b => BadgeWitness :a * :a * :b -> Integer))
      (define (eval-badge-witness-param (HasBadge) x _unrelated)
        (badge x))

      (define-type SomeNum
        (declare PackNum (Num :a => :a -> SomeNum)))

      (define-type (NumWitness :a)
        (declare HasNum (Num :a => NumWitness :a)))

      (declare packed-zero? (SomeNum -> Boolean))
      (define (packed-zero? p)
        (match p
          ((PackNum 0) True)
          ((PackNum _) False)))

      (inline)
      (declare inlined-packed-zero? (SomeNum -> Boolean))
      (define (inlined-packed-zero? p)
        (match p
          ((PackNum 0) True)
          (_ False)))

      (declare call-inlined-packed-zero? (Integer -> Boolean))
      (define (call-inlined-packed-zero? n)
        (inlined-packed-zero? (PackNum n)))

      (define-type MyNum (MkMyNum Integer))
      (define-instance (Eq MyNum)
        (define (== (MkMyNum a) (MkMyNum b)) (== a b)))
      (define-instance (Num MyNum)
        (define (+ (MkMyNum a) (MkMyNum b)) (MkMyNum (+ a b)))
        (define (- (MkMyNum a) (MkMyNum b)) (MkMyNum (- a b)))
        (define (* (MkMyNum a) (MkMyNum b)) (MkMyNum (* a b)))
        (define (fromInt n) (MkMyNum n)))
      (define-type (MaybeSame :a :b)
        (declare IsSame (MaybeSame :a :a))
        (declare NotSame (MaybeSame :a :b)))
      (define-type (GuardedNumPack :x)
        (declare MkGuardedNumPack (Num :a => :x * MaybeSame :a :x -> GuardedNumPack :x)))
      (declare guarded-num-zero? (GuardedNumPack :x -> Boolean))
      (define (guarded-num-zero? p)
        (match p
          ((MkGuardedNumPack 0 (IsSame)) True)
          (_ False)))

      (define-class (DecoderFD :k :v (:k -> :v)) (decode-key (:k -> :v)))
      (define-class (RenderVal :v) (render-val (:v -> String)))
      (define-type GroundDecoderPack
        (declare MkGroundDecoderPack ((DecoderFD Integer :v) (RenderVal :v) => GroundDecoderPack)))
      (declare run-ground-decoder (GroundDecoderPack -> String))
      (define (run-ground-decoder p)
        (match p
          ((MkGroundDecoderPack) (render-val (decode-key (the Integer 1))))))

      (define-class (PushColl :c :e (:c -> :e)) (push-elem (:c * :e -> :c)))
      (define-type (BoxPushColl :e)
        (declare MkBoxPushColl (PushColl :c :e => :c -> BoxPushColl :e)))
      (define (push-42 bc)
        (match bc
          ((MkBoxPushColl c)
           (progn (push-elem c (the Integer 42)) (values)))))

      (declare shared-join-packed-num (Tuple SomeNum Boolean -> Integer))
      (define (shared-join-packed-num p)
        (match p
          ((Tuple (PackNum 1) (True)) 10)
          ((Tuple (PackNum 2) (False)) 20)
          (_ 30)))

      (declare witnessed-zero? (:a * NumWitness :a -> Boolean))
      (define (witnessed-zero? x w)
        (match (Tuple x w)
          ((Tuple 0 (HasNum)) True)
          (_ False)))

      (declare param-witness-add (:a * :a * NumWitness :a -> :a))
      (define (param-witness-add x y (HasNum)) (+ x y))

      (define-type (SomeChain :c)
        (declare PackChain ((ChainFD :a :b) (ChainFD :b :c) => :a -> SomeChain :c)))

      (declare run-chain (SomeChain :c -> :c))
      (define (run-chain p)
        (match p
          ((PackChain x) (step-fd (step-fd x)))))

      (define-class (DefVal :a) (def-val :a))
      (define-type (DefWitness :a)
        (declare HasDefVal (DefVal :a => DefWitness :a)))

      (declare read-def-witness (DefVal :b => DefWitness :a * :b -> :a))
      (define (read-def-witness w _unrelated)
        (let ((r (match w ((HasDefVal) def-val))))
          r))

      (define-class (CollFD :c :e (:c -> :e)) (cfirst (:c -> :e)))
      (define-class (CollFD :c :e => SeqWithHiddenElem :c) (slen (:c -> UFix)))
      (define-type (CW :c :e)
        (declare HasCW (CollFD :c :e => :c -> CW :c :e))
        (declare NoCW (CW :c :e)))
      (define-type SomeSeq
        (declare PackSeq (SeqWithHiddenElem :c => :c -> SomeSeq)))

      (define (pick-cw w d)
        (match w
          ((HasCW c) (cfirst c))
          ((NoCW) d)))

      (define (unwrap-cw w)
        (match w
          ((HasCW c) (cfirst c))))

      (declare some-seq-len (SomeSeq -> UFix))
      (define (some-seq-len p)
        (match p
          ((PackSeq c) (slen c))))

      (define-class (KeyFD :k :v (:k -> :v)))
      (define-type (KeyWitness :k)
        (declare HasKeyWitness ((KeyFD :k :y) (Into :y String) => KeyWitness :k)))

      (declare format-keyed-match (KeyFD :k :x => KeyWitness :k * :x -> String))
      (define (format-keyed-match w x)
        (match w
          ((HasKeyWitness) (into x))))

      (declare format-keyed-param (KeyFD :k :x => KeyWitness :k * :x -> String))
      (define (format-keyed-param (HasKeyWitness) x)
        (into x))

      (define-type (KeyedCollWitness :k)
        (declare HasKeyedColl ((KeyFD :k :y) (CollFD :y String) => KeyedCollWitness :k)))

      (declare take-keyed-coll (KeyFD :k :x => KeyedCollWitness :k * :x -> String))
      (define (take-keyed-coll w x)
        (match w
          ((HasKeyedColl) (cfirst x))))

      (define-class (KeyFD :k :x => TwoOutFD :k :x :y (:k -> :x :y))
        (ask-two-out (:k * :x -> :y)))

      (define-type (TwoOutWitness :k)
        (declare MkTwoOutWitness ((TwoOutFD :k :h1 :h2) (RenderVal :h2) => TwoOutWitness :k)))

      (declare lookup-two-out (KeyFD :k :x => TwoOutWitness :k * :k * :x -> String))
      (define (lookup-two-out w k x)
        (match w
          ((MkTwoOutWitness) (render-val (ask-two-out k x)))))

      (define (lookup-two-out-rankn)
        (the (forall (:k :x) (KeyFD :k :x => TwoOutWitness :k * :k * :x -> String))
             (fn (w k x)
               (match w
                 ((MkTwoOutWitness) (render-val (ask-two-out k x)))))))

      (define-type (MaybeBoolKey :k)
        (declare YesBoolKey (TwoOutFD :k Boolean Integer => MaybeBoolKey :k))
        (declare NoBoolKey (MaybeBoolKey :k)))

      (declare lookup-maybe-bool-key (KeyFD :k :x => MaybeBoolKey :k * :k * :x -> Tuple :x String))
      (define (lookup-maybe-bool-key m k x)
        (match m
          ((YesBoolKey) (Tuple x (into (ask-two-out k x))))
          ((NoBoolKey) (Tuple x \"none\"))))

      (define-type (SameType :a :b)
        (declare ReflType (SameType :a :a)))

      (define-type (DecoderPack :k)
        (declare MkDecoderPack ((DecoderFD :k :v) (RenderVal :v) => DecoderPack :k)))

      (declare run-refl-ba (DecoderPack :a * SameType :b :a * :b -> String))
      (define (run-refl-ba p same x)
        (match p
          ((MkDecoderPack)
           (match same
             ((ReflType) (render-val (decode-key x)))))))

      (declare abstract-head-witness-zero? (Tuple3 :v :x (MaybeSame :v (NumWitness :x)) -> Boolean))
      (define (abstract-head-witness-zero? t)
        (match t
          ((Tuple3 (HasNum) 0 (IsSame)) True)
          (_ False)))

      (define-class (ColKey :tag :key (:tag -> :key)))
      (define-class (ColKey :tag :key => HasColKey :tag))
      (define-class ((ColKey :tag :key) (Num :key) => NumColKey :tag :key))
      (define-type (ColEnv :t1 :t2)
        (declare MkColEnv ((HasColKey :t1) (NumColKey :t2 :k2) (ColKey :t1 :k1)
                           => :k1 * MaybeSame :t1 :t2 -> ColEnv :t1 :t2)))

      (declare col-env-one? (ColEnv :t1 :t2 -> Boolean))
      (define (col-env-one? e)
        (match e
          ((MkColEnv 1 (IsSame)) True)
          (_ False)))

      (define-class (ColVal :key :val (:key -> :val)))
      (define-class ((ColKey :tag :key) (ColVal :key :val) => HiddenColVal :tag :val))
      (define-class ((ColKey :tag :key) (ColVal :key :val) (Num :val) => HiddenNumColVal :tag :val))
      (define-type (HiddenColEnv :t1 :t2)
        (declare MkHiddenColEnv ((HiddenColVal :t1 :v1) (HiddenNumColVal :t2 :v2)
                                 => :v1 * MaybeSame :t1 :t2 -> HiddenColEnv :t1 :t2)))

      (declare hidden-col-env-one? (HiddenColEnv :t1 :t2 -> Boolean))
      (define (hidden-col-env-one? e)
        (match e
          ((MkHiddenColEnv 1 (IsSame)) True)
          (_ False)))

      (define-class (FunFD :k :f (:k -> :f))
        (make-fun-fd (:k -> :f)))

      (define-type (FunFDWitness :k)
        (declare MkFunFDWitness ((KeyFD :k :h) (FunFD :k (:h -> :v)) (RenderVal :v) => FunFDWitness :k)))

      (declare lookup-fun-fd (KeyFD :k :x => FunFDWitness :k * :k * :x -> String))
      (define (lookup-fun-fd w k x)
        (match w
          ((MkFunFDWitness) (render-val ((make-fun-fd k) x)))))

      (define-type (CW2 :c :e)
        (declare HasCW2 (CollFD :c :e => :c -> CW2 :c :e))
        (declare NoCW2 (:e -> CW2 :c :e)))

      (define (cw-branch-outer-index w)
        (match w
          ((HasCW2 c) (+ (cfirst c) (the Integer 1)))
          ((NoCW2 x) (if (== x \"\") 0 1))))

      (declare same-val (:a * :a -> :a))
      (define (same-val x _y) x)

      (define (cw-branch-outer-param w y)
        (match w
          ((HasCW2 c) (let ((_ignored (same-val y (cfirst c)))) 0))
          ((NoCW2 x) (if (== x \"\") (if (== y (the Integer 5)) 0 1) 1))))

      (define-type SomeThingExist (declare MkSomeThingExist (:z -> SomeThingExist)))
      (declare e-len-exist (SeqWithHiddenElem :c => :c * SomeThingExist -> UFix))
      (define (e-len-exist c s)
        (match s
          ((MkSomeThingExist _) (slen c))))

      (define-type (CW5 :c :e)
        (declare HasCW5 (CollFD :c (List :e) => :c * :z -> CW5 :c :e))
        (declare NoCW5 (:e -> CW5 :c :e)))

      (define (cw5-outer-with-exist w ys)
        (let ((n (coalton/list:length ys)))
          (match w
            ((HasCW5 c _) (let ((_ignored (same-val ys (cfirst c)))) n))
            ((NoCW5 x) (if (== x \"\") (+ n (coalton/list:length (the (List Integer) ys))) n)))))

      (define-type (FunFDMultiWitness :k)
        (declare MkFunFDMultiWitness ((KeyFD :k :h) (FunFD :k (:h -> Boolean * String)) => FunFDMultiWitness :k)))

      (define (discard-fun-fd-multi-rankn)
        (the (forall (:k :x) (KeyFD :k :x => FunFDMultiWitness :k * :k * :x -> Unit))
             (fn (w k x)
               (match w
                 ((MkFunFDMultiWitness)
                  ((make-fun-fd k) x)
                  Unit)))))

      (define-class (Fd3 :k :tag :out (:k -> :out))
        (use-fd3 (:k * :tag * :out -> Unit)))
      (define-type (TwoWithHidden :a)
        (declare LeftWH (Fd3 :a :h Integer => :h -> TwoWithHidden :a))
        (declare RightWH (Fd3 :a :h String => :h -> TwoWithHidden :a)))
      (declare same-wh (TwoWithHidden :a * :a -> Unit))
      (define (same-wh _ _) Unit)
      (define (f-wh t k out)
        (let _ = (same-wh t k))
        (match t
          ((LeftWH _h) (use-fd3 k True out))
          ((RightWH _h) (use-fd3 k True out))))

      (define-type (MaybeCW4 :c)
        (declare HasCW4 (CollFD :c :e => :c -> MaybeCW4 :c))
        (declare NoCW4 (:c -> MaybeCW4 :c)))
      (define (check-cw4 w y)
        (match w
          ((HasCW4 c) (let ((_ignored (same-val y (cfirst c)))) 0))
          ((NoCW4 c) (let ((_ignored (same-val y (cfirst c)))) 1))))

      (declare ok-cw4-match (forall (:c :e) (CollFD :c :e => MaybeCW4 :c -> :e)))
      (define (ok-cw4-match w)
        (match w
          ((HasCW4 c) (cfirst c))
          ((NoCW4 c) (cfirst c))))

      (define-struct (ProbeHolder :k) (key :k))
      (define-struct (ProbeRow :k) (label Integer) (tag :k))
      (define-class (ProbeLookup :k :r (:k -> :r))
        (get-probe (:k -> :r)))
      (define-type SomeProbeBox
        (declare MkSomeProbeBox (ProbeLookup :k (ProbeRow :k) => ProbeHolder :k -> SomeProbeBox)))
      (declare read-probe-label (SomeProbeBox -> Integer))
      (define (read-probe-label b)
        (match b
          ((MkSomeProbeBox h) (.label (get-probe (.key h))))))

      (define-type (WrapProbe :k) (WrapProbe :k))
      (define-class (ReadProbe :w :v (:w -> :v))
        (read-probe (:w -> :v)))
      (define-instance (DecoderFD :k :v => ReadProbe (WrapProbe :k) :v)
        (define (read-probe (WrapProbe k)) (decode-key k)))
      (define-type SomeWrappedProbe
        (declare PackWrappedProbe ((DecoderFD :k :v) (RenderVal :v) => :k -> SomeWrappedProbe)))
      (declare run-wrapped-probe (SomeWrappedProbe -> String))
      (define (run-wrapped-probe p)
        (match p
          ((PackWrappedProbe k) (render-val (read-probe (WrapProbe k))))))

      (declare run-ground-wrapped-probe (GroundDecoderPack * ProbeHolder Integer -> String))
      (define (run-ground-wrapped-probe p h)
        (match p
          ((MkGroundDecoderPack)
           (let _ = (render-val (decode-key (.key h))))
           (render-val (read-probe (WrapProbe (the Integer 1)))))))

      (define-class (ReadProbeRow :w :r (:w -> :r))
        (read-probe-row (:w -> :r)))
      (define-instance (ProbeLookup :k :r => ReadProbeRow (WrapProbe :k) :r)
        (define (read-probe-row (WrapProbe k)) (get-probe k)))
      (declare read-wrapped-probe-label (SomeProbeBox -> Integer))
      (define (read-wrapped-probe-label b)
        (match b
          ((MkSomeProbeBox h) (.label (read-probe-row (WrapProbe (.key h)))))))

      (define-type SomeTwoStepProbe
        (declare PackTwoStepProbe ((DecoderFD :k1 :k2) (DecoderFD :k2 :v) (RenderVal :v)
                                   => :k1 -> SomeTwoStepProbe)))
      (declare run-two-step-probe (SomeTwoStepProbe -> String))
      (define (run-two-step-probe p)
        (match p
          ((PackTwoStepProbe k1)
           (render-val (read-probe (WrapProbe (read-probe (WrapProbe k1))))))))

      (define-class (ShowableVal :a)
        (show-val (:a -> String)))
      (define-class (FormatAsVal :a :out (:a -> :out))
        (format-as-val (:a -> :out)))
      (define-instance (ShowableVal :a => FormatAsVal :a String)
        (define (format-as-val x) (show-val x)))
      (define-type SomeShowableVal
        (declare PackShowableVal (ShowableVal :a => :a -> SomeShowableVal)))
      (declare into-format-some-val (SomeShowableVal -> String))
      (define (into-format-some-val s)
        (match s
          ((PackShowableVal x) (into (format-as-val x)))))

      (define-class (PairFD :c :h :e (:c -> :e))
        (pfirst (:c * :h -> :e)))
      (define-instance (CollFD :c :e => PairFD :c :h :e)
        (define (pfirst c _h) (cfirst c)))
      (define-type (MaybePCW :c)
        (declare HasPCW (PairFD :c :h :e => :c * :h -> MaybePCW :c))
        (declare NoPCW (:c * Boolean -> MaybePCW :c)))
      (define (check-pcw w y)
        (match w
          ((HasPCW c h) (let ((_ignored (same-val y (pfirst c h)))) 0))
          ((NoPCW c b) (let ((_ignored (same-val y (pfirst c b)))) 1))))

      (define-type (OuterPCW :c :e)
        (declare MkOuterPCW (PairFD :c :h :e => :h -> OuterPCW :c :e)))
      (declare ok-nested-pcw (forall (:c :e) (OuterPCW :c :e * MaybePCW :c -> :e)))
      (define (ok-nested-pcw ow mw)
        (match ow
          ((MkOuterPCW h1)
           (match mw
             ((HasPCW c _h2) (pfirst c h1))
             ((NoPCW c _b) (pfirst c h1))))))

      (define-type (TaggedColl :t :c) (TaggedColl :t :c))
      (define-instance (CollFD :c :e => CollFD (TaggedColl :t :c) :e)
        (define (cfirst (TaggedColl _ c)) (cfirst c)))
      (define-type (TwoTagged :c)
        (declare LeftTagged (CollFD (TaggedColl :h :c) Integer => :h * :c -> TwoTagged :c))
        (declare RightTagged (CollFD (TaggedColl :h :c) String => :h * :c -> TwoTagged :c)))
      (define (f-tagged t out)
        (match t
          ((LeftTagged h c) (let ((_ignored (same-val out (cfirst (TaggedColl h c))))) 0))
          ((RightTagged h c) (let ((_ignored (same-val out (cfirst (TaggedColl h c))))) 1))))

      (declare repack-eq-optional (SomeEqPair -> SomeEqPair))
      (define (repack-eq-optional p)
        (match p
          ((PackEqPair x y) (PackEqPair (Some x) (Some y)))))

      (declare check-pcw-decl2 (forall (:c :e) (CollFD :c :e => MaybePCW :c -> :e)))
      (define (check-pcw-decl2 w)
        (match w
          ((HasPCW c _h) (pfirst c True))
          ((NoPCW c b) (pfirst c b))))

      (define (check-pcw-local2 w)
        (match w
          ((HasPCW c _h) (let ((_x (pfirst c True))) 0))
          ((NoPCW c b) (let ((_x (pfirst c b))) 1))))

      (define (use-pcw-mono w)
        (let ((r (match w
                   ((HasPCW c h) (let ((_v (pfirst c h)) (_o (pfirst c True))) c))
                   ((NoPCW c b) (let ((_o (pfirst c b))) c)))))
          (the (List Integer) r)))

      (define-class (ExtraProbe :k)
        (extra-probe (:k -> Integer)))
      (define-class (ReadProbeExtra :w :v (:w -> :v))
        (read-probe-extra (:w -> :v)))
      (define-instance ((DecoderFD :k :v) (ExtraProbe :k) => ReadProbeExtra (WrapProbe :k) :v)
        (define (read-probe-extra (WrapProbe k))
          (let _ = (extra-probe k))
          (decode-key k)))
      (declare tie-decoder-pack (DecoderPack :b * MaybeSame :a :b * :a -> Unit))
      (define (tie-decoder-pack _ _ _) Unit)
      (define (run-maybe-same-extra p ms x)
        (let _ = (tie-decoder-pack p ms x))
        (match p
          ((MkDecoderPack)
           (match ms
             ((IsSame) (render-val (read-probe-extra (WrapProbe x))))
             ((NotSame) \"not-same\")))))

      (define-class (StepA :k :mid (:k -> :mid))
        (step-a (:k -> :mid)))
      (define-class (StepB :mid :out (:mid -> :out))
        (step-b (:mid -> :out)))
      (define-class ((StepA :k :mid) (StepB :mid :out) => CombinedSteps :k :out)
        (run-combined-steps (:k -> :out)))
      (declare test-combined-steps ((StepA :k :m) (StepB :m :out) (CombinedSteps :k :out) => :k -> Integer))
      (define (test-combined-steps k)
        (let ((_x (run-combined-steps k)))
          0))

      (define-class (TwoStepProbe :w :v (:w -> :v))
        (two-step-probe (:w -> :v)))
      (define-instance ((DecoderFD :k :m) (DecoderFD :m :v) => TwoStepProbe (WrapProbe :k) :v)
        (define (two-step-probe (WrapProbe k))
          (decode-key (decode-key k))))
      (declare run-two-step-instance (SomeTwoStepProbe -> String))
      (define (run-two-step-instance p)
        (match p
          ((PackTwoStepProbe k1)
           (render-val (two-step-probe (WrapProbe k1))))))

      (define-type (WrapN :k) (WrapN :k))
      (define-class (ReadN :w :v (:w -> :v))
        (read-n (:w -> :v)))
      (define-instance (ReadN :k :v => ReadN (WrapN :k) :v)
        (define (read-n (WrapN k)) (read-n k)))
      (define-type ReadNPack
        (declare MkReadNPack ((ReadN Integer :v) (RenderVal :v) => ReadNPack)))
      (declare run-nine-wrap-probe (ReadNPack -> String))
      (define (run-nine-wrap-probe p)
        (match p
          ((MkReadNPack)
           (render-val
            (read-n
             (WrapN (WrapN (WrapN (WrapN (WrapN
              (WrapN (WrapN (WrapN (WrapN (the Integer 1)))))))))))))))

      (define-type SomeOrdPair (declare PackOrdPair (Ord :a => :a * :a -> SomeOrdPair)))
      (inline)
      (declare helper-eq-twice (Eq :a => :a * :a -> Tuple SomeEqPair Boolean))
      (define (helper-eq-twice x y)
        (Tuple (PackEqPair (Some x) (Some y)) (== x y)))
      (declare caller-ord (SomeOrdPair -> Tuple SomeEqPair Boolean))
      (define (caller-ord p)
        (match p
          ((PackOrdPair x y) (helper-eq-twice x y))))

      (define-type SomeCombined
        (declare PackCombined ((CombinedSteps :k :v) (RenderVal :v) => :k -> SomeCombined)))
      (declare run-some-combined (SomeCombined -> String))
      (define (run-some-combined p)
        (match p
          ((PackCombined k) (render-val (run-combined-steps k)))))

      (define-class (MultiFD :k :a :b (:k -> :a :b))
        (ask-multi-fd (:k -> Tuple :a :b)))
      (define-type SomeMultiFD
        (declare PackMultiFD (MultiFD :k Integer :y => :k -> SomeMultiFD)))
      (declare discard-multi-fd (SomeMultiFD -> Integer))
      (define (discard-multi-fd p)
        (match p
          ((PackMultiFD k)
           (match (ask-multi-fd k)
             ((Tuple n _) n)))))

      (declare run-two-step-with-keys (KeyWitness :t * KeyWitness :t * SomeTwoStepProbe -> String))
      (define (run-two-step-with-keys w1 w2 p)
        (match w1
          ((HasKeyWitness)
           (match w2
             ((HasKeyWitness)
              (match p
                ((PackTwoStepProbe k1)
                 (render-val (two-step-probe (WrapProbe k1))))))))))

      (define-class (StepWrap1 :k :mid (:k -> :mid))
        (step-wrap-1 (:k -> :mid)))
      (define-class (StepWrap2 :mid :v (:mid -> :v))
        (step-wrap-2 (:mid -> :v)))
      (define-instance (DecoderFD :m :v => StepWrap2 (WrapProbe :m) :v)
        (define (step-wrap-2 (WrapProbe m)) (decode-key m)))
      (define-class (TwoStepWrap :w :v (:w -> :v))
        (two-step-wrap (:w -> :v)))
      (define-instance ((StepWrap1 :k :mid) (StepWrap2 :mid :v) => TwoStepWrap (WrapProbe :k) :v)
        (define (two-step-wrap (WrapProbe k))
          (step-wrap-2 (step-wrap-1 k))))
      (define-type SomeTwoStepWrap
        (declare PackTwoStepWrap ((StepWrap1 :k (WrapProbe :m)) (DecoderFD :m :v) (RenderVal :v)
                                  => :k -> SomeTwoStepWrap)))
      (declare run-two-step-wrap (SomeTwoStepWrap -> String))
      (define (run-two-step-wrap p)
        (match p
          ((PackTwoStepWrap k)
           (render-val (two-step-wrap (WrapProbe k))))))

      (define-class (GlobalFD :c :m (:c -> :m))
        (global-fd (:c -> :m)))
      (define-instance (GlobalFD Integer String)
        (define (global-fd _) \"abc\"))
      (define-class (HiddenCheck :h :m)
        (check-hidden (:h * :m -> Integer)))
      (define-class (MyGlobalCheck :w :h)
        (run-my-global-check (:w * :h -> Integer)))
      (define-instance ((GlobalFD :c :m) (HiddenCheck :h :m) => MyGlobalCheck (WrapProbe :c) :h)
        (define (run-my-global-check (WrapProbe c) h)
          (check-hidden h (global-fd c))))
      (define-type SomeHiddenCheck
        (declare MkSomeHiddenCheck (HiddenCheck :h String => :h -> SomeHiddenCheck)))
      (declare call-my-global-check (SomeHiddenCheck -> Integer))
      (define (call-my-global-check s)
        (match s
          ((MkSomeHiddenCheck h)
           (run-my-global-check (WrapProbe (the Integer 7)) h))))

      (define-class (UseMid :m :v (:m -> :v))
        (use-mid (:m -> :v)))
      (define-class (WrapTwo :w :v (:w -> :v))
        (wrap-two (:w -> :v)))
      (define-instance ((CombinedSteps :k :m) (UseMid :m :v) => WrapTwo (WrapProbe :k) :v)
        (define (wrap-two (WrapProbe k)) (use-mid (run-combined-steps k))))
      (define-type SomeStepPack
        (declare MkSomeStepPack ((CombinedSteps :k :h2) (UseMid :h2 :v) (RenderVal :v) => :k -> SomeStepPack)))
      (declare run-step-pack (SomeStepPack -> String))
      (define (run-step-pack p)
        (match p
          ((MkSomeStepPack k) (render-val (wrap-two (WrapProbe k))))))

      (define-class (StepWrap0 :k :m (:k -> :m))
        (step-wrap-0 (:k -> :m)))
      (define-class (StepWrap1B :w :m (:w -> :m))
        (step-wrap-1b (:w -> :m)))
      (define-instance (StepWrap0 :k :m => StepWrap1B (WrapProbe :k) :m)
        (define (step-wrap-1b (WrapProbe k)) (step-wrap-0 k)))
      (define-class (StepWrap2B :m :v (:m -> :v))
        (step-wrap-2b (:m -> :v)))
      (define-class (TwoStepWrapB :w :v (:w -> :v))
        (two-step-wrap-b (:w -> :v)))
      (define-instance ((StepWrap1B :k :m) (StepWrap2B :m :v) => TwoStepWrapB (WrapProbe :k) :v)
        (define (two-step-wrap-b (WrapProbe k))
          (step-wrap-2b (step-wrap-1b k))))
      (define-type SomeTwoStepWrapB
        (declare PackTwoStepWrapB ((StepWrap0 :k :m) (StepWrap2B :m :v) (RenderVal :v) => :k -> SomeTwoStepWrapB)))
      (declare run-two-step-wrap-b (SomeTwoStepWrapB -> String))
      (define (run-two-step-wrap-b p)
        (match p
          ((PackTwoStepWrapB k)
           (render-val (two-step-wrap-b (WrapProbe (WrapProbe k)))))))

      (define-class (PairStep :k :p (:k -> :p))
        (pair-step (:k -> :p)))
      (define-class (UsePairVal :m)
        (use-pair-val (:m -> String)))
      (define-class (RunPair :w :k)
        (run-pair (:w * :k -> String)))
      (define-instance ((PairStep :k (Tuple :y :m)) (UsePairVal :m) => RunPair (WrapProbe :y) :k)
        (define (run-pair (WrapProbe _) k)
          (match (pair-step k)
            ((Tuple _ m) (use-pair-val m)))))
      (define-type (PairW1 :k)
        (declare MkPairW1 (KeyFD :k :y1 => :y1 -> PairW1 :k)))
      (define-type (PairW2 :k)
        (declare MkPairW2 ((KeyFD :k :y2) (PairStep :k (Tuple :y2 :m)) (UsePairVal :m) => PairW2 :k)))
      (declare call-two-existentials (PairW1 :k * PairW2 :k * :k -> String))
      (define (call-two-existentials w1 w2 k)
        (match w1
          ((MkPairW1 y1)
           (match w2
             ((MkPairW2) (run-pair (WrapProbe y1) k))))))

      (declare reflect-box-inside (SomeProbeBox -> coalton/types:TypeScheme))
      (define (reflect-box-inside b)
        (match b
          ((MkSomeProbeBox h) (coalton:type-of (.label (get-probe (.key h)))))))

      (define-class (BarFD :a :b (:a -> :b))
        (use-bar-fd (:a * :b -> Integer)))
      (define-type (BarWitness :a)
        (declare MkBarWitness (BarFD :a String => BarWitness :a)))
      (define-type OuterBarBox
        (declare MkOuterBar (:h * BarWitness :h -> OuterBarBox)))
      (define (test-nested-witness-bar box y)
        (match box
          ((MkOuterBar h w)
           (match w
             ((MkBarWitness) (use-bar-fd h y))))))

      (define-type (WrapP :a) (WrapP :a))
      (define-class (StepW :k :w (:k -> :w))
        (step-w (:k -> :w)))
      (define-instance (StepW Boolean (WrapP Boolean))
        (define (step-w b) (WrapP b)))
      (define-class (Step2P :mid :v (:mid -> :v))
        (step-2p (:mid -> :v)))
      (define-instance (Step2P Boolean Integer)
        (define (step-2p _) 42))
      (define-class ((StepW :k (WrapP :mid)) (Step2P :mid :v) => BigGiven :k :v (:k -> :v))
        (big-given (:k -> :v)))
      (define-class (ProduceWrap :w1 :t :w2 (:w1 :t -> :w2))
        (produce-wrap (:w1 * :t -> :w2)))
      (define-instance (ProduceWrap (WrapP :x) (WrapP :a) (WrapP :a))
        (define (produce-wrap _ t) t))
      (define-class (RunBig :w :z)
        (run-big (:w * :z -> Integer)))
      (define-instance ((StepW :k :w) (ProduceWrap :w (WrapP :m) :w) (Step2P :m Integer) => RunBig (WrapP :k) :z)
        (define (run-big (WrapP k) _)
          (let ((w (step-w k))
                (wm (WrapP (lisp (-> :m) () 0)))
                (_ignored (produce-wrap w wm)))
            (match wm
              ((WrapP m) (step-2p m))))))
      (define-type DummyExist
        (declare MkDummy ((Step2P :z Integer) => :z -> DummyExist)))
      (declare use-big-with-dummy (BigGiven :k Integer => :k * DummyExist -> Integer))
      (define (use-big-with-dummy k d)
        (match d
          ((MkDummy z) (run-big (WrapP k) z))))

      (define-type (MayBeStr :b)
        (declare IsStr (MayBeStr String))
        (declare NotStr (MayBeStr :b)))
      (define-type (OuterBar2 :b)
        (declare MkOuterBar2 (BarFD :h :b => :h * MayBeStr :b -> OuterBar2 :b)))
      (declare run-outer-bar2 (OuterBar2 :b -> Integer))
      (define (run-outer-bar2 ob)
        (match ob
          ((MkOuterBar2 h mbs)
           ((fn (y)
              (match mbs
                ((IsStr) (use-bar-fd h y))
                ((NotStr) (if (== y \"\") 0 1))))
            \"abc\"))))

      (define-class (BridgeHK :h :k (:h -> :k))
        (bridge-hk (:h -> :k)))
      (define-class (KeyOut :k :out (:k -> :out))
        (key-out (:k -> :out)))
      (define-class (UseHY :h :out)
        (use-hy (:h * :out -> Integer)))
      (define-class ((BridgeHK :h :k) (KeyOut :k :out) (UseHY :h :out) => CombinedHY :h :out)
        (use-combined-hy (:h * :out -> Integer)))
      (define-instance ((BridgeHK :h :k) (KeyOut :k :out) (UseHY :h :out) => CombinedHY :h :out)
        (define (use-combined-hy h out)
          (use-hy h out)))
      (define-type SingleHYPack
        (declare MkSingleHYPack ((BridgeHK :h :k) (KeyOut :k String) (UseHY :h String) => :h -> SingleHYPack)))
      (define (test-single-pack p y)
        (match p
          ((MkSingleHYPack h) (use-combined-hy h y))))

      (define-type (PairW3 :k)
        (declare MkPairW3 ((KeyFD :k :h) (PairStep :k :h) => :k -> PairW3 :k)))
      (define-type (PairW4 :k)
        (declare MkPairW4 ((KeyFD :k (Tuple :y :b)) (UsePairVal :b) => :y -> PairW4 :k)))
      (declare call-equated-pair-witness (PairW3 :k * PairW4 :k -> String))
      (define (call-equated-pair-witness w3 w4)
        (match w3
          ((MkPairW3 k)
           (match w4
             ((MkPairW4 y) (run-pair (WrapProbe y) k))))))

      (declare reflect-two-step-inside (SomeTwoStepProbe -> coalton/types:TypeScheme))
      (define (reflect-two-step-inside p)
        (match p
          ((PackTwoStepProbe k1)
           (coalton:type-of (render-val (two-step-probe (WrapProbe k1)))))))

      (declare reflect-two-step-wrap-inside (SomeTwoStepWrap -> coalton/types:TypeScheme))
      (define (reflect-two-step-wrap-inside p)
        (match p
          ((PackTwoStepWrap k1)
           (coalton:type-of (render-val (two-step-wrap (WrapProbe k1)))))))

      (define-class (KeyFD :k :v => ViewKeyFD :k :v))
      (define-instance (KeyFD :k :v => ViewKeyFD :k :v))
      (declare run-view-key-fd ((ViewKeyFD :a :x) (ViewKeyFD :b :y) (RenderVal :y) => MaybeSame :a :b * :x -> String))
      (define (run-view-key-fd s x)
        (match s
          ((IsSame) (render-val x))
          ((NotSame) \"\")))

      (define-class (GlobalHelperFD :a :m (:a -> :m)))
      (define-instance (GlobalHelperFD Integer String))
      (define-class (GivenHelperFD :k :m :out (:k :m -> :out)))
      (define-instance (GivenHelperFD Integer String Integer))
      (define-class (RunHelperFD :w :k :out (:w :k -> :out))
        (run-helper-fd (:w * :k -> :out)))
      (define-instance ((GlobalHelperFD :a :m) (GivenHelperFD :k :m :out) => RunHelperFD (WrapP :a) :k :out)
        (define (run-helper-fd _ _) (lisp (-> :out) () 99)))
      (define-type (HelperWitness :k)
        (declare MkHelperWitness (GivenHelperFD :k String Integer => HelperWitness :k)))
      (declare use-helper-witness (HelperWitness :k * :k -> String))
      (define (use-helper-witness w k)
        (match w
          ((MkHelperWitness) (into (run-helper-fd (WrapP (the Integer 1)) k)))))
      (define-type HelperBox
        (declare MkHelperBox (GivenHelperFD :h String Integer => :h -> HelperBox)))
      (define (use-helper-box b y)
        (match b
          ((MkHelperBox h)
           (== (run-helper-fd (WrapP (the Integer 1)) h) y))))

      (define-class (DecoderFD :k :v => HiddenKeyFD :k))
      (define-instance (DecoderFD :k :v => HiddenKeyFD :k))
      (declare reflect-hidden-key (HiddenKeyFD :k => :k * HelperWitness :i -> coalton/types:TypeScheme))
      (define (reflect-hidden-key k w)
        (coalton:type-of
          (match w
            ((MkHelperWitness) (decode-key k)))))

      (define-class ((DecoderFD :k :v) (RenderVal :v) => HiddenDecodeRender :k))
      (define-instance ((DecoderFD :k :v) (RenderVal :v) => HiddenDecodeRender :k))
      (define-type (HiddenDecodeRenderWitness :k)
        (declare MkHiddenDecodeRender (HiddenDecodeRender :k => HiddenDecodeRenderWitness :k)))
      (declare run-hidden-decode-render (HiddenDecodeRenderWitness :k * :k -> String))
      (define (run-hidden-decode-render w k)
        (match w
          ((MkHiddenDecodeRender) (render-val (decode-key k)))))

      (define-class (MultiDec :k :v1 :v2 (:k -> :v1 :v2))
        (multi-dec (:k -> Tuple :v1 :v2)))
      (define-instance (MultiDec Integer Integer String)
        (define (multi-dec k) (Tuple k \"ok\")))
      (define-class (RenderPair :v1 :v2)
        (render-pair (Tuple :v1 :v2 -> String)))
      (define-instance (RenderPair Integer String)
        (define (render-pair (Tuple _ s)) s))
      (define-class ((MultiDec :k :v1 :v2) (RenderPair :v1 :v2) => HiddenMultiRender :k))
      (define-instance ((MultiDec :k :v1 :v2) (RenderPair :v1 :v2) => HiddenMultiRender :k))
      (define-type (HiddenMultiWitness :k)
        (declare MkHiddenMulti (HiddenMultiRender :k => HiddenMultiWitness :k)))
      (declare run-hidden-multi (HiddenMultiWitness :k * :k -> String))
      (define (run-hidden-multi w k)
        (match w
          ((MkHiddenMulti) (render-pair (multi-dec k)))))

      (define-class (Step1ChFD :k :m (:k -> :m))
        (step1-ch (:k -> :m)))
      (define-instance (Step1ChFD Integer Boolean)
        (define (step1-ch _) True))
      (define-class (Step2ChFD :m :v (:m -> :v))
        (step2-ch (:m -> :v)))
      (define-instance (Step2ChFD Boolean Integer)
        (define (step2-ch _) 77))
      (define-class ((Step1ChFD :k :m) (Step2ChFD :m :v) (RenderVal :v) => HiddenTwoStepCh :k))
      (define-instance ((Step1ChFD :k :m) (Step2ChFD :m :v) (RenderVal :v) => HiddenTwoStepCh :k))
      (define-type (HiddenTwoStepChWitness :k)
        (declare MkHiddenTwoStepCh (HiddenTwoStepCh :k => HiddenTwoStepChWitness :k)))
      (declare run-hidden-two-step-ch (HiddenTwoStepChWitness :k * :k -> String))
      (define (run-hidden-two-step-ch w k)
        (match w
          ((MkHiddenTwoStepCh) (render-val (step2-ch (step1-ch k))))))

      (define-struct (BoxStructVal :v) (val :v))
      (define-instance (DecoderFD Boolean (BoxStructVal Integer))
        (define (decode-key _) (BoxStructVal 42)))
      (define-class ((DecoderFD :k (BoxStructVal :v)) (RenderVal :v) => HiddenBoxRender :k))
      (define-instance ((DecoderFD :k (BoxStructVal :v)) (RenderVal :v) => HiddenBoxRender :k))
      (define-type (HiddenBoxWitness :k)
        (declare MkHiddenBox (HiddenBoxRender :k => HiddenBoxWitness :k)))
      (declare reflect-hidden-box (HiddenBoxWitness :k * :k -> coalton/types:TypeScheme))
      (define (reflect-hidden-box w k)
        (coalton:type-of
          (match w
            ((MkHiddenBox) (render-val (.val (decode-key k)))))))

      (declare reflect-discarded (HiddenDecodeRenderWitness :k * :k -> coalton/types:TypeScheme))
      (define (reflect-discarded w k)
        (coalton:type-of
          (match w
            ((MkHiddenDecodeRender) (progn (decode-key k) Unit)))))

      (declare reflect-discarded-inside (HiddenDecodeRenderWitness :k * :k -> coalton/types:TypeScheme))
      (define (reflect-discarded-inside w k)
        (match w
          ((MkHiddenDecodeRender)
           (coalton:type-of (progn (decode-key k) Unit)))))

      (declare reflect-with-match (HiddenDecodeRenderWitness :k * :k -> coalton/types:TypeScheme))
      (define (reflect-with-match w k)
        (coalton:type-of
          (match w
            ((MkHiddenDecodeRender)
             (let ((v (decode-key k)))
               (Tuple (render-val v) v))))))

      (define-instance (DecoderFD (Tuple Integer Integer) Integer)
        (define (decode-key (Tuple a b)) (+ a b)))
      (declare f-visible-intermediate ((DecoderFD (Tuple :a :b) :v) (RenderVal :v) => MaybeSame :a :b * :a -> String))
      (define (f-visible-intermediate s a)
        (match s
          ((IsSame) (render-val (decode-key (Tuple a a))))
          ((NotSame) \"\")))

      (define-class (FooAccFD :k :m :x (:k -> :m))
        (call-foo-acc (:k * (:m -> :x) -> :m)))
      (define-class (RenderMVal :m)
        (render-m-val (:m -> String)))
      (define-struct (BoxIntField :h) (field Integer))
      (define-instance (FooAccFD Integer (BoxIntField Boolean) Integer)
        (define (call-foo-acc _ _) (BoxIntField 42)))
      (define-instance (RenderMVal (BoxIntField Boolean))
        (define (render-m-val (BoxIntField n)) (into n)))
      (define-type (AccWitness :k)
        (declare MkAccWitness ((FooAccFD :k (BoxIntField :h) Integer) (RenderMVal (BoxIntField :h)) => :h -> AccWitness :k)))
      (declare run-acc-foo (AccWitness :k * :k -> String))
      (define (run-acc-foo w k)
        (match w ((MkAccWitness _) (render-m-val (call-foo-acc k .field)))))

      (define-class (StepXFD :m :x (:m -> :x))
        (step-x-fd (:m -> :x)))
      (define-instance (StepXFD (BoxIntField Boolean) Integer)
        (define (step-x-fd (BoxIntField n)) n))
      (define-class ((FooAccFD :k :m :x) (StepXFD :m :x) (RenderMVal :m) => HiddenCoupledFD :k))
      (define-instance ((FooAccFD :k :m :x) (StepXFD :m :x) (RenderMVal :m) => HiddenCoupledFD :k))
      (define-type (HiddenCoupledW :k)
        (declare MkHiddenCoupledW (HiddenCoupledFD :k => HiddenCoupledW :k)))
      (declare run-coupled-foo (HiddenCoupledW :k * :k -> String))
      (define (run-coupled-foo w k)
        (match w ((MkHiddenCoupledW) (render-m-val (call-foo-acc k step-x-fd)))))

      (define-class (GlobalUFD :a :u (:a -> :u)))
      (define-instance (GlobalUFD Integer Integer))
      (define-class (CheckHFD :h :x)
        (do-check-h (:h * :x -> String)))
      (define-instance (CheckHFD Boolean Integer)
        (define (do-check-h _ n) (into (+ n 10))))
      (define-class (RunWrapH :w :h)
        (run-wrap-h (:w * :h -> String)))
      (define-instance ((GlobalUFD :a :u) (FooAccFD :u :m :x) (StepXFD :m :x) (CheckHFD :h :x) => RunWrapH (WrapP :a) :h)
        (define (run-wrap-h _ h) (do-check-h h (lisp (-> :x) () 5))))
      (define-type SomeCoupledPack
        (declare MkSomeCoupledPack ((FooAccFD Integer :m Integer) (StepXFD :m Integer) (CheckHFD :h Integer) => :h -> SomeCoupledPack)))
      (declare test-coupled-pack (SomeCoupledPack -> String))
      (define (test-coupled-pack p)
        (match p ((MkSomeCoupledPack h) (run-wrap-h (WrapP (the Integer 1)) h))))

      (declare f2-ordered ((HiddenKeyFD (Tuple :a :b)) (DecoderFD (Tuple :a :b) (BoxStructVal :vis))
                           => MaybeSame :a :b * :a * :vis -> :vis))
      (define (f2-ordered s a dflt)
        (match s
          ((IsSame) (.val (decode-key (Tuple a a))))
          ((NotSame) dflt)))

      (define-type (DummyExist2 :k)
        (declare MkDummy2 ((DecoderFD :k :v) (CheckHFD :h :v) => :h -> DummyExist2 :k)))
      (declare run-gadt3-ordered (HiddenKeyFD :k => :k * DummyExist2 :k -> String))
      (define (run-gadt3-ordered k d)
        (match d ((MkDummy2 h) (do-check-h h (decode-key k)))))

      (define-type (BothHiddenW :k :j)
        (declare MkBothHiddenW ((HiddenKeyFD :k) (HiddenKeyFD :j) => BothHiddenW :k :j)))
      (declare run-partial-witness ((DecoderFD :j :v) (RenderVal :v) => BothHiddenW :k :j * :k * :j -> String))
      (define (run-partial-witness w k j)
        (match w
          ((MkBothHiddenW)
           (progn (decode-key k)
                  (render-val (decode-key j))))))

      (define-class (StepU1 :u :x (:u -> :x)))
      (define-class (StepU2 :x :res (:x -> :res)))
      (define-class (UseTwoU :x :res) (use-two-u (:x -> :res)))
      (define-instance ((StepU1 Unit :x) (StepU2 :x :res) => UseTwoU :x :res)
        (define (use-two-u _) (lisp (-> :res) () (cl:error \"uncalled\"))))

      (define-exception BadgedErr
        (BadgedErr SomeBadgedPair))

      (define-resumption (UseBadged SomeBadgedPair))

      (declare catch-badged-pair (Badge :b => SomeBadgedPair * :b -> Integer))
      (define (catch-badged-pair p _unrelated)
        (catch (progn (throw (BadgedErr p)) 0)
          ((BadgedErr (PackBadgedPair x y)) (+ (badge x) (scale y)))))

      (declare handle-badged-pair (Badge :b => SomeBadgedPair * :b -> Integer))
      (define (handle-badged-pair p _unrelated)
        (resumable (handle (progn (throw (BadgedErr p)) 0)
                     ((BadgedErr (PackBadgedPair x y))
                      (resume-to (UseBadged (PackBadgedPair x y)))
                      0))
          ((UseBadged (PackBadgedPair a b)) (+ (badge a) (scale b)))))")
    ;; Install concrete instances after the generic producers and consumers are compiled.
    (codegen-test-compile
     "(define-instance (Badge (PhantomInt Integer))
        (define (badge (PhantomInt n)) (+ 100 n)))
      (define-instance (Scale (PhantomInt Integer))
        (define (scale (PhantomInt n)) (* 10 n)))
      (define-instance (SuperBadge (PhantomInt Integer)))
      (define-instance (Badge (PhantomInt String))
        (define (badge (PhantomInt n)) (+ 200 n)))
      (define-instance (Scale (PhantomInt String))
        (define (scale (PhantomInt n)) (* 100 n)))
      (define-instance (Badge (PhantomInt Boolean))
        (define (badge (PhantomInt _)) 999))
      (define-instance (ChainFD Integer String)
        (define (step-fd n) (into n)))
      (define-instance (ChainFD String UFix)
        (define (step-fd s) (coalton/string:length s)))
      (define-instance (DefVal (PhantomInt Integer))
        (define def-val (PhantomInt 77)))
      (define-instance (DefVal (PhantomInt Boolean))
        (define def-val (PhantomInt 888)))
      (define-instance (CollFD (List :x) :x)
        (define (cfirst xs)
          (match xs
            ((Cons x _) x)
            ((Nil) (error \"empty\")))))
      (define-instance (SeqWithHiddenElem (List :x))
        (define (slen xs) (coalton/list:length xs)))
      (define-instance (KeyFD Integer Integer))
      (define-instance (DecoderFD Integer Integer)
        (define (decode-key k) (+ k 10)))
      (define-instance (RenderVal Integer)
        (define (render-val n) (into n)))
      (define-instance (PushColl (List :x) :x)
        (define (push-elem xs x) (Cons x xs)))
      (define-instance (ColKey String String))
      (define-instance (HasColKey String))
      (define-instance (ColKey MyNum MyNum))
      (define-instance (HasColKey MyNum))
      (define-instance (NumColKey MyNum MyNum))
      (define-instance (ColVal String String))
      (define-instance (HiddenColVal String String))
      (define-instance (ColVal MyNum MyNum))
      (define-instance (HiddenColVal MyNum MyNum))
      (define-instance (HiddenNumColVal MyNum MyNum))
      (define-instance (FunFD Integer (Integer -> Integer))
        (define (make-fun-fd k) (fn (x) (+ k x))))
      (define-instance (ProbeLookup Integer (ProbeRow Integer))
        (define (get-probe k) (ProbeRow (+ k 20) k)))
      (define-instance (ShowableVal Integer)
        (define (show-val n) (into (+ n 100))))
      (define-instance (ExtraProbe Integer)
        (define (extra-probe n) n))
      (define-instance (ReadN Integer Integer)
        (define (read-n k) (+ k 10)))
      (define-instance (StepA Integer Integer)
        (define (step-a k) (+ k 1)))
      (define-instance (StepB Integer Integer)
        (define (step-b m) (+ m 2)))
      (define-instance (CombinedSteps Integer Integer)
        (define (run-combined-steps k) (step-b (step-a k))))
      (define-instance (MultiFD Integer Integer String)
        (define (ask-multi-fd k) (Tuple (+ k 10) \"ok\")))
      (define-instance (StepWrap1 Integer (WrapProbe Integer))
        (define (step-wrap-1 k) (WrapProbe (+ k 3))))
      (define-instance (HiddenCheck Boolean String)
        (define (check-hidden _ s) ( into (coalton/string:length s))))
      (define-instance (UseMid Integer Integer)
        (define (use-mid m) (+ m 100)))
      (define-instance (StepWrap0 Integer Integer)
        (define (step-wrap-0 k) (+ k 1)))
      (define-instance (StepWrap2B Integer Integer)
        (define (step-wrap-2b m) (+ m 2)))
      (define-instance (PairStep Integer (Tuple Integer Integer))
        (define (pair-step k) (Tuple k (+ k 50))))
      (define-instance (UsePairVal Integer)
        (define (use-pair-val m) (into m)))
      (define-instance (BarFD Integer String)
        (define (use-bar-fd n s) (+ n (into (coalton/string:length s)))))
      (define-instance (BigGiven Boolean Integer)
        (define (big-given _) 42))
      (define-instance (BridgeHK Integer Integer)
        (define (bridge-hk n) n))
      (define-instance (KeyOut Integer String)
        (define (key-out _) \"ok\"))
      (define-instance (UseHY Integer String)
        (define (use-hy n s) (+ n (into (coalton/string:length s)))))
      (define-instance (KeyFD String (Tuple Integer Integer)))
      (define-instance (PairStep String (Tuple Integer Integer))
        (define (pair-step _) (Tuple 1 99)))")
    (is (eq t (codegen-test-eval "(same-elements (pack-pair 4 4))")))
    (is (eq nil (codegen-test-eval "(same-elements (pack-pair 4 5))")))
    (is (eq t (codegen-test-eval "(same-elements (pack-pair \"x\" \"x\"))")))
    (is (eq t (codegen-test-eval "(eq-with HasEq \"a\" \"a\")")))
    (is (eq nil (codegen-test-eval "(eq-with HasEq \"a\" \"b\")")))
    (is (eql 123 (codegen-test-eval
                  "(eval-badged-pair
                    (pack-badged (the (PhantomInt Integer) (PhantomInt 3))
                                 (the (PhantomInt Integer) (PhantomInt 2)))
                    (the (PhantomInt Boolean) (PhantomInt 0)))")))
    (is (eql 504 (codegen-test-eval
                  "(eval-badged-pair
                    (pack-badged-higher-order (the (PhantomInt String) (PhantomInt 4))
                                              (the (PhantomInt String) (PhantomInt 3)))
                    (the (PhantomInt Boolean) (PhantomInt 0)))")))
    (is (eql 107 (codegen-test-eval
                  "(eval-badge-witness
                    (make-badge-witness)
                    (the (PhantomInt Integer) (PhantomInt 7))
                    (the (PhantomInt Boolean) (PhantomInt 0)))")))
    (is (eql 109 (codegen-test-eval
                  "(eval-super-badge-witness
                    HasSuperBadge
                    (the (PhantomInt Integer) (PhantomInt 9))
                    (the (PhantomInt Boolean) (PhantomInt 0)))")))
    (is (eql 205 (codegen-test-eval
                  "(eval-badge-witness-param
                    HasBadge
                    (the (PhantomInt String) (PhantomInt 5))
                    (the (PhantomInt Boolean) (PhantomInt 0)))")))
    (is (eq t (codegen-test-eval "(packed-zero? (PackNum (the Integer 0)))")))
    (is (eq nil (codegen-test-eval "(packed-zero? (PackNum (the Integer 3)))")))
    (is (eq t (codegen-test-eval "(call-inlined-packed-zero? 0)")))
    (is (eq nil (codegen-test-eval "(call-inlined-packed-zero? 3)")))
    (is (eq nil (codegen-test-eval
                 "(guarded-num-zero? (the (GuardedNumPack String)
                                          (MkGuardedNumPack \"hello\" (the (MaybeSame MyNum String) NotSame))))")))
    (is (eq t (codegen-test-eval
               "(guarded-num-zero? (MkGuardedNumPack (MkMyNum 0) IsSame))")))
    (is (string= "11" (codegen-test-eval "(run-ground-decoder MkGroundDecoderPack)")))
    (codegen-test-eval "(push-42 (MkBoxPushColl (Cons (the Integer 1) Nil)))")
    (is (eql 10 (codegen-test-eval "(shared-join-packed-num (Tuple (PackNum (the Integer 1)) True))")))
    (is (eql 30 (codegen-test-eval "(shared-join-packed-num (Tuple (PackNum (the Integer 1)) False))")))
    (is (eql 20 (codegen-test-eval "(shared-join-packed-num (Tuple (PackNum (the Integer 2)) False))")))
    (is (eq t (codegen-test-eval "(witnessed-zero? (the Integer 0) HasNum)")))
    (is (eq nil (codegen-test-eval "(witnessed-zero? (the Integer 5) HasNum)")))
    (is (eql 15 (codegen-test-eval "(param-witness-add (the Integer 7) (the Integer 8) HasNum)")))
    (is (eql 3 (codegen-test-eval "(run-chain (PackChain (the Integer 123)))")))
    (is (eql 77 (codegen-test-eval
                 "(match (read-def-witness (the (DefWitness (PhantomInt Integer)) HasDefVal)
                                           (the (PhantomInt Boolean) (PhantomInt 0)))
                    ((PhantomInt n) n))")))
    (is (eql 11 (codegen-test-eval "(pick-cw (HasCW (Cons (the Integer 11) Nil)) 99)")))
    (is (eql 99 (codegen-test-eval "(pick-cw (the (CW (List Integer) Integer) NoCW) 99)")))
    (is (eql 23 (codegen-test-eval "(unwrap-cw (HasCW (Cons (the Integer 23) Nil)))")))
    (is (eql 2 (codegen-test-eval "(some-seq-len (PackSeq (Cons (the Integer 1) (Cons 2 Nil))))")))
    (is (string= "42" (codegen-test-eval "(format-keyed-match (the (KeyWitness Integer) HasKeyWitness) (the Integer 42))")))
    (is (string= "42" (codegen-test-eval "(format-keyed-param (the (KeyWitness Integer) HasKeyWitness) (the Integer 42))")))
    (is (eq t (codegen-test-eval "(abstract-head-witness-zero? (Tuple3 HasNum (the Integer 0) IsSame))")))
    (is (eq nil (codegen-test-eval "(abstract-head-witness-zero? (Tuple3 HasNum (the Integer 5) IsSame))")))
    (is (eq nil (codegen-test-eval
                 "(col-env-one? (the (ColEnv String MyNum)
                                     (MkColEnv \"text\" (the (MaybeSame String MyNum) NotSame))))")))
    (is (eq t (codegen-test-eval
               "(col-env-one? (the (ColEnv MyNum MyNum) (MkColEnv (MkMyNum 1) IsSame)))")))
    (is (eq nil (codegen-test-eval
                 "(hidden-col-env-one? (the (HiddenColEnv String MyNum)
                                            (MkHiddenColEnv \"text\" (the (MaybeSame String MyNum) NotSame))))")))
    (is (eq t (codegen-test-eval
               "(hidden-col-env-one? (the (HiddenColEnv MyNum MyNum) (MkHiddenColEnv (MkMyNum 1) IsSame)))")))
    (is (string= "15" (codegen-test-eval
                       "(lookup-fun-fd (the (FunFDWitness Integer) MkFunFDWitness) (the Integer 10) (the Integer 5))")))
    (is (eql 0 (codegen-test-eval "(cw-branch-outer-index (the (CW2 (List Integer) String) (NoCW2 \"\")))")))
    (is (eql 1 (codegen-test-eval "(cw-branch-outer-index (the (CW2 (List Integer) String) (NoCW2 \"hello\")))")))
    (is (eql 0 (codegen-test-eval "(cw-branch-outer-param (the (CW2 (List Integer) String) (NoCW2 \"\")) 5)")))
    (is (eql 2 (codegen-test-eval "(e-len-exist (Cons (the Integer 1) (Cons 2 Nil)) (MkSomeThingExist \"hi\"))")))
    (is (eql 2 (codegen-test-eval "(cw5-outer-with-exist (the (CW5 (List (List Integer)) String) (NoCW5 \"\")) (Cons 1 Nil))")))
    (is (eql 0 (codegen-test-eval "(check-cw4 (HasCW4 (Cons (the Integer 9) Nil)) 9)")))
    (is (eql 9 (codegen-test-eval "(ok-cw4-match (HasCW4 (Cons (the Integer 9) Nil)))")))
    (is (eql 23 (codegen-test-eval "(read-probe-label (MkSomeProbeBox (ProbeHolder (the Integer 3))))")))
    (is (string= "42" (codegen-test-eval "(run-wrapped-probe (PackWrappedProbe (the Integer 32)))")))
    (is (string= "11" (codegen-test-eval "(run-ground-wrapped-probe MkGroundDecoderPack (ProbeHolder (the Integer 1)))")))
    (is (eql 23 (codegen-test-eval "(read-wrapped-probe-label (MkSomeProbeBox (ProbeHolder (the Integer 3))))")))
    (is (string= "25" (codegen-test-eval "(run-two-step-probe (PackTwoStepProbe (the Integer 5)))")))
    (is (string= "107" (codegen-test-eval "(into-format-some-val (PackShowableVal (the Integer 7)))")))
    (is (eql 0 (codegen-test-eval "(check-pcw (HasPCW (Cons (the Integer 9) Nil) True) 9)")))
    (is (eql 9 (codegen-test-eval "(ok-nested-pcw (the (OuterPCW (List Integer) Integer) (MkOuterPCW True))
                                                  (HasPCW (Cons (the Integer 9) Nil) False))")))
    (is (eql 0 (codegen-test-eval "(f-tagged (LeftTagged True (Cons (the Integer 9) Nil)) 9)")))
    (is (eq t (codegen-test-eval "(same-elements (repack-eq-optional (pack-pair (the Integer 4) 4)))")))
    (is (eq nil (codegen-test-eval "(same-elements (repack-eq-optional (pack-pair (the Integer 4) 5)))")))
    (is (eql 9 (codegen-test-eval "(check-pcw-decl2 (HasPCW (Cons (the Integer 9) Nil) True))")))
    (is (eql 0 (codegen-test-eval "(check-pcw-local2 (HasPCW (Cons (the Integer 9) Nil) True))")))
    (is (eql 1 (codegen-test-eval "(coalton/list:length (use-pcw-mono (HasPCW (Cons (the Integer 9) Nil) True)))")))
    (is (string= "14" (codegen-test-eval "(run-maybe-same-extra MkDecoderPack IsSame (the Integer 4))")))
    (is (string= "25" (codegen-test-eval "(run-two-step-instance (PackTwoStepProbe (the Integer 5)))")))
    (is (string= "11" (codegen-test-eval "(run-nine-wrap-probe MkReadNPack)")))
    (is (eq t (codegen-test-eval "(snd (caller-ord (PackOrdPair (the Integer 4) 4)))")))
    (is (string= "8" (codegen-test-eval "(run-some-combined (PackCombined (the Integer 5)))")))
    (is (eql 17 (codegen-test-eval "(discard-multi-fd (PackMultiFD (the Integer 7)))")))
    (is (string= "25" (codegen-test-eval
                       "(run-two-step-with-keys (the (KeyWitness Integer) HasKeyWitness)
                                                (the (KeyWitness Integer) HasKeyWitness)
                                                (PackTwoStepProbe (the Integer 5)))")))
    (is (string= "18" (codegen-test-eval "(run-two-step-wrap (PackTwoStepWrap (the Integer 5)))")))
    (is (eql 3 (codegen-test-eval "(call-my-global-check (MkSomeHiddenCheck True))")))
    (is (string= "108" (codegen-test-eval "(run-step-pack (MkSomeStepPack (the Integer 5)))")))
    (is (string= "8" (codegen-test-eval "(run-two-step-wrap-b (PackTwoStepWrapB (the Integer 5)))")))
    (is (string= "57" (codegen-test-eval "(call-two-existentials (the (PairW1 Integer) (MkPairW1 (the Integer 7)))
                                                                 (the (PairW2 Integer) MkPairW2)
                                                                 (the Integer 7))")))
    (is (eql 10 (codegen-test-eval "(test-nested-witness-bar (MkOuterBar (the Integer 7) MkBarWitness) \"abc\")")))
    (is (eql 42 (codegen-test-eval "(use-big-with-dummy True (MkDummy True))")))
    (is (eql 10 (codegen-test-eval "(run-outer-bar2 (MkOuterBar2 (the Integer 7) IsStr))")))
    (is (eql 10 (codegen-test-eval "(test-single-pack (MkSingleHYPack (the Integer 7)) \"abc\")")))
    (is (string= "99" (codegen-test-eval "(call-equated-pair-witness (MkPairW3 \"k\") (the (PairW4 String) (MkPairW4 (the Integer 1))))")))
    (is (null (tc:qualified-ty-predicates
               (tc:ty-scheme-type
                (codegen-test-eval "(reflect-two-step-inside (PackTwoStepProbe (the Integer 5)))")))))
    (is (null (tc:qualified-ty-predicates
               (tc:ty-scheme-type
                (codegen-test-eval "(reflect-two-step-wrap-inside (PackTwoStepWrap (the Integer 5)))")))))
    (is (string= "7" (codegen-test-eval "(run-view-key-fd (the (MaybeSame Integer Integer) IsSame) (the Integer 7))")))
    (is (string= "99" (codegen-test-eval "(use-helper-witness (the (HelperWitness Integer) MkHelperWitness) (the Integer 1))")))
    (is (eq t (codegen-test-eval "(use-helper-box (MkHelperBox (the Integer 1)) 99)")))
    (is (= 1 (length (tc:qualified-ty-predicates
                      (tc:ty-scheme-type
                       (codegen-test-eval
                        "(reflect-hidden-key (the Integer 1) (the (HelperWitness Integer) MkHelperWitness))"))))))
    (is (string= "11" (codegen-test-eval
                       "(run-hidden-decode-render (the (HiddenDecodeRenderWitness Integer) MkHiddenDecodeRender) (the Integer 1))")))
    (is (string= "ok" (codegen-test-eval
                       "(run-hidden-multi (the (HiddenMultiWitness Integer) MkHiddenMulti) (the Integer 1))")))
    (is (string= "77" (codegen-test-eval
                       "(run-hidden-two-step-ch (the (HiddenTwoStepChWitness Integer) MkHiddenTwoStepCh) (the Integer 1))")))
    (is (tc:ty-scheme= (tc:to-scheme tc:*string-type*)
                       (codegen-test-eval "(reflect-hidden-box (the (HiddenBoxWitness Boolean) MkHiddenBox) True)")))
    (is (tc:ty-scheme= (tc:to-scheme tc:*unit-type*)
                       (codegen-test-eval
                        "(reflect-discarded (the (HiddenDecodeRenderWitness Integer) MkHiddenDecodeRender) (the Integer 1))")))
    (is (tc:ty-scheme= (tc:to-scheme tc:*unit-type*)
                       (codegen-test-eval
                        "(reflect-discarded-inside (the (HiddenDecodeRenderWitness Integer) MkHiddenDecodeRender) (the Integer 1))")))
    (is (= 2 (length (tc:qualified-ty-predicates
                      (tc:ty-scheme-type
                       (codegen-test-eval
                        "(reflect-with-match (the (HiddenDecodeRenderWitness Integer) MkHiddenDecodeRender) (the Integer 1))"))))))
    (is (string= "10" (codegen-test-eval "(f-visible-intermediate (the (MaybeSame Integer Integer) IsSame) (the Integer 5))")))
    (is (string= "42" (codegen-test-eval "(run-acc-foo (the (AccWitness Integer) (MkAccWitness True)) (the Integer 1))")))
    (is (string= "42" (codegen-test-eval "(run-coupled-foo (the (HiddenCoupledW Integer) MkHiddenCoupledW) (the Integer 1))")))
    (is (string= "15" (codegen-test-eval "(test-coupled-pack (MkSomeCoupledPack True))")))
    (is (string= "27" (codegen-test-eval "(run-gadt3-ordered (the Integer 7) (the (DummyExist2 Integer) (MkDummy2 True)))")))
    (is (string= "17" (codegen-test-eval "(run-partial-witness (the (BothHiddenW Integer Integer) MkBothHiddenW) (the Integer 1) (the Integer 7))")))
    (codegen-test-compile
     "(define-instance (StepU1 Unit Integer))
      (define-instance (StepU2 Integer String))
      (define-instance (StepU2 Boolean UFix))
      (define (baseline-use-two x)
        (Tuple (coalton:type-of (use-two-u x)) (not x)))
      (define (witness-use-two w x)
        (Tuple (coalton:type-of
                 (match w
                   ((MkHelperWitness) (use-two-u x))))
               (not x)))")
    (is (tc:ty-scheme=
         (codegen-test-eval "(match (baseline-use-two True) ((Tuple s _) s))")
         (codegen-test-eval "(match (witness-use-two (the (HelperWitness Integer) MkHelperWitness) True) ((Tuple s _) s))")))
    (codegen-test-compile
     "(define-instance (RenderVal String)
        (define (render-val s) s))
      (define-class (ReadV12 :k :v (:k -> :v)) (read-v12 (:k -> :v)))
      (define-class (ViewV12 :k :v (:k -> :v)) (view-v12 (:k -> :v)))
      (define-instance (ReadV12 :k :v => ViewV12 :k :v)
        (define (view-v12 k) (read-v12 k)))
      (define-instance (ReadV12 Integer String)
        (define (read-v12 _) \"global12\"))
      (define-type PackedRead12
        (declare MkPackedRead12 ((ReadV12 Integer :v) (RenderVal :v) => PackedRead12)))
      (declare consume-packed-read12 (PackedRead12 -> String))
      (define (consume-packed-read12 p)
        (match p
          ((MkPackedRead12) (render-val (view-v12 (the Integer 1))))))
      (define-struct (Crate12 :a) (box-field12 :a))
      (define-class (ReadBox12 :k :b (:k -> :b)) (read-box12 (:k -> :b)))
      (define-instance (ReadBox12 Integer (Crate12 Boolean))
        (define (read-box12 _) (Crate12 True)))
      (define-type (HasCrateW12 :k)
        (declare MkHasCrateW12 (ReadBox12 :k (Crate12 :h) => :h -> HasCrateW12 :k)))
      (declare reflect-crate-mismatch12 (HasCrateW12 :k * :k -> coalton/types:TypeScheme))
      (define (reflect-crate-mismatch12 _w _k)
        (coalton:type-of
          (match _w
            ((MkHasCrateW12 _) (the String (.box-field12 (read-box12 _k)))))))
      (define-class (OuterFD12 :k :v (:k -> :v)) (outer-fd12 (:k -> :v)))
      (define-class (OuterFD12 :k :v => SubHidden12 :k))
      (define-class (NeedOther12 :v))
      (define-class (ConsumeV12 :v) (consume-v12 (:v -> Boolean)))
      (define-class (BridgeOp12 :k :r (:k -> :r)) (bridge-op12 (:k -> :r)))
      (define-instance ((OuterFD12 :k :v) (NeedOther12 :v) => BridgeOp12 :k :v)
        (define (bridge-op12 k) (outer-fd12 k)))
      (define-type (WitTag12 :a)
        (declare MkWitTag12 (WitTag12 Integer)))
      (declare reflect-bridge12 (SubHidden12 :k => WitTag12 :a * :k -> coalton/types:TypeScheme))
      (define (reflect-bridge12 _w _k)
        (coalton:type-of
          (match _w
            ((MkWitTag12) (consume-v12 (bridge-op12 _k))))))
      (define-instance (OuterFD12 Integer String)
        (define (outer-fd12 _) \"ok\"))
      (define-instance (SubHidden12 Integer))
      (define-type (Proxied12 :a) Proxied12)
      (declare from-proxied12 (RenderVal :a => Proxied12 :a * :a -> :a))
      (define (from-proxied12 _ x) x)
      (define-type AnyTag12
        (declare PackAnyTag12 (:a -> AnyTag12)))
      (declare inspect-any-tag12 (AnyTag12 -> String))
      (define (inspect-any-tag12 p)
        (match p
          ((PackAnyTag12 _x)
           (let ((w Proxied12))
             (let ((keep-w (fn (z) (let ((_ignore w)) z))))
               (let ((_ignore2 (keep-w True)))
                 (render-val (from-proxied12 w (the Integer 7)))))))))")
    (is (string= "global12" (codegen-test-eval "(consume-packed-read12 MkPackedRead12)")))
    (let ((crate-scheme
            (codegen-test-eval
             "(reflect-crate-mismatch12 (the (HasCrateW12 Integer) (MkHasCrateW12 True)) (the Integer 1))"))
          (bridge-scheme
            (codegen-test-eval "(reflect-bridge12 MkWitTag12 (the Integer 1))")))
      (is (null (tc:type-variables crate-scheme)))
      (is (= 1 (length (tc:qualified-ty-predicates (tc:ty-scheme-type crate-scheme)))))
      (is (null (tc:type-variables bridge-scheme)))
      (is (= 2 (length (tc:ty-scheme-kinds bridge-scheme))))
      (is (= 2 (length (tc:qualified-ty-predicates (tc:ty-scheme-type bridge-scheme))))))
    (is (string= "7" (codegen-test-eval "(inspect-any-tag12 (PackAnyTag12 True))")))
    (codegen-test-compile
     "(define-type (Same13 :a :b) (declare Refl13 (Same13 :a :a)))
      (define-type AnyBox13 (declare MkAnyBox13 (:e -> AnyBox13)))
      (define-class (StepFD13 :x :y (:x -> :y)) (step-fd13 (:x -> :y)))
      (define-class (Parent13 :k :v (:k -> :v)) (get-it13 (:k -> :v)))
      (define-class (Parent13 :k (List :h) => HiddenList13 :k))
      (define-class (Parent13 :k :p => Visible13 :k :p))
      (define-class (Convert13 :p :out) (convert-val13 (:p -> :out)))
      (define-class (StepAndParent13 :k :p (:k -> :p)) (step-and-parent13 (:k -> :p)))
      (define-instance ((StepFD13 :k :q) (Parent13 :q :p) => StepAndParent13 :k :p)
        (define (step-and-parent13 k) (get-it13 (step-fd13 k))))
      (define-class (UseBoxConv13 :e :k :out) (use-box-conv13 (:e * :k -> :out)))
      (define-instance ((StepFD13 :k :q) (Parent13 :q :p) (Convert13 :p :out) => UseBoxConv13 :e :k :out)
        (define (use-box-conv13 _ k) (convert-val13 (get-it13 (step-fd13 k)))))
      (define-class (ConsumeOpt13 :p) (consume-opt13 (:p -> String)))
      (define-class (UseBox13 :e :k :p (:k -> :p)) (use-box13 (:e * :k -> String)))
      (define-instance ((StepFD13 :k :q) (Parent13 :q :p) (ConsumeOpt13 :p) => UseBox13 :e :k :p)
        (define (use-box13 _ k) (consume-opt13 (get-it13 (step-fd13 k)))))
      (define-type (Wrap13 :a) (Wrap13 :a))
      (define-class (Pick13 :k :v (:k -> :v)))
      (define-class (Pick13 (Wrap13 :k) :v => HiddenPick13 :k))
      (define-class (Observe13 :v) (observe13 (:v -> Boolean)))
      (define-class (Pick13 :k :v => View13 :k :v (:k -> :v)) (view13 (:k -> :v)))
      (define-instance (Pick13 (Wrap13 :k) :v => View13 (Wrap13 :k) :v)
        (define (view13 _) (lisp (-> :v) () (cl:error \"unevaluated\"))))")
    (codegen-test-compile
     "(define-instance (StepFD13 :x :x) (define (step-fd13 x) x))
      (declare ok1-13 ((Visible13 :b :r) (HiddenList13 :a) (Convert13 :r String) => Same13 :a :b * :a -> String))
      (define (ok1-13 w k)
        (match w ((Refl13) (convert-val13 (step-and-parent13 k)))))
      (declare ok2-13 ((Visible13 :b :r) (HiddenList13 :a) (Convert13 :r String) => Same13 :a :b * AnyBox13 * :a -> String))
      (define (ok2-13 w bx k)
        (match w
          ((Refl13)
           (match bx
             ((MkAnyBox13 e) (use-box-conv13 e k))))))
      (define-type (HasHiddenList13 :a)
        (declare MkHasHiddenList13 (HiddenList13 :a => HasHiddenList13 :a)))
      (declare reflect-unsealed-alias13
        (Visible13 :b :r => Same13 :a :b * HasHiddenList13 :a * AnyBox13 * :a * :r -> coalton/types:TypeScheme))
      (define (reflect-unsealed-alias13 w hl _bx _k _r)
        (match w
          ((Refl13)
           (match hl
             ((MkHasHiddenList13)
              (coalton:type-of
                (match _bx
                  ((MkAnyBox13 e) (Tuple (use-box13 e _k) _r)))))))))
      (define-instance (Parent13 Integer (List Integer)) (define (get-it13 _) (Cons 1 Nil)))
      (define-instance (HiddenList13 Integer))
      (define-instance (Visible13 Integer (List Integer)))
      (define-instance (Pick13 (Wrap13 :k) String))
      (define-type (W13 :i :k) (declare MkW13 (W13 (Wrap13 :k) :k)))
      (declare reflect-in13 (HiddenPick13 :outer => W13 :i :outer * :outer -> coalton/types:TypeScheme))
      (define (reflect-in13 w _o)
        (match w ((MkW13) (coalton:type-of (fn (k) (observe13 (view13 (Wrap13 k))))))))
      (declare reflect-out13 (HiddenPick13 :outer => W13 :i :outer * :outer -> coalton/types:TypeScheme))
      (define (reflect-out13 _w _o)
        (coalton:type-of (fn (k) (match _w ((MkW13) (observe13 (view13 (Wrap13 k))))))))
      (define-instance (HiddenPick13 Integer))
      (define-class (Fetch13 :k :v (:k -> :v)) (fetch13 (:k -> :v)))
      (define-class (Render13 :v) (render13 (:v -> String)))
      (define-class (Overlap13 :a :b))
      (overlap) (define-instance (Overlap13 :v :x => Render13 :v) (define (render13 _) \"fallback\"))
      (overlap) (define-instance (Overlap13 :v Integer))
      (overlap) (define-instance (Overlap13 :v String))
      (define-type PackedFetchRender13
        (declare MkPackedFetchRender13 ((Fetch13 Integer :h) (Render13 :h) => PackedFetchRender13)))
      (declare consume-packed-fetch13 (PackedFetchRender13 -> String))
      (define (consume-packed-fetch13 p)
        (match p ((MkPackedFetchRender13) (render13 (fetch13 (the Integer 1))))))
      (define-instance (Fetch13 Integer Boolean) (define (fetch13 _) True))
      (overlap) (define-instance (Render13 Boolean) (define (render13 _) \"bool13\"))
      (define-class (GetV13 :k :v (:k -> :v)) (get-v13 (:k -> :v)))
      (define-class (Touch13 :h) (touch13 (:h -> Unit)))
      (define-class (Needs13 :v) (needs13 (:v -> Boolean)))
      (define-type (HasGetTouch13 :k)
        (declare MkGetTouch13 ((GetV13 :k :h) (Touch13 :h) => :h -> HasGetTouch13 :k)))
      (declare reflect-get-touch13 (HasGetTouch13 :k * :k -> coalton/types:TypeScheme))
      (define (reflect-get-touch13 _w _k)
        (coalton:type-of
          (match _w
            ((MkGetTouch13 h) (progn (touch13 h) (needs13 (get-v13 _k)))))))
      (define-instance (GetV13 Integer Boolean) (define (get-v13 _) True))
      (define-instance (Touch13 Boolean) (define (touch13 _) Unit))")
    (let ((alias-scheme
            (codegen-test-eval
             "(reflect-unsealed-alias13 (the (Same13 Integer Integer) Refl13) MkHasHiddenList13 (MkAnyBox13 True) (the Integer 1) (Cons (the Integer 1) Nil))"))
          (s-in13 (codegen-test-eval "(reflect-in13 (the (W13 (Wrap13 Integer) Integer) MkW13) (the Integer 1))"))
          (s-out13 (codegen-test-eval "(reflect-out13 (the (W13 (Wrap13 Integer) Integer) MkW13) (the Integer 1))"))
          (s-gt13 (codegen-test-eval "(reflect-get-touch13 (the (HasGetTouch13 Integer) (MkGetTouch13 True)) (the Integer 1))")))
      (is (null (tc:type-variables alias-scheme)))
      (is (= 1 (length (tc:ty-scheme-kinds alias-scheme))))
      (is (tc:ty-scheme= s-in13 s-out13))
      (is (= 2 (length (tc:qualified-ty-predicates (tc:ty-scheme-type s-in13)))))
      (is (string= "bool13" (codegen-test-eval "(consume-packed-fetch13 MkPackedFetchRender13)")))
      (is (= 2 (length (tc:qualified-ty-predicates (tc:ty-scheme-type s-gt13))))))
    (codegen-test-compile
     "(define-class (Step14 :x :y (:x -> :y)) (need-step14 (:x * :y -> Unit)))
      (define-class (Lookup14 :k :v (:k -> :v)) (lookup14 (:k -> :v)))
      (define-type (HasStep14 :a)
        (declare MkStep14 (Step14 :a Integer => HasStep14 :a))
        (declare NoStep14 (HasStep14 :a)))
      (define-instance (Step14 Integer Integer) (define (need-step14 _ _) Unit))
      (define-instance (Step14 Double-Float Boolean) (define (need-step14 _ _) Unit))
      (define-instance (Lookup14 Integer String) (define (lookup14 _) \"str\"))
      (define-instance (Lookup14 Boolean Integer) (define (lookup14 _) 99))
      (declare reflect-has-step-applied14 (HasStep14 :a * :a -> coalton/types:TypeScheme))
      (define (reflect-has-step-applied14 _hs _a)
        (coalton:type-of
          ((fn (k)
             (match _hs
               ((MkStep14) (progn (need-step14 _a k) (lookup14 k)))
               ((NoStep14) (lookup14 k))))
           True)))
      (declare reflect-has-step-fn14 (HasStep14 :a * :a -> coalton/types:TypeScheme))
      (define (reflect-has-step-fn14 _hs _a)
        (coalton:type-of
          (fn (k)
            (match _hs
              ((MkStep14) (progn (need-step14 _a k) (lookup14 k)))
              ((NoStep14) (lookup14 k))))))
      (define-class (OtherFD14 :k :v (:k -> :v)))
      (define-class ((OtherFD14 :k :h) (Parent13 :k :h) => HiddenLhs14 :k))
      (define-class (OtherFD14 :k (List :elem) => VisibleLhs14 :k :elem))
      (declare test-unsealed-lhs14
        ((HiddenLhs14 :a) (VisibleLhs14 :b :elem) (Convert13 (List :elem) String) => Same13 :a :b * :a -> String))
      (define (test-unsealed-lhs14 w a)
        (match w ((Refl13) (convert-val13 (get-it13 a)))))
      (define-type (CtorList14 :k :r)
        (declare MkCtorList14 (OtherFD14 :k (List :r) => CtorList14 :k :r)))
      (declare test-ctor-unsealed-lhs14
        ((HiddenLhs14 :k) (Convert13 (List :r) String) => CtorList14 :k :r * :k -> String))
      (define (test-ctor-unsealed-lhs14 w k)
        (match w ((MkCtorList14) (convert-val13 (get-it13 k)))))
      (define-class (Via14 :h :k :v (:k -> :v)) (via14 (:h * :k -> :v)))
      (define-instance (GetV13 :k :v => Via14 :h :k :v)
        (define (via14 _ k) (get-v13 k)))
      (define-type (HasGetListTouch14 :k)
        (declare MkGetListTouch14 ((GetV13 :k (List :h)) (Touch13 :h) => :h -> HasGetListTouch14 :k)))
      (declare reflect-compound-blocked14 (HasGetListTouch14 :k * :k -> coalton/types:TypeScheme))
      (define (reflect-compound-blocked14 _w _k)
        (coalton:type-of
          (match _w
            ((MkGetListTouch14 h) (progn (touch13 h) (needs13 (get-v13 _k)))))))
      (declare reflect-result-blocked14 (HasGetTouch13 :k * :k -> coalton/types:TypeScheme))
      (define (reflect-result-blocked14 _w _k)
        (coalton:type-of
          (match _w
            ((MkGetTouch13 h) (progn (touch13 h) (get-v13 _k))))))
      (declare reflect-via-blocked14 (HasGetTouch13 :k * :k -> coalton/types:TypeScheme))
      (define (reflect-via-blocked14 _w _k)
        (coalton:type-of
          (match _w
            ((MkGetTouch13 h) (needs13 (via14 h _k))))))
      (define-class (PickKw14 :a :b (:a -> :b)) (pick-kw14 (:a -> :b)))
      (define-type (TagKw14 :a) (declare IntTagKw14 (TagKw14 Integer)) (declare OtherTagKw14 (TagKw14 :a)))
      (define-type BoxKw14 (declare MkBoxKw14 (Touch13 :h => :h -> BoxKw14)))
      (declare valid-kw14 ((PickKw14 :a :b) (PickKw14 Integer :r) => TagKw14 :a * :a -> (BoxKw14 &key (:kw :r) -> Unit)))
      (define (valid-kw14 tag _a)
        (match tag
          ((IntTagKw14)
           (let ((g (fn ((MkBoxKw14 h) &key (kw (lisp (-> :x) () (cl:error \"req\"))))
                      (progn (touch13 h)
                             (let ((_x (if True kw (pick-kw14 (the Integer 1)))))
                               Unit)))))
             g))
          ((OtherTagKw14)
           (fn (_bh &key (kw (lisp (-> :x) () (cl:error \"req\"))))
             (let ((_y kw)) Unit)))))
      (declare consume-let-packed-fetch14 (PackedFetchRender13 -> String))
      (define (consume-let-packed-fetch14 p)
        (match p ((MkPackedFetchRender13) (let ((text (render13 (fetch13 (the Integer 1))))) text))))")
    (let ((s-app14 (codegen-test-eval "(reflect-has-step-applied14 (the (HasStep14 Double-Float) NoStep14) 1.0d0)"))
          (s-fn14 (codegen-test-eval "(reflect-has-step-fn14 (the (HasStep14 Double-Float) NoStep14) 1.0d0)")))
      (is (= 1 (length (tc:qualified-ty-predicates (tc:ty-scheme-type s-app14)))))
      (is (= 3 (length (tc:ty-scheme-kinds s-fn14))))
      (is (= 2 (length (tc:qualified-ty-predicates (tc:ty-scheme-type s-fn14)))))
      (is (string= "bool13" (codegen-test-eval "(consume-let-packed-fetch14 MkPackedFetchRender13)"))))
    (codegen-test-compile
     "(define-type (Wrap15 :k) (Wrap15 :k))
      (define-class (Pick15 :k :v (:k -> :v)))
      (define-class (Pick15 :k :v => View15 :k :v (:k -> :v)) (view15 (:k -> :v)))
      (define-instance (Pick15 (Wrap15 :k) :v => View15 (Wrap15 :k) :v)
        (define (view15 _) (error \"unevaluated\")))
      (define-type (PickTag15 :k :v)
        (declare MkPickTag15 (Pick15 (Wrap15 :k) :v => PickTag15 :k :v)))")
    (let* ((basis15 entry:*global-environment*)
           (qual-pick15
             (tc:parse-qualified-type-info
              (parse-form "(View15 (Wrap15 :k) :r => Tuple :v (Tuple :r String))" #'parser:parse-qualified-type)
              basis15 nil nil))
           (expected-pick15 (tc:quantify (tc:type-variables qual-pick15) qual-pick15)))
      (codegen-test-compile "(define-instance (Pick15 (Wrap15 :k) String))")
      (codegen-test-compile
       "(declare inspect-pick-tag15 (PickTag15 :k :v * :k * :v -> coalton/types:TypeScheme))
        (define (inspect-pick-tag15 _pt _k _v)
          (coalton:type-of
            (let ((f (fn (pt0 x)
                       (match pt0
                         ((MkPickTag15) (view15 (Wrap15 x)))))))
              (Tuple _v (Tuple (f _pt _k) (f _pt True))))))
        (define-class (Conv15 :a :b (:a -> :b)))
        (define-struct Point15 (px15 Integer))
        (define-instance (Conv15 Integer Point15))
        (define-type (ConvW15 :a)
          (declare MkConvW15 (Conv15 :a Point15 => ConvW15 :a))
          (declare NoConvW15 (ConvW15 :a)))
        (declare same-conv15 (Conv15 :a :b => :a * :b -> Unit))
        (define (same-conv15 _ _) Unit)
        (declare reflect-conv-let15 (ConvW15 :a * :a -> coalton/types:TypeScheme))
        (define (reflect-conv-let15 _w _a)
          (match _w
            ((MkConvW15) (coalton:type-of (fn (p) (let ((v (progn (same-conv15 _a p) (.px15 p)))) v))))
            ((NoConvW15) (coalton:type-of (fn (p) (.px15 (the Point15 p)))))))
        (define-class (Act15 :a) (act15 (:a -> Unit)))
        (define-type (KeyW15 :a)
          (declare BKeyW15 ((Lookup14 Boolean String) (Act15 Boolean) => KeyW15 Boolean))
          (declare OKeyW15 (KeyW15 :a)))
        (declare reflect-keyw-late15 (KeyW15 :a -> coalton/types:TypeScheme))
        (define (reflect-keyw-late15 _w)
          (coalton:type-of ((fn (k) (match _w ((BKeyW15) (lookup14 k)) ((OKeyW15) 0))) True)))
        (declare reflect-keyw-bo15 (KeyW15 :a -> coalton/types:TypeScheme))
        (define (reflect-keyw-bo15 _w)
          (coalton:type-of (let ((f (fn (x) (match _w ((BKeyW15) (act15 x)) ((OKeyW15) (act15 x)))))) (f True))))
        (declare reflect-keyw-ob15 (KeyW15 :a -> coalton/types:TypeScheme))
        (define (reflect-keyw-ob15 _w)
          (coalton:type-of (let ((f (fn (x) (match _w ((OKeyW15) (act15 x)) ((BKeyW15) (act15 x)))))) (f True))))
        (define-class (Extra15 :h))
        (define-class (ViaStep15 :h :a :k) (via-step15 (:h * :a * :k -> Unit)))
        (define-instance ((Extra15 :h) (Step14 :a :k) => ViaStep15 :h :a :k)
          (define (via-step15 _ a k) (need-step14 a k)))
        (define-type (BoxVia15 :a)
          (declare PackVia15 (Extra15 :h => :h -> BoxVia15 Integer))
          (declare OtherVia15 (BoxVia15 :a)))
        (declare reflect-pack-via15 (BoxVia15 :a * :a -> coalton/types:TypeScheme))
        (define (reflect-pack-via15 _box _a)
          (coalton:type-of
            (let ((f (fn (k)
                       (match _box
                         ((PackVia15 h) (progn (via-step15 h _a k) (lookup14 k)))
                         ((OtherVia15) (lookup14 k))))))
              (f True))))")
      (let ((got-pick15 (codegen-test-eval "(inspect-pick-tag15 (the (PickTag15 String String) MkPickTag15) \"k\" \"v\")"))
            (got-conv15 (codegen-test-eval "(reflect-conv-let15 (the (ConvW15 Integer) MkConvW15) (the Integer 0))"))
            (got-late15 (codegen-test-eval "(reflect-keyw-late15 (the (KeyW15 Integer) OKeyW15))"))
            (got-bo15 (codegen-test-eval "(reflect-keyw-bo15 (the (KeyW15 Integer) OKeyW15))"))
            (got-ob15 (codegen-test-eval "(reflect-keyw-ob15 (the (KeyW15 Integer) OKeyW15))"))
            (got-via15 (codegen-test-eval "(reflect-pack-via15 (the (BoxVia15 Integer) OtherVia15) (the Integer 0))"))
            (expected-conv15 (tc:parse-ty-scheme (parse-form "(Point15 -> Integer)" #'parser:parse-qualified-type)
                                                 entry:*global-environment*))
            (expected-late15 (tc:parse-ty-scheme (parse-form "Integer" #'parser:parse-qualified-type)
                                                 entry:*global-environment*))
            (expected-act15 (tc:parse-ty-scheme (parse-form "(Act15 Boolean => Unit)" #'parser:parse-qualified-type)
                                                entry:*global-environment*))
            (expected-via15 (tc:parse-ty-scheme (parse-form "(Step14 Integer Boolean => Integer)" #'parser:parse-qualified-type)
                                                entry:*global-environment*)))
        (is (tc:ty-scheme= expected-pick15 got-pick15))
        (is (tc:ty-scheme= expected-conv15 got-conv15))
        (is (tc:ty-scheme= expected-late15 got-late15))
        (is (tc:ty-scheme= expected-act15 got-bo15))
        (is (tc:ty-scheme= expected-act15 got-ob15))
        (is (tc:ty-scheme= expected-via15 got-via15)))
      (let* ((qual-mark16
               (tc:parse-qualified-type-info
                (parse-form "(View15 (Wrap15 :x) :r => :x -> Tuple :r :v)" #'parser:parse-qualified-type)
                basis15 nil nil))
             (expected-mark16 (tc:quantify (tc:type-variables qual-mark16) qual-mark16)))
        (codegen-test-compile
         "(define-class (Mark16 :a))
          (define-instance (Mark16 Boolean))
          (define-type MarkW16 (declare MkMarkW16 (Mark16 Boolean => MarkW16)))
          (define-type (TagWrap16 :i :k) (declare AtWrap16 (TagWrap16 (Wrap15 :k) :k)))
          (declare reflect-outer-mark16 (Pick15 :i :v => MarkW16 * TagWrap16 :i :k * :v -> coalton/types:TypeScheme))
          (define (reflect-outer-mark16 _mw _tag _v)
            (coalton:type-of (match _mw ((MkMarkW16) (fn (x) (match _tag ((AtWrap16) (Tuple (view15 (Wrap15 x)) _v))))))))
          (declare reflect-catch-input16 (coalton/types:TypeScheme))
          (define reflect-catch-input16
            (coalton:type-of (fn (p) (catch (.px15 p) (_ (progn (same-conv15 (the Integer 1) p) 0))))))
          (define-class (StepA16 :a :b (:a -> :b)) (step-a16 (:a -> :b)))
          (define-class (StepB16 :b :c (:b -> :c)) (step-b16 (:b -> :c)))
          (define-instance (StepA16 Integer String) (define (step-a16 _) \"s16\"))
          (define-instance (StepB16 String Point15) (define (step-b16 _) (Point15 42)))
          (define-type PackLetRec16
            (declare MkPackLetRec16 ((StepA16 Integer :h) (StepB16 :h Point15) => :h -> PackLetRec16)))
          (declare use-pack-let16 (PackLetRec16 -> Integer))
          (define (use-pack-let16 p)
            (match p
              ((MkPackLetRec16 _h)
               (let ((x (step-a16 (the Integer 1)))
                     (y (.px15 (step-b16 x))))
                 y))))
          (declare use-pack-nested-let16 (PackLetRec16 -> Integer))
          (define (use-pack-nested-let16 p)
            (match p
              ((MkPackLetRec16 _h)
               (let ((x (step-a16 (the Integer 1))))
                 (let ((y (.px15 (step-b16 x))))
                   y)))))
          (declare use-pack-rec16 (PackLetRec16 -> Integer))
          (define (use-pack-rec16 p)
            (match p
              ((MkPackLetRec16 _h)
               (rec loop ((x (step-a16 (the Integer 1))))
                 (.px15 (step-b16 x))))))
          (declare use-pack-rec-nested-let17 (PackLetRec16 -> Integer))
          (define (use-pack-rec-nested-let17 p)
            (match p
              ((MkPackLetRec16 _h)
               (rec loop ((x (step-a16 (the Integer 1))))
                 (let ((y (.px15 (step-b16 x))))
                   y)))))
          (define (conflict-via-let17 k)
            (let ((a (the Integer (lookup14 k))))
              (Tuple a (coalton:type-of (let ((b (the String (lookup14 k)))) b)))))
          (define (non-conflict-via-let17 k)
            (let ((a (the Integer (lookup14 k))))
              (Tuple a (coalton:type-of (let ((b (lookup14 k))) b)))))
          (define (non-conflict-via-progn17 k)
            (let ((a (the Integer (lookup14 k))))
              (Tuple a (coalton:type-of (progn (lookup14 k))))))
          (declare reflect-decl-local17 (HasGetTouch13 :k * :k -> coalton/types:TypeScheme))
          (define (reflect-decl-local17 _w _k)
            (coalton:type-of
              (match _w
                ((MkGetTouch13 h)
                 (progn (touch13 h)
                        (let ((declare b Boolean)
                              (b (needs13 (get-v13 _k))))
                          b))))))
          (declare reflect-forall-local17 (HasGetTouch13 :k * :k -> coalton/types:TypeScheme))
          (define (reflect-forall-local17 _w _k)
            (coalton:type-of
              (match _w
                ((MkGetTouch13 h)
                 (progn (touch13 h)
                        (the (forall (:q) (:q -> Boolean))
                             (fn (_) (needs13 (get-v13 _k)))))))))
          (declare reflect-unrelated-acc17 (HasGetTouch13 :k * :k -> coalton/types:TypeScheme))
          (define (reflect-unrelated-acc17 _w _k)
            (coalton:type-of
              (match _w
                ((MkGetTouch13 h)
                 (progn (touch13 h)
                        (let ((b (needs13 (get-v13 _k)))
                              (n (.px15 (Point15 1))))
                          (Tuple b n)))))))
          (define-class (Badge17 :a) (default-badge17 (Void -> :a)))
          (overlap) (define-instance (Badge17 :a) (define (default-badge17) (lisp (-> :a) () -999)))
          (define-type (SameBadge17 :a :b)
            (declare MkSameBadge17 (Badge17 :a => SameBadge17 :a :a)))
          (declare extract-mirror17 (SameBadge17 :b Integer -> Integer))
          (define (extract-mirror17 w)
            ((fn (u)
               (match u
                 ((MkSameBadge17) (default-badge17))))
             w))
          (overlap) (define-instance (Badge17 Integer) (define (default-badge17) 77))
          (declare reflect-catch-in-arm18 (ConvW15 :k * :k -> coalton/types:TypeScheme))
          (define (reflect-catch-in-arm18 _w _k)
            (coalton:type-of
              (fn (x)
                (match _w
                  ((MkConvW15) (catch (same-conv15 _k x) (_ Unit)))
                  ((NoConvW15) Unit)))))
          (declare reflect-tuple-direct18 (PackLetRec16 -> coalton/types:TypeScheme))
          (define (reflect-tuple-direct18 _p)
            (coalton:type-of
              (match _p
                ((MkPackLetRec16 _h)
                 (let ((x (step-a16 (the Integer 1))))
                   (Tuple x (.px15 (step-b16 x))))))))
          (declare reflect-tuple-let18 (PackLetRec16 -> coalton/types:TypeScheme))
          (define (reflect-tuple-let18 _p)
            (coalton:type-of
              (match _p
                ((MkPackLetRec16 _h)
                 (let ((x (step-a16 (the Integer 1))))
                   (let ((y (Tuple x (.px15 (step-b16 x)))))
                     y))))))
          (define-struct (BoxInner18 :a) (inner18 :a))
          (define-class (StageA18 :a :b (:a -> :b)) (stage-a18 (:a -> :b)))
          (define-instance (StageA18 Unit (BoxInner18 String)) (define (stage-a18 _) (BoxInner18 \"s16\")))
          (define-type PackBox18
            (declare MkPackBox18 ((StageA18 Unit (BoxInner18 :h)) (StepB16 :h Point15) => :h -> PackBox18)))
          (declare run-stage-let18 (PackBox18 -> Integer))
          (define (run-stage-let18 p)
            (match p
              ((MkPackBox18 _h)
               (let ((r (.px15 (step-b16 (.inner18 (stage-a18 Unit))))))
                 r))))
          (declare run-stage-typeof18 (PackBox18 -> coalton/types:TypeScheme))
          (define (run-stage-typeof18 _p)
            (coalton:type-of
              (match _p
                ((MkPackBox18 _h)
                 (let ((r (.px15 (step-b16 (.inner18 (stage-a18 Unit))))))
                   r)))))
          (define-class (StepC18 :a :b (:a -> :b)) (step-c18 (:a * :b -> Unit)))
          (define-class (StepD18 :b :c (:b -> :c)) (step-d18 (:b * :c -> Unit)))
          (define-instance (StepC18 Integer String) (define (step-c18 _ _) Unit))
          (define-instance (StepD18 String Point15) (define (step-d18 _ _) Unit))
          (define-type PackSteps18
            (declare MkPackSteps18 ((StepC18 Integer :h) (StepD18 :h Point15) => :h -> PackSteps18)))
          (declare reflect-no-preds-let18 (PackSteps18 -> coalton/types:TypeScheme))
          (define (reflect-no-preds-let18 _p)
            (coalton:type-of
              (match _p
                ((MkPackSteps18 _h)
                 (fn (x y)
                   (let ((u1 (step-c18 (the Integer 0) y))
                         (u2 (step-d18 y x))
                         (v (.px15 x)))
                     (Tuple u1 (Tuple u2 v))))))))
          (declare reflect-rec-multi-init18 (PackSteps18 -> coalton/types:TypeScheme))
          (define (reflect-rec-multi-init18 _p)
            (coalton:type-of
              (match _p
                ((MkPackSteps18 _h)
                 (fn (x y)
                   (rec again ((u (step-c18 (the Integer 0) y))
                               (v (progn (step-d18 y x) (.px15 x))))
                     (Tuple u v)))))))
          (define-class (FieldF18 :k :v (:k -> :v)) (field-f18 (:k -> :v)))
          (declare reflect-earlier-wanted18 (PackSteps18 -> coalton/types:TypeScheme))
          (define (reflect-earlier-wanted18 _p)
            (coalton:type-of
              (match _p
                ((MkPackSteps18 _h)
                 (fn (k)
                   (let ((a (the Point15 (field-f18 k)))
                         (b (.px15 (field-f18 k))))
                     (Tuple a b)))))))
          (declare reflect-decl-earlier-wanted19 (PackSteps18 -> coalton/types:TypeScheme))
          (define (reflect-decl-earlier-wanted19 _p)
            (coalton:type-of
              (match _p
                ((MkPackSteps18 _h)
                 (fn (k)
                   (let ((declare a Point15)
                         (a (field-f18 k))
                         (b (.px15 (field-f18 k))))
                     (Tuple a b)))))))
          (define-type (StepWitness19 :a)
            (declare MkStepWitness19 ((StepC18 Integer :a) (StepD18 :a Point15) => StepWitness19 :a)))
          (declare reflect-no-exist-let19 (StepWitness19 :a -> coalton/types:TypeScheme))
          (define (reflect-no-exist-let19 _w)
            (coalton:type-of
              (match _w
                ((MkStepWitness19)
                 (fn (x y)
                   (let ((u2 (step-d18 y x))
                         (u1 (step-c18 (the Integer 0) y))
                         (v (.px15 x)))
                     (Tuple u1 (Tuple u2 v))))))))
          (define-type (IndexedFieldBox19 :i :k)
            (declare MkIndexedFieldBox19 (FieldF18 :k Point15 => :k -> IndexedFieldBox19 Integer :k)))
          (define-instance (FieldF18 String Point15) (define (field-f18 _) (Point15 42)))
          (declare demo-indexed-fn19 (IndexedFieldBox19 :i :k -> Tuple Point15 Integer))
          (define (demo-indexed-fn19 box)
            (match box
              ((MkIndexedFieldBox19 k)
               ((fn (pt) (Tuple pt (.px15 pt))) (field-f18 k)))))
          (declare demo-indexed-match19 (IndexedFieldBox19 :i :k -> Tuple Point15 Integer))
          (define (demo-indexed-match19 box)
            (match box
              ((MkIndexedFieldBox19 k)
               (match (field-f18 k)
                 (pt (Tuple pt (.px15 pt)))))))
          (define-type BoxVia19
            (declare MkBoxVia19 (Extra15 :h => :h -> BoxVia19)))
          (declare reflect-box-via19 (:a -> coalton/types:TypeScheme))
          (define (reflect-box-via19 _a)
            (coalton:type-of
              (fn (b)
                (match b
                  ((MkBoxVia19 h) (via-step15 h 1.0d0 _a))))))
          (declare reflect-no-exist-the20 (StepWitness19 :a -> coalton/types:TypeScheme))
          (define (reflect-no-exist-the20 _w)
            (coalton:type-of
              (match _w
                ((MkStepWitness19)
                 (fn (x y)
                   (let ((u2 (step-d18 y x))
                         (u1 (step-c18 (the Integer 0) y))
                         (v (the Integer (.px15 x))))
                     (Tuple u1 (Tuple u2 v))))))))
          (declare reflect-fwd-decl20 (PackSteps18 -> coalton/types:TypeScheme))
          (define (reflect-fwd-decl20 _p)
            (coalton:type-of
              (match _p
                ((MkPackSteps18 _h)
                 (fn (k)
                   (let ((declare a Point15)
                         (b (Tuple a (.px15 (field-f18 k))))
                         (a (field-f18 k)))
                     b))))))
          (define (inferred-let20 k)
            (let ((a (the Point15 (field-f18 k)))
                  (b (Tuple a (.px15 (field-f18 k)))))
              b))
          (define-struct (BoxP20 :a) (bx20 Integer) (val20 :a))
          (define-type (Tag20 :a) (declare I20 (Tag20 Integer)) (declare O20 (Tag20 :a)))
          (define-class (Route20 :a :b (:a -> :b)) (route20 (:a * :b -> Unit)))
          (declare by-arm-box20 ((Route20 :k :p) (Route20 Unit Boolean) => Tag20 :a * :k * :p -> coalton/types:TypeScheme))
          (define (by-arm-box20 _tag _k _p)
            (coalton:type-of
              (fn (x d)
                (let ((u (route20 _k x))
                      (v (.bx20 (BoxP20 2 x))))
                  (Tuple u v))
                (route20 Unit d)
                (match _tag ((I20) (progn (route20 d x) (route20 True (Point15 1)))) ((O20) Unit))
                (.px15 x))))
          (define-class (Tie20 :k :h (:k -> :h)) (get-tie20 (:k -> :h)))
          (define-class (Step20 :h :e (:h -> :e)))
          (define-instance (Extra15 :h => Step20 :h Integer))
          (define-class (Prove20 :x :e) (prove-it20 (:x * :e -> Unit)))
          (define-instance (Step20 :x :e => Prove20 :x :e)
            (define (prove-it20 _ _) Unit))
          (define-type (BoxTie20 :k)
            (declare PackTie20 ((Extra15 :h) (Tie20 :k :h) => :h -> BoxTie20 :k)))
          (declare outer-direct20 (:e * :k * BoxTie20 :k -> coalton/types:TypeScheme))
          (define (outer-direct20 _e _k _box)
            (coalton:type-of
              (match _box
                ((PackTie20 _h)
                 (prove-it20 (get-tie20 _k) _e)))))
          (define (f1-decl-acc21 k)
            (let ((declare a Integer)
                  (a (.px15 k))
                  (b (Tuple a (the Point15 k))))
              b))
          (define (f2-decl-acc21 k)
            (let ((declare a Integer)
                  (b (Tuple a (the Point15 k)))
                  (a (.px15 k)))
              b))
          (define-class (Relate21 :a :b) (relate21 (:a * :b -> Unit)))
          (declare check-uncommitted21
            ((Route20 :k :p) (Route20 Unit :j) (Route20 :j Point15)
             => :k * :p * :j -> coalton/types:TypeScheme))
          (define (check-uncommitted21 _k _p _j)
            (coalton:type-of
              (fn (x a y)
                (let ((u (progn (route20 _k x)
                                (relate21 x a)
                                (route20 Unit a)
                                (route20 a y)))
                      (v (.px15 y)))
                  (Tuple (Tuple u v) (the Point15 x))))))
          (declare reflect-earlier-wanted-ba21 (PackSteps18 -> coalton/types:TypeScheme))
          (define (reflect-earlier-wanted-ba21 _p)
            (coalton:type-of
              (match _p
                ((MkPackSteps18 _h)
                 (fn (k)
                   (let ((b (.px15 (field-f18 k)))
                         (a (the Point15 (field-f18 k))))
                     (Tuple a b)))))))
          (declare reflect-decl-wanted-ba21 (PackSteps18 -> coalton/types:TypeScheme))
          (define (reflect-decl-wanted-ba21 _p)
            (coalton:type-of
              (match _p
                ((MkPackSteps18 _h)
                 (fn (k)
                   (let ((b (.px15 (field-f18 k)))
                         (declare a Point15)
                         (a (field-f18 k)))
                     (Tuple a b)))))))
          (declare reflect-steps-321-21 (PackSteps18 -> coalton/types:TypeScheme))
          (define (reflect-steps-321-21 _p)
            (coalton:type-of
              (match _p
                ((MkPackSteps18 _h)
                 (fn (x y)
                   (let ((v (.px15 x))
                         (u2 (step-d18 y x))
                         (u1 (step-c18 (the Integer 0) y)))
                     (Tuple u1 (Tuple u2 v))))))))
          (declare reflect-rec-vu21 (PackSteps18 -> coalton/types:TypeScheme))
          (define (reflect-rec-vu21 _p)
            (coalton:type-of
              (match _p
                ((MkPackSteps18 _h)
                 (fn (x y)
                   (rec again ((v (progn (step-d18 y x) (.px15 x)))
                               (u (step-c18 (the Integer 0) y)))
                     (Tuple u v)))))))
          (define-class (Key21 :q :p (:q -> :p)))
          (define-class (GetR21 :h :r (:h -> :r)) (get-r21 (:h -> :r)))
          (define-type (Pack21 :q)
            (declare MkPack21 ((Key21 :q :e) (GetR21 :e Point15) => (Pack21 :q))))
          (declare use-pack21
            (forall (:q) ((Pack21 :q) * ((forall (:p) (Key21 :q :p => :q * :p -> Integer)) -> Integer) -> Integer)))
          (define (use-pack21 pack run)
            (match pack
              ((MkPack21) (run (fn (_q p) (.px15 (get-r21 p)))))))
          (declare use-pack-outer-key21
            (forall (:q :h) ((Key21 :q :h) => (Pack21 :q) * :q * :h * ((forall (:p) (Key21 :q :p => :q * :p -> Integer)) -> Integer) -> Integer)))
          (define (use-pack-outer-key21 pack _q _h run)
            (match pack
              ((MkPack21) (run (fn (_q p) (.px15 (get-r21 p)))))))
          (define-instance (Key21 Char Boolean))
          (define-instance (GetR21 Boolean Point15) (define (get-r21 b) (Point15 (if b 73 19))))
          (define-struct (Wrap22 :a) (inner22 :a))
          (define-class (Pick22 :k :c (:k -> :c)) (pick22 (:k * :c -> :c)))
          (define-instance (Pick22 Char (coalton/vector:Vector (Wrap22 Integer))) (define (pick22 _ c) c))
          (define (z2-22 key)
            (let ((n (coalton/classes:fold (fn (acc w) (+ acc (.inner22 w))) 0 (pick22 key [(Wrap22 1) (Wrap22 2)])))
                  (m (the Char key)))
              (Tuple n m)))
          (define-type (Ctx22 :k :p)
            (declare MkCtx22 ((Route20 Unit :k) (StepD18 :k (Wrap22 :p)) => Ctx22 :k :p)))
          (declare f2-22 (forall (:k :p :a) (Ctx22 :k :p * :a -> coalton/types:TypeScheme)))
          (define (f2-22 ctx _p)
            (match ctx
              ((MkCtx22)
               (coalton:type-of (fn (x d)
                 (let ((_setup (progn (route20 Unit d) (step-d18 d x)))
                       (u (.inner22 x)))
                   (the (Wrap22 Integer) x)
                   u))))))
          (define (f-rec-let22 p)
            (let ((a (rec loop ((x (.px15 p))) x))
                  (_b (the Point15 p)))
              a))
          (define (f-rec-fd-let22 k)
            (let ((a (rec again ((n (.px15 (field-f18 k)))) n))
                  (b (the Point15 (field-f18 k))))
              (Tuple a b)))
          (declare astra3-22 ((Route20 Unit :j) (Route20 :j Point15) => :j -> coalton/types:TypeScheme))
          (define (astra3-22 _j)
            (coalton:type-of
              (fn (a x y)
                (let ((u1 (progn (route20 Unit a) (route20 a x)))
                      (u2 (progn (route20 a y) (.px15 x))))
                  (Tuple u1 u2)))))
          (define-class (Forward22 :k :v) (send-it22 (:k * :v -> Unit)))
          (define-instance (FieldF18 :k :v => Forward22 :k :v) (define (send-it22 _ _) Unit))
          (define (astra4-let22 k)
            (let ((u (send-it22 k (Point15 1)))
                  (v (.px15 (field-f18 k))))
              (Tuple u v)))
          (define (astra4-rec22 k)
            (rec loop ((u (send-it22 k (Point15 1)))
                       (v (.px15 (field-f18 k))))
              (Tuple u v)))
          (define-type (AnyCtx23 :u)
            (declare MkAnyCtx23 ((Route20 :u :k) (StepD18 :k (Wrap22 :p)) => AnyCtx23 :u)))
          (declare run-forall23
            ((forall (:u :k :p) ((Route20 :u :k) (StepD18 :k (Wrap22 :p)) => :u * :k * :p -> coalton/types:TypeScheme)) -> Unit))
          (define (run-forall23 _) Unit)
          (define (f2-forall23)
            (run-forall23
              (fn (u0 _k _p)
                (coalton:type-of (fn (x d)
                  (let ((_setup (progn (route20 u0 d) (step-d18 d x)))
                        (u (.inner22 x)))
                    (the (Wrap22 Integer) x)
                    u))))))
          (declare f2-exist23 (forall (:u) (AnyCtx23 :u * :u -> coalton/types:TypeScheme)))
          (define (f2-exist23 ctx u0)
            (match ctx
              ((MkAnyCtx23)
               (coalton:type-of (fn (x d)
                 (let ((_setup (progn (route20 u0 d) (step-d18 d x)))
                       (u (.inner22 x)))
                   (the (Wrap22 Integer) x)
                   u))))))
          (define-type AnyKey23 (declare MkAnyKey23 (:h -> AnyKey23)))
          (define (ok-rigid23 box)
            (match box
              ((MkAnyKey23 h)
               (coalton:type-of
                 (let* ((u (if True (field-f18 h) (Point15 1)))
                        (v (.px15 (field-f18 h))))
                   (Tuple u v))))))
          (define (ok-ground23)
            (coalton:type-of
              (let ((a (the Point15 (field-f18 Unit)))
                    (b (progn a (.px15 (field-f18 Unit)))))
                (Tuple a b))))
          (define (ok-single-rec23)
            (coalton:type-of
              (fn (p)
                (let ((f (fn (xs)
                           (let ((r (rec again ((v (progn (if True xs [True]) (.px15 p)))) v))
                                 (len (coalton/list:length xs)))
                             (+ r (into len)))))
                      (q (the Point15 p)))
                  (Tuple (f Nil) q)))))
          (define-class (ShowEx24 :a) (show-ex24 (:a -> String)))
          (define-instance (ShowEx24 Integer) (define (show-ex24 _) \"int\"))
          (define-class (ConvertEx24 :a :r) (convert-ex24 (:a -> :r)))
          (define-instance (ShowEx24 :a => ConvertEx24 :a String) (define (convert-ex24 a) (show-ex24 a)))
          (define-instance (ConvertEx24 Integer Boolean) (define (convert-ex24 _) True))
          (define-type AnyShow24 (declare MkAnyShow24 (ShowEx24 :a => :a -> AnyShow24)))
          (define-exception WrapEx24 (WrapEx24 AnyShow24))
          (define-exception FallbackEx24 (FallbackEx24))
          (define-resumption (WrapRes24 AnyShow24))
          (define-resumption FallbackRes24)
          (define (catch-ex-wrap-first24 _)
            (catch (throw (WrapEx24 (MkAnyShow24 42)))
              ((WrapEx24 (MkAnyShow24 a)) (convert-ex24 a))
              ((FallbackEx24) \"fallback\")))
          (define (res-wrap-first24 _)
            (resumable (progn (resume-to (WrapRes24 (MkAnyShow24 42))) \"init\")
              ((WrapRes24 (MkAnyShow24 a)) (convert-ex24 a))
              ((FallbackRes24) \"fallback\")))
          (define-class (FieldF18 :k :v => SubField24 :k :v) (sub-needs24 (:k * :v -> Unit)))
          (define (sub-let-star24 _x)
            (coalton:type-of
              (let* ((u (sub-needs24 Unit (Point15 1)))
                     (v (.px15 (field-f18 Unit))))
                (Tuple u v))))
          (define (rec-ground-order24)
            (coalton:type-of
              (rec again ((n (.px15 (field-f18 Unit)))
                          (row (the Point15 (field-f18 Unit))))
                (Tuple row n))))
          (define (rec-ground-declared25)
            (coalton:type-of
              (rec again ((declare n Integer)
                          (n (.px15 (field-f18 Unit)))
                          (row (the Point15 (field-f18 Unit))))
                (Tuple row n))))
          (define (let-ground-order25)
            (coalton:type-of
              (let ((n (.px15 (field-f18 Unit)))
                    (row (the Point15 (field-f18 Unit))))
                (Tuple row n))))
          (define (let-ground-declared25)
            (coalton:type-of
              (let ((declare n Integer)
                    (n (.px15 (field-f18 Unit)))
                    (row (the Point15 (field-f18 Unit))))
                (Tuple row n))))
          (define (rec-builder-order25-1)
            (coalton:type-of
              (rec go ((n (coalton/classes:fold (fn (_ r) (.px15 r)) 0 (pick22 Unit [(Point15 5)])))
                       (_xs (pick22 Unit (the (List Point15) Nil))))
                n)))
          (define (rec-builder-order25-2)
            (coalton:type-of
              (rec go ((_xs (pick22 Unit (the (List Point15) Nil)))
                       (n (coalton/classes:fold (fn (_ r) (.px15 r)) 0 (pick22 Unit [(Point15 5)]))))
                n)))
          (define (let-star-via-ground25)
            (coalton:type-of
              (let* ((_u (send-it22 Unit (Point15 0)))
                     (x (.px15 (field-f18 Unit))))
                x)))")
        (codegen-test-compile
         "(declare *dyn25* (Unit -> Integer))
          (define *dyn25* (fn (_) 0))
          (define (inside-dyn-exist25 any-val z)
            (match any-val
              ((MkAnyKey23 _)
               (let* ((u (send-it22 z (Point15 1))))
                 (dynamic-bind ((*dyn25* (fn (_) (.px15 (field-f18 z)))))
                   (Tuple u (Tuple (the String z) (*dyn25* Unit))))))))
          (define-struct BoxStr25 (bs25 String))
          (define-class (PickBox25 :a :r :box (:a :r -> :box))
            (pick-box25 (:a -> Tuple :r :box)))
          (define-instance (PickBox25 Integer String BoxStr25)
            (define (pick-box25 _) (Tuple \"picked\" (BoxStr25 \"picked\"))))
          (define-type (Constrained25 :a)
            (declare MkConstrained25 (PickBox25 :a String BoxStr25 => :a -> Constrained25 :a)))
          (define-exception WrapConstrained25 (WrapConstrained25 (Constrained25 Integer)))
          (define-exception FallbackConstrained25 (FallbackConstrained25))
          (define-resumption (WrapResConstrained25 (Constrained25 Integer)))
          (define-resumption FallbackResConstrained25)
          (define (catch-constrained-first25 _)
            (catch (throw (WrapConstrained25 (MkConstrained25 1)))
              ((WrapConstrained25 (MkConstrained25 x))
               (match (pick-box25 x)
                 ((Tuple r box) (if False r (.bs25 box)))))
              ((FallbackConstrained25) \"fallback\")))
          (define (res-constrained-first25 _)
            (resumable (progn (resume-to (WrapResConstrained25 (MkConstrained25 1))) \"init\")
              ((WrapResConstrained25 (MkConstrained25 x))
               (match (pick-box25 x)
                 ((Tuple r box) (if False r (.bs25 box)))))
              ((FallbackResConstrained25) \"fallback\")))
          (define (catch-guarded-field25 _)
            (catch (.bs25 (BoxStr25 \"ok\"))
              ((WrapEx24 (MkAnyShow24 a)) (convert-ex24 a))))
          (define (res-guarded-field25 _)
            (resumable (.bs25 (BoxStr25 \"ok\"))
              ((WrapRes24 (MkAnyShow24 a)) (convert-ex24 a))))
          (define (rec-seed-list26 k)
            (Tuple (rec go ((xs [1 2])
                            (n (.px15 (field-f18 k))))
                     (Tuple (the (List Integer) xs) n))
                   (the String k)))
          (define (rec-seed-list-swapped26 k)
            (Tuple (rec go ((n (.px15 (field-f18 k)))
                            (xs [1 2]))
                     (Tuple (the (List Integer) xs) n))
                   (the String k)))
          (define-class (PickVia26 :tag :k :v (:k -> :v)) (pick-via26 (:tag * :k -> :v)))
          (define-instance (PickVia26 :tag Unit Point15) (define (pick-via26 _ _) (Point15 26)))
          (define-class (ForwardVia26 :tag :k :v) (send-via26 (:tag * :k * :v -> Unit)))
          (define-instance (PickVia26 :tag :k :v => ForwardVia26 :tag :k :v)
            (define (send-via26 _ _ _) Unit))
          (define (poly-let-star26 t1 t2)
            (let* ((_u (send-via26 t1 Unit (Point15 0)))
                   (x (.px15 (pick-via26 t2 Unit))))
              x))
          (define (nested-let-ground26 t1 t2)
            (let ((n (let ((v (.px15 (pick-via26 t1 Unit)))) v))
                  (row (the Point15 (pick-via26 t2 Unit))))
              (Tuple (.px15 row) n)))
          (define-class (PickC26 :tag :k :c (:k -> :c)) (pick-c26 (:tag * :k * :c -> :c)))
          (define-instance (PickC26 :tag Unit (List Point15)) (define (pick-c26 _ _ c) c))
          (define-class (PickU26 :k :c :t (:k -> :c)) (pick-u26 (:k * :c * :t -> Unit)))
          (define-instance (PickU26 Unit (List Boolean) :t) (define (pick-u26 _ _ _) Unit))
          (define (run-pick-decl26 tag)
            (rec go ((declare n Unit)
                     (n (pick-u26 Unit [True] tag))
                     (_m (pick-u26 Unit (Cons True Nil) tag)))
              n))
          (define (pure-let-builder26 t1 t2)
            (let ((n (coalton/classes:fold (fn (_ r) (.px15 r)) 0 (pick-c26 t1 Unit [(Point15 5)])))
                  (_xs (pick-c26 t2 Unit (the (List Point15) Nil))))
              n))
          (define (pure-rec-decl-builder26 t1 t2)
            (rec go ((declare n Integer)
                     (n (coalton/classes:fold (fn (_ r) (.px15 r)) 0 (pick-c26 t1 Unit [(Point15 5)])))
                     (_xs (pick-c26 t2 Unit (the (List Point15) Nil))))
              n))
          (define-struct (Box26 :a) (v26 :a))
          (define-exception ExistEx26 (ExistEx26 AnyKey23))
          (define-exception ForceBoxEx26 (ForceBoxEx26))
          (define-resumption (ExistRes26 AnyKey23))
          (define-resumption ForceBoxRes26)
          (define (read-box-catch26 flag x fallback)
            (catch (.v26 x)
              ((WrapEx24 (MkAnyShow24 a)) (convert-ex24 a))
              (_ (fallback (if flag x (.v26 (Box26 (Box26 \"ok26\"))))))))
          (define (read-box-res26 flag x fallback)
            (resumable (.v26 x)
              ((WrapRes24 (MkAnyShow24 a)) (convert-ex24 a))
              ((ForceBoxRes26) (fallback (if flag x (.v26 (Box26 (Box26 \"ok26\"))))))))
          (define (catch-exist26 box)
            (catch (throw (WrapEx24 (MkAnyShow24 42)))
              ((WrapEx24 (MkAnyShow24 a)) (convert-ex24 a))
              ((ExistEx26 (MkAnyKey23 _)) (.v26 box))
              ((ForceBoxEx26) (progn (the (Box26 String) box) \"unreached\"))))
          (define (res-exist26 box)
            (resumable (progn (resume-to (WrapRes24 (MkAnyShow24 42))) \"init\")
              ((WrapRes24 (MkAnyShow24 a)) (convert-ex24 a))
              ((ExistRes26 (MkAnyKey23 _)) (.v26 box))
              ((ForceBoxRes26) (progn (the (Box26 String) box) \"unreached\"))))
          (define-class (Triv26 :h))
          (define-instance (Triv26 Unit))
          (define-class (PickFD26 :i :v (:i -> :v)) (pick-fd26 (:i -> :v)))
          (define-instance (PickFD26 Integer Integer) (define (pick-fd26 _) 42))
          (define-instance (PickFD26 Boolean String) (define (pick-fd26 _) \"hello\"))
          (define-class (PickFD26 :i :v => UseHidden26 :h :i :v)
            (use-hidden26 (:h * :i * :v -> Unit)))
          (define-instance (Triv26 :h => UseHidden26 :h Integer Integer)
            (define (use-hidden26 _ _ _) Unit))
          (define-type (Tag26 :i)
            (declare MkInt26 ((Triv26 :h) (PickFD26 Integer Integer) => :h -> Tag26 Integer))
            (declare MkBool26 (Tag26 Boolean)))
          (declare valid-poly26 (PickFD26 :i :v => Tag26 :i * :i * :v -> Unit))
          (define (valid-poly26 tag x r)
            (match tag
              ((MkInt26 h) (use-hidden26 h x r))
              ((MkBool26) Unit)))
          (define-class (Grow27 :a) (grow27 (:a -> Unit)))
          (define-instance ((Grow27 (List :a)) (Grow27 (Optional :a)) => Grow27 :a)
            (define (grow27 _) Unit))
          (declare f-grow27 ((Grow27 (List :v)) (Grow27 (Optional :v)) => :v -> Unit))
          (define (f-grow27 v)
            ((fn (w y) (let ((h (fn (_u) (progn (grow27 y) (.v26 w))))) (h Unit)))
             (Box26 Unit) v))
          (define-class (TypeEq27 :k :t (:k -> :t)))
          (define-instance (TypeEq27 Integer (Integer * Integer -> Boolean)))
          (define-type (AnyFn27 :i)
            (declare MkAnyFn27 (TypeEq27 :i :h => :h -> AnyFn27 :i)))
          (define-type (WitFn27 :i)
            (declare MkWitFn27 (TypeEq27 Integer (Integer * Integer -> Boolean) => WitFn27 Integer)))
          (declare test-any-fn27 (AnyFn27 :i * WitFn27 :i -> UFix))
          (define (test-any-fn27 a w)
            (match (Tuple a w)
              ((Tuple (MkAnyFn27 h) (MkWitFn27))
               (coalton/lisparray:length (coalton/lisparray:make 1 h)))))
          (define-class (Key27 :k :v (:k -> :v)))
          (define-instance (Key27 Integer Integer))
          (define-instance (Key27 String (Unit * Unit -> Unit)))
          (define-instance (Key27 Char Boolean))
          (define-type (Pack27 :k)
            (declare MkPack27 (Key27 :k :h => :h -> Pack27 :k)))
          (declare cmp27 (Key27 :k Integer => Pack27 :k -> Boolean))
          (define (cmp27 p)
            (match p ((MkPack27 h) (== h h))))
          (declare fun-repr27 (Key27 :k (Unit * Unit -> Unit) => Pack27 :k -> coalton/types:LispType))
          (define (fun-repr27 p)
            (match p ((MkPack27 h) (coalton/types:runtime-repr-of h))))
          (define-type (WithKey27 :k)
            (declare MkWith27 ((Key27 :k Boolean) (Eq :h) => :h -> WithKey27 :k)))
          (declare check-it27 (Key27 :k :v => WithKey27 :k * :v -> Boolean))
          (define (check-it27 p x)
            (match p ((MkWith27 h) (== (Tuple h x) (Tuple h x)))))
          (define-class (PickFD26 :i :v => UseNoHidden27 :i :v)
            (use-no-hidden27 (:i * :v -> Unit)))
          (define-instance (UseNoHidden27 Integer Integer)
            (define (use-no-hidden27 _ _) Unit))
          (declare valid-no-hidden27 (PickFD26 :i :v => Tag26 :i * :i * :v -> Unit))
          (define (valid-no-hidden27 tag x r)
            (match tag
              ((MkInt26 _) (use-no-hidden27 x r))
              ((MkBool26) Unit)))
          (define-class (RelayC27 :tag :k :c) (relay-c27 (:tag * :k * :c -> :c)))
          (define-instance (PickC26 :tag :k :c => RelayC27 :tag :k :c)
            (define (relay-c27 tag k c) (pick-c26 tag k c)))
          (define (relay-no-acc27 t1 t2)
            (let ((n (coalton/classes:fold (fn (_ _) (the Integer 5)) 0 (relay-c27 t1 Unit [(Point15 5)])))
                  (_xs (relay-c27 t2 Unit (the (List Point15) Nil))))
              n))
          (declare use-relay-no-acc27 ((PickC26 :t1 Unit (List Point15)) (PickC26 :t2 Unit (List Point15)) => :t1 * :t2 -> Integer))
          (define (use-relay-no-acc27 t1 t2) (relay-no-acc27 t1 t2))
          (define-class (Sink27 :v) (sink27 (:v -> Integer)))
          (define-instance (Sink27 Point15) (define (sink27 p) (.px15 p)))
          (define-class (RelayVia27 :tag :k :v) (relay-via27 (:tag * :k -> :v)))
          (define-instance (PickVia26 :tag :k :v => RelayVia27 :tag :k :v)
            (define (relay-via27 tag k) (pick-via26 tag k)))
          (define (relay-sink-let27 t1 t2)
            (let ((f (fn (_) (sink27 (relay-via27 t1 Unit))))
                  (_v (the Point15 (relay-via27 t2 Unit))))
              (f Unit)))
          (define-class (SourceUn27 :t :k :v (:k -> :v))
            (fetch-un27 (:t * :k * :v -> :v)))
          (define-instance (SourceUn27 :t Unit Point15)
            (define (fetch-un27 _ _ p) p))
          (define (probe-unused27 tag x)
            (let ((n (.px15 (fetch-un27 tag Unit x)))
                  (_unused (fn (q) (fetch-un27 q Unit False))))
              (Tuple n (the Point15 x))))
          (define (probe-rec-body27 tag)
            (rec loop ((a (pick-via26 tag Unit))
                       (b (.px15 (pick-via26 tag Unit))))
              (Tuple (the Point15 a) b)))
          (define-class (GetCatch27 :k :v (:k -> :v)) (get-val-catch27 (:k -> :v)))
          (define-instance (GetCatch27 Unit BoxStr25) (define (get-val-catch27 _) (BoxStr25 \"ok27\")))
          (define (probe-catch-fd27 _)
            (catch (.bs25 (get-val-catch27 Unit))
              ((WrapEx24 (MkAnyShow24 x)) (convert-ex24 x))))
          (define (probe-res-fd27 _)
            (resumable (.bs25 (get-val-catch27 Unit))
              ((WrapRes24 (MkAnyShow24 x)) (convert-ex24 x))))
          (define-class (Big28 :a) (big28 (:a -> Unit)))
          (define-instance (Big28 :a) (define (big28 _) Unit))
          (define (g-grow28)
            (coalton:type-of
              (fn (x y)
                (let ((_u (grow27 x))
                      (_w (big28 (Cons (Cons (Cons (Cons (Cons (Cons (Cons (Cons (Cons (Cons (Cons (Cons y Nil) Nil) Nil) Nil) Nil) Nil) Nil) Nil) Nil) Nil) Nil) Nil))))
                  Unit))))
          (define-class (GrowG28 :a) (grow-fn28 (:a -> Integer)))
          (define-instance (GrowG28 (List :a) => GrowG28 :a)
            (define (grow-fn28 _) 99))
          (define-type (GrowBox28 :k1 :k2 :u :v2)
            (declare MkGrowBox28
              ((Key27 :k1 (List (List :v2)))
               (Key27 :k2 (List (List :h)))
               (Key27 :u :k3)
               (GrowG28 :k3)
               => :h -> GrowBox28 :k1 :k2 :u :v2)))
          (declare run-grow28
            ((Key27 :k2 :v2) (Key27 :k1 :m) (Key27 :u (List (List (List :m))))
             => GrowBox28 :k1 :k2 :u :v2 -> Integer))
          (define (run-grow28 b)
            (match b
              ((MkGrowBox28 x) (grow-fn28 x))))
          (define-class (Step1-28 :a :u (:a -> :u))
            (to-u28 (:a -> :u)))
          (define-instance (Step1-28 Integer String)
            (define (to-u28 _) \"ok28\"))
          (define-class (Step2-28 :u)
            (step2-msg28 (:u -> String)))
          (define-instance (Step2-28 String)
            (define (step2-msg28 s) s))
          (define-class (UseBoth28 :a)
            (use-both28 (:a -> String)))
          (define-instance ((Step1-28 :a :u) (Step2-28 :u) => UseBoth28 :a)
            (define (use-both28 a) (step2-msg28 (to-u28 a))))
          (declare run-chained28 (Key27 :k Integer => Pack27 :k -> String))
          (define (run-chained28 b)
            (match b
              ((MkPack27 x) (step2-msg28 (to-u28 x)))))
          (declare run-both28 (Key27 :k Integer => Pack27 :k -> String))
          (define (run-both28 b)
            (match b
              ((MkPack27 x) (use-both28 x))))
          (define (probe-multi28 tag x y)
            (let ((n (.px15 (fetch-un27 tag Unit x)))
                  (_unused (fn (q) (Tuple (.px15 y) (fetch-un27 q Unit False)))))
              (Tuple n (Tuple (the Point15 x) (the Point15 y)))))
          (define (demo-scheme-acc28 tag x y)
            (let ((n (.px15 (fetch-un27 tag Unit x)))
                  (_g (fn (q) (fetch-un27 q Unit False) (.px15 y))))
              (the Point15 x)
              (the Point15 y)
              n))
          (define (one-binding-rec28 t1 t2)
            (rec loop ((b (.px15 (relay-via27 t1 Unit))))
              (progn (the Point15 (relay-via27 t2 Unit))
                     b)))
          (define (demo-rec-builder28)
            (rec go ((b (coalton/classes:fold (fn (_ row) (.px15 row)) 0 [(Point15 28)]))
                     (_u Unit))
              b))
          (define-class (Anchor28 :k :v (:k -> :v)))
          (define-class (Probe28 :v) (probe-v28 (:v -> Unit)))
          (define-instance (Anchor28 Unit :v => Probe28 :v)
            (define (probe-v28 _) Unit))
          (define (demo-anchor28)
            (let ((_f (fn (x) (probe-v28 x)))
                  (_u Unit))
              Unit))
          (define (catch-exist-branch28 _)
            (catch (throw (WrapEx24 (MkAnyShow24 42)))
              ((WrapEx24 (MkAnyShow24 x)) (convert-ex24 x))
              ((ExistEx26 (MkAnyKey23 _)) (.bs25 (get-val-catch27 Unit)))))
          (define (catch-cross-fd28 t1 t2)
            (catch (progn (the Point15 (fetch-un27 t1 Unit (Point15 1)))
                          (throw (WrapEx24 (MkAnyShow24 42))))
              ((WrapEx24 (MkAnyShow24 x)) (if (== (.px15 (fetch-un27 t2 Unit (Point15 1))) 1) (convert-ex24 x) \"no\"))))
          (define-type Packed28 (declare Pack28 (Into :x Boolean => :x -> Packed28)))
          (define-exception E28 (E28 Boolean Packed28))
          (define-resumption (ERes28 Boolean Packed28))
          (define-class (ReadV28 :k :r (:k -> :r)) (read-v28 (:k -> :r)))
          (define-instance (ReadV28 Unit Boolean) (define (read-v28 _) True))
          (define (demo-catch-pack28 _)
            (catch (throw (E28 True (Pack28 True)))
              ((E28 (True) (Pack28 x)) (into x))
              ((E28 (False) (Pack28 _)) (read-v28 Unit))))
          (define (demo-res-pack28 _)
            (resumable (progn (resume-to (ERes28 True (Pack28 True))) False)
              ((ERes28 (True) (Pack28 x)) (into x))
              ((ERes28 (False) (Pack28 _)) (read-v28 Unit))))")
        (codegen-test-compile
         "(declare outer-grow29 ((Big28 (List (List (List (List (List (List (List (List (List (List (List Unit))))))))))))
                                 (Grow27 :y) => :y -> Unit))
          (define (outer-grow29 y) (rec go ((f (fn (x) (grow27 x)))) (f y)))
          (define-class (Step0-29 :b :u (:b -> :u))
            (to-u0-29 (:b -> :u)))
          (define-instance (Step0-29 Boolean String)
            (define (to-u0-29 _) \"ok29\"))
          (define-class (Mid29 :a :u (:a -> :u))
            (mid-u29 (:a -> :u)))
          (define-instance (Step0-29 Boolean :u => Mid29 Integer :u)
            (define (mid-u29 _) (to-u0-29 True)))
          (define-class (UseBothMid29 :a)
            (use-both-mid29 (:a -> String)))
          (define-instance ((Mid29 :a :u) (Step2-28 :u) => UseBothMid29 :a)
            (define (use-both-mid29 a) (step2-msg28 (mid-u29 a))))
          (declare run-gadt-both29 (Key27 :k Integer => Pack27 :k -> String))
          (define (run-gadt-both29 p)
            (match p
              ((MkPack27 x) (use-both-mid29 x))))
          (define-class (GrowOut29 :a :r (:a -> :r))
            (grow-out29 (:a -> :r)))
          (define-instance (GrowOut29 (List :a) :r => GrowOut29 :a :r)
            (define (grow-out29 x) (grow-out29 (Cons x Nil))))
          (define-class (UseBothGrow29 :a)
            (use-both-grow29 (:a -> Integer)))
          (define-instance ((GrowOut29 :a :r) (Sink27 :r) => UseBothGrow29 :a)
            (define (use-both-grow29 x) (sink27 (grow-out29 x))))
          (define-type (GrowBox29 :k1 :k2 :u :v2)
            (declare MkGrowBox29
              ((Key27 :k1 (List (List :v2)))
               (Key27 :k2 (List (List :h)))
               (Key27 :u :k3)
               (GrowOut29 :k3 Point15)
               => :h -> GrowBox29 :k1 :k2 :u :v2)))
          (declare run-grow-both29
            ((Key27 :k2 :v2) (Key27 :k1 :m) (Key27 :u (List (List (List :m))))
             => GrowBox29 :k1 :k2 :u :v2 -> Integer))
          (define (run-grow-both29 b)
            (match b
              ((MkGrowBox29 x) (use-both-grow29 x))))
          (define-instance (Key27 Unit (List Integer)))
          (define-class (Valid29 :p) (valid29 (:p -> Boolean)))
          (define-instance (Valid29 (Tuple (List :a) (Optional :a)))
            (define (valid29 _) True))
          (declare demo-nonlinear29 (Key27 :k (List Integer) => Pack27 :k -> Boolean))
          (define (demo-nonlinear29 p)
            (match p ((MkPack27 h) (valid29 (Tuple h None)))))
          (define-class (GrowH29 :a :r (:a -> :r))
            (grow-h29 (:a * :r -> Unit)))
          (define-instance (GrowH29 (List :a) :r => GrowH29 :a :r)
            (define (grow-h29 x r) (grow-h29 (Cons x Nil) r)))
          (define-class (StartHigh29 :b :r)
            (start-high29 (:b * :r -> Unit)))
          (define-instance (GrowH29 (List (List (List :x))) :r => StartHigh29 (List (List (List (List (List (List :x)))))) :r)
            (define (start-high29 _ _) Unit))
          (define (test-low-first29 x y)
            (let ((_a (grow-h29 (Cons (Cons (Cons (Cons (Cons (Cons x Nil) Nil) Nil) Nil) Nil) Nil) (Point15 1)))
                  (_l (grow-h29 (Cons x Nil) y))
                  (_h (start-high29 (Cons (Cons (Cons (Cons (Cons (Cons x Nil) Nil) Nil) Nil) Nil) Nil) y)))
              (coalton:type-of (fn (_) (.px15 y)))))
          (define-class (Step1Hop29 :q :a :u (:a -> :u))
            (step1-hop29 (:q * :a * :u -> Unit)))
          (define-instance (Step1Hop29 :q Integer Boolean)
            (define (step1-hop29 _ _ _) Unit))
          (define-class (Step2Hop29 :u :r (:u -> :r))
            (step2-hop29 (:u -> :r)))
          (define-instance (Step2Hop29 Boolean Point15)
            (define (step2-hop29 _) (Point15 42)))
          (define (two-hop29 a u)
            (let ((_f (fn (q)
                        (step1-hop29 q a u)
                        (.px15 (step2-hop29 u))))
                  (_fix (the Integer a)))
              _fix))
          (define (demo-tag29 k x y)
            (let ((n (.px15 (fetch-un27 Unit k x)))
                  (_g (fn (q) (fetch-un27 (Tuple q y) k False) (.px15 y))))
              (the Point15 x)
              (the Point15 y)
              n))
          (define-class (SubProbe29 :x :w (:x -> :w) (:w -> :x)))
          (define-class (ProbeP29 :x) (probe-p29 (:x -> Unit)))
          (define-instance ((SubProbe29 :x :w) (Anchor28 Unit :w) => ProbeP29 :x)
            (define (probe-p29 _) Unit))
          (define (demo-multi-probe29)
            (let ((_f (fn (x) (probe-p29 x)))
                  (_u Unit))
              Unit))
          (define-class (KeyAssoc29 :k :v (:k -> :v)) (check-key29 (:k * :v -> Unit)))
          (declare demo-assoc29 (Void -> Unit))
          (define (demo-assoc29)
            (let ((_f (fn (x) (check-key29 Unit x) (the (:f Boolean) [x => True])))
                  (_u Unit))
              Unit))
          (define-class (PickRec29 :tag :k :c (:k -> :c)) (pick-rec29 (:tag * :k * :c -> :c)))
          (define (demo-rec-single29 tag)
            (rec step ((xs (map .px15 (pick-rec29 tag Unit [(Point15 29)]))))
              xs))
          (define-instance (Anchor28 Unit Point15))
          (declare rec-1-ver29 (Probe28 Point15 => Unit -> Integer))
          (define (rec-1-ver29 _)
            (rec go ((b (coalton/classes:fold (fn (_ row) (probe-v28 row) (.px15 row)) 0 [(Point15 28)])))
              b))
          (declare rec-2-ver29 (Probe28 Point15 => Unit -> Integer))
          (define (rec-2-ver29 _)
            (rec go ((b (coalton/classes:fold (fn (_ row) (probe-v28 row) (.px15 row)) 0 [(Point15 28)]))
                     (_u Unit))
              b))
          (define-class (KeyAssoc29 :k :v => ReadAt29 :h :k :v) (read-it29 (:h * :k -> :v)))
          (define-instance (KeyAssoc29 :k Boolean => ReadAt29 :h :k Boolean)
            (define (read-it29 _ _) True))
          (define-instance (KeyAssoc29 Unit Boolean) (define (check-key29 _ _) Unit))
          (define (demo-catch-sup29 k)
            (catch (check-key29 k True)
              ((ExistEx26 (MkAnyKey23 h)) (read-it29 h k) Unit)))
          (define (demo-res-sup29 k)
            (resumable (check-key29 k True)
              ((ExistRes26 (MkAnyKey23 h)) (read-it29 h k) Unit)))
          (define-class (UniKey30 :k :v (:k -> :v))
            (uni-key30 (:k * :v -> Unit)))
          (define-class (UniKey30 :k :v => UniSub30 :k)
            (uni-sub30 (:k -> Unit)))
          (define-instance (UniKey30 Boolean Integer) (define (uni-key30 _ _) Unit))
          (define-instance (UniSub30 Boolean) (define (uni-sub30 _) Unit))
          (define-instance (UniKey30 Char String) (define (uni-key30 _ _) Unit))
          (define-instance (UniSub30 Char) (define (uni-sub30 _) Unit))
          (define (uni-catch30 x y)
            (catch (progn (uni-key30 x (the Integer 1))
                          (uni-key30 y \"hi\"))
              (_ (uni-sub30 x)
                 (uni-sub30 y))))
          (define (uni-res30 x y)
            (resumable (progn (uni-key30 x (the Integer 1))
                              (uni-key30 y \"hi\"))
              ((FallbackResConstrained25)
               (uni-sub30 x)
               (uni-sub30 y))))
          (define-class (BiKey30 :k :v (:k -> :v) (:v -> :k)))
          (define-class (BiKey30 :k :v => BiWrapped30 :k)
            (bi-wrapped30 (:k -> Unit)))
          (define (bi-catch-scheme30)
            (coalton:type-of
              (fn (a b)
                (catch Unit
                  (_ (bi-wrapped30 a)
                     (bi-wrapped30 b))))))
          (define (bi-res-scheme30)
            (coalton:type-of
              (fn (a b)
                (resumable Unit
                  ((FallbackResConstrained25)
                   (bi-wrapped30 a)
                   (bi-wrapped30 b))))))
          (define-class (ProbeEq30 :a :k :out)
            (probe-eq30 (:a * :k -> :out)))
          (define-instance (FieldF18 :k :out => ProbeEq30 Integer :k :out)
            (define (probe-eq30 _ k) (field-f18 k)))
          (define-instance (FieldF18 Integer Point15) (define (field-f18 _) (Point15 42)))
          (define-type (WitEq30 :k)
            (declare MkWitEq30 (Key27 :k Integer => WitEq30 :k)))
          (declare use-wit-probe30 ((Key27 :k :a) (FieldF18 :k Point15) => WitEq30 :k * :a * :k -> Integer))
          (define (use-wit-probe30 w a k)
            (match w
              ((MkWitEq30) (.px15 (probe-eq30 a k)))))
          (define-class (NoInstVia30 :tag :k :v (:k -> :v))
            (no-inst-via30 (:tag * :k -> :v)))
          (define-instance (NoInstVia30 Boolean Unit Point15)
            (define (no-inst-via30 _ _) (Point15 30)))
          (define-class (RelayVia30 :tag :k :v)
            (relay-via30 (:tag * :k -> :v)))
          (define-instance (NoInstVia30 :tag :k :v => RelayVia30 :tag :k :v)
            (define (relay-via30 tag k) (no-inst-via30 tag k)))
          (define (relay-sink30 t1 t2)
            (let ((f (fn (_) (sink27 (relay-via30 t1 Unit))))
                  (_v (the Point15 (relay-via30 t2 Unit))))
              (f Unit)))
          (define-class (NoInstPickC30 :tag :k :c (:k -> :c))
            (no-inst-pick-c30 (:tag * :k * :c -> :c)))
          (define-instance (NoInstPickC30 Boolean Unit (List Point15))
            (define (no-inst-pick-c30 _ _ c) c))
          (define-class (RelayH30 :h :tag :k :c)
            (relay-h30 (:h * :tag * :k * :c -> :c)))
          (define-instance (NoInstPickC30 :tag :k :c => RelayH30 Integer :tag :k :c)
            (define (relay-h30 _ tag k c) (no-inst-pick-c30 tag k c)))
          (define-type (BothEq30 :k) (BothEq30 (Pack27 :k) (WitEq30 :k)))
          (define (gadt-relay-top30 bw t1 t2)
            (match bw
              ((BothEq30 (MkPack27 h) (MkWitEq30))
               (let ((n (coalton/classes:fold (fn (_ _) (the Integer 30)) 0 (relay-h30 h t1 Unit [(Point15 5)])))
                     (_xs (relay-h30 h t2 Unit (the (List Point15) Nil))))
                 n))))
          (define-class (JumpGrow30 :a :r)
            (jump-grow30 (:a * :r -> Unit)))
          (define-instance (GrowH29 (List (List :a)) :r => JumpGrow30 :a :r)
            (define (jump-grow30 _ _) Unit))
          (define (jump-after-grow30 x y)
            (let ((_d (grow-h29 (Cons (Cons (Cons x Nil) Nil) Nil) (Point15 1)))
                  (_g (grow-h29 x y))
                  (_j (jump-grow30 x y)))
              (coalton:type-of (fn (_) (.px15 y)))))
          (define-class (Step2Multi30 :u :r :v (:u -> :r :v))
            (step2-multi30 (:u * :v -> :r)))
          (define-instance (Step2Multi30 Boolean Point15 String)
            (define (step2-multi30 _ _) (Point15 30)))
          (define (two-hop-multi30 a u v)
            (let ((_f (fn (q)
                        (step1-hop29 q a u)
                        (.px15 (step2-multi30 u v))))
                  (_fix (the Integer a)))
              _fix))
          (define-type (Base31 :i) Base31)
          (define-type (Tag31 :i :k :p)
            (declare P31 (Tag31 (Wrap15 (Tuple :k :p)) :k :p)))
          (declare attach31 (Base31 :i * :k * :p -> Tag31 :i :k :p))
          (define (attach31 _ _ _) (error \"unevaluated\"))
          (define-class (Pick31 :k :v (:k -> :v)))
          (define-class (Pick31 :k :v => Hold31 :h :k :v (:k -> :v))
            (hold31 (:h * :k -> :v)))
          (define-instance (Pick31 (Wrap15 :k) String))
          (define-class (Witness31 :h))
          (define-instance (Witness31 Unit))
          (define-type BoxedH31
            (declare MkBoxedH31 (Witness31 :h => :h -> BoxedH31))
            (declare NoBox31 BoxedH31))
          (define-exception BoxedNotice31 (BoxedNotified31 BoxedH31))
          (define-resumption (BoxedRetry31 BoxedH31))
          (define-instance ((Witness31 :h) (Pick31 (Wrap15 :k) :v) => Hold31 :h (Wrap15 :k) :v)
            (define (hold31 _ _) (error \"unevaluated\")))
          (declare via-catch-2branch31 (Pick31 :i :v => Base31 :i * :k * :v -> coalton/types:TypeScheme))
          (define (via-catch-2branch31 _base _k _v)
            (coalton:type-of
              (Tuple _v
                ((fn (u)
                   (catch (Tuple u (error \"r\"))
                     ((BoxedNotified31 (MkBoxedH31 h))
                      (let ((f (fn (w) (match (attach31 _base _k (the Integer 1)) ((P31) (hold31 h w))))))
                        (Tuple u (f u))))
                     ((BoxedNotified31 (NoBox31))
                      (Tuple (Wrap15 (Tuple _k (the Integer 1))) (error \"r2\")))))
                 (error \"u0\")))))
          (declare via-catch-2branch-flipped31 (Pick31 :i :v => Base31 :i * :k * :v -> coalton/types:TypeScheme))
          (define (via-catch-2branch-flipped31 _base _k _v)
            (coalton:type-of
              (Tuple _v
                ((fn (u)
                   (catch (Tuple u (error \"r\"))
                     ((BoxedNotified31 (NoBox31))
                      (Tuple (Wrap15 (Tuple _k (the Integer 1))) (error \"r2\")))
                     ((BoxedNotified31 (MkBoxedH31 h))
                      (let ((f (fn (w) (match (attach31 _base _k (the Integer 1)) ((P31) (hold31 h w))))))
                        (Tuple u (f u))))))
                 (error \"u0\")))))
          (declare via-res-2branch31 (Pick31 :i :v => Base31 :i * :k * :v -> coalton/types:TypeScheme))
          (define (via-res-2branch31 _base _k _v)
            (coalton:type-of
              (Tuple _v
                ((fn (u)
                   (resumable (Tuple u (error \"r\"))
                     ((BoxedRetry31 (MkBoxedH31 h))
                      (let ((f (fn (w) (match (attach31 _base _k (the Integer 1)) ((P31) (hold31 h w))))))
                        (Tuple u (f u))))
                     ((BoxedRetry31 (NoBox31))
                      (Tuple (Wrap15 (Tuple _k (the Integer 1))) (error \"r2\")))))
                 (error \"u0\")))))
          (define-class (Route31 :h :v (:h -> :v)))
          (define-class ((Key27 :k :h) (Route31 :h :v) => Combo31 :k :v (:k -> :v)))
          (define-type WitRoute31
            (declare MkWitRoute31 (Route31 Integer Boolean => WitRoute31)))
          (define-class (SelectH31 :v :tag :k :c)
            (select-h31 (:v * :tag * :k * :c -> :c)))
          (define-instance (NoInstPickC30 :tag :k :c => SelectH31 Boolean :tag :k :c)
            (define (select-h31 _ tag k c) (no-inst-pick-c30 tag k c)))
          (declare combo-private-eq31
            ((Combo31 :k :v) (Key27 :k Integer)
             (NoInstPickC30 :t1 Unit (List Point15))
             (NoInstPickC30 :t2 Unit (List Point15))
             => WitRoute31 * :k * :v * :t1 * :t2 -> Integer))
          (define (combo-private-eq31 w _k v t1 t2)
            (match w
              ((MkWitRoute31)
               (let ((n (coalton/classes:fold (fn (_ _) (the Integer 31)) 0 (select-h31 v t1 Unit [(Point15 5)])))
                     (_xs (select-h31 v t2 Unit (the (List Point15) Nil))))
                 n))))
          (define-class (GroundBadge31 :a)
            (ground-badge31 (:a -> String)))
          (define-type GroundGate31
            (declare MkGroundGate31 (GroundBadge31 Integer => GroundGate31)))
          (declare invoke-ground-gate31
            (GroundGate31 * (forall (:x) (GroundBadge31 Integer => :x -> String)) -> String))
          (define (invoke-ground-gate31 (MkGroundGate31) cb) (cb Unit))
          (define (from-ground-gate31 gate)
            (invoke-ground-gate31 gate (fn (_) (ground-badge31 (the Integer 1)))))")
        (codegen-test-compile
         "(define (via-match-boxed-first32 b k)
            ((fn (u)
               (match b
                 ((MkBoxedH31 h) (Tuple u (hold31 h u)))
                 ((NoBox31) (Tuple (Wrap15 k) \"none\"))))
             (error \"u0\")))
          (define (via-match-nobox-first32 b k)
            ((fn (u)
               (match b
                 ((NoBox31) (Tuple (Wrap15 k) \"none\"))
                 ((MkBoxedH31 h) (Tuple u (hold31 h u)))))
             (error \"u0\")))
          (define-class (PrereqFD32 :x :y (:x -> :y))
            (prereq-fd32 (:x * :y -> Unit)))
          (define-instance (PrereqFD32 (Tuple Unit Integer) String)
            (define (prereq-fd32 _ _) Unit))
          (define-class (CSup32 :k :x :y)
            (cm-sup32 (:k * :x * :y -> Unit)))
          (define-instance (PrereqFD32 :x :y => CSup32 (Wrap15 :k) :x :y)
            (define (cm-sup32 _ _ _) Unit))
          (define-type WitSup32
            (declare MkWitSup32 (CSup32 (Wrap15 Boolean) (Tuple Unit Integer) Boolean => WitSup32)))
          (define (test-supplier-prereq32 w)
            (match w
              ((MkWitSup32)
               ((fn (t k y z)
                  (let ((_a (cm-sup32 (Wrap15 k) (Tuple t (the Integer 1)) y))
                        (_b (prereq-fd32 (Tuple t (the Integer 1)) z)))
                    (Tuple (== k True) (Tuple (== y True) (== z \"ok\")))))
                Unit True True \"ok\"))))
          (define-class (RealFD32 :x :y (:x -> :y))
            (real-fd32 (:x * :y -> Unit)))
          (define-class (PMut32 :x :y :m)
            (pm32 (:x * :y * :m -> Unit)))
          (define-class (QMut32 :x :y :m)
            (qm32 (:x * :y * :m -> Unit)))
          (define-instance ((QMut32 :x :y :m) (RealFD32 :x :y) => PMut32 :x :y :m)
            (define (pm32 _ _ _) Unit))
          (define-instance (PMut32 (Wrap15 (Wrap15 (Wrap15 :x))) :y :m => QMut32 :x :y :m)
            (define (qm32 _ _ _) Unit))
          (define-type (WitPQ32 :u)
            (declare MkWitPQ32
              ((RealFD32 (Wrap15 (Wrap15 (Wrap15 :u))) Point15)
               (PMut32 :u Point15 (Wrap15 Unit))
               (QMut32 :u Point15 (Wrap15 Unit))
               => WitPQ32 :u)))
          (define (run-pq32 w u)
            (match w
              ((MkWitPQ32)
               ((fn (y)
                  (let ((_r (if False (real-fd32 (Wrap15 (Wrap15 (Wrap15 u))) (Point15 0)) Unit))
                        (_p (if False (pm32 u y (Wrap15 Unit)) Unit))
                        (_q (if False (qm32 u y (Wrap15 Unit)) Unit)))
                    (.px15 y)))
                (Point15 0)))))
          (define (run-qp32 w u)
            (match w
              ((MkWitPQ32)
               ((fn (y)
                  (let ((_r (if False (real-fd32 (Wrap15 (Wrap15 (Wrap15 u))) (Point15 0)) Unit))
                        (_q (if False (qm32 u y (Wrap15 Unit)) Unit))
                        (_p (if False (pm32 u y (Wrap15 Unit)) Unit)))
                    (.px15 y)))
                (Point15 0)))))
          (define-class (Look32 :k :v (:k -> :v))
            (lookup-at32 (:k * :v -> Unit)))
          (declare tie32 (:f :a * :a -> :f :a))
          (define (tie32 c _) c)
          (define (build-let-pending32 v y k)
            (let ((r ((fn (p _ _ _) p)
                      (Tuple (tie32 [\"k\" => True] y) (tie32 [v] y))
                      (.px15 v)
                      (lookup-at32 (Tuple [Unit] k) v)
                      (lookup-at32 (Tuple (coalton/seq:singleton Unit) k) (Point15 1)))))
              r))
          (define (build-rec1-pending32 v y k)
            (rec go ((r ((fn (p _ _ _) p)
                         (Tuple (tie32 [\"k\" => True] y) (tie32 [v] y))
                         (.px15 v)
                         (lookup-at32 (Tuple [Unit] k) v)
                         (lookup-at32 (Tuple (coalton/seq:singleton Unit) k) (Point15 1)))))
              r))
          (define (build-rec2-pending32 v y k)
            (rec go ((r ((fn (p _ _ _) p)
                         (Tuple (tie32 [\"k\" => True] y) (tie32 [v] y))
                         (.px15 v)
                         (lookup-at32 (Tuple [Unit] k) v)
                         (lookup-at32 (Tuple (coalton/seq:singleton Unit) k) (Point15 1))))
                     (_q Unit))
              r))
          (define (build-rec-body-pending32 v y k)
            (rec go ((d (the Integer 0)))
              (progn d
                     ((fn (p _ _ _) p)
                      (Tuple (tie32 [\"k\" => True] y) (tie32 [v] y))
                      (.px15 v)
                      (lookup-at32 (Tuple [Unit] k) v)
                      (lookup-at32 (Tuple (coalton/seq:singleton Unit) k) (Point15 1))))))
          (define (build-let-fn-pending32 y k)
            (let ((r (fn (v)
                       ((fn (p _ _ _) p)
                        (Tuple (tie32 [\"k\" => True] y) (tie32 [v] y))
                        (.px15 v)
                        (lookup-at32 (Tuple [Unit] k) v)
                        (lookup-at32 (Tuple (coalton/seq:singleton Unit) k) (Point15 1))))))
              r))
          (define (build-rec-fn-pending32 y k)
            (rec go ((r (fn (v)
                          ((fn (p _ _ _) p)
                           (Tuple (tie32 [\"k\" => True] y) (tie32 [v] y))
                           (.px15 v)
                           (lookup-at32 (Tuple [Unit] k) v)
                           (lookup-at32 (Tuple (coalton/seq:singleton Unit) k) (Point15 1))))))
              r))
          (define (f-match-second33 b u)
            (match b
              ((NoBox31) (progn (the (Wrap15 Integer) u) \"none\"))
              ((MkBoxedH31 h) (progn (hold31 h u) \"ok\"))))
          (define-class (Extra33 :a))
          (define-instance (Extra33 Boolean))
          (define-class (UseIt33 :h :a)
            (use-it33 (:h * :a -> String)))
          (define-instance ((Witness31 :h) (Extra33 :a) => UseIt33 :h (Wrap15 :a))
            (define (use-it33 _ _) \"ok33\"))
          (define (read-box-second33 b k u)
            (match b
              ((NoBox31) (Tuple (Wrap15 k) \"n\"))
              ((MkBoxedH31 h) (Tuple u (use-it33 h u)))))
          (define-class (Lookup33 :k :h :r (:k :h -> :r))
            (lookup-val33 (:k * :h -> :r)))
          (define-type (ExistWit33 :k)
            (declare MkExist33 (Lookup33 :k :h Point15 => :h -> ExistWit33 :k))
            (declare EmptyExist33 (ExistWit33 :k)))
          (declare arm-1-first33 (ExistWit33 :k * :k -> Integer))
          (define (arm-1-first33 w k)
            ((fn (x)
               (match w
                 ((MkExist33 e) (.px15 (lookup-val33 x e)))
                 ((EmptyExist33) (let _ = (if True x k)) 0)))
             (error \"unused\")))
          (declare arm-2-second33 (ExistWit33 :k * :k -> Integer))
          (define (arm-2-second33 w k)
            ((fn (x)
               (match w
                 ((EmptyExist33) (let _ = (if True x k)) 0)
                 ((MkExist33 e) (.px15 (lookup-val33 x e)))))
             (error \"unused\")))
          (define-class (ShowVal33 :h)
            (show-val33 (:h -> String)))
          (define-class (Lookup1-33 :k :h (:k -> :h))
            (lookup1-33 (:k -> :h)))
          (define-type (ExistWit1-33 :k)
            (declare MkExist1-33 ((Lookup1-33 :k :h) (ShowVal33 :h) => ExistWit1-33 :k))
            (declare EmptyExist1-33 (ExistWit1-33 :k)))
          (declare indirect-exist33 (ExistWit1-33 :k * :k -> String))
          (define (indirect-exist33 w k)
            ((fn (x)
               (match w
                 ((MkExist1-33) (show-val33 (lookup1-33 x)))
                 ((EmptyExist1-33) (let _ = (if True x k)) \"empty\")))
             (error \"unused\")))
          (define-class (Lookup0-33 :k :v (:k -> :v))
            (lookup0-33 (:k -> :v)))
          (define-type (Wit0-33 :k)
            (declare MkWit0-33 (Lookup0-33 :k Point15 => Wit0-33 :k))
            (declare EmptyWit0-33 (Wit0-33 :k)))
          (declare use-wit-match33 (Wit0-33 :k * :k -> Integer))
          (define (use-wit-match33 w k)
            ((fn (x)
               (match w
                 ((MkWit0-33) (.px15 (lookup0-33 x)))
                 ((EmptyWit0-33) (let _ = (if True x k)) 0)))
             (error \"unused\")))
          (define *dyn33* 0)
          (define-class (PickRow33 :tag :k :v (:k -> :v))
            (pick-row33 (:tag * :k -> :v)))
          (define-class (Outer33 :t1 :t2 :tag :k :v)
            (run-outer33 (:t1 * :t2 * :tag * :k * :v -> Unit)))
          (define-instance (PickRow33 :tag :k :v => Outer33 Unit :t2 :tag :k :v)
            (define (run-outer33 _ _ _ _ _) Unit))
          (declare broken-outer33 (Outer33 :t Unit Boolean :k Point15 => :t * :k -> Unit))
          (define (broken-outer33 t _)
            (let ((_f (fn (a b key)
                        (rec go ((_u (run-outer33 Unit t a key (Point15 1)))
                                 (n (dynamic-bind ((*dyn33* (.px15 (pick-row33 b key)))) *dyn33*)))
                          n))))
              Unit))
          (define-struct (Bag33 :a) (items33 (List :a)))
          (define-instance (FromItemizedCollection (Bag33 Boolean) Boolean Unit)
            (define (begin-collection-builder _ _) Unit)
            (define (adjoin-to-collection-builder _ _ _ _) Unit)
            (define (finalize-collection-builder _ _) (Bag33 Nil)))
          (define-instance (FromItemizedAssociation (Bag33 :a) String Boolean Boolean)
            (define (begin-association-builder _ _) False)
            (define (adjoin-to-association-builder _ _ _ _ v) v)
            (define (finalize-association-builder _ _) (Bag33 Nil)))
          (define-class (Leaf33 :k :c (:k -> :c))
            (pick-leaf33 (:k * :c -> Unit)))
          (define-class (Inner33 :c :v)
            (run-inner33 (:c * :v -> Unit)))
          (define-instance (Leaf33 :k :v => Inner33 (List :k) :v)
            (define (run-inner33 _ _) Unit))
          (define-class (Outer2-33 :c :v)
            (run-outer2-33 (:c * :v -> Unit)))
          (define-instance (Inner33 :c :v => Outer2-33 :c :v)
            (define (run-outer2-33 _ _) Unit))
          (define-type (GuardBox33 :a)
            (declare MkGuard33 (Inner33 (List Boolean) :g => :g -> GuardBox33 Unit))
            (declare NoGuard33 (GuardBox33 :a)))
          (define (guarded-first33)
            (coalton:type-of
              (fn (gbox)
                (let ((r ((fn (c)
                            (Tuple (match gbox
                                     ((MkGuard33 _) (run-outer2-33 (Cons True Nil) c))
                                     ((NoGuard33) Unit))
                                   (Tuple (run-outer2-33 (Cons True Nil) c) c)))
                          [True]))
                      (_bag (the (Bag33 Boolean) (snd (snd r)))))
                  r))))
          (define (plain-first33)
            (coalton:type-of
              (fn (gbox)
                (let ((r ((fn (c)
                            (Tuple (run-outer2-33 (Cons True Nil) c)
                                   (Tuple (match gbox
                                            ((MkGuard33 _) (run-outer2-33 (Cons True Nil) c))
                                            ((NoGuard33) Unit))
                                          c)))
                          [True]))
                      (_bag (the (Bag33 Boolean) (snd (snd r)))))
                  r))))
          (define-class (SameTag33 :tag :p :d (:tag :p -> :d))
            (same-tag33 (:tag * :p * :d -> Unit)))
          (define-instance (SameTag33 Boolean (Tuple :x :x) Unit)
            (define (same-tag33 _ _ _) Unit))
          (define-instance (SameTag33 Integer (Tuple (Bag33 Boolean) (coalton/seq:Seq (Tuple String Boolean))) Unit)
            (define (same-tag33 _ _ _) Unit))
          (define (test1-rec33)
            ((fn (tag y)
               (Tuple
                 (rec go ((r ((fn (q) (same-tag33 tag (Tuple (Bag33 Nil) q) Unit))
                              (tie32 [\"k\" => True] y))))
                   r)
                 (Tuple (the Boolean tag) (the Boolean y))))
             True False))
          (define (test2-rec33)
            ((fn (tag y)
               (Tuple
                 (rec go ((_dummy Unit)
                          (r ((fn (q) (same-tag33 tag (Tuple (Bag33 Nil) q) Unit))
                              (tie32 [\"k\" => True] y))))
                   r)
                 (Tuple (the Boolean tag) (the Boolean y))))
             True False))
          (define-class (LookGet33 :k :v (:k -> :v))
            (get-v33 (:k -> :v)))
          (define-class (Hold1-33 :tag :v :c (:v -> :c))
            (hold1-33 (:tag * :v * :c -> Unit)))
          (define-class (Hold2-33 :tag :v :c (:v -> :c))
            (hold2-33 (:tag * :v * :c -> Unit)))
          (define (let-single33 t1 t2 y k)
            (let ((r ((fn (v)
                        ((fn (c1 c2)
                           ((fn (p _ _ _ _) p)
                            (Tuple c1 c2) (.px15 v)
                            (the Point15 (get-v33 (Tuple (coalton/seq:singleton Unit) k)))
                            (hold1-33 t1 v c1) (hold2-33 t2 v c2)))
                         (tie32 [v] y) (tie32 [\"k\" => True] y)))
                      (get-v33 (Tuple [Unit] k)))))
              r))
          (define (let-multi33 t1 t2 y k)
            (let ((r ((fn (v)
                        ((fn (c1 c2)
                           ((fn (p _ _ _ _) p)
                            (Tuple c1 c2) (.px15 v)
                            (the Point15 (get-v33 (Tuple (coalton/seq:singleton Unit) k)))
                            (hold1-33 t1 v c1) (hold2-33 t2 v c2)))
                         (tie32 [v] y) (tie32 [\"k\" => True] y)))
                      (get-v33 (Tuple [Unit] k))))
                  (_q Unit))
              r))
          (define (rec-multi-no-acc33 v y k)
            (rec go ((r ((fn (p _ _) p)
                         (Tuple (tie32 [\"k\" => True] y) (tie32 [v] y))
                         (lookup-at32 (Tuple [Unit] k) v)
                         (lookup-at32 (Tuple (coalton/seq:singleton Unit) k) (Point15 1))))
                     (z Unit))
              (progn z r)))
          (define (rec-single-no-acc33 v y k)
            (rec go ((r ((fn (p _ _) p)
                         (Tuple (tie32 [\"k\" => True] y) (tie32 [v] y))
                         (lookup-at32 (Tuple [Unit] k) v)
                         (lookup-at32 (Tuple (coalton/seq:singleton Unit) k) (Point15 1)))))
              r))")
        (codegen-test-compile
         "(define-class (Dm34 :a)
            (dm34 (:a -> String)))
          (define-instance (Dm34 Integer)
            (define (dm34 _) \"Integer instance\"))
          (define-instance (Dm34 String)
            (define (dm34 s) s))
          (define-type (T34 :a)
            (declare TInt34 (T34 Integer))
            (declare TAny34 (T34 :a)))
          (define-type (U34 :d)
            (declare UB34 (U34 Boolean)))
          (declare f-nested-arm34 (Dm34 :a => T34 :a * U34 :d * :a * (String -> :b) -> :b))
          (define (f-nested-arm34 t u x k)
            (match t
              ((TInt34) (k (dm34 x)))
              (_ (match u ((UB34) (k (dm34 x)))))))
          (declare probe-nested-arm34 (Dm34 :a => T34 :a * T34 :b * :a -> String))
          (define (probe-nested-arm34 w z x)
            (match w
              ((TInt34) (dm34 x))
              ((TAny34) (let ((s (match z ((TInt34) (dm34 x)) ((TAny34) (dm34 x))))) s))))
          (define-class (Pin34 :k :c (:k -> :c))
            (pin34 (:k * :c -> :c)))
          (define (single-scc34)
            (coalton:type-of
              (fn (z)
                (let ((r (Tuple (pin34 True (tie32 [(the Integer 1)] z))
                                (pin34 Unit (tie32 [\"k\" => True] z)))))
                  r))))
          (define (two-sccs34)
            (coalton:type-of
              (fn (z)
                (let ((x (pin34 True (tie32 [(the Integer 1)] z)))
                      (y (pin34 Unit (tie32 [\"k\" => True] z))))
                  (Tuple x y)))))
          (define-type (GuardBox34 :t :a)
            (declare MkGuard34 (Inner33 (List (Tuple :t Unit)) :g => :g -> GuardBox34 :t Unit))
            (declare NoGuard34 (GuardBox34 :t :a)))
          (declare as-guard34 (:t * GuardBox34 :t :a -> GuardBox34 :t :a))
          (define (as-guard34 _ g) g)
          (declare inside-items34 (:t -> coalton/types:TypeScheme))
          (define (inside-items34 _t)
            (coalton:type-of
              (fn (gbox)
                (let ((u0 (pick-leaf33 (Tuple Unit _t) (the (Bag33 Boolean) (Bag33 Nil))))
                      (r ((fn (c)
                            (Tuple (match (as-guard34 _t gbox)
                                     ((MkGuard34 _) (run-outer2-33 (Cons (Tuple Unit _t) Nil) c))
                                     ((NoGuard34) Unit))
                                   c))
                          [True])))
                  (progn u0 (.items33 (snd r)))))))
          (declare in-sibling-branch34 (ExistWit33 :k * :k -> Integer))
          (define (in-sibling-branch34 w k)
            ((fn (x)
               (.px15 (match w
                        ((MkExist33 e) (lookup-val33 x e))
                        ((EmptyExist33) (progn (let _ = (if True x k)) (error \"empty\"))))))
             (error \"unused\")))
          (define-class (PinY34 :k :y (:k -> :y))
            (pin-y34 (:k * :y -> Unit)))
          (define-class (UseX34 :x :h)
            (use-x34 (:x * :h -> String)))
          (define-class (WitH34 :h)
            (wit-str34 (:h -> String)))
          (define-instance (WitH34 :h => UseX34 (Optional Integer) :h)
            (define (use-x34 _ h) (wit-str34 h)))
          (define-instance (WitH34 :h => UseX34 (Optional Boolean) :h)
            (define (use-x34 _ h) (wit-str34 h)))
          (define-class (StepY34 :e :y :x (:e :y -> :x))
            (step-y34 (:e * :y * :x -> Unit)))
          (define-type Box1-34
            (declare MkBox1-34 (WitH34 :h => :h -> Box1-34)))
          (define-type Box2-34
            (declare MkBox2-34 (StepY34 :e (Optional Boolean) (Optional Integer) => :e -> Box2-34)))
          (define-exception MyEx34 (Ex1-34 Box1-34) (Ex2-34 Box2-34) Ex3-34)
          (declare ex1-first34 (PinY34 :k (Optional Boolean) => :k -> String))
          (define (ex1-first34 k)
            (match (Tuple None None)
              ((Tuple x y)
               (catch \"ok\"
                 ((Ex1-34 (MkBox1-34 h)) (use-x34 x h))
                 ((Ex2-34 (MkBox2-34 e)) (progn (pin-y34 k y) (step-y34 e y x) \"b2\"))
                 ((Ex3-34) (progn (let _ = (the (Optional Boolean) y)) \"b3\"))))))
          (define (read-via-sibling34 v0)
            (rec go ((_v v0)
                     (f (fn (y) (let _ = (if True y _v)) (.px15 _v))))
              (if False (go (Point15 1) f) (f (Point15 1)))))
          (define (probe-sibling-row34 x)
            (rec go ((a x)
                     (f (fn (b) (.px15 (if True b a)))))
              (f (the Point15 a))))
          (define-class (KeyObs35 :k :v (:k -> :v))
            (key-at35 (:k -> :v)))
          (define-instance (KeyObs35 (Tuple Boolean :x) (List :x))
            (define (key-at35 _) Nil))
          (define-type ExObs35
            (declare MkExObs35 (:e -> ExObs35)))
          (define (deferred-rec-obs35 ex k0)
            (match ex
              ((MkExObs35 e)
               (rec go ((s (coalton:type-of (Tuple e (key-at35 (Tuple k e)))))
                        (k k0))
                 (progn (the Boolean k) s)))))
          (define (direct-rec-obs35 ex k0)
            (match ex
              ((MkExObs35 e)
               (rec go ((k (the Boolean k0))
                        (s (coalton:type-of (Tuple e (key-at35 (Tuple k e))))))
                 s))))
          (define-struct MyInt35 (val35 Integer))
          (define-instance (Eq MyInt35)
            (define (== a b) (== (.val35 a) (.val35 b))))
          (define-instance (Num MyInt35)
            (define (+ a b) (MyInt35 (+ (.val35 a) (.val35 b))))
            (define (- a b) (MyInt35 (- (.val35 a) (.val35 b))))
            (define (* a b) (MyInt35 (* (.val35 a) (.val35 b))))
            (define (fromInt n) (MyInt35 n)))
          (define-type (MyNum35 :a) (MyNum35 :a))
          (define-instance (Eq :a => Eq (MyNum35 :a))
            (define (== (MyNum35 x) (MyNum35 y)) (== x y)))
          (define-instance (Num :a => Num (MyNum35 :a))
            (define (+ (MyNum35 x) (MyNum35 y)) (MyNum35 (+ x y)))
            (define (- (MyNum35 x) (MyNum35 y)) (MyNum35 (- x y)))
            (define (* (MyNum35 x) (MyNum35 y)) (MyNum35 (* x y)))
            (define (fromInt n) (MyNum35 (fromInt n))))
          (define-class (Route35 :k :v (:k -> :v))
            (route-val35 (:k -> :v)))
          (define-instance (Route35 Boolean MyInt35)
            (define (route-val35 _) (MyInt35 0)))
          (define-type (Witness35 :k :v)
            (declare MkWitness35 (Route35 :k :v => Witness35 :k :v))
            (declare OtherWitness35 (Witness35 :k :v)))
          (declare test-soundness35 (Route35 :k MyInt35 => Tuple (MyNum35 :v) (Witness35 :k :v) -> String))
          (define (test-soundness35 pair)
            (match pair
              ((Tuple 0 (MkWitness35)) \"matched-zero\")
              ((Tuple _ _) \"fallback\")))
          (define-type NoInst35 MkNoInst35)
          (define-class (Show1-35 :a)
            (show1-35 (:a -> String)))
          (define-class (IdAt35 :k :v (:k -> :v))
            (id-at35 (:k -> :v)))
          (define-instance (IdAt35 Integer NoInst35)
            (define (id-at35 _) MkNoInst35))
          (define-type (W35 :a)
            (declare W1-35 (Show1-35 NoInst35 => W35 NoInst35))
            (declare W2-35 (:a -> W35 :a)))
          (define (f-nonex35 w)
            ((fn (k)
               (match w
                 ((W1-35)
                  (let ((v (id-at35 k)))
                    (show1-35 v)
                    v))
                 ((W2-35 x)
                  (let _ = (the Integer k))
                  x)))
             (the Integer 0)))
          (define-class (Cross35 :k :y :x (:k :y -> :x))
            (cross35 (:k * :y * :x -> Unit)))
          (define (probe-catch-cross35 k)
            (match (Tuple None (Tuple None None))
              ((Tuple x (Tuple y z))
               (catch (progn (cross35 k y x) \"ok\")
                 ((Ex1-34 (MkBox1-34 h)) (use-x34 x h))
                 ((Ex2-34 (MkBox2-34 e)) (step-y34 e z y) \"b2\")
                 ((Ex3-34)
                  (let _ = (the (Optional Boolean) z))
                  (cross35 k (the (Optional Integer) None) (the (Optional Integer) None))
                  \"b3\")))))
          (define-type N36 N36)
          (define-class (Mark36 :a)
            (mark36 (:a -> String)))
          (define-type (W36 :a)
            (declare Yes36 (Mark36 N36 => W36 N36))
            (declare Other36 (:a -> W36 :a)))
          (define (foo36-kx w k)
            (match w
              ((Yes36) (mark36 k))
              ((Other36 x) (let _ = (if True k x)) \"ok\")))
          (define (foo36-xk w k)
            (match w
              ((Yes36) (mark36 k))
              ((Other36 x) (let _ = (if True x k)) \"ok\")))
          (define-type (Chain36 :v1 :v2 :v3 :v4 :v5 :v6)
            (declare MkChain36
              (Mark36 (Wrap15 (Wrap15 (Wrap15 Integer))) =>
               Chain36 (Wrap15 :v2) :v2 (Wrap15 :v4) :v4 (Wrap15 :v6) :v6))
            (declare OtherChain36
              (:v1 * :v2 * :v3 * :v4 * :v5 * :v6 -> Chain36 :v1 :v2 :v3 :v4 :v5 :v6)))
          (define (run-chain36 c x1)
            (match c
              ((MkChain36) (mark36 x1))
              ((OtherChain36 y1 y2 y3 y4 y5 y6)
               (let _ = (if True x1 y1))
               (let _ = (if True y2 y3))
               (let _ = (if True y4 y5))
               (let _ = (if True y6 (the Integer 0)))
               \"fallback\")))
          (define-type (Same36 :x :y)
            (declare Refl36 (Same36 :a :a))
            (declare Nope36 (Same36 :a :b)))
          (define-class (Sup36 :a :s (:a -> :s))
            (get-sup36 (:a -> :s))
            (sup-proof36 (:a -> Same36 :s Integer)))
          (define-instance (Sup36 Integer Integer)
            (define (get-sup36 n) n)
            (define (sup-proof36 _) Refl36))
          (define-type PackSup36
            (declare MkPackSup36 (Sup36 :a :s => :a -> PackSup36)))
          (declare use-pack-sup-let36 (PackSup36 -> Integer))
          (define (use-pack-sup-let36 pk)
            (match pk
              ((MkPackSup36 x)
               (let ((p (sup-proof36 x)))
                 (match p
                   ((Refl36) (+ (get-sup36 x) 1))
                   ((Nope36) 0))))))")
        (let* ((got-mark16 (codegen-test-eval "(reflect-outer-mark16 MkMarkW16 (the (TagWrap16 (Wrap15 Integer) Integer) AtWrap16) \"v\")"))
               (got-catch16 (codegen-test-eval "reflect-catch-input16"))
               (expected-catch16 (tc:parse-ty-scheme (parse-form "(Point15 -> Integer)" #'parser:parse-qualified-type)
                                                     entry:*global-environment*))
               (qual-str17 (tc:parse-qualified-type-info
                            (parse-form "(Lookup14 :k String => String)" #'parser:parse-qualified-type)
                            entry:*global-environment* nil nil))
               (expected-str17 (tc:quantify (tc:type-variables qual-str17) qual-str17))
               (qual-poly17 (tc:parse-qualified-type-info
                             (parse-form "(Lookup14 :k :v => :v)" #'parser:parse-qualified-type)
                             entry:*global-environment* nil nil))
               (expected-poly17 (tc:quantify (tc:type-variables qual-poly17) qual-poly17))
               (qual-catch-arm18 (tc:parse-qualified-type-info
                                  (parse-form "(Conv15 :k :v => :v -> Unit)" #'parser:parse-qualified-type)
                                  entry:*global-environment* nil nil))
               (expected-catch-arm18 (tc:quantify (tc:type-variables qual-catch-arm18) qual-catch-arm18))
               (qual-box-via19 (tc:parse-qualified-type-info
                                (parse-form "(Step14 Double-Float :a => BoxVia19 -> Unit)" #'parser:parse-qualified-type)
                                entry:*global-environment* nil nil))
               (expected-box-via19 (tc:quantify (tc:type-variables qual-box-via19) qual-box-via19)))
          (is (tc:ty-scheme= expected-mark16 got-mark16))
          (is (tc:ty-scheme= expected-catch16 got-catch16))
          (is (eql 42 (codegen-test-eval "(use-pack-let16 (MkPackLetRec16 \"s16\"))")))
          (is (eql 42 (codegen-test-eval "(use-pack-nested-let16 (MkPackLetRec16 \"s16\"))")))
          (is (eql 42 (codegen-test-eval "(use-pack-rec16 (MkPackLetRec16 \"s16\"))")))
          (is (eql 42 (codegen-test-eval "(use-pack-rec-nested-let17 (MkPackLetRec16 \"s16\"))")))
          (is (tc:ty-scheme= expected-str17 (codegen-test-eval "(snd (conflict-via-let17 True))")))
          (is (tc:ty-scheme= expected-poly17 (codegen-test-eval "(snd (non-conflict-via-let17 True))")))
          (is (tc:ty-scheme= expected-poly17 (codegen-test-eval "(snd (non-conflict-via-progn17 True))")))
          (is (= 2 (length (tc:qualified-ty-predicates (tc:ty-scheme-type
                            (codegen-test-eval "(reflect-decl-local17 (the (HasGetTouch13 Integer) (MkGetTouch13 True)) (the Integer 1))"))))))
          (is (= 2 (length (tc:qualified-ty-predicates (tc:ty-scheme-type
                            (codegen-test-eval "(reflect-forall-local17 (the (HasGetTouch13 Integer) (MkGetTouch13 True)) (the Integer 1))"))))))
          (is (= 2 (length (tc:qualified-ty-predicates (tc:ty-scheme-type
                            (codegen-test-eval "(reflect-unrelated-acc17 (the (HasGetTouch13 Integer) (MkGetTouch13 True)) (the Integer 1))"))))))
          (is (eql 77 (codegen-test-eval "(extract-mirror17 (the (SameBadge17 Integer Integer) MkSameBadge17))")))
          (is (tc:ty-scheme= expected-catch-arm18
                             (codegen-test-eval "(reflect-catch-in-arm18 (the (ConvW15 Integer) NoConvW15) (the Integer 0))")))
          (is (tc:ty-scheme= (codegen-test-eval "(reflect-tuple-direct18 (MkPackLetRec16 \"s16\"))")
                             (codegen-test-eval "(reflect-tuple-let18 (MkPackLetRec16 \"s16\"))")))
          (is (eql 42 (codegen-test-eval "(run-stage-let18 (MkPackBox18 \"s16\"))")))
          (is (eql 42 (codegen-test-eval "(snd (demo-indexed-fn19 (MkIndexedFieldBox19 \"k\")))")))
          (is (eql 42 (codegen-test-eval "(snd (demo-indexed-match19 (MkIndexedFieldBox19 \"k\")))")))
          (is (tc:ty-scheme= expected-box-via19
                             (codegen-test-eval "(reflect-box-via19 (the Integer 0))")))
          (is (eql 42 (codegen-test-eval "(snd (inferred-let20 \"k\"))")))
          (is (eql 42 (codegen-test-eval "(fst (f1-decl-acc21 (Point15 42)))")))
          (is (eql 42 (codegen-test-eval "(fst (f2-decl-acc21 (Point15 42)))")))
          (is (eql 73 (codegen-test-eval "(use-pack21 (the (Pack21 Char) MkPack21) (fn (cb) (cb #\\a True)))")))
          (is (eql 19 (codegen-test-eval "(use-pack-outer-key21 (the (Pack21 Char) MkPack21) #\\a True (fn (cb) (cb #\\a False)))")))
          (is (eql 3 (codegen-test-eval "(fst (z2-22 #\\a))")))
          (is (eql 42 (codegen-test-eval "(f-rec-let22 (Point15 42))")))
          (is (eql 42 (codegen-test-eval "(fst (f-rec-fd-let22 \"k\"))")))
          (is (eql 42 (codegen-test-eval "(snd (astra4-let22 \"k\"))")))
          (is (eql 42 (codegen-test-eval "(snd (astra4-rec22 \"k\"))")))
          (is (string= "int" (codegen-test-eval "(catch-ex-wrap-first24 Unit)")))
          (is (string= "int" (codegen-test-eval "(res-wrap-first24 Unit)")))
          (is (tc:ty-scheme= (codegen-test-eval "(rec-ground-order24)")
                             (codegen-test-eval "(rec-ground-declared25)")))
          (is (tc:ty-scheme= (codegen-test-eval "(rec-ground-order24)")
                             (codegen-test-eval "(let-ground-order25)")))
          (is (tc:ty-scheme= (codegen-test-eval "(rec-ground-order24)")
                             (codegen-test-eval "(let-ground-declared25)")))
          (is (tc:ty-scheme= (codegen-test-eval "(rec-builder-order25-1)")
                             (codegen-test-eval "(rec-builder-order25-2)")))
          (is (eql 42 (codegen-test-eval "(snd (snd (inside-dyn-exist25 (MkAnyKey23 True) \"k\")))")))
          (is (string= "picked" (codegen-test-eval "(catch-constrained-first25 Unit)")))
          (is (string= "picked" (codegen-test-eval "(res-constrained-first25 Unit)")))
          (is (string= "ok" (codegen-test-eval "(catch-guarded-field25 Unit)")))
          (is (string= "ok" (codegen-test-eval "(res-guarded-field25 Unit)")))
          (is (eql 42 (codegen-test-eval "(snd (fst (rec-seed-list26 \"k\")))")))
          (is (eql 42 (codegen-test-eval "(snd (fst (rec-seed-list-swapped26 \"k\")))")))
          (is (eql 26 (codegen-test-eval "(poly-let-star26 True False)")))
          (is (eql 26 (codegen-test-eval "(snd (nested-let-ground26 True False))")))
          (is (eq coalton:Unit (codegen-test-eval "(run-pick-decl26 True)")))
          (is (eql 5 (codegen-test-eval "(pure-let-builder26 True False)")))
          (is (eql 5 (codegen-test-eval "(pure-rec-decl-builder26 True False)")))
          (is (string= "ok26" (codegen-test-eval "(read-box-catch26 False (Box26 \"ok26\") (fn (_) \"fallback\"))")))
          (is (string= "ok26" (codegen-test-eval "(read-box-res26 False (Box26 \"ok26\") (fn (_) \"fallback\"))")))
          (is (string= "int" (codegen-test-eval "(catch-exist26 (Box26 \"s\"))")))
          (is (string= "int" (codegen-test-eval "(res-exist26 (Box26 \"s\"))")))
          (is (eq coalton:Unit (codegen-test-eval "(valid-poly26 (MkInt26 Unit) (the Integer 1) (the Integer 2))")))
          (is (eq coalton:Unit (codegen-test-eval "(valid-poly26 MkBool26 True \"hello\")")))
          (is (eql 1 (codegen-test-eval "(test-any-fn27 (the (AnyFn27 Integer) (MkAnyFn27 (fn (x y) (== x y)))) MkWitFn27)")))
          (is (eq t (codegen-test-eval "(cmp27 (the (Pack27 Integer) (MkPack27 7)))")))
          (is (eq t (codegen-test-eval "(check-it27 (the (WithKey27 Char) (MkWith27 5)) True)")))
          (is (eq coalton:Unit (codegen-test-eval "(valid-no-hidden27 (MkInt26 Unit) (the Integer 1) (the Integer 2))")))
          (is (eq coalton:Unit (codegen-test-eval "(valid-no-hidden27 MkBool26 True \"hello\")")))
          (is (eql 5 (codegen-test-eval "(use-relay-no-acc27 True False)")))
          (is (eql 26 (codegen-test-eval "(relay-sink-let27 True False)")))
          (is (eql 42 (codegen-test-eval "(fst (probe-unused27 True (Point15 42)))")))
          (is (eql 26 (codegen-test-eval "(snd (probe-rec-body27 True))")))
          (is (string= "ok27" (codegen-test-eval "(probe-catch-fd27 Unit)")))
          (is (string= "ok27" (codegen-test-eval "(probe-res-fd27 Unit)")))
          (is (= 1 (length (tc:qualified-ty-predicates (tc:ty-scheme-type (codegen-test-eval "(g-grow28)"))))))
          (is (string= "ok28" (codegen-test-eval "(run-chained28 (the (Pack27 Integer) (MkPack27 1)))")))
          (is (string= "ok28" (codegen-test-eval "(run-both28 (the (Pack27 Integer) (MkPack27 1)))")))
          (is (eql 42 (codegen-test-eval "(fst (probe-multi28 True (Point15 42) (Point15 1)))")))
          (is (eql 42 (codegen-test-eval "(demo-scheme-acc28 True (Point15 42) (Point15 1))")))
          (is (eql 26 (codegen-test-eval "(one-binding-rec28 True False)")))
          (is (eql 28 (codegen-test-eval "(demo-rec-builder28)")))
          (is (eq coalton:Unit (codegen-test-eval "(demo-anchor28)")))
          (is (string= "int" (codegen-test-eval "(catch-exist-branch28 Unit)")))
          (is (string= "int" (codegen-test-eval "(catch-cross-fd28 True False)")))
          (is (eq t (codegen-test-eval "(demo-catch-pack28 Unit)")))
          (is (eq t (codegen-test-eval "(demo-res-pack28 Unit)")))
          (is (string= "ok29" (codegen-test-eval "(run-gadt-both29 (the (Pack27 Integer) (MkPack27 1)))")))
          (is (eq t (codegen-test-eval "(demo-nonlinear29 (the (Pack27 Unit) (MkPack27 (Cons 1 Nil))))")))
          (is (eql 1 (codegen-test-eval "(two-hop29 1 True)")))
          (is (eql 42 (codegen-test-eval "(demo-tag29 Unit (Point15 42) (Point15 1))")))
          (is (eq coalton:Unit (codegen-test-eval "(demo-multi-probe29)")))
          (is (eq coalton:Unit (codegen-test-eval "(demo-assoc29)")))
          (is (= 1 (length (tc:qualified-ty-predicates (tc:ty-scheme-type (codegen-test-eval "(coalton:type-of demo-rec-single29)"))))))
          (is (eql 28 (codegen-test-eval "(rec-1-ver29 Unit)")))
          (is (eql 28 (codegen-test-eval "(rec-2-ver29 Unit)")))
          (is (eq coalton:Unit (codegen-test-eval "(demo-catch-sup29 Unit)")))
          (is (eq coalton:Unit (codegen-test-eval "(demo-res-sup29 Unit)")))
          (is (eq coalton:Unit (codegen-test-eval "(uni-catch30 True #\\a)")))
          (is (eq coalton:Unit (codegen-test-eval "(uni-res30 True #\\a)")))
          (is (= 2 (length (tc:qualified-ty-predicates (tc:ty-scheme-type (codegen-test-eval "(bi-catch-scheme30)"))))))
          (is (= 2 (length (tc:qualified-ty-predicates (tc:ty-scheme-type (codegen-test-eval "(bi-res-scheme30)"))))))
          (is (eql 42 (codegen-test-eval "(use-wit-probe30 (the (WitEq30 Integer) MkWitEq30) 1 1)")))
          (is (eql 30 (codegen-test-eval "(relay-sink30 True False)")))
          (is (eql 30 (codegen-test-eval "(gadt-relay-top30 (BothEq30 (the (Pack27 Integer) (MkPack27 1)) (the (WitEq30 Integer) MkWitEq30)) True False)")))
          (is (eql 9 (codegen-test-eval "(two-hop-multi30 9 True \"abc\")")))
          (is (tc:ty-scheme= (codegen-test-eval "(via-catch-2branch-flipped31 (the (Base31 (Wrap15 Boolean)) Base31) (the Integer 1) \"s\")")
                             (codegen-test-eval "(via-catch-2branch31 (the (Base31 (Wrap15 Boolean)) Base31) (the Integer 1) \"s\")")))
          (is (tc:ty-scheme= (codegen-test-eval "(via-catch-2branch-flipped31 (the (Base31 (Wrap15 Boolean)) Base31) (the Integer 1) \"s\")")
                             (codegen-test-eval "(via-res-2branch31 (the (Base31 (Wrap15 Boolean)) Base31) (the Integer 1) \"s\")")))
          (is (null (tc:qualified-ty-predicates (tc:ty-scheme-type (codegen-test-eval "(coalton:type-of test-supplier-prereq32)")))))
          (is (tc:ty-scheme= (codegen-test-eval "(coalton:type-of run-qp32)")
                             (codegen-test-eval "(coalton:type-of run-pq32)")))
          (is (tc:ty-scheme= (codegen-test-eval "(coalton:type-of build-let-pending32)")
                             (codegen-test-eval "(coalton:type-of build-rec1-pending32)")))
          (is (tc:ty-scheme= (codegen-test-eval "(coalton:type-of build-let-pending32)")
                             (codegen-test-eval "(coalton:type-of build-rec2-pending32)")))
          (is (tc:ty-scheme= (codegen-test-eval "(coalton:type-of build-let-pending32)")
                             (codegen-test-eval "(coalton:type-of build-rec-body-pending32)")))
          (is (tc:ty-scheme= (codegen-test-eval "(coalton:type-of build-let-fn-pending32)")
                             (codegen-test-eval "(coalton:type-of build-rec-fn-pending32)")))
          (is (string= "ok33" (codegen-test-eval "(snd (read-box-second33 (MkBoxedH31 Unit) True (Wrap15 True)))")))
          (is (tc:ty-scheme= (codegen-test-eval "(plain-first33)")
                             (codegen-test-eval "(guarded-first33)")))
          (is (eq t (codegen-test-eval "(fst (snd (test2-rec33)))")))
          (is (tc:ty-scheme= (codegen-test-eval "(coalton:type-of let-single33)")
                             (codegen-test-eval "(coalton:type-of let-multi33)")))
          (is (tc:ty-scheme= (codegen-test-eval "(coalton:type-of rec-single-no-acc33)")
                             (codegen-test-eval "(coalton:type-of rec-multi-no-acc33)")))
          (is (string= "str" (codegen-test-eval "(f-nested-arm34 TAny34 UB34 \"str\" (fn (s) s))")))
          (is (string= "str" (codegen-test-eval "(noinline (probe-nested-arm34 TAny34 TInt34 \"str\"))")))
          (is (tc:ty-scheme= (codegen-test-eval "(single-scc34)")
                             (codegen-test-eval "(two-sccs34)")))
          (is (eql 1 (codegen-test-eval "(read-via-sibling34 (Point15 1))")))
          (is (eql 42 (codegen-test-eval "(probe-sibling-row34 (Point15 42))")))
          (is (null (tc:qualified-ty-predicates (tc:ty-scheme-type (codegen-test-eval "(deferred-rec-obs35 (MkExObs35 1) True)")))))
          (is (null (tc:ty-scheme-kinds (codegen-test-eval "(deferred-rec-obs35 (MkExObs35 1) True)"))))
          (is (string= "fallback"
                       (codegen-test-eval
                        "(test-soundness35 (the (Tuple (MyNum35 String) (Witness35 Boolean String))
                                                (Tuple (MyNum35 \"not-a-MyInt\") OtherWitness35)))")))
          (is (string= "matched-zero"
                       (codegen-test-eval
                        "(test-soundness35 (the (Tuple (MyNum35 MyInt35) (Witness35 Boolean MyInt35))
                                                (Tuple (MyNum35 (MyInt35 0)) MkWitness35)))")))
          (is (string= "ok" (codegen-test-eval "(foo36-kx (Other36 Unit) Unit)")))
          (is (string= "ok" (codegen-test-eval "(foo36-xk (Other36 Unit) Unit)")))
          (is (string= "fallback"
                       (codegen-test-eval
                        "(run-chain36
                          (OtherChain36
                           (Wrap15 (Wrap15 (Wrap15 (the Integer 0))))
                           (Wrap15 (Wrap15 (the Integer 0)))
                           (Wrap15 (Wrap15 (the Integer 0)))
                           (Wrap15 (the Integer 0))
                           (Wrap15 (the Integer 0))
                           (the Integer 0))
                          (Wrap15 (Wrap15 (Wrap15 (the Integer 0)))))")))
          (is (eql 42 (codegen-test-eval "(use-pack-sup-let36 (MkPackSup36 (the Integer 41)))"))))))
    (is (eql 123 (codegen-test-eval
                  "(catch-badged-pair
                    (pack-badged (the (PhantomInt Integer) (PhantomInt 3))
                                 (the (PhantomInt Integer) (PhantomInt 2)))
                    (the (PhantomInt Boolean) (PhantomInt 0)))")))
    (is (eql 133 (codegen-test-eval
                  "(handle-badged-pair
                    (pack-badged (the (PhantomInt Integer) (PhantomInt 3))
                                 (the (PhantomInt Integer) (PhantomInt 3)))
                    (the (PhantomInt Boolean) (PhantomInt 0)))")))
    (is (null coalton-impl/typechecker/define::*existential-origins*))
    (let ((pair-val (codegen-test-eval "(pack-pair (the Integer 4) (the Integer 5))"))
          (witness-val (codegen-test-eval "(the (EqWitness Integer) HasEq)")))
      (is (search "PACKEQPAIR" (write-to-string pair-val :escape t :readably nil)))
      (is (search "HASEQ" (write-to-string witness-val :escape t :readably nil)))
      (signals print-not-readable
        (let ((*read-eval* t))
          (write-to-string pair-val :readably t)))
      (signals print-not-readable
        (let ((*read-eval* t))
          (write-to-string witness-val :readably t)))))
  ;; Verify the TieHidden fixture compiles cleanly on its own before testing bad-tie.
  (check-coalton-types
   "(define-class (PickResult :a :b (:a -> :b)) (pick-result (:a -> :b)))
    (define-class (TieHidden :h :a :r) (tie-hidden (:h * :a * :r -> :r)))
    (define-instance (PickResult :a :b => TieHidden :h :a :b)
      (define (tie-hidden _ a _) (pick-result a)))
    (define-type (PackTie :x)
      (declare MkPackTie (:h -> PackTie Integer)))
    (define-class (XC31 :a) (xm31 (:a -> Unit)))
    (define-class (YC31 :a) (ym31 (:a -> Unit)))
    (define-type (Fw31 :a) (Fw31 :a))
    (define-instance ((XC31 :a) (YC31 :a) => XC31 (Fw31 :a)) (define (xm31 _) Unit))
    (define-instance ((XC31 :a) (YC31 :a) => YC31 (Fw31 :a)) (define (ym31 _) Unit))
    (define (diamond-deep31 v)
      (let ((a (xm31 (Fw31 (Fw31 (Fw31 (Fw31 (Fw31 (Fw31 (Fw31 (Fw31 (Fw31 (Fw31 (Fw31 (Fw31 (Fw31 (Fw31 (Fw31 v)))))))))))))))))
            (b (ym31 (Fw31 (Fw31 (Fw31 (Fw31 (Fw31 (Fw31 (Fw31 (Fw31 (Fw31 (Fw31 (Fw31 (Fw31 (Fw31 (Fw31 (Fw31 v))))))))))))))))))
        (Tuple a b)))")
  ;; Reject missing producer constraints, sibling arm leaks, and cross-package comparisons.
  (dolist (invalid
            '("(define-type (Wrap :a) (Wrap :a))
               (define-class (NeedInt :a :r) (need-int (:a -> :r)))
               (define-instance (NeedInt (Wrap Integer) Integer) (define (need-int (Wrap x)) (+ x 1)))
               (define-class (StepK :k :h :r (:k -> :k)) (step-k (:k * :h -> :r)))
               (define-class (WitH :h))
               (define-instance (WitH :h => StepK (Optional Unit) :h :r) (define (step-k _ _) (error \"unreachable\")))
               (define-class (Triv :u))
               (define-instance (Triv Unit))
               (define-type (Tag :a)
                 (declare MkInt (WitH :h => :h -> Tag Integer))
                 (declare MkOther (Triv Unit => Tag :a)))
               (declare unsound (NeedInt (Wrap Integer) :r => Tag :a * Wrap :a -> :r))
               (define (unsound tag x)
                 (match None
                   (k
                    (match tag
                      ((MkInt h) (step-k k h))
                      ((MkOther)
                       (progn
                         (let _ = (the (Optional Unit) k))
                         (match (the (Tag Unit) MkOther)
                           ((MkOther) (need-int x)))))))))"
              "(define-struct (Box :a) (contents :a))
               (declare same (:a * :a -> Unit)) (define (same _ _) Unit)
               (define-class (Key :q :r (:q -> :r)) (key (:q -> :r)))
               (define-class (Key :q (Box :h) => Hidden :q))
               (declare bad (Hidden :q => :q -> Integer))
               (define (bad q)
                 ((fn (x y)
                    (let ((_link (same (key y) x))
                          (v (progn (same y q) (.contents x))))
                      (+ 1 (the Integer v))))
                  (key q) q))"
              "(define-type SomeEqPair (declare PackEqPair (Eq :a => :a * :a -> SomeEqPair)))
               (declare bad-pack (:a * :a -> SomeEqPair))
               (define (bad-pack x y) (PackEqPair x y))"
              "(define-type SomeEqPair (declare PackEqPair (Eq :a => :a * :a -> SomeEqPair)))
               (declare bad-pack-val (Void -> (:a * :a -> SomeEqPair)))
               (define (bad-pack-val) PackEqPair)"
              "(define-type (EqWitness :a) (declare HasEq (Eq :a => EqWitness :a)))
               (declare bad-witness (Void -> EqWitness :a))
               (define (bad-witness) HasEq)"
              "(define-type (MaybeEq :a)
                 (declare YesEq (Eq :a => MaybeEq :a))
                 (declare NoEq (MaybeEq :a)))
               (declare bad-sibling (MaybeEq :a * :a * :a -> Boolean))
               (define (bad-sibling w x y)
                 (match w ((YesEq) (== x y)) ((NoEq) (== x y))))"
              "(define-type SomePair
                 (declare PackEq (Eq :a => :a * :a -> SomePair))
                 (declare PackAny (:a * :a -> SomePair)))
               (declare bad-existential-sibling (SomePair -> Boolean))
               (define (bad-existential-sibling p)
                 (match p ((PackEq x y) (== x y)) ((PackAny x y) (== x y))))"
              "(define-type SomeEqPair (declare PackEqPair (Eq :a => :a * :a -> SomeEqPair)))
               (declare bad-cross (SomeEqPair * SomeEqPair -> Boolean))
               (define (bad-cross p q)
                 (match (Tuple p q)
                   ((Tuple (PackEqPair x _) (PackEqPair y _)) (== x y))))"
              "(define-type SomeEqPair (declare PackEqPair (Eq :a => :a * :a -> SomeEqPair)))
               (declare bad-nested-cross (SomeEqPair * SomeEqPair -> Boolean))
               (define (bad-nested-cross p q)
                 (match p
                   ((PackEqPair x _)
                    (match q
                      ((PackEqPair y _) (== x y))))))"
              "(define-class (Coll :c :e (:c -> :e)) (cfirst (:c -> :e)))
               (define-type (CW :c :e)
                 (declare HasCW (Coll :c :e => :c -> CW :c :e))
                 (declare NoCW (CW :c :e)))
               (define-instance (Coll (List :x) :x)
                 (define (cfirst xs) (match xs ((Cons x _) x) ((Nil) (error \"e\")))))
               (define (pick w d) (match w ((HasCW c) (cfirst c)) ((NoCW) d)))
               (define (bad) (the String (pick (HasCW (Cons (the Integer 1) Nil)) \"dflt\")))"
              "(define-class (Coll :c :e (:c -> :e)) (cfirst (:c -> :e)))
               (define-type (CW4 :c)
                 (declare HasCW4 (Coll :c :e => :c -> CW4 :c)))
               (define (bad w) (match w ((HasCW4 c) (cfirst c))))"
              "(define-class (Coll :c :e (:c -> :e)) (cfirst (:c -> :e)))
               (define-type (CW4 :c)
                 (declare HasCW4 (Coll :c :e => :c -> CW4 :c)))
               (define (bad (HasCW4 c)) (cfirst c))"
              "(define-class (Container :c :e (:c -> :e)) (cfirst (:c -> :e)))
               (define-type SomeC (declare MkC (Container :c :e => :c -> SomeC)))
               (define (bad s) (match s ((MkC c) (the Integer (cfirst c)))))"
              "(define-type (WrapBox :c) (WrapBox :c))
               (define-class (PickFD :c :x (:c -> :x)) (pick-fd (:c -> :x)))
               (define-class (LoopC :w :x (:w -> :x)) (loop-fn (:w -> :x)))
               (define-instance ((LoopC (WrapBox :a) :m) (PickFD (List :a) :m) (PickFD (List :a) :x) => LoopC (WrapBox :a) :x)
                 (define (loop-fn (WrapBox a)) (pick-fd (Cons a Nil))))
               (define-type (G :a) (declare MkG ((PickFD (List :a) :h) => :a -> G :a)))
               (declare ignore-val (:a -> Integer))
               (define (ignore-val _) 0)
               (define (boom g)
                 (match g ((MkG a) (ignore-val (loop-fn (WrapBox a))))))"
              "(define-class (Pick :a :b (:a -> :b)))
               (define-instance (Pick Integer String))
               (define-class (Res :r))
               (define-instance (Res String))
               (define-class (Wrap :a))
               (define-instance ((Pick :a String) (Pick Integer Boolean) (Pick :a :r) (Res :r) => Wrap :a))
               (declare wrap-it (Wrap :a => :a -> Unit))
               (define (wrap-it _) Unit)
               (define (g) (wrap-it 1))"
              "(define-class (Keyed :k :v (:k -> :v)) (get-value (:k -> :v)))
               (define-class (Keyed :k :v => Hidden :k))
               (define-class (Stamp :i))
               (define-type (Badge :i) (declare BadgeC (Stamp :i => Badge :i)))
               (declare bad (Hidden :k => :k * Badge :i -> :v))
               (define (bad k b)
                 (match b
                   ((BadgeC) (get-value k))))"
              "(define-class (KeyFD :a :b (:a -> :b)))
               (define-class (UseVal :x) (use-val (:x -> Integer)))
               (define-class (UseVal :x => SubUse :a :x))
               (define-instance ((KeyFD :a :y) (KeyFD :a :x) (UseVal :y) => SubUse :a :x))"
              "(define-type (Tag :a) (declare Whole (:e -> Tag Integer)) (declare Text (:e -> Tag String)))
               (define-class (Convert :a :b (:a -> :b)) (convert-value (:a -> :b)))
               (declare bad (Convert :a :b => Tag :a * :a * :b -> Tuple String Integer))
               (define (bad tag x _)
                 (let ((result (match tag ((Whole _) (convert-value x)) ((Text _) (convert-value x)))))
                   (Tuple (the String result) (the Integer result))))"
              "(define-type (Tag :a) (declare Whole (Eq Integer => Tag Integer)) (declare Text (Eq String => Tag String)))
               (define-class (Convert :a :b (:a -> :b)) (convert-value (:a -> :b)))
               (declare bad (Convert :a :b => Tag :a * :a * :b -> Tuple String Integer))
               (define (bad tag x _)
                 (let ((result (match tag ((Whole) (convert-value x)) ((Text) (convert-value x)))))
                   (Tuple (the String result) (the Integer result))))"
              "(define-type Box (declare MkBox (:e -> Box)))
               (define-type (Tag :a) (declare Whole (Tag Integer)) (declare Text (Tag String)))
               (define-class (Convert :a :b (:a -> :b)) (convert-value (:a -> :b)))
               (declare bad (Convert :a :b => Box * Tag :a * :a * :b -> Tuple String Integer))
               (define (bad bx tag x _)
                 (match bx
                   ((MkBox _)
                    (let ((result (match tag ((Whole) (convert-value x)) ((Text) (convert-value x)))))
                      (Tuple (the String result) (the Integer result))))))"
              "(define-class (PickResult :a :b (:a -> :b)) (pick-result (:a -> :b)))
               (define-class (TieHidden :h :a :r) (tie-hidden (:h * :a * :r -> :r)))
               (define-instance (PickResult :a :b => TieHidden :h :a :b)
                 (define (tie-hidden _ a _) (pick-result a)))
               (define-type (PackTie :x)
                 (declare MkPackTie (:h -> PackTie Integer)))
               (declare bad-tie (PickResult Integer :b => PackTie :x * Integer -> :r))
               (define (bad-tie p a)
                 (match p
                   ((MkPackTie h)
                    (let ((r (lisp (-> :c) () (cl:error \"uncalled\"))))
                      (tie-hidden h a r)))))"
              "(define-type (EqIx :a :b)
                 (declare ReflIx (EqIx :a :a)))
               (define-type DummyUnit DummyU)
               (define-class (PickFD :a :b (:a -> :b)) (pick-fd-op (:a -> :b)))
               (declare bad-nested-match (PickFD :a :b => EqIx :a Integer * DummyUnit * :a -> :r))
               (define (bad-nested-match (ReflIx) u a)
                 (match u
                   ((DummyU) (pick-fd-op a))))"
              "(define-class (PickPair :k :p (:k -> :p)) (pick-pair (:k -> :p)))
               (declare need-same (PickPair :k (Tuple :v :v) => :k -> Unit))
               (define (need-same _) Unit)
               (declare caller (PickPair :k (Tuple Integer String) => :k -> Unit))
               (define (caller k) (need-same k))"
              "(define-class (PickFD :k :v (:k -> :v)) (pick-fd (:k -> :v)))
               (define-instance (PickFD Integer String) (define (pick-fd _) \"not-an-integer\"))
               (define-class (Triv :a))
               (define-instance (Triv Unit))
               (define-type TrivBox (declare MkTrivBox (Triv Unit => TrivBox)))
               (declare exploit-let-decl (PickFD :k :v => TrivBox * :k -> Integer))
               (define (exploit-let-decl tb k)
                 (let ((declare bad (Unit -> :c))
                       (bad (fn (_u) (let ((v (match tb ((MkTrivBox) (pick-fd k))))) v))))
                   (+ 1 (bad Unit))))"
              "(define-class (PickFD :k :v (:k -> :v)) (pick-fd (:k -> :v)))
               (define-instance (PickFD Integer String) (define (pick-fd _) \"not-an-integer\"))
               (define-class (Triv :a))
               (define-instance (Triv Unit))
               (define-type TrivBox (declare MkTrivBox (Triv Unit => TrivBox)))
               (declare *dyn-fn* (Unit -> :c))
               (define *dyn-fn* (fn (_u) (error \"unset\")))
               (declare exploit-dyn (PickFD :k :v => TrivBox * :k -> Integer))
               (define (exploit-dyn tb k)
                 (dynamic-bind ((*dyn-fn* (fn (_u) (let ((v (match tb ((MkTrivBox) (pick-fd k))))) v))))
                   (+ 1 (*dyn-fn* Unit))))"))
    (signals tc:tc-error
      (check-coalton-types invalid))))

(deftest test-gadt-independent-existentials-have-distinct-diagnostic-names ()
  (handler-case
      (progn
        (check-coalton-types
         "(define-type Hidden (declare Pack (:e * (:e -> String) -> Hidden)))
          (declare bad (Hidden * Hidden -> String))
          (define (bad p q)
            (match p ((Pack x _) (match q ((Pack _ use) (use x))))))")
        (is nil "Different packages must not share an existential type."))
    (tc:tc-error (condition)
      (let* ((message (source:message (first (source:notes condition))))
             (names (loop :for start := (search "<existential " message)
                            :then (search "<existential " message :start2 (1+ start))
                          :while start
                          :collect (subseq message start (1+ (position #\> message :start start))))))
        (is (string= "Type mismatch" (source:message condition)))
        (is (= 2 (length names)))
        (is (= 2 (length (remove-duplicates names :test #'string=))))))))

(deftest test-gadt-result-proof-scopes-do-not-supply-missing-evidence ()
  (dolist (rank '(nil t))
    (dolist (body '("(let ((r (match tag (_ def)))) r)"
                    "(let ((r (match tag ((Left) def) (_ def)))) r)"
                    "(let ((r (match tag ((Left) def) (_ unrelated)))) r)"
                    "(match hidden ((Pack y) (let ((r (match tag ((Left) def) (_ y)))) r)))"))
      (signals tc:tc-error
        (check-coalton-types
         (format nil
                 "(define-type (Tag :a) (declare Left (Tag Integer)) (declare Right (Tag String)))
                  (define-type Hidden (declare Pack (:x -> Hidden)))
                  (define-class (Def :a) (def :a))
                  (define-instance (Def Integer) (define def 42))
                  ~A
                  ~A"
                 (if rank
                     "(declare use-proof ((forall (:a :b :c) (Def :b => Tag :a * :b * :c * Hidden -> :a)) -> Void))
                      (define (use-proof _f) (values))"
                     "")
                 (if rank
                     (format nil "(declare test (Void -> Void))
                                  (define (test) (use-proof (fn (tag _b unrelated hidden) ~A)))" body)
                     (format nil "(declare test (forall (:a :b :c) (Def :b => Tag :a * :b * :c * Hidden -> :a)))
                                  (define (test tag _b unrelated hidden) ~A)" body)))))))
  (signals tc:tc-error
    (check-coalton-types
     "(define-type (Tag :a) (declare Left (Tag Integer)) (declare Right (Tag String)))
      (define-class (Def :a) (def :a))
      (define-instance (Def Integer) (define def 42))
      (declare use-proof ((forall (:a :b) (Def :b => Tag :a * :b * :a -> :a)) -> Void))
      (define (use-proof _f) (values))
      (define (test y)
        (use-proof (fn (tag _b _x) (let ((r (match tag ((Left) def) (_ y)))) r))))")))

(deftest test-rank-result-proofs-can-belong-to-the-enclosing-result ()
  (dolist (wrapper '("~A" "(let ((r ~A)) r)"))
    (check-coalton-types
     (format nil
             "(define-type (Tag :a) (declare Left (Tag Integer)) (declare Right (Tag String)))
              (define-class (Def :a) (def :a))
              (define-instance (Def Integer) (define def 42))
              (define-instance (Def String) (define def \"s\"))
              (declare call-it ((forall (:b) (:b -> :r)) -> :r))
              (define (call-it f) (f Unit))
              (declare test (Tag :a -> :a))
              (define (test tag)
                (let ((y (call-it (fn (_) ~A)))) y))"
             (format nil wrapper "(match tag ((Left) def) ((Right) def))"))))
  (dolist (given '("" "Def :a =>"))
    (let ((text
            (format nil
                    "(define-type (Tag :a) (declare Left (Tag Integer)) (declare Right (Tag String)))
                     (define-class (Def :a) (def :a))
                     (declare call-it ((forall (:b) (Def :b => :b -> :r)) -> :r))
                     (define (call-it _f) (error \"unused\"))
                     (declare test (~A Tag :a -> :a))
                     (define (test tag)
                       (let ((y (call-it (fn (_) (match tag ((Left) def) ((Right) def)))))) y))"
                    given)))
      (cond
        ((string= given "") (signals tc:tc-error (check-coalton-types text)))
        (t (check-coalton-types text))))))

(deftest test-rank-result-proof-forwarding-respects-local-generalization ()
  (dolist (wrapper '("~A" "(let ((r ~A)) r)"))
    (check-coalton-types
     (format nil
             "(define-type (Tag :a) (declare Left (Tag Integer)) (declare Right (Tag String)))
              (define-class (Def :a) (def :a))
              (define-instance (Def Integer) (define def 42))
              (define-instance (Def String) (define def \"s\"))
              (declare call-it ((forall (:b) (:b -> :r)) -> :r))
              (define (call-it f) (f Unit))
              (declare test (Tag :a -> Tuple Integer String))
              (define (test tag)
                (let ((g (fn (_u) (call-it (fn (_) ~A)))))
                  (Tuple (g Unit) (g Unit))))"
             (format nil wrapper "(match tag ((Left) def) ((Right) def))")))))

(deftest test-result-proof-transport-preserves-existing-diagnostics ()
  (dolist (case
            '(("Incompatible match pattern"
               "(declare any-tag (Unit -> Tag :a))
                (define (any-tag _) (error \"no\"))
                (declare f (Unit -> Integer))
                (define (f _)
                  (let ((tag (any-tag Unit)))
                    (let ((r (match tag ((Left) def) ((Right) def))))
                      (let ((_x (the (Tag Integer) tag))) r))))")
              ("Declared type is too general"
               "(declare f (Tag :a * :a -> :a))
                (define (f tag x)
                  (let ((r (match tag ((Left) def) (_ \"s\")))) r))")))
    (handler-case
        (progn
          (check-coalton-types
           (format nil
                   "(define-type (Tag :a) (declare Left (Tag Integer)) (declare Right (Tag String)))
                    (define-class (Def :a) (def :a))
                    (define-instance (Def Integer) (define def 42))
                    (define-instance (Def String) (define def \"s\"))
                    ~A" (second case)))
          (is nil "Contradictory result evidence must still reject."))
      (tc:tc-error (condition)
        (is (string= (first case) (source:message condition)))
        (is (source:location (first (source:notes condition))))))))

(deftest test-lisp-captures-check-and-preserve-their-predicates ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (FirstValue :a) (first-value :a))
      (define-class (SecondValue :a) (second-value :a))
      (define-instance (FirstValue Integer) (define first-value 42))
      (define-instance (SecondValue String) (define second-value \"second\"))
      (declare f ((FirstValue :a) (SecondValue :b) => :a * :b -> :a * :b))
      (define (f _a _b)
        (lisp (-> :a * :b) ((one first-value) (two second-value)) (cl:values one two)))")
    (is (equal '(42 "second") (multiple-value-list (codegen-test-eval "(f 0 \"\")")))))
  (dolist (context '("FirstValue :a" "(FirstValue :a) (FirstValue :b)"))
    (signals tc:tc-error
      (check-coalton-types
       (format nil
               "(define-class (FirstValue :a) (first-value :a))
                (define-class (SecondValue :a) (second-value :a))
                (declare f (~A => :a * :b -> Void))
                (define (f _a _b)
                  (lisp (-> Void) ((value ~A)) (cl:values)))"
               context (if (string= context "FirstValue :a") "second-value" "first-value")))))
  (check-coalton-types
   "(declare f (Num :a => :a -> :a))
    (define (f x)
      (let ((c (fn (z) (+ z 1))))
        (lisp (-> :a) (c x) (cl:funcall c x))))")
  (dolist (program
            '("(declare f ((Num :a) (Num :b) => :a * :b -> :a))
               (define (f x _y)
                 (let ((c (fn (z) (+ z 1))))
                   (lisp (-> :a) (c x) (cl:funcall c x))))"
              "(define (h x)
                 (let ((c (fn (z) (+ z 1))))
                   (lisp (-> Integer) (c x) (cl:funcall c x))))"))
    (signals tc:tc-error (check-coalton-types program))))

(deftest test-gadt-local-functions-with-independent-results-still-generalize ()
  (dolist (wrapper '("~A" "(the (Tag :e -> :r) ~A)"))
    (dolist (result '("(Tuple (the Integer (g t)) (the W (g u)))"
                     "(Tuple (the Integer (g TI)) (the W (g TS)))"
                     "(Tuple 1 (W 3))"))
      (check-coalton-types
       (format nil
               "(define-type (Tag :a) (declare TI (Tag Integer)) (declare TS (Tag String)))
                (repr :transparent) (define-type W (W Integer))
                (define-class (Def :a) (def :a))
                (define-instance (Def Integer) (define def 42))
                (define-instance (Def String) (define def \"s\"))
                (define-instance (Def W) (define def (W 3)))
                (declare f (Tag :a * Tag :b -> Tuple Integer W))
                (define (f t u) (let ((g ~A)) ~A))"
               (format nil wrapper "(fn (x) (match x ((TI) def) ((TS) def)))") result)))))

(deftest test-return-bare-result-index-retains-its-declared-context ()
  (dolist (body '("(match tag ((TI) 1) ((TS) \"s\"))"
                 "(return (match tag ((TI) 1) ((TS) \"s\")))"
                 "(return (let ((r (match tag ((TI) 1) ((TS) \"s\")))) r))"
                 "(return (the :a (match tag ((TI) (fromInt 1)) ((TS) \"s\"))))"))
    (check-coalton-types
     (format nil
             "(define-type (Tag :a) (declare TI (Tag Integer)) (declare TS (Tag String)))
              (declare f (forall (:a) (Tag :a -> :a)))
              (define (f tag) ~A)" body)
     '("f" . "(Tag :a -> :a)")))
  (signals tc:tc-error
    (check-coalton-types
     "(define-type (Tag :a) (declare TI (Tag Integer)) (declare TS (Tag String)))
      (declare bad (Tag :a * :b -> :a))
      (define (bad tag x) (return (match tag ((TI) x) ((TS) x))))")))

(deftest test-ground-missing-predicate-is-not-ambiguous ()
  (dolist (program
            '("(define-type (Tag :a) (declare Whole (Tag Integer)) (declare Text (Tag String)))
               (define (read-unknown tag) (match tag ((Whole) 0) ((Text) \"text\")))"
              "(define-type (Tag :a) (declare Whole (Tag Integer)) (declare Text (Tag String)))
               (define (read-unknown tag x)
                 (match tag ((Whole) (+ x 1)) ((Text) (<> x \"!\"))))"
              "(declare bad (Void -> String)) (define (bad) 1)"))
    (handler-case
        (progn (check-coalton-types program) (is nil "Missing numeric evidence must be rejected."))
      (tc:tc-error (condition)
        (is (string= "Unknown instance" (source:message condition)))
        (is (search "Num String" (source:message (first (source:notes condition))))))))
  (handler-case
      (progn
        (check-coalton-types
         "(define-class (Unchosen :a) (unchosen (:a -> Void)))
          (define (bad) (unchosen (undefined Unit)))")
        (is nil "A genuinely ambiguous predicate must be rejected."))
    (tc:tc-error (condition)
      (is (string= "Ambiguous predicate" (source:message condition))))))

(deftest test-gadt-existentials-are-labelled-in-mismatches ()
  (dolist (variable '(":a" ":b"))
    (handler-case
        (progn
          (check-coalton-types
           (format nil
                   "(define-type (PolyAt :a)
                      (declare MkPolyAt ((forall (:y) (:y * :a -> :y)) -> PolyAt Integer)))
                    (declare inspect-it (PolyAt ~A * ~A -> String))
                    (define (inspect-it p x)
                      (match p ((MkPolyAt f) (f \"fixed\" (+ x 1)))))" variable variable))
          (is nil "The constructor existential must not unify with the outer index."))
      (tc:tc-error (condition)
        (is (string= "Type mismatch" (source:message condition)))
        (is (search "<existential :A>" (source:message (first (source:notes condition)))))
        (is (search "Integer" (source:message (first (source:notes condition))))))))
  (handler-case
      (progn
        (check-coalton-types
         "(declare ordinary (forall (:a) (:a -> :a)))
          (define (ordinary x) (the :a \"wrong\"))")
        (is nil "A lexical type variable must remain general."))
    (tc:tc-error (condition)
      (is (not (search "existential" (source:message (first (source:notes condition))))))
      (is (search ":A" (source:message (first (source:notes condition))))))))

(deftest test-hidden-ascription-generality-diagnostic ()
  (handler-case
      (progn
        (check-coalton-types
         "(define-type Hidden (declare Wrap (:a -> Hidden)))
          (declare bad (forall (:b) Hidden * :b -> Boolean))
          (define (bad p fallback)
            (match p ((Wrap x) (let _ = (the :b x)) True)))")
        (is nil "A hidden value cannot have an arbitrary enclosing type."))
    (tc:tc-error (condition)
      (let ((message (princ-to-string condition)))
        (is (search "Declared type too general" message))
        (is (search "Declared type ':B' is more general than inferred type '<existential :A>'" message))))))

(deftest test-matching-preserves-target-variables ()
  (let* ((a (tc:make-variable))
         (b (tc:make-variable))
         (left (tc:make-function-ty :positional-input-types (list a) :output-types (list a)))
         (right (tc:make-function-ty :positional-input-types (list b)
                                     :output-types (list tc:*integer-type*))))
    (signals tc:coalton-internal-type-error (tc:match left right))
    (signals tc:coalton-internal-type-error
      (tc:match (tc:make-result-ty :output-types (list a a))
                (tc:make-result-ty :output-types (list b tc:*integer-type*))))
    (signals tc:coalton-internal-type-error
      (tc:match
       (tc:make-function-ty
        :positional-input-types (list a)
        :keyword-input-types (list (tc:make-keyword-ty-entry :keyword :x :type a)))
       (tc:make-function-ty
        :positional-input-types (list b)
        :keyword-input-types (list (tc:make-keyword-ty-entry :keyword :x :type tc:*integer-type*)))))
    (let* ((target (tc:make-function-ty :positional-input-types (list b) :output-types (list b)))
           (subs (tc:match left target)))
      (is (tc:ty= (tc:apply-substitution subs left) target))
      (is (tc:ty= (tc:apply-substitution subs target) target))))
  (let* ((a (tc:make-variable :allow-result-p t))
         (poly (tc:make-function-ty :output-types (list a)))
         (void (tc:make-function-ty :output-types nil)))
    (signals tc:coalton-internal-type-error (tc:match void poly))
    (is (tc:ty= (tc:apply-substitution (tc:match poly void) poly) void)))
  (signals tc:tc-error
    (check-coalton-types
     "(define (bad-annotation)
        (let ((annotated (the (:a -> Integer) (fn (x) x)))) annotated))"))
  (check-coalton-types
   "(define (good-annotation)
      (let ((annotated (the (Integer -> Integer) (fn (x) x)))) annotated))"
   '("good-annotation" . "(Void -> (Integer -> Integer))")))

(deftest test-unification-shares-component-solutions ()
  (let* ((a (tc:make-variable))
         (b (tc:make-variable))
         (generic (tc:make-function-ty
                   :positional-input-types (list a)
                   :keyword-input-types (list (tc:make-keyword-ty-entry :keyword :x :type a)
                                              (tc:make-keyword-ty-entry :keyword :y :type b))
                   :output-types (list b a)))
         (concrete (tc:make-function-ty
                    :positional-input-types (list tc:*integer-type*)
                    :keyword-input-types (list (tc:make-keyword-ty-entry :keyword :x :type tc:*integer-type*)
                                               (tc:make-keyword-ty-entry :keyword :y :type tc:*string-type*))
                    :output-types (list tc:*string-type* tc:*integer-type*)))
         (subs (tc:unify nil generic concrete)))
    (is (tc:ty= concrete (tc:apply-substitution subs generic)))
    (signals tc:coalton-internal-type-error
      (tc:unify nil generic
                (tc:make-function-ty
                 :positional-input-types (tc:function-ty-positional-input-types concrete)
                 :keyword-input-types (tc:function-ty-keyword-input-types concrete)
                 :output-types (list tc:*integer-type* tc:*string-type*))))
    ;; Result components also share substitutions: a repeated variable cannot
    ;; independently become Integer and String in the same result sequence.
    (signals tc:coalton-internal-type-error
      (tc:unify nil (tc:make-result-ty :output-types (list a a))
                    (tc:make-result-ty :output-types (list tc:*integer-type* tc:*string-type*))))))

(deftest test-loop-bindings-are-monomorphic ()
  (dolist (loop-name '("for" "for*"))
    (dolist (declaration '("" "(declare v (Optional :a))"))
      (signals tc:tc-error
        (check-coalton-types
         (format nil
                 "(define (read-string)
                    (~A (~A (v None (Some (the Integer 42))))
                      :returns (the (Optional String) v)
                      :repeat 1 Unit))"
                 loop-name declaration))))
    (check-coalton-types
     (format nil
             "(define (read-integer)
                (~A ((v None (Some (the Integer 42))))
                  :returns v :repeat 1 Unit))"
             loop-name)
     '("read-integer" . "(Void -> Optional Integer)")))
  ;; Generalizing a dependency before checking another initializer is unsafe too.
  (signals tc:tc-error
    (check-coalton-types
     "(define (read-string)
        (for ((v None (Some (the Integer 42)))
              (w (the (Optional String) v) w))
          :returns w :repeat 1 Unit))")))

(deftest test-explicit-value-restriction ()
  (signals tc:tc-error
    (check-coalton-types
     "(declare stash (coalton/cell:Cell (Optional :a)))
      (define stash (coalton/cell:new None))"))
  (signals tc:tc-error
    (check-coalton-types
     "(declare stash (forall (:a) (coalton/cell:Cell (Optional :a))))
      (define stash (coalton/cell:new None))"))
  (signals tc:tc-error
    (check-coalton-types
     "(define (read-string)
        (let ((declare stash (coalton/cell:Cell (Optional :a)))
              (stash (coalton/cell:new None)))
          (coalton/cell:write! stash (Some (the Integer 42)))
          (the (Optional String) (coalton/cell:read stash))))"))
  (check-coalton-types
   "(declare stash (coalton/cell:Cell (Optional Integer)))
    (define stash (coalton/cell:new None))
    (declare empty-value (Optional :a))
    (define empty-value (id None))
    (declare make-stash (Void -> coalton/cell:Cell (Optional :a)))
    (define (make-stash) (coalton/cell:new None))
    (declare qualified-stash (Num :a => coalton/cell:Cell (Optional :a)))
    (define qualified-stash (coalton/cell:new None))"
   '("empty-value" . "(Optional :a)")
   '("make-stash" . "(Void -> coalton/cell:Cell (Optional :a))")
   '("qualified-stash" . "(Num :a => coalton/cell:Cell (Optional :a))")))

(deftest test-type-inference ()
  (check-coalton-types
   "(define f 5)"

   '("f" . "Integer"))

  (check-coalton-types
   "(define f (fn (x) x))
    (define g (f 5))"

   '("f" . "(:a -> :a)")
   '("g" . "Integer"))

  (check-coalton-types
   "(define f (fn (x _y) x))
    (define g (f 5 \"str\"))
    (define h (f \"str\" 5))"

   '("f" . "(:a * :b -> :a)")
   '("g" . "Integer")
   '("h" . "String"))

  ;; Check that identity qualifies
  (check-coalton-types
   "(define (id_ a) a)
    (define x (id_ 3))
    (define y (id_ \"three\"))"

   '("id_" . "(:a -> :a)")
   '("x" . "Integer")
   '("y" . "String"))

  ;; Check that let bindings are polymorphic over kinds
  (check-coalton-types
   "(define x
     (let ((id (fn (a) a)))
       ((id id) 5)))"

   '("x" . "Integer"))

  ;; Check that let bindings can have explicit types
  (check-coalton-types
   "(define (f x)
      (let ((declare g (Integer -> Integer))
            (g id))
       (g x)))"

   '("f" . "(Integer -> Integer)"))

  (check-coalton-types
   "(define (example f)
      (f))"

   '("example" . "(forall ((:a Values)) ((Void -> :a) -> :a))"))

  (check-coalton-types
   "(define (example2 f)
      (let (values a b) = (f))
      (+ a b))"

   '("example2" . "(Num :a => (Void -> :a * :a) -> :a)"))

  (check-coalton-types
   "(declare unit-identity (Unit -> Integer))
    (define (unit-identity _) 1)
    (define y (unit-identity Unit))"

   '("unit-identity" . "(Unit -> Integer)")
   '("y" . "Integer"))

  (signals coalton-impl/typechecker:tc-error
    (check-coalton-types
     "(declare unit-identity (Unit -> Integer))
      (define (unit-identity _) 1)
      (define x (unit-identity))"))

  (signals coalton-impl/typechecker:tc-error
    (check-coalton-types
     "(define (add2 x y) (+ x y))
      (define partial (add2 1))"))

  (signals coalton-impl/typechecker:tc-error
    (check-coalton-types
     "(declare impossible (Void -> Integer))
      (define (impossible _x) 1)"))

  ;; Void (zero values) cannot be bound to a variable
  (signals coalton-impl/typechecker:tc-error
    (check-coalton-types
     "(define (f)
        (let b = (values))
        b)"))

  ;; Result of a Void function cannot be bound to a variable
  (signals coalton-impl/typechecker:tc-error
    (check-coalton-types
     "(define (g) (values))
      (define (f)
        (let b = (g))
        b)"))

  ;; Result of when (which is Void) cannot be bound to a variable
  (signals coalton-impl/typechecker:tc-error
    (check-coalton-types
     "(define (f b)
        (let r = (when b 1))
        r)"))

  ;; Multiple values cannot be bound to a single variable
  (signals coalton-impl/typechecker:tc-error
    (check-coalton-types
     "(define (f)
        (let b = (values 1 2))
        b)"))

  ;; Result of a multi-value function cannot be bound to a single variable
  (signals coalton-impl/typechecker:tc-error
    (check-coalton-types
     "(declare two-vals (Void -> Integer * Integer))
      (define (two-vals)
        (values 1 2))
      (define (f)
        (let b = (two-vals))
        b)"))

  (check-coalton-types
   "(define (when-zero-values b)
      (when b
        1))

    (define (unless-zero-values b)
      (unless b
        1))

    (define (bare-return)
      (return))"

   '("when-zero-values" . "(Boolean -> Void)")
   '("unless-zero-values" . "(Boolean -> Void)")
   '("bare-return" . "(Void -> Void)"))

  (check-coalton-types
   "(define-exception CatchResultError
      (CatchPayload Integer))

    (define (catch-pair x)
      (catch (values x (1+ x))
        ((CatchPayload y) (values y (1+ y)))
        (_ (values 0 0))))

    (define (catch-pair-bind x)
      (let (values a b) = (catch (throw (CatchPayload x))
                            ((CatchPayload y) (values y (1+ y)))
                            (_ (values 0 0))))
      (+ a b))

    (define (catch-void b)
      (catch (when b 1)
        ((CatchPayload _) (values))
        (_ (values))))"

   '("catch-pair" . "(Integer -> Integer * Integer)")
   '("catch-pair-bind" . "(Integer -> Integer)")
   '("catch-void" . "(Boolean -> Void)"))

  (check-coalton-types
   "(define-exception PolyThrowError
      (PolyThrowError Integer))

    (define (rethrow e)
      (throw e))

    (define (rethrow-integer e)
      (the Integer (throw e)))

    (define (throw-poly-error x)
      (the Integer (rethrow (PolyThrowError x))))"

   '("rethrow" . "(forall (:a (:b Values)) (Exception :a => :a -> :b))")
   '("rethrow-integer" . "(Exception :a => :a -> Integer)")
   '("throw-poly-error" . "(Integer -> Integer)"))

  (check-coalton-types
   "(define-resumption (PolyResume Integer))

    (define (resume-any r)
      (resume-to r))

    (define (resume-poly x)
      (the Integer (resume-any (PolyResume x))))"

   '("resume-any" . "(forall (:a (:b Values)) (Resumption :a => :a -> :b))")
   '("resume-poly" . "(Integer -> Integer)"))

  (check-coalton-types
   "(define-exception TestException
      (TestException Integer))

    (declare foo (Void -> Void))
    (define (foo)
      (values))

    (declare bar (Void -> Void))
    (define (bar)
      (catch (foo)
        ((TestException _) (values)))
      (values))"

   '("foo" . "(Void -> Void)")
   '("bar" . "(Void -> Void)"))

  (check-coalton-types
   "(define (count-down n)
      (rec loop ((i n))
        (unless (== i 0)
          (loop (- i 1)))))"

   '("count-down" . "(Num :a => :a -> Void)"))

  (check-coalton-types
   "(define (count-to n)
      (for ((declare i UFix)
            (i 0 (1+ i)))
        :returns i
        :while (< i n)
        Unit))

    (define (repeat-from-binding)
      (for ((x 10 x))
        :repeat x
        (show \"hi\")))

    (define (for-init-binding-scope)
      (for ((declare a UFix)
            (declare b UFix)
            (a b a)
            (b 1 (+ b 1)))
        :returns b
        :while (< b 10)
        Unit))

    (define (sum-to n)
      (for ((declare i UFix)
            (declare acc UFix)
            (i 0 (1+ i))
            (acc 0 (+ acc i)))
        :returns acc
        :repeat n
        Unit))"

   '("count-to" . "(UFix -> UFix)")
   '("repeat-from-binding" . "(Void -> Void)")
   '("for-init-binding-scope" . "(Void -> UFix)")
   '("sum-to" . "(UFix -> UFix)")))

(deftest test-keyword-function-types ()
  (check-coalton-types
   "(declare declared-keyword-only (&key (:x Integer) -> Integer))
    (define (declared-keyword-only &key (x 1))
      x)

    (declare declared-empty-keyword (&key -> Integer))
    (define (declared-empty-keyword &key)
      5)

    (define (keyword-add x &key (y 1))
      (+ x y))

    (define (keyword-only &key (x 1))
      x)

    (define (empty-keyword x &key)
      x)

   (define (optional-default &key (tag None))
      tag)"

   '("declared-keyword-only" . "(&key (:x Integer) -> Integer)")
   '("declared-empty-keyword" . "(Void -> Integer)")
   '("keyword-add" . "(Num :a => :a &key (:y :a) -> :a)")
   '("keyword-only" . "(Num :a => &key (:x :a) -> :a)")
   '("empty-keyword" . "(:a -> :a)")
   '("optional-default" . "(&key (:tag (Optional :a)) -> Optional :a)")))

(deftest test-keyword-default-binding-dependencies ()
  (let ((helper "(define (helper x) x)")
        (caller "(define (use-helper x &key (k (helper x))) k)"))
    (dolist (forms (list (list helper caller) (list caller helper)))
      (check-coalton-types (format nil "~{~A~%~}" forms)
                           '("use-helper" . "(:a &key (:k :a) -> :a)"))))
  ;; The declaration seeds inference, but does not break a recursive value cycle.
  (signals tc:tc-error
    (check-coalton-types
     "(declare f (&key (:k Integer) -> Integer))
      (define (f &key (k v)) k)
      (define v (f))"))
  (signals tc:tc-error
    (check-coalton-types
     "(define-class (C :a) (f (&key (:k :a) -> :a)) (v :a))
      (define-instance (C Integer)
        (define (f &key (k v)) k)
        (define v (f)))")))

(deftest test-keyword-parser-rejections ()
  (signals coalton-impl/parser:parse-error
    (check-coalton-types
     "(define broken
        (fn (x &key timeout)
          x))"))

  (signals coalton-impl/parser:parse-error
    (check-coalton-types
     "(define broken
        (fn (x)
          (f x :y)))"))

  (signals coalton-impl/parser:parse-error
    (check-coalton-types
     "(define broken
        (fn (x)
          (f x :y 1 2)))"))

  (signals coalton-impl/parser:parse-error
    (check-coalton-types
     "(define broken
        (fn (x)
          (f x :y 1 :y 2)))")))

(deftest test-keyword-higher-order-inference ()
  (check-coalton-types
   "(define (run f x)
      (f x))

    (define (run0 f)
      (f))

    (define (run-timeout f x)
      (f x :timeout 5))

    (define (plain x)
      x)

    (define (keywordy x &key (timeout 0) (extra 10))
      (+ (+ x timeout) extra))

    (define (keywordy0 &key (timeout 0) (extra 10))
      (+ timeout extra))

    (define a (run plain 7))
    (define b (run keywordy 7))
    (define c (run-timeout keywordy 7))
    (define d (run0 keywordy0))"

   '("plain" . "(:a -> :a)")
   '("keywordy" . "(Num :a => :a &key (:extra :a) (:timeout :a) -> :a)")
   '("a" . "Integer")
   '("b" . "Integer")
   '("c" . "Integer")
   '("d" . "Integer")))

(deftest test-keyword-only-higher-order-inference ()
  (let* ((toplevel-string
           "(define (a f)
              (f :x \"hi\"))

            (define (g &key (x \"x\") (_y \"y\"))
              x)

            (define test (a g))")
         (*package* (make-package "COALTON-KEYWORD-ONLY-HOF-PACKAGE"
                                  :use '("COALTON" "COALTON-PRELUDE"))))
    (unwind-protect
         (let ((source (source:make-source-string toplevel-string)))
           (with-open-stream (stream (source:source-stream source))
             (let ((program (parser:with-reader-context stream
                              (parser:read-program stream source))))
               (multiple-value-bind (program env)
                   (entry:entry-point program)
                 (declare (ignore program))
                 (flet ((lookup (name)
                          (tc:lookup-value-type env (intern (string-upcase name) *package*)))
                        (parse-scheme (string)
                          (let ((source (source:make-source-string string)))
                            (with-open-stream (stream (source:source-stream source))
                              (tc:parse-ty-scheme
                               (parser:parse-qualified-type
                                (parser:with-reader-context stream
                                  (eclector.concrete-syntax-tree:read stream))
                                source)
                               env)))))
                   (is (tc:ty-scheme=
                        (lookup "g")
                        (parse-scheme "(&key (:x String) (:_y String) -> String)")))
                   (is (tc:ty-scheme=
                        (lookup "test")
                        (parse-scheme "String")))
                   (let* ((a-qual-type (tc:fresh-inst (lookup "a")))
                          (a-type (tc:qualified-ty-type a-qual-type))
                          (f-type (first (tc:function-ty-positional-input-types a-type)))
                          (f-keyword (first (tc:function-ty-keyword-input-types f-type)))
                          (a-output (first (tc:function-ty-output-types a-type)))
                          (f-output (first (tc:function-ty-output-types f-type))))
                     (is (typep a-type 'tc:function-ty))
                     (is (= 1 (length (tc:function-ty-positional-input-types a-type))))
                     (is (null (tc:function-ty-keyword-input-types a-type)))
                     (is (not (tc:function-ty-keyword-open-p a-type)))
                     (is (typep f-type 'tc:function-ty))
                     (is (null (tc:function-ty-positional-input-types f-type)))
                     (is (= 1 (length (tc:function-ty-keyword-input-types f-type))))
                     (is (tc:function-ty-keyword-open-p f-type))
                     (is (eq :x (tc:keyword-ty-entry-keyword f-keyword)))
                     (is (tc:ty= tc:*string-type* (tc:keyword-ty-entry-type f-keyword)))
                     (is (tc:ty= a-output f-output))))))))
      (delete-package *package*))))

(deftest test-keyword-typechecker-rejections ()
  (signals coalton-impl/typechecker:tc-error
    (check-coalton-types
     "(define (f x &key (y 1))
        (+ x y))

      (define bad
        (f 1 :unknown 2))"))

  (signals coalton-impl/typechecker:tc-error
    (check-coalton-types
     "(declare expect-timeout
        ((Integer &key (:timeout Integer) -> Integer) -> Integer))

      (define (expect-timeout f)
        (f 1 :timeout 2))

      (define (plain x)
        x)

      (define bad
        (expect-timeout plain))")))

(deftest test-recursive-type-inference ()
  ;; Check mutually recursive definitions
  (check-coalton-types
   "(define (f a) (g a))
    (define (g b) (f b))"

   '("f" . "(forall (:a (:b Values)) (:a -> :b))")
   '("g" . "(forall (:a (:b Values)) (:a -> :b))"))

  ;; Check unusual recursive definitions
  (check-coalton-types
   "(define f
     (fn (a) (f a)))"

   '("f" . "(forall (:a (:b Values)) (:a -> :b))"))

  (check-coalton-types
   "(define f
       (fn (_a) (f 5)))"

   '("f" . "(forall (:a (:b Values)) (Num :a => :a -> :b))")))

(deftest test-explicit-type-declarations ()
  ;; Check that explicit declarations can reduce the type of a definition
  (check-coalton-types
   "(declare f Integer)
    (define f (undefined \"hello\"))"

   '("f" . "Integer"))

  ;; Implicitly typed functions should only infer types from the declared type signature of an explicitly typed functions
  ;; http://jeremymikkola.com/posts/2019_01_12_type_inference_for_haskell_part_12.html
  (check-coalton-types
   "(declare lst (List Integer))
    (define lst (undefined \"a list\"))

    (define (a x) (singleton (b x)))

    (declare b (:a -> :a))
    (define (b y)
      (let ((_foo (c 5)))
        y))

    (define (c z) (append lst (a z)))"

   '("a" . "(:a -> (List :a))")))

(deftest test-explicit-forall-declarations ()
  (check-coalton-types
   "(declare choose (forall (:result :input) (:input * :result -> :input)))
    (define (choose x _y) x)"

   '("choose" . "(forall (:result :input) (:input * :result -> :input))"))

  (check-coalton-types
   "(declare keep-first (forall (:outer) (forall (:inner) (:outer * :inner -> :outer))))
    (define (keep-first x _y) x)"

   '("keep-first" . "(forall (:outer :inner) (:outer * :inner -> :outer))"))

  (check-coalton-types
   "(declare choose-short (forall (:result :input) :input * :result -> :input))
    (define (choose-short x _y) x)"

   '("choose-short" . "(forall (:result :input) (:input * :result -> :input))"))

  (check-coalton-types
   "(declare keep-first-short (forall (:outer) (forall (:inner) :outer * :inner -> :outer)))
    (define (keep-first-short x _y) x)"

   '("keep-first-short" . "(forall (:outer :inner) (:outer * :inner -> :outer))"))

  (check-coalton-types
   "(define (f x)
      (let ((declare local-id (forall (:item) (:item -> :item)))
            (local-id (fn (y) y)))
        (local-id x)))"

   '("f" . "(:a -> :a)"))

  (check-coalton-types
   "(declare scoped-local-implicit (forall (:item) :item -> :item))
    (define (scoped-local-implicit x)
      (let ((declare keep-item (Unit -> :item))
            (keep-item (fn (_unit) (the :item x))))
        (keep-item Unit)))"

   '("scoped-local-implicit" . "(forall (:item) (:item -> :item))"))

  (check-coalton-types
   "(declare scoped-local-explicit (forall (:outer) :outer -> :outer))
    (define (scoped-local-explicit x)
      (let ((declare keep-outer (forall (:inner) :outer * :inner -> :outer))
            (keep-outer (fn (y _z) (lisp (-> :outer) (y) y))))
        (keep-outer x Unit)))"

   '("scoped-local-explicit" . "(forall (:outer) (:outer -> :outer))"))

  (check-coalton-types
   "(define the-scoped-forall
      (the (forall (:item) (:item -> :item))
        (fn (x)
          (the :item x))))"

   '("the-scoped-forall" . "(forall (:item) (:item -> :item))"))

  (check-coalton-types
   "(declare scoped-proxy-roundtrip (forall (:item) :item -> :item))
    (define (scoped-proxy-roundtrip x)
      (let ((declare reify (coalton/types:Proxy :item -> :item))
            (reify (fn (p)
                     (coalton/types:as-proxy-of
                      (the :item x)
                      p))))
        (reify (coalton/types:proxy-of x))))"

   '("scoped-proxy-roundtrip" . "(forall (:item) (:item -> :item))"))

  (check-coalton-types
   "(declare scoped-proxy-inner
      (forall (:item)
        coalton/types:Proxy (Optional :item) -> coalton/types:Proxy :item))
    (define (scoped-proxy-inner maybe-proxy)
      (let ((declare drop-outer
                    (forall (:wrapper)
                      coalton/types:Proxy (:wrapper :item)
                      -> coalton/types:Proxy :item))
            (drop-outer (fn (p)
                          (coalton/types:proxy-inner p))))
        (drop-outer maybe-proxy)))"

   '("scoped-proxy-inner" . "(forall (:item) (coalton/types:Proxy (Optional :item) -> coalton/types:Proxy :item))"))

  (check-coalton-types
   "(define-type (ScopedMethodWrap :f :a)
      (ScopedMethodWrap (:f :a)))

    (define-class (ScopedMethodClass :wrapper)
      (scoped-method
        (forall (:item)
          ((:wrapper :item) * (coalton/types:Proxy :item) -> (:wrapper :item)))))

    (define-instance (ScopedMethodClass (ScopedMethodWrap :f))
      (define (scoped-method wrapped proxy)
        (match wrapped
          ((ScopedMethodWrap inner)
           (let ((declare rebuild
                         (forall (:ignored)
                           (coalton/types:Proxy :ignored) * (:f :item)
                           -> (ScopedMethodWrap :f :item)))
                 (rebuild (fn (_other value)
                            (ScopedMethodWrap (the (:f :item) value)))))
             (rebuild proxy inner))))))

    (declare use-scoped-method
      (forall (:f :item)
        ((ScopedMethodWrap :f :item) * (coalton/types:Proxy :item) -> (ScopedMethodWrap :f :item))))
    (define (use-scoped-method wrapped proxy)
      (scoped-method wrapped proxy))"

   '("use-scoped-method" . "(forall (:f :item) ((ScopedMethodWrap :f :item) * (coalton/types:Proxy :item) -> (ScopedMethodWrap :f :item)))"))

  (check-coalton-types
   "(define-type (ScopedMethodWrap :f :a)
      (ScopedMethodWrap (:f :a)))

    (define-class (ScopedLispMethodClass :wrapper)
      (scoped-lisp-method
        (forall (:item)
          ((:wrapper :item) * (coalton/types:Proxy :item) -> (:wrapper :item)))))

    (define-instance (ScopedLispMethodClass (ScopedMethodWrap :f))
      (define (scoped-lisp-method wrapped _proxy)
        (lisp (-> (ScopedMethodWrap :f :item)) (wrapped)
          wrapped)))

    (declare use-scoped-lisp-method
      (forall (:f :item)
        ((ScopedMethodWrap :f :item) * (coalton/types:Proxy :item) -> (ScopedMethodWrap :f :item))))
    (define (use-scoped-lisp-method wrapped proxy)
      (scoped-lisp-method wrapped proxy))"

   '("use-scoped-lisp-method" . "(forall (:f :item) ((ScopedMethodWrap :f :item) * (coalton/types:Proxy :item) -> (ScopedMethodWrap :f :item)))"))

  (check-coalton-types
   "(define-type (ScopedConstraintBox :a)
      (ScopedConstraintBox :a))

    (define-class (ScopedConstraintMethodClass :wrapper)
      (scoped-constrained-method
        (forall (:item)
          (Eq :item => (:wrapper :item) * (coalton/types:Proxy :item) -> (:wrapper :item)))))

    (define-instance (ScopedConstraintMethodClass ScopedConstraintBox)
      (define (scoped-constrained-method wrapped proxy)
        (match wrapped
          ((ScopedConstraintBox inner)
           (let ((declare rebuild
                         (forall (:ignored)
                           (Eq :item => (coalton/types:Proxy :ignored)
                                       * :item
                                       -> Boolean)))
                 (rebuild (fn (_other value)
                            (== value inner))))
             (if (rebuild proxy inner)
                 wrapped
                 (ScopedConstraintBox inner)))))))

    (declare use-scoped-constrained-method
      (forall (:item)
        (Eq :item => (ScopedConstraintBox :item)
                     * (coalton/types:Proxy :item)
                     -> (ScopedConstraintBox :item))))
    (define (use-scoped-constrained-method wrapped proxy)
      (scoped-constrained-method wrapped proxy))"

   '("use-scoped-constrained-method" . "(forall (:item) (Eq :item => (ScopedConstraintBox :item) * (coalton/types:Proxy :item) -> (ScopedConstraintBox :item)))"))

  (check-coalton-types
   "(define-type (ScopedMethodWrap :f :a)
      (ScopedMethodWrap (:f :a)))

    (define-class (ShadowedMethodClass :wrapper)
      (shadowed-method
        (forall (:item)
          ((:wrapper :item) -> (coalton/types:Proxy Unit)))))

    (define-instance (ShadowedMethodClass (ScopedMethodWrap :f))
      (define (shadowed-method wrapped)
        (match wrapped
          ((ScopedMethodWrap _inner)
           (let ((declare make-shadowed
                         (forall (:item)
                           :item -> (coalton/types:Proxy :item)))
                 (make-shadowed (fn (value)
                                  (coalton/types:proxy-of value))))
             (make-shadowed Unit))))))

    (declare use-shadowed-method
      (forall (:f :item)
        ((ScopedMethodWrap :f :item) -> (coalton/types:Proxy Unit))))
    (define (use-shadowed-method wrapped)
      (shadowed-method wrapped))"

   '("use-shadowed-method" . "(forall (:f :item) ((ScopedMethodWrap :f :item) -> (coalton/types:Proxy Unit)))")))

(deftest test-type-definitions ()
  ;; Test recursive type definitions
  (check-coalton-types
   "(define-type (Tree_ :a)
      (Leaf :a)
      (Branch (Tree_ :a) (Tree_ :a)))

    (define (f a)
      (Branch a (f a)))"

   '("Leaf" . "(:a -> Tree_ :a)")
   '("Branch" . "(Tree_ :a * Tree_ :a -> Tree_ :a)")
   '("f" . "(Tree_ :a -> Tree_ :a)"))

  ;; Check mutually recursive type definitions
  (check-coalton-types
   "(define-type (A :a)
      (A (B :a)))

    (define-type (B :a)
      (B (A :a)))")

  ;; Check higher kinded type variables
  (check-coalton-types
   "(define-type (TFix :f)
      (InType (:f (TFix :f))))"

   '("InType" . "(:f (TFix :f) -> TFix :f)")))

(deftest test-monomorphism-restriction ()
  ;; Check that functions defined as a lambda are not subject to the
  ;; monomorphism restriction
  (check-coalton-types
   "(define-class (Disp :a))

    (declare disp (Disp :a => :a -> String))
    (define (disp _x) \"not impl\")

    (define (f a)
      (disp a))

    (define g
      (fn (b)
        (disp b)))"

   '("f" . "(Disp :a => :a -> String)")
   '("g" . "(Disp :a => :a -> String)")))

(deftest test-type-classes ()
  ;; Check that type constraints are propagated
  (check-coalton-types
   "(define (f a b) (== a b))"

   '("f" . "(Eq :a => :a * :a -> Boolean)"))


  (check-coalton-types
   "(define-class (Eq_ :a)
      (==_ (:a * :a -> Boolean)))

    (define-type Color Red Green Blue)

    (define-instance (Eq_ Color)
      (define (==_ a b) False))

    (define a (==_ Red Green))

    (define (g x y)
      (==_ x (singleton y)))

    (define (h x y)
      (==_ (singleton x) (singleton y)))"

   '("a" . "Boolean")
   '("g" . "(Eq_ (List :a) => (List :a) * :a -> Boolean)")))

(deftest test-typeclass-polymorphic-recursion ()
  ;; Check that polymorphic recursion is possible
  (check-coalton-types
   "(declare f (Eq :a => :a * :a -> Boolean))
    (define (f a b)
      (if (== a b)
        True
        (f (singleton a) (singleton b))))"

   '("f" . "(Eq :a => :a * :a -> Boolean)")))

(deftest test-typeclass-definition-constraints ()

  ;; Check that typeclass methods can constrain other variables
  (check-coalton-types
   "(define-class (Test :a)
      (test (Eq :b => :a -> :b)))"))

(deftest test-typeclass-additional-constraints ()

  ;; Check that typeclass methods can provide additional constraints
  (check-coalton-types
   "(define-class (Test :a)
      (test-bare (:a -> :a))
      (test-addl (Eq :a => :a -> :a)))

    ;; Can define on types without Eq
    (define-type TestType A B)

    (define-instance (Test TestType)
      (define test-bare id)
      (define test-addl id))

    ;; Can define generic function that uses Eq if constrained
    (declare test-generic ((Eq :a) (Test :a) => :a -> :a))
    (define test-generic test-addl)

    ;; Can use test-addl on TestType if Eq defined
    (define-instance (Eq TestType)
      (define (== x y)
        (match (Tuple x y)
          ((Tuple (A) (A)) True)
          ((Tuple (B) (B)) True)
          (_ False))))

    (declare test-addl-testtype (TestType -> TestType))
    (define test-addl-testtype test-addl)")

  ;; Check that methods not requiring additional constraints can be used
  (check-coalton-types
   "(define-class (Test :a)
      (test-bare (:a -> :a))
      (test-addl (Eq :a => :a -> :a)))

    ;; Can define on types without Eq
    (define-type TestType A B)

    (define-instance (Test TestType)
      (define test-bare id)
      (define test-addl id))

    (declare test-bare-testtype (TestType -> TestType))
    (define test-bare-testtype test-bare)")

  (check-coalton-types
   "(declare lifted (Integer -> Integer))
    (define lifted
      (map (fn (x) (+ x 1))
           (fn (x) x)))"

   '("lifted" . "(Integer -> Integer)"))

  ;; Check that it works with functional dependencies
  (check-coalton-types
   "(define-type (Box :a)
      (Box :a))

    (define-class (ClassA :m :a (:m -> :a))
      (get-a (:m -> :a)))

    (define-class (ClassB :m :a (:m -> :a))
      (convert (ClassA :n :a => :n -> :m)))

    (define-instance (ClassA (Box :a) :a)
      (define (get-a (Box a)) a))

    (define-instance (ClassB (Box :a) :a)
      (define (convert bx)
        (Box (get-a bx))))"))

(deftest test-typeclass-flexible-instances ()
  (check-coalton-types
   "(define-class (Eq_ :a)
      (==? (:a * :a -> Boolean)))

     (define-instance (Eq_ :a => Eq_ (Tuple :a Integer))
       (define (==? a b) False))

     (define-instance (Eq_ Integer)
       (define (==? a b) False))

     (declare f
      (Tuple Integer Integer *
       Tuple Integer Integer ->
       Boolean))
     (define (f a b)
       (==? a b))")

  ;; https://github.com/coalton-lang/coalton/issues/1918
  (check-coalton-types
   "(define-type (Issue1918Box :x :y :a)
      (Issue1918Box% :a (:y -> :x)))

    (define-instance (Functor (Issue1918Box :x :y))
      (define (map f (Issue1918Box% a y->x))
        (Issue1918Box% (f a) y->x)))

    (define-instance (Applicative (Issue1918Box :r :r))
      (define (pure a)
        (Issue1918Box% a id))

      (define (lifta2 f (Issue1918Box% a _) (Issue1918Box% b _))
        (Issue1918Box% (f a b) id)))

    (declare issue-1918-project ((:a -> :y) * Issue1918Box :x :y :a -> :x))
    (define (issue-1918-project a->y (Issue1918Box% a y->x))
      (y->x (a->y a)))

    (define issue-1918-value
      (issue-1918-project id (pure \"hi\")))"

   '("issue-1918-value" . "String"))

  (signals coalton-impl/typechecker:tc-error
    (check-coalton-types
     "(repr :transparent)
      (define-type (IssuePtState :s1 :s2 :a)
        (IssuePtSt% (:s1 -> :s2 * :a)))

      (declare issue-run-state
        (:s1 * IssuePtState :s1 :s2 :a -> :s2 * :a))
      (define (issue-run-state st (IssuePtSt% f-state))
        (f-state st))

      (define-instance (Functor (IssuePtState :s1 :s2))
        (define (map f st)
          (IssuePtSt%
            (fn (s)
              (let (values s2 a) = (issue-run-state s st))
              (values s2 (f a))))))

      (define-instance (Applicative (IssuePtState :s1 :s2))
        (define (pure a)
          (IssuePtSt%
            (fn (s)
              (values s a))))

        (define (lifta2 f st-a st-b)
          (IssuePtSt%
            (fn (s1)
              (let (values s2 a) = (issue-run-state s1 st-a))
              (let (values s3 b) = (issue-run-state s2 st-b))
              (values s3 (f a b))))))")))

(deftest test-typeclass-cyclic-superclass-checks ()
  (check-coalton-types
   "(define-class (TestClassA :a)
     (example-method (TestClassA :b => :a -> :b)))"))

(deftest test-the ()
  (check-coalton-types
   "(define (f a b)
      ((the (Integer * Integer -> Boolean) ==) a b))"

   '("f" . "(Integer * Integer -> Boolean)"))

  (check-coalton-types
   "(define x (the U32 (+ 1 2)))"

   '("x" . "U32")))

(deftest test-regression ()
  ;; Fixed in #283
  (check-coalton-types
   "(define (f a)
      (let ((g (fn (x) (Tuple x a))))
        (g 5)))"

   '("f" . "(Num :b => :a -> Tuple :b :a)")))

(deftest test-weak-type-variables ()
  ;; See gh #84
  (signals coalton-impl/typechecker:tc-error
    (check-coalton-types
     "(define f
        (let ((x (coalton/vector:new)))
          (fn (n)
            (coalton/vector:push! n x)
            x)))"))

  ;; Allocating in a function body remains polymorphic because each call
  ;; gets a fresh allocation site.
  (check-coalton-types
   "(define (mk _x)
      (let ((x (coalton/vector:new)))
        (fn (n)
          (coalton/vector:push! n x)
          x)))"

   '("mk" . "(:a -> :b -> Vector :b)")))

(deftest stored-instance-field-value-restriction ()
  ;; One stored value would serve every :b that callers choose.
  (signals tc:tc-error
    (check-coalton-types
     "(define-class (Memo :a) (previous (:a * :b -> Optional :b)))
      (define-instance (Memo Integer)
        (define previous
          (let ((cache (coalton/cell:new None)))
            (fn (_ x) (coalton/cell:swap! cache (Some x))))))"))
  ;; A dictionary built from a context computes such a value at each use,
  ;; including a bare alias that applies a dictionary.
  (check-coalton-types
   "(define-class (Seed :a) (seed :a))
    (define-class (Memo :a) (previous (:a * :b -> Optional :b)))
    (define-instance (Seed :a => Memo :a)
      (define previous
        (let ((cache (coalton/cell:new None)))
          (fn (_ x) (coalton/cell:swap! cache (Some x))))))
    (declare allocate (forall (:a :b) (Seed :a => Tuple :a (coalton/cell:Cell (Optional :b)))))
    (define allocate (Tuple seed (coalton/cell:new None)))
    (define-class (Slots :a) (slot (Tuple :a (coalton/cell:Cell (Optional :b)))))
    (define-instance (Seed :a => Slots :a) (define slot allocate))"))

(deftest test-weak-type-variables-advanced ()
  ;; Relaxed value restriction: expansive expressions can still generalize
  ;; weak variables that occur only covariantly.
  (check-coalton-types
   "(define wrapped-id
      ((fn (x) x) None))"

   '("wrapped-id" . "(Optional :a)"))

  (check-coalton-types
   "(define-type (Cov :a)
      (Cov :a))
    (define cov-app
      ((fn (x) x) (Cov None)))"

   '("cov-app" . "(Cov (Optional :a))"))

  ;; Contravariant weak occurrences are still blocked.
  (signals coalton-impl/typechecker:tc-error
    (check-coalton-types
     "(define-type (Contra :a)
        (Contra (:a -> Unit)))
      (define contra-app
        ((fn (x) x) (Contra (fn (_x) Unit))))"))

  ;; Opaque mutable containers are treated as invariant.
  (signals coalton-impl/typechecker:tc-error
    (check-coalton-types
     "(define boxed-vec
        ((fn (x) x) (coalton/vector:new)))"))

  (signals coalton-impl/typechecker:tc-error
    (check-coalton-types
     "(define boxed-cell
        ((fn (x) x) (coalton/cell:new None)))"))

  (signals coalton-impl/typechecker:tc-error
    (check-coalton-types
     "(define boxed-queue
        ((fn (x) x) (coalton/queue:new)))"))

  ;; User-defined opaque native types default to invariant.
  (signals coalton-impl/typechecker:tc-error
    (check-coalton-types
     "(repr :native cl:t)
      (define-type (Opaque :a))
      (declare opaque-wrap (:a -> Opaque :a))
      (define (opaque-wrap x)
        (lisp (-> (Opaque :a)) (x) x))
      (define opaque-top
        ((fn (x) x) (opaque-wrap None)))"))

  ;; Constructor wrappers are only non-expansive when their arguments are.
  (signals coalton-impl/typechecker:tc-error
    (check-coalton-types
     "(define wrapped-new
        (Some (coalton/vector:new)))"))

  (check-coalton-types
   "(define wrapped-none
      (Some None))"

   '("wrapped-none" . "(Optional (Optional :a))"))

  ;; Capturing a top-level mutable cell in an implicit binding is expansive.
  (signals coalton-impl/typechecker:tc-error
    (check-coalton-types
     "(define stash
        (let ((c (coalton/cell:new None)))
          (fn (x)
            (coalton/cell:write! c (Some x))
            (coalton/cell:read c))))"))

  ;; Explicit type declarations still allow expansive bindings to be monomorphic.
  (check-coalton-types
   "(declare int-vec (Vector Integer))
    (define int-vec (coalton/vector:new))

    (define (push-int n)
      (coalton/vector:push! n int-vec))

    (define peek-int
      (fn ()
        (coalton/vector:index 0 int-vec)))"

   '("push-int" . "(Integer -> UFix)")
   '("peek-int" . "(Void -> Optional Integer)"))

  (check-coalton-types
   "(declare int-queue (coalton/queue:Queue Integer))
    (define int-queue (coalton/queue:new))

    (define (push-int-queue n)
      (coalton/queue:push! n int-queue))

    (define pop-int-queue
      (fn ()
        (coalton/queue:pop! int-queue)))"

   '("push-int-queue" . "(Integer -> Void)")
   '("pop-int-queue" . "(Void -> Optional Integer)"))

  ;; A single inferred queue binding must not be usable at multiple element
  ;; types; Queue remains invariant for relaxed value restriction.
  (signals coalton-impl/typechecker:tc-error
    (check-coalton-types
     "(define shared-queue (coalton/queue:new))

      (define (push-shared-int)
        (coalton/queue:push! 1 shared-queue))

      (define (push-shared-string)
        (coalton/queue:push! \"oops\" shared-queue))"))

  ;; Mutable allocations inside function bodies remain polymorphic per call.
  (check-coalton-types
   "(define (mk-stash _seed)
      (let ((c (coalton/cell:new None)))
        (fn (x)
          (coalton/cell:write! c (Some x))
          (coalton/cell:read c))))"

   '("mk-stash" . "(:a -> :b -> Optional :b)")))

(deftest test-dynamic-variable-types ()
  (check-coalton-types
   "(declare *id* (:a -> :a))
    (define *id* (fn (x) x))

    (define use-id
      (dynamic-bind ((*id* (fn (x) x)))
        (Tuple (*id* 1) (*id* True))))"

   '("use-id" . "(Tuple Integer Boolean)"))

  (signals coalton-impl/typechecker:tc-error
    (check-coalton-types
     "(declare *id* (:a -> :a))
      (define *id* (fn (x) x))

      (define bad-id
        (dynamic-bind ((*id* (the (String -> String) (fn (x) x))))
          (*id* \"hello\")))"))

  (signals coalton-impl/typechecker:tc-error
    (check-coalton-types
     "(declare *id* (:a -> :a))
      (define *id* (fn (x) x))

      (define bad-id
        (dynamic-bind ((*id* ((fn (f) f) (fn (x) x))))
          (Tuple (*id* 1) (*id* True))))")))

(deftest test-dynamic-binding-generalization ()
  ;; Expansive covariant values can remain polymorphic during rebinding too.
  (check-coalton-types
   "(declare *empty* (Optional :a))
    (define *empty* None)
    (define use-empty
      (dynamic-bind ((*empty* (id None)))
        (Tuple (the (Optional Integer) *empty*) (the (Optional String) *empty*))))"
   '("use-empty" . "(Tuple (Optional Integer) (Optional String))"))
  (check-coalton-types
   "(declare *forward* (forall ((:r Values)) ((Void -> :r) -> :r)))
    (define *forward* (fn (f) (f)))
    (define (use-forward)
      (dynamic-bind ((*forward* (fn (f) (f))))
        (*forward* (fn () (values)))
        (*forward* (fn () True))
        (*forward* (fn () (values (the Integer 42) True)))))"
   '("use-forward" . "(Void -> Integer * Boolean)")))

(deftest test-dynamic-binding-builders ()
  ;; The declared collection determines both element types and builder state,
  ;; for value initializers as well as function initializers.
  (check-coalton-types
   "(declare *items* (coalton/seq:Seq Integer))
    (define *items* [1])
    (declare *make-items* (Void -> coalton/seq:Seq Integer))
    (define *make-items* (fn () [1]))
    (define use-items
      (dynamic-bind ((*items* [1 2])) *items*))
    (define use-maker
      (dynamic-bind ((*make-items* (fn () [1 2]))) (*make-items*)))"
   '("use-items" . "(coalton/seq:Seq Integer)")
   '("use-maker" . "(coalton/seq:Seq Integer)")))

(deftest test-function-definition-shorthand ()
  (check-coalton-types
   "(define f (fn () 5))"
   '("f" . "(Num :a => (Void -> :a))")))

(deftest test-short-lambda-shorthand ()
  (check-coalton-types
   "(define short-id ƒx.x)
    (define short-zero ƒ.True)
    (define short-add ƒxy.(+ x y))
    (define short-nested-add ƒx.ƒy.(+ x y))
    (define short-ignore ƒ_x_.x)"
   '("short-id" . "(:a -> :a)")
   '("short-zero" . "(Void -> Boolean)")
   '("short-add" . "(Num :a => :a * :a -> :a)")
   '("short-nested-add" . "(Num :a => :a -> :a -> :a)")
   '("short-ignore" . "(:a * :b * :c -> :b)"))

  (signals coalton-impl/parser:parse-error
    (check-coalton-types
     "(define duplicate-param ƒxx.x)"))

  (signals coalton-impl/parser:parse-error
    (check-coalton-types
     "(define bad-param ƒx1.x)")))

(deftest test-collection-builder-defaults ()
  (check-coalton-types
   "(define seq-default [1 2 3])
    (define assoc-default [1 => 2 3 => 4])"
   '("seq-default" . "(coalton/seq:Seq Integer)")
   '("assoc-default" . "(coalton/seq:Seq (Tuple Integer Integer))")))

(deftest test-consumed-builder-defaults ()
  ;; The collection and builder state can both disappear from the result type.
  ;; Foldable additionally exposes the collection as an applied type, :f :a.
  (check-coalton-types
   "(define (ignore-items _) True)
    (define ignored (ignore-items [True False]))
    (define itemized (fold (fn (n _) (+ n 1)) (the Integer 0) [True False]))
    (define association
      (fold (fn (n _) (+ n 1)) (the Integer 0) [True => False]))
    (define (comprehension)
      (fold (fn (n _) (+ n 1)) (the Integer 0)
        [x :for x :in (coalton/iterator:once True)]))
    (declare association-comprehension (Void -> Integer))
    (define (association-comprehension)
      (fold (fn (n _) (+ n 1)) 0
        [x => x :for x :in (coalton/iterator:once True)]))"
   '("ignored" . "Boolean")
   '("itemized" . "Integer")
   '("association" . "Integer")
   '("comprehension" . "(Void -> Integer)")
   '("association-comprehension" . "(Void -> Integer)")))

(deftest test-consumed-builder-element-constraints ()
  ;; Defaulting the representation must happen before generalization or
  ;; numeric defaulting, without defaulting the element early. Seq, the default
  ;; representation, does not constrain its elements, so they keep only the
  ;; constraints of their uses.
  (check-coalton-types
   "(define (count-items x)
      (fold (fn (n _) (+ n 1)) (the Integer 0) [x x]))
    (define (sum-items) (fold + 0 [1 2]))
    (define numeric-count (fold (fn (n _) (+ n 1)) (the Integer 0) [1 2]))
    (define (float-sum)
      (let ((sum (fold + 0 [1 2]))) (+ sum 0.5)))"
   '("count-items" . "(:a -> Integer)")
   '("sum-items" . "(Num :a => Void -> :a)")
   '("numeric-count" . "Integer")
   '("float-sum" . "(Void -> F32)")))

(deftest test-builder-defaults-respect-declarations ()
  (check-coalton-types
   "(declare make-items (FromItemizedCollection :c Boolean :b => Void -> :c))
    (define (make-items) [True False])
    (declare count-items (:a -> Integer))
    (define (count-items x) (fold (fn (n _) (+ n 1)) 0 [x x]))
    (declare same-container
      (forall (:f :a :b) (FromItemizedCollection (:f :a) :a :b => :f :a -> :f :a)))
    (define (same-container _xs)
      (let ((items (the (:f :a) []))) items))
    (define vector-items (the (coalton/vector:Vector Boolean) (make-items)))"
   '("make-items" . "(FromItemizedCollection :c Boolean :b => Void -> :c)")
   '("count-items" . "(:a -> Integer)")
   '("same-container" . "(FromItemizedCollection (:f :a) :a :b => :f :a -> :f :a)")
   '("vector-items" . "(coalton/vector:Vector Boolean)")))

(deftest test-builder-defaults-preserve-declared-types ()
  ;; Defaulting [y] to a Seq of the fold's elements makes :b Integer. Without a
  ;; declaration, that is the inferred type; a declaration may not hide it.
  (check-coalton-types
   "(define (narrow y) (fold (fn (acc z) (+ acc z)) (the Integer 0) [y]))"
   '("narrow" . "(Integer -> Integer)"))
  (dolist (program
            '("(declare narrow (:b -> Integer))
               (define (narrow y) (fold (fn (acc z) (+ acc z)) (the Integer 0) [y]))"
              "(declare narrow (forall (:b) (:b -> Integer)))
               (define (narrow y) (fold (fn (acc z) (+ acc z)) (the Integer 0) [y]))"
              "(define (outer)
                 (let ((declare narrow (:b -> Integer))
                       (narrow (fn (y) (fold (fn (acc z) (+ acc z)) (the Integer 0) [y]))))
                   (narrow \"hello\")))"
              "(define-class (Narrow :t)
                 (narrow (:t * :b -> Integer)))
               (define-instance (Narrow Unit)
                 (define (narrow _ y) (fold (fn (acc z) (+ acc z)) (the Integer 0) [y])))"))
    (signals tc:tc-error (check-coalton-types program))))

(deftest test-builder-defaults-with-constrained-elements ()
  ;; A declared binding defaults the builder even when the body constrains the
  ;; elements. Defaulting may rename a declared variable, as in sum-items, but
  ;; it may not identify two of them, and omitted constraints are reported.
  (check-coalton-types
   "(declare total (Num :a => :a * :a -> :a))
    (define (total x y) (fold + x [y]))
    (declare comprehension-total (Num :a => :a * :a -> :a))
    (define (comprehension-total x y)
      (fold + x [z :for z :in (coalton/iterator:once y)]))
    (declare all-same? (Eq :a => :a -> Boolean))
    (define (all-same? x) (fold (fn (acc y) (and acc (== x y))) True [x x]))
    (declare sum-items (Num :a => Void -> :a))
    (define (sum-items) (fold + 0 [1 2]))"
   '("total" . "(Num :a => :a * :a -> :a)")
   '("comprehension-total" . "(Num :a => :a * :a -> :a)")
   '("all-same?" . "(Eq :a => :a -> Boolean)")
   '("sum-items" . "(Num :a => Void -> :a)"))
  (dolist (program
            '("(declare total (:a * :a -> :a))
               (define (total x y) (fold + x [y]))"
              "(declare pick (:a * :b -> :a))
               (define (pick x y) (fold (fn (_acc z) z) x [y]))"
              "(define-class (Pick :t)
                 (pick (:t * :a * :b -> :a)))
               (define-instance (Pick Unit)
                 (define (pick _ x y) (fold (fn (_acc z) z) x [y])))"))
    (signals tc:tc-error (check-coalton-types program))))

(deftest test-builder-defaults-in-standalone-expressions ()
  (let ((*package* (find-package "COALTON-USER"))
        (entry:*global-environment* entry:*global-environment*))
    (dolist (text '("(fold + 0 [1 2 3])"
                    "(fold + 0 [x :for x :in (coalton/iterator:up-to 4)])"
                    "(fold (fn (n (Tuple k v)) (+ n (+ k v))) 0 [1 => 2 2 => 1])"
                    "(fold (fn (n (Tuple k v)) (+ n (+ k v))) 0
                       [x => x :for x :in (coalton/iterator:up-to 3)])"))
      (let ((source (source:make-source-string text)))
        (with-open-stream (stream (source:source-stream source))
          (is (= 6 (eval (entry:expression-entry-point
                         (parser:with-reader-context stream
                           (parser:read-expression stream source)))))))))))

(deftest test-consumed-dynamic-builder-defaults ()
  (check-coalton-types
   "(declare *count* Integer)
    (define *count* 0)
    (declare *count-items* (Void -> Integer))
    (define *count-items* (fn () 0))
    (define use-count
      (dynamic-bind ((*count* (fold (fn (n _) (+ n 1)) 0 [True False])))
        *count*))
    (define use-count-items
      (dynamic-bind ((*count-items* (fn () (fold (fn (n _) (+ n 1)) 0 [True False]))))
        (*count-items*)))"
   '("use-count" . "Integer")
   '("use-count-items" . "Integer")))

(deftest test-empty-association-builder ()
  (check-coalton-types
   "(define empty-assoc
      (the (coalton/seq:Seq (Tuple Integer Integer))
           [=>]))"
   '("empty-assoc" . "(coalton/seq:Seq (Tuple Integer Integer))")))

(deftest test-explicit-builder-instances ()
  (check-coalton-types
   "(define vector-builder
      (the (coalton/vector:Vector Integer) [1 2 3]))
    (define lisparray-builder
      (the (coalton/lisparray:LispArray Integer) [1 2 3]))
    (define lisparray-comprehension-builder
      (the (coalton/lisparray:LispArray Integer)
           [x :for x :in (coalton/iterator:up-to 3)]))
    (define seq-below-builder
      (the (coalton/seq:Seq F32)
           [x :for x :below 3.0]))
    (define queue-builder
      (the (coalton/queue:Queue Integer) [1 2 3]))
    (define ordmap-builder
      (the (coalton/ordmap:OrdMap Integer Integer)
           [1 => 2 3 => 4]))
    (define hashtable-builder
      (the (coalton/hashtable:Hashtable Integer Integer)
           [1 => 2 3 => 4]))"
   '("vector-builder" . "(coalton/vector:Vector Integer)")
   '("lisparray-builder" . "(coalton/lisparray:LispArray Integer)")
   '("lisparray-comprehension-builder" . "(coalton/lisparray:LispArray Integer)")
   '("seq-below-builder" . "(coalton/seq:Seq F32)")
   '("queue-builder" . "(coalton/queue:Queue Integer)")
   '("ordmap-builder" . "(coalton/ordmap:OrdMap Integer Integer)")
   '("hashtable-builder" . "(coalton/hashtable:Hashtable Integer Integer)")))

(deftest test-collection-builder-function-defaults ()
  (check-coalton-types
   "(define (mk-seq-default)
      [True False])
    (define (mk-assoc-default)
      [True => False False => True])
   (define (mk-seq-comprehension-default)
      [x :for x :in (coalton/iterator:once True)])
    (define (mk-seq-comprehension-underscore)
      [False :for _ :in (coalton/iterator:once True)])
    (define (mk-seq-below-default)
      [x :for x :below 3])
    (define (mk-assoc-comprehension-default)
      [x => x :for x :in (coalton/iterator:once True)])
    (define (mk-assoc-comprehension-underscore)
      [False => True :for _ :in (coalton/iterator:once True)])
    (define (mk-assoc-below-default)
      [x => x :for x :below 3])"
   '("mk-seq-default" . "(Void -> coalton/seq:Seq Boolean)")
   '("mk-assoc-default" . "(Void -> coalton/seq:Seq (Tuple Boolean Boolean))")
   '("mk-seq-comprehension-default" . "(Void -> coalton/seq:Seq Boolean)")
   '("mk-seq-comprehension-underscore" . "(Void -> coalton/seq:Seq Boolean)")
   '("mk-seq-below-default" . "((Num :num) (Ord :num) => (Void -> coalton/seq:Seq :num))")
   '("mk-assoc-comprehension-default" . "(Void -> coalton/seq:Seq (Tuple Boolean Boolean))")
   '("mk-assoc-comprehension-underscore" . "(Void -> coalton/seq:Seq (Tuple Boolean Boolean))")
   '("mk-assoc-below-default" . "((Num :num) (Ord :num) => (Void -> coalton/seq:Seq (Tuple :num :num)))")))

(deftest test-function-implicit-progn ()
  (check-coalton-types
   "(define (f a)
      (let _a = (+ a 1))
      a)"

   '("f" . "(Num :a => :a -> :a)")))

(deftest test-returns ()
  (check-coalton-types
   "(define (f a)
      (return \"hello\")
      a)"

   '("f" . "(String -> String)")))

(deftest test-defaulting ()
  ;; See gh #505
  (check-coalton-types
   "(declare a (Num :a => :a -> :a))
    (define (a x)
      (let ((y 2))
        (+ x y)))"

   '("a" . "(Num :a => :a -> :a)"))

  ;; See gh #505
  (check-coalton-types
   "(declare f (:a -> :a))
    (define (f x)
      2
      x)"

   '("f" . "(:a -> :a)"))

  ;; Check that bindings aren't defaulted too early
  (check-coalton-types
   "(define (f _x)
      (let ((y 1))
        (+ 0.5 y)))"

   '("f" . "(:a -> F32)"))

  ;; Check that superclasses of Num are defaulted
  (check-coalton-types
   "(define x (even? 2))"

   '("x" . "Boolean")))

(deftest test-nameless-overapplication ()
  ;; See gh #1208
  (check-coalton-types
   "(define f (fn (x) (fn (y) (+ x y))))"

   '("f" . "(Num :a => :a -> :a -> :a)")))

(deftest test-rank-n-types ()
  ;; Rank-2 polymorphic function arguments with and without constraints
  (check-coalton-types
   "(derive Eq)
    (define-type (Dual :a) (Dual :a :a))
    (define (primal-part (Dual x _)) x)
    (define (dual-part (Dual _ dx)) dx)
    (define-instance (Num :a => Num (Dual :a))
      (define (+ (Dual a da) (Dual b db)) (Dual (+ a b) (+ da db)))
      (define (- (Dual a da) (Dual b db)) (Dual (- a b) (- da db)))
      (define (* (Dual a da) (Dual b db)) (Dual (* a b) (+ (* a db) (* da b))))
      (define (fromInt n) (Dual (fromInt n) (fromInt 0))))

    (declare differentiate ((forall (:a) (Num :a => (:a -> :a))) -> (F32 -> F32)))
    (define (differentiate f)
      (fn (x)
        (dual-part (f (Dual x 1)))))

    (declare val-and-deriv ((forall (:a) (Num :a => (:a -> :a))) -> (F32 -> Tuple F32 F32)))
    (define (val-and-deriv f)
      (fn (x)
        (Tuple (f x) (dual-part (f (Dual x 1))))))

    (declare square (Num :a => (:a -> :a)))
    (define (square x) (* x x))

    (define d-square-var (differentiate square))
    (define d-square-fn (differentiate (fn (x) (+ (* x x) (* 2 x)))))
    (define vd-square (val-and-deriv square))"

   '("differentiate" . "((forall (:a) (Num :a => (:a -> :a))) -> (F32 -> F32))")
   '("val-and-deriv" . "((forall (:a) (Num :a => (:a -> :a))) -> (F32 -> Tuple F32 F32))")
   '("d-square-var" . "(F32 -> F32)")
   '("d-square-fn" . "(F32 -> F32)")
   '("vd-square" . "(F32 -> Tuple F32 F32)"))

  ;; Rank-2 and Rank-3 types, ADT/struct fields, natural transformations, and type aliases
  (check-coalton-types
   "(define-type-alias PolyId (forall (:a) (:a -> :a)))
    (define-type-alias PolyNumFn (forall (:a) (Num :a => (:a -> :a))))

    (declare apply-both (PolyId * :x * :y -> Tuple :x :y))
    (define (apply-both f x y)
      (Tuple (f x) (f y)))

    (declare rank3 (((PolyId -> Tuple Integer String) -> Tuple Integer String)))
    (define (rank3 k)
      (k (fn (x) x)))

    (define-type PolyBox
      (PolyBox PolyId))

    (define-struct PolyStruct
      (poly-fn PolyId))

    (declare use-box (PolyBox -> Tuple Integer String))
    (define (use-box (PolyBox f))
      (Tuple (f 1) (f \"a\")))

    (declare use-struct (PolyStruct -> Tuple Integer String))
    (define (use-struct s)
      (Tuple ((.poly-fn s) 1) ((.poly-fn s) \"a\")))

    (declare make-scaler (Integer -> PolyNumFn))
    (define (make-scaler k)
      (fn (x) (* (fromInt k) x)))

    (declare apply-nat
      (forall (:f :g)
        ((forall (:a) ((:f :a) -> (:g :a)))
         * (:f Integer)
         * (:f String)
         -> Tuple (:g Integer) (:g String))))
    (define (apply-nat nat fi fs)
      (Tuple (nat fi) (nat fs)))"

   '("apply-both" . "((forall (:a) (:a -> :a)) * :x * :y -> Tuple :x :y)")
   '("rank3" . "((((forall (:a) (:a -> :a)) -> Tuple Integer String) -> Tuple Integer String))")
   '("use-box" . "(PolyBox -> Tuple Integer String)")
   '("use-struct" . "(PolyStruct -> Tuple Integer String)")
   '("make-scaler" . "(Integer -> (forall (:a) (Num :a => (:a -> :a))))"))

  ;; Skolem escape (runST phantom type token cannot escape)
  (signals tc:tc-error
    (check-coalton-types
     "(define-type (ST :s :a) (ST :a))
      (define-type (STRef :s :a) (STRef :a))
      (declare new-st-ref (:a -> (ST :s (STRef :s :a))))
      (define (new-st-ref x) (ST (STRef x)))
      (declare run-st ((forall (:s) (ST :s :a)) -> :a))
      (define (run-st (ST x)) x)
      (define leaked (run-st (new-st-ref (the Integer 42))))"))

  ;; Skolem cannot unify with a concrete type inside a Rank-2 argument
  (signals tc:tc-error
    (check-coalton-types
     "(declare run-id ((forall (:a) (:a -> :a)) -> Integer))
      (define (run-id f) (f 1))
      (define bad (run-id (fn (x) (+ x (the Integer 1)))))"))

  ;; Missing predicate on Rank-2 argument is rejected
  (signals tc:tc-error
    (check-coalton-types
     "(declare run-id ((forall (:a) (:a -> :a)) -> Integer))
      (define (run-id f) (f 1))
      (define bad (run-id (fn (x) (+ x x))))"))

  ;; Impredicative type constructor arguments are rejected
  (signals tc:tc-error
    (check-coalton-types
     "(declare bad (List (forall (:a) (:a -> :a))))
      (define bad Nil)"))

  ;; Nested qualified types without an explicit forall are rejected
  (signals parser:parse-error
    (check-coalton-types
     "(declare bad ((Num :a => (:a -> :a)) -> Integer))
      (define (bad _f) 1)"))

  ;; Nested forall binder scopes remain distinct during ty= and unification
  (signals tc:tc-error
    (check-coalton-types
     "(declare use ((forall (:a) ((forall (:b) (:b -> :b)) -> :a)) -> Integer))
      (define (use f) (+ 1 (f (fn (x) x))))
      (declare apply-k2 (((forall (:a) ((forall (:b) (:b -> :a)) -> :a)) -> Integer) -> Integer))
      (define (apply-k2 k) (k (fn (g) (g Unit))))
      (define (bad2 _) (apply-k2 use))"))

  ;; Relaxed value restriction applies to unconstrained forall expressions
  (signals tc:tc-error
    (check-coalton-types
     "(declare exploit ((forall (:a) (coalton/cell:Cell (:a -> :a))) -> String))
      (define (exploit r)
        (let _ = (coalton/cell:write! r (the (Integer -> Integer) (fn (n) (+ n 1)))))
        ((coalton/cell:read r) \"oops\"))
      (define bad (exploit (coalton/cell:new (fn (x) x))))"))

  ;; Impredicative type constructor arguments via type aliases are rejected
  (signals tc:tc-error
    (check-coalton-types
     "(define-type-alias PolyId (forall (:a) (:a -> :a)))
      (define-type Bad (Bad (List PolyId)))"))

  ;; Match and if branches propagate expected higher-rank types
  (check-coalton-types
   "(declare match-rank2 (Boolean -> ((forall (:a) (:a -> :a)) -> Tuple Integer String)))
    (define (match-rank2 flag)
      (match flag
        ((True) (fn (f) (Tuple (f 1) (f \"true\"))))
        ((False) (fn (f) (Tuple (f 2) (f \"false\"))))))"
   '("match-rank2" . "(Boolean -> ((forall (:a) (:a -> :a)) -> Tuple Integer String))")))



(deftest test-value-restriction-defaulted-builders ()
  ;; Defaulting [] to a Seq substitutes a weak variable with a composite type;
  ;; the variables of that type remain weak.
  (signals tc:tc-error
    (check-coalton-types
     "(define bad-cell (coalton/cell:new []))"))
  (check-coalton-types
   "(define (cell-items)
      (let ((c (coalton/cell:new [])))
        (coalton/cell:write! c (the (coalton/seq:Seq Integer) [1]))
        (coalton/cell:read c)))"
   '("cell-items" . "(Void -> coalton/seq:Seq Integer)"))
  (signals tc:tc-error
    (check-coalton-types
     "(define (mixed-cell)
        (let ((c (coalton/cell:new [])))
          (coalton/cell:write! c (the (coalton/seq:Seq Integer) [1]))
          (coalton/cell:write! c (the (coalton/seq:Seq String) [\"x\"]))
          Unit))")))

(deftest test-builders-with-binders ()
  ;; Builder elements are inferred once, so elements that bind variables do
  ;; not rebind them when the desugared builder is checked.
  (check-coalton-types
   "(define fns (the (List (Integer -> Integer)) [(fn (x) x) (fn (y) (+ y 1))]))
    (define lets (the (List Integer) [(let ((x 1)) x)]))
    (define (matches y) (the (List Integer) [(match y ((Some x) x) ((None) 0))]))
    (define nested (the (List (List Integer)) [[x :for x :in (make-list 1 2)]]))
    (define deep (the (List (List (List Integer))) [[[(let ((x 1)) x)]]]))
    (define assocs
      (the (List (Tuple Integer (Integer -> Integer)))
           [(let ((k 1)) k) => (fn (x) x)]))"
   '("fns" . "(List (Integer -> Integer))")
   '("lets" . "(List Integer)")
   '("matches" . "(Optional Integer -> List Integer)")
   '("nested" . "(List (List Integer))")
   '("deep" . "(List (List (List Integer)))")
   '("assocs" . "(List (Tuple Integer (Integer -> Integer)))")))

(deftest test-keyword-extension-across-call-sites ()
  ;; Each call site may extend the parameter's keywords; all extensions must
  ;; reach the parameter's type and every call's operator without conflating
  ;; independent function parameters that temporarily share the same shape.
  (check-coalton-types
   "(define (apply-both f)
      (Tuple (f 1 :x 2) (f 1 :y \"hi\")))
   (define (apply-three f)
     (Tuple3 (f 1 :x 2) (f 1 :y 3) (f 1 :z 4)))
    (define (k a &key (x 0) (y \"\"))
      (+ a (+ x (coalton/string:length y))))
   (define (k3 a &key (x 0) (y 0) (z 0))
     (+ a (+ x (+ y z))))
    (define both (apply-both k))
   (define three-result (apply-three k3))
    (define (apply-two f x0)
      (Tuple (f x0 :x 2) (f \"s\" :y 3)))
    (define (multi-kw f)
      (Tuple (f 1 :x 2) (f 1 :y \"s\" :z \"t\")))
    (declare use-xy ((Integer &key (:x Integer) (:y Integer) -> Integer) -> Integer))
    (define (use-xy g)
      (g 1 :y 5))
    (define (via-coercion f)
      (Tuple (f 1 :x 2) (use-xy f)))
    (define (apply-fg f g)
      (Tuple3 (the Boolean (f True :x True))
              (the Boolean (g True :x True))
              (the Boolean (f True :y \"hi\"))))
    (define (only-x a &key (x False))
      (and a x))
    (define (both-xy a &key (x False) (y \"\"))
      (and a (or x (== y \"hi\"))))
    (define fg-result (apply-fg both-xy only-x))
    (define (app f) (f 1 :x 2))
    (define (app-mono f) (the Integer (f (the Integer 1) :x (the Integer 2))))
    (define (use-two-instantiations p q)
      (app p)
      (app q)
      (Tuple (p 1 :y \"s\") (q 1 :y 5)))
    (define (use-mono-instantiations p q)
      (app-mono p)
      (app-mono q)
      (Tuple (p 1 :y \"s\") (q 1 :y 5)))
    (define (pick-and-extend c f g)
      (f 1 :x 1)
      (g 1 :x 1)
      ((if c f g) 1 :y 2))
    (define (captured-open-extend g)
      (g 1 :x 1)
      (let ((p (fn (u) (Tuple u g))))
        (match (p 0)
          ((Tuple _ h)
           (h 1 :y 2)
           (g 1 :x 3)))))
    (define (captured-open-unify g)
      (g 1 :x 1)
      (let ((p (fn (u) (Tuple u g))))
        (let ((g2 (match (p 0) ((Tuple _ h) h))))
          (g 1 :y 2)
          ((if True g g2) 1 :x 3))))"
   '("both" . "(Tuple UFix UFix)")
   '("fg-result" . "(Tuple3 Boolean Boolean Boolean)"))
  (dolist (program
            '("(define (apply-two f x0)
                 (Tuple (f x0 :x 2) (f \"s\" :y 3)))
               (define (only-x s &key (x 0))
                 (+ x (coalton/string:length s)))
               (define bad (apply-two only-x \"a\"))"
              "(define (multi-kw f)
                 (Tuple (f 1 :x 2) (f 1 :y \"s\" :z \"t\")))
               (define (missing-z a &key (x 0) (y \"\"))
                 (+ a (+ x (coalton/string:length y))))
               (define bad (multi-kw missing-z))"
              "(declare use-xy ((Integer &key (:x Integer) (:y Integer) -> Integer) -> Integer))
               (define (use-xy g) (g 1 :y 5))
               (define (via-coercion f) (Tuple (f 1 :x 2) (use-xy f)))
               (define (only-x a &key (x 0)) (+ a x))
               (define bad (via-coercion only-x))"
              "(define (pick-and-extend c f g)
                 (f 1 :x 1)
                 (g 1 :x 1)
                 ((if c f g) 1 :y 2))
               (define (both-xy a &key (x 0) (y 0)) (+ a (+ x y)))
               (define (only-x a &key (x 0)) (+ a x))
               (define bad (pick-and-extend True both-xy only-x))"
              "(define (apply-three f)
                 (Tuple3 (f 1 :x 2) (f 1 :y 3) (f 1 :z 4)))
               (define (only-xy a &key (x 0) (y 0))
                 (+ a (+ x y)))
               (define bad (apply-three only-xy))"
              "(define (captured-open-extend g)
                 (g 1 :x 1)
                 (let ((p (fn (u) (Tuple u g))))
                   (match (p 0)
                     ((Tuple _ h)
                      (h 1 :y 2)
                      (g 1 :x 3)))))
               (define (only-x a &key (x 0))
                 (+ a x))
               (define bad (captured-open-extend only-x))"))
    (signals tc:tc-error (check-coalton-types program)))
  (let ((*package* (make-package (symbol-name (gensym "TYPE-OF-ACCESSOR-FUNDEP-"))
                                 :use '("COALTON" "COALTON-PRELUDE")))
        (saved-env entry:*global-environment*))
    (unwind-protect
         (let ((source (source:make-source-string
                        "(define-struct P (field Integer))
                         (define-class (C :a :b (:a -> :b)) (c (:a -> :b)))
                         (define-instance (C Integer String) (define (c _) \"ok\"))")))
           (with-open-stream (stream (source:source-stream source))
             (setf entry:*global-environment*
                   (nth-value 1
                              (entry:entry-point
                               (parser:with-reader-context stream
                                 (parser:read-program stream source))))))
           (let ((expr-source (source:make-source-string "(type-of (c (.field (P 1))))")))
             (with-open-stream (stream (source:source-stream expr-source))
               (is (tc:ty-scheme=
                    (tc:to-scheme tc:*string-type*)
                    (eval (entry:expression-entry-point
                           (parser:with-reader-context stream
                             (parser:read-expression stream expr-source)))))))))
      (setf entry:*global-environment* saved-env)
      (delete-package *package*))))

(deftest test-return-in-keyword-default ()
  (check-coalton-types
   "(define (early &key (x (return 1))) x)
    (define (early-or-body &key (x (return 1))) (return 2) x)"
   '("early" . "(Num :a => &key (:x :a) -> :a)")
   '("early-or-body" . "(Num :a => &key (:x :a) -> :a)"))
  (dolist (program '("(define (bad &key (x (return \"bad\"))) 1)"
                     "(define (bad &key (x (return \"bad\"))) True)"))
    (signals tc:tc-error (check-coalton-types program))))

(deftest test-do-with-function-monad ()
  (check-coalton-types
   "(define (reader-sum r0)
      ((do (x <- (fn (r) (+ r 1)))
           (fn (r) r)
           (y <- (fn (r) (* r 2)))
           (pure (+ x y)))
       r0))"
   '("reader-sum" . "(Num :a => :a -> :a)"))
  (let ((*package* (find-package "COALTON-USER"))
        (entry:*global-environment* entry:*global-environment*)
        (source (source:make-source-string
                 "((do (x <- (fn (r) (+ r 1)))
                       (fn (r) r)
                       (y <- (fn (r) (* r 2)))
                       (pure (+ x y)))
                   (the Integer 5))")))
    (with-open-stream (stream (source:source-stream source))
      (is (= 16 (eval (entry:expression-entry-point
                       (parser:with-reader-context stream
                         (parser:read-expression stream source)))))))))

(deftest test-accessor-type-mismatch ()
  (dolist (program '("(define-struct P (field Integer))
                      (define bad (the Integer .field))"
                     "(define-struct P (field Integer))
                      (declare bad Integer)
                      (define bad .field)"))
    (signals tc:tc-error (check-coalton-types program))))

(deftest test-type-equality-and-arrow-normalization ()
  ;; Predicate and qualified type equality must respect list lengths.
  (let* ((ty tc:*integer-type*)
         (pred (tc:make-ty-predicate :class 'coalton/classes:Num :types (list ty))))
    (is (not (tc:type-predicate=
              pred
              (tc:make-ty-predicate :class 'coalton/classes:Num :types nil))))
    (is (not (tc:qualified-ty= (tc:qualify nil ty) (tc:qualify (list pred) ty))))
    (is (not (tc:qualified-ty= (tc:qualify (list pred) ty) (tc:qualify nil ty))))
    (is (tc:qualified-ty= (tc:qualify (list pred) ty) (tc:qualify (list pred) ty))))

  ;; Aliased and unaliased occurrences of a tyvar are the same variable.
  (let* ((v (tc:make-variable))
         (aliased (tc:push-type-alias v tc:*integer-type*)))
    (is (= 1 (length (tc:type-variables (tc:make-function-type aliased v)))))
    (is (= 1 (length (tc:type-variables
                      (tc:make-result-ty :output-types (list aliased v)))))))

  ;; Fully applied Arrow types normalize their output types.
  (let* ((void (tc:make-result-ty :output-types nil))
         (target (tc:make-function-type tc:*integer-type* void))
         (arrow (tc:apply-type-argument-list tc:*arrow-type*
                                             (list tc:*integer-type* void)))
         (a (tc:make-variable :allow-result-p t))
         (substituted (tc:apply-substitution
                       (list (tc:make-substitution :from a :to void))
                       (tc:make-tapp :from (tc:make-tapp :from tc:*arrow-type*
                                                         :to tc:*integer-type*)
                                     :to a))))
    (dolist (ty (list arrow substituted))
      (is (null (tc:function-ty-output-types ty)))
      (is (tc:ty= ty target))
      (is (null (tc:unify nil ty target))))))
