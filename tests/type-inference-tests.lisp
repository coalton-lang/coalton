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
    (is (codegen-test-eval "(== (noinline (by-crossed-views KeysMatch Green 0 0)) (Tuple 31 37))"))
    (is (codegen-test-eval "(== (noinline (by-reader Green)) (Tuple 31 37))"))))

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
        (define (check-hidden _ s) ( into (coalton/string:length s))))")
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
  ;; Reject missing producer constraints, sibling arm leaks, and cross-package comparisons.
  (dolist (invalid
            '("(define-type SomeEqPair (declare PackEqPair (Eq :a => :a * :a -> SomeEqPair)))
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
                 (match g ((MkG a) (ignore-val (loop-fn (WrapBox a))))))"))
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
