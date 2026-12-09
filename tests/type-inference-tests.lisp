;;;; type-inference-tests.lisp

(in-package #:coalton-tests)

(defun reflected-scheme (type &optional (env entry:*global-environment*))
  "Parse TYPE as a type scheme in ENV. Context checks are skipped because a
reflected scheme may constrain a type that occurs only in its predicates."
  (let ((qual (tc:parse-qualified-type-info (parse-form type #'parser:parse-qualified-type) env nil nil)))
    (tc:quantify (tc:type-variables qual) qual)))

(defun is-scheme (expected got &key (env entry:*global-environment*))
  "Check that GOT has the type scheme EXPECTED. A string EXPECTED is parsed in
ENV. A string GOT is evaluated as Coalton code, and a symbol GOT names a value."
  (let ((expected (if (stringp expected) (reflected-scheme expected env) expected))
        (scheme (etypecase got
                  (string (codegen-test-eval got))
                  (symbol (tc:lookup-value-type entry:*global-environment* got))
                  (tc:ty-scheme got))))
    (is (tc:ty-scheme= expected scheme) "~A has scheme ~A, expected ~A" got scheme expected)))

(defun check-evaluations (cases)
  "Check that the Coalton code in each (EXPECTED CODE) case evaluates to EXPECTED."
  (loop :for (expected code) :in cases
        :for value := (codegen-test-eval code)
        :do (is (equal expected value) "~A evaluated to ~S, expected ~S" code value expected)))

(defmacro is-tc-error ((message &optional note) &body body)
  "Check that BODY signals a type error with MESSAGE, unless MESSAGE is NIL, and
that its first note mentions NOTE. Return the condition."
  (let ((condition (gensym "CONDITION")))
    `(let ((,condition (handler-case (progn ,@body nil) (tc:tc-error (c) c))))
       (is ,condition "Expected a type error~@[: ~A~]" ,message)
       (when ,condition
         ,@(when message `((is (string= ,message (source:message ,condition)))))
         ,@(when note `((is (search ,note (source:message (first (source:notes ,condition))))))))
       ,condition)))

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
                 '(coalton/classes:HasAdd coalton/classes:Eq coalton/classes:Ring
                   coalton/classes:Ring coalton/classes:Ord)))
      (destructuring-bind (add comparison less-than)
          (coalton-impl/typechecker/expression:node-values-nodes node)
        (flet ((classes (node)
                 (mapcar #'tc:ty-predicate-class
                         (tc:qualified-ty-predicates
                          (coalton-impl/typechecker/expression:node-type node)))))
          (is (equal (classes add) '(coalton/classes:HasAdd)))
          (is (equal (classes (coalton-impl/typechecker/expression:node-application-rator comparison))
                     '(coalton/classes:Eq)))
          (is (equal (classes less-than) '(coalton/classes:Ord))))))))

(deftest test-toplevel-binding-substitutions-stay-local ()
  (with-codegen-test-environment
    (let ((source
            (source:make-source-string
             "(define (left x) (right x))
              (define (right x) (if True x (left x)))
              (define answer (left (the Integer 42)))
              (declare label String)
              (define label (right \"ready\"))")))
      (with-open-stream (stream (source:source-stream source))
        (let* ((program (parser:rename-variables
                         (parser:with-reader-context stream
                           (parser:read-program stream source))))
               (declares (make-hash-table :test #'eq))
               (env (coalton-impl/typechecker/tc-env:make-tc-env
                     :env entry:*global-environment*)))
          (dolist (declaration (parser:program-declares program))
            (setf (gethash (parser:identifier-src-name
                           (parser:toplevel-declare-name declaration))
                          declares)
                  (parser:toplevel-declare-type declaration)))
          (multiple-value-bind (preds accessors bindings subs)
              (coalton-impl/typechecker/define::infer-bindings-type
               (tc:resolve-control-flow (parser:program-defines program))
               declares nil env)
            (is (null preds))
            (is (null accessors))
            (is (null subs) "Completed top-level SCCs must not retain local substitutions")
            (dolist (expected (list (cons "ANSWER" tc:*integer-type*)
                                    (cons "LABEL" tc:*string-type*)))
              (let ((binding
                      (find (intern (car expected)) bindings
                            :key (lambda (binding)
                                   (tc:node-variable-name (tc:toplevel-define-name binding))))))
                (is (tc:ty= (cdr expected) (tc:qualified-ty-type (tc:binding-type binding))))
                (is (tc:ty= (cdr expected)
                            (tc:qualified-ty-type
                             (tc:node-type (tc:binding-last-node binding)))))))))))))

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
   '("one?" . "((Ring :a) (Eq :a) => :a -> Boolean)")
   '("nested-one?" . "((Ring :a) (Eq :a) => Optional :a -> Boolean)"))
  (signals tc:tc-error
    (check-coalton-types
     "(declare one? (Ring :a => :a -> Boolean))
      (define (one? x) (match x (1 True) (_ False)))"))
  (signals tc:tc-error
    (check-coalton-types
     "(declare one? (String -> Boolean))
      (define (one? x) (match x (1 True) (_ False)))")))

(deftest computable-real-comparison-constraints ()
  (let ((setup "(declare needs-num (Num :a => :a -> :a))
                (define (needs-num n) n)
                (define x (the coalton/computable-reals:CReal (+ 2 (into 1/3))))"))
    (check-coalton-types
     (concatenate 'string setup
                  "(define decision (coalton/computable-reals:compare-at 8 x (* x x)))
                   (define z (* (complex x x) (complex x x)))")
     '("decision" . "(Optional Ordering)")
     '("z" . "(Complex coalton/computable-reals:CReal)"))
    (dolist (expression '("(== x x)" "(<=> x x)" "(match x (1 True) (_ False))"
                          "(needs-num x)" "(hash x)" "(floor x)"
                          "(== (complex x x) (complex x x))"
                          "(coalton/math:phase (complex x x))"))
      (signals tc:tc-error
        (check-coalton-types (format nil "~A (define invalid ~A)" setup expression))))))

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

(defparameter *optional-branch-wrappers*
  '("(match b ((True) ~A) ((False) None))"
    "(cond (b ~A) (True None))"
    "(if b ~A None)"
    "(catch ~A (_ None))"
    "(catch None (_ ~A))"
    "(handle ~A (_ None))"
    "(handle None (_ ~A))"
    "(protect ~A (values))"
    "(resumable ~A ((Again) None))"
    "(resumable None ((Again) ~A))")
  "Forms that return the expression in ~A from one branch and None from another.")

(defparameter *two-branch-wrappers*
  '("(match b ((True) ~A) ((False) ~A))"
    "(cond (b ~A) (True ~A))"
    "(if b ~A ~A)"
    "(catch ~A (_ ~A))"
    "(protect ~A ~A)")
  "Forms that can return either of two expressions.")

(deftest test-branch-results-use-enclosing-expectation ()
  (dolist (wrapper *optional-branch-wrappers*)
    (check-coalton-types
     (format nil
             "(define-type (Same :a :b) (declare Refl (Same :x :x)))
              (define-resumption (Again))
              (declare pass (Boolean * Same :a :b -> Optional (Same :a :b)))
              (define (pass b w) ~A)"
             (format nil wrapper "(match w ((Refl) (Some Refl)))"))
     '("pass" . "(Boolean * Same :a :b -> Optional (Same :a :b))"))))

(deftest test-branch-results-do-not-invent-evidence ()
  (dolist (wrapper *optional-branch-wrappers*)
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
  (dolist (wrapper *two-branch-wrappers*)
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
  (dolist (wrapper *two-branch-wrappers*)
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
    (define (keep b x) (when b (return x)) x)"
   '("early" . "(Boolean * Same :a :b -> Optional (Same :a :b))")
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
      (let ((condition (is-tc-error ("Return type mismatch")
                         (check-coalton-types
                          (format nil "~A (define (mismatch b)
                                           (when b (return ~A)) (return ~A))"
                                  declaration first-value second-value)))))
        (when condition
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
        (let ((condition
                (is-tc-error (nil)
                  (check-coalton-types
                   (format nil
                           "(define-type (Tag :a) (declare Whole (Tag Integer)) (declare Text (Tag String)))
                            (define-type Hidden (declare Pack (:x -> Hidden)))
                            (define-class (Convert :a :b ~A) (convert-value (:a -> :b)))
                            (define-instance (Convert Integer Integer) (define (convert-value x) x))
                            (define-instance (Convert String Integer)
                              (define (convert-value x) (into (coalton/string:length x))))
                            (declare bad (Convert :a :b => Tag :a * :a * :b * Hidden -> Void))
                            ~A" fundep (format nil definition body))))))
          (when condition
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
    (is-scheme "String" "(reflect Refl (the Integer 41))")))

(deftest test-gadt-result-proofs-specialize-the-elaborated-arm ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(repr :transparent)
      (define-type (Sentinel :kind) (Sentinel Integer))
      (define-type (Tag :a)
        (declare TI (Tag (Sentinel Integer))) (declare TS (Tag (Sentinel String))))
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
      (declare numeric-result (Num :b => Tag :a * :b * :a -> :a))
      (define (numeric-result tag _b x)
        (let r = (match tag ((TI) (let ((g (fn (_) (+ (fromInt 2) 3)))) (g Unit)))
                           ((TS) x)))
        r)")
    ;; An unrelated supplied dictionary must not replace the concrete
    ;; instance justified by TI, including inside a generalized closure.
    ;; All sentinels erase to Integer, so wrong dispatch fails safely.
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

(deftest constructor-fundeps-determine-hidden-field-types ()
  ;; Functional dependencies supplied by a constructor determine the types of
  ;; its hidden fields and of the values computed from them.
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (ChainFD :a :b (:a -> :b)) (step-fd (:a -> :b)))

      (define-type (MaybeSame :a :b)
        (declare IsSame (MaybeSame :a :a))
        (declare NotSame (MaybeSame :a :b)))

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

      (define-type (SomeChain :c)
        (declare PackChain ((ChainFD :a :b) (ChainFD :b :c) => :a -> SomeChain :c)))

      (declare run-chain (SomeChain :c -> :c))
      (define (run-chain p)
        (match p
          ((PackChain x) (step-fd (step-fd x)))))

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

      (define-class (KeyFD :k :v => ViewKeyFD :k :v))
      (define-instance (KeyFD :k :v => ViewKeyFD :k :v))
      (declare run-view-key-fd ((ViewKeyFD :a :x) (ViewKeyFD :b :y) (RenderVal :y) => MaybeSame :a :b * :x -> String))
      (define (run-view-key-fd s x)
        (match s
          ((IsSame) (render-val x))
          ((NotSame) \"\")))

      (define-struct (BoxStructVal :v) (val :v))
      (define-instance (DecoderFD Boolean (BoxStructVal Integer))
        (define (decode-key _) (BoxStructVal 42)))

      (define-instance (DecoderFD (Tuple Integer Integer) Integer)
        (define (decode-key (Tuple a b)) (+ a b)))
      (declare f-visible-intermediate ((DecoderFD (Tuple :a :b) :v) (RenderVal :v) => MaybeSame :a :b * :a -> String))
      (define (f-visible-intermediate s a)
        (match s
          ((IsSame) (render-val (decode-key (Tuple a a))))
          ((NotSame) \"\")))")
    (codegen-test-compile
     "(define-instance (ChainFD Integer String)
        (define (step-fd n) (into n)))
      (define-instance (ChainFD String UFix)
        (define (step-fd s) (coalton/string:length s)))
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
      (define-instance (FunFD Integer (Integer -> Integer))
        (define (make-fun-fd k) (fn (x) (+ k x))))
      (define-instance (ProbeLookup Integer (ProbeRow Integer))
        (define (get-probe k) (ProbeRow (+ k 20) k)))
      (define-instance (MultiFD Integer Integer String)
        (define (ask-multi-fd k) (Tuple (+ k 10) \"ok\")))
      (define-instance (BarFD Integer String)
        (define (use-bar-fd n s) (+ n (into (coalton/string:length s)))))
      (define-instance (KeyFD String (Tuple Integer Integer)))")
    (codegen-test-compile
     "(define-instance (RenderVal String)
        (define (render-val s) s))")
    (codegen-test-eval "(push-42 (MkBoxPushColl (Cons (the Integer 1) Nil)))")
    (check-evaluations
     '(("11" "(run-ground-decoder MkGroundDecoderPack)")
       (3 "(run-chain (PackChain (the Integer 123)))")
       (11 "(pick-cw (HasCW (Cons (the Integer 11) Nil)) 99)")
       (99 "(pick-cw (the (CW (List Integer) Integer) NoCW) 99)")
       (23 "(unwrap-cw (HasCW (Cons (the Integer 23) Nil)))")
       (2 "(some-seq-len (PackSeq (Cons (the Integer 1) (Cons 2 Nil))))")
       ("42" "(format-keyed-match (the (KeyWitness Integer) HasKeyWitness) (the Integer 42))")
       ("42" "(format-keyed-param (the (KeyWitness Integer) HasKeyWitness) (the Integer 42))")
       ("15" "(lookup-fun-fd (the (FunFDWitness Integer) MkFunFDWitness) (the Integer 10) (the Integer 5))")
       (0 "(cw-branch-outer-index (the (CW2 (List Integer) String) (NoCW2 \"\")))")
       (1 "(cw-branch-outer-index (the (CW2 (List Integer) String) (NoCW2 \"hello\")))")
       (0 "(cw-branch-outer-param (the (CW2 (List Integer) String) (NoCW2 \"\")) 5)")
       (2 "(e-len-exist (Cons (the Integer 1) (Cons 2 Nil)) (MkSomeThingExist \"hi\"))")
       (2 "(cw5-outer-with-exist (the (CW5 (List (List Integer)) String) (NoCW5 \"\")) (Cons 1 Nil))")
       (0 "(check-cw4 (HasCW4 (Cons (the Integer 9) Nil)) 9)")
       (9 "(ok-cw4-match (HasCW4 (Cons (the Integer 9) Nil)))")
       (23 "(read-probe-label (MkSomeProbeBox (ProbeHolder (the Integer 3))))")
       (0 "(check-pcw (HasPCW (Cons (the Integer 9) Nil) True) 9)")
       (9 "(ok-nested-pcw (the (OuterPCW (List Integer) Integer) (MkOuterPCW True))
                          (HasPCW (Cons (the Integer 9) Nil) False))")
       (0 "(f-tagged (LeftTagged True (Cons (the Integer 9) Nil)) 9)")
       (9 "(check-pcw-decl2 (HasPCW (Cons (the Integer 9) Nil) True))")
       (0 "(check-pcw-local2 (HasPCW (Cons (the Integer 9) Nil) True))")
       (1 "(coalton/list:length (use-pcw-mono (HasPCW (Cons (the Integer 9) Nil) True)))")
       (17 "(discard-multi-fd (PackMultiFD (the Integer 7)))")
       (10 "(test-nested-witness-bar (MkOuterBar (the Integer 7) MkBarWitness) \"abc\")")
       (10 "(run-outer-bar2 (MkOuterBar2 (the Integer 7) IsStr))")
       ("7" "(run-view-key-fd (the (MaybeSame Integer Integer) IsSame) (the Integer 7))")
       ("10" "(f-visible-intermediate (the (MaybeSame Integer Integer) IsSame) (the Integer 5))")))))

(deftest constructor-givens-satisfy-instance-prerequisites ()
  ;; Instance contexts can be satisfied by a constructor's givens through
  ;; wrappers, chains of dependencies, and hidden superclasses. A reflected
  ;; scheme keeps only the predicates that the givens cannot discharge.
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (MaybeSame :a :b)
        (declare IsSame (MaybeSame :a :a))
        (declare NotSame (MaybeSame :a :b)))

      (define-class (DecoderFD :k :v (:k -> :v)) (decode-key (:k -> :v)))
      (define-class (RenderVal :v) (render-val (:v -> String)))
      (define-type GroundDecoderPack
        (declare MkGroundDecoderPack ((DecoderFD Integer :v) (RenderVal :v) => GroundDecoderPack)))

      (define-class (KeyFD :k :v (:k -> :v)))
      (define-type (KeyWitness :k)
        (declare HasKeyWitness ((KeyFD :k :y) (Into :y String) => KeyWitness :k)))

      (define-type (DecoderPack :k)
        (declare MkDecoderPack ((DecoderFD :k :v) (RenderVal :v) => DecoderPack :k)))

      (define-struct (ProbeHolder :k) (key :k))
      (define-struct (ProbeRow :k) (label Integer) (tag :k))
      (define-class (ProbeLookup :k :r (:k -> :r))
        (get-probe (:k -> :r)))
      (define-type SomeProbeBox
        (declare MkSomeProbeBox (ProbeLookup :k (ProbeRow :k) => ProbeHolder :k -> SomeProbeBox)))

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

      (define-type SomeCombined
        (declare PackCombined ((CombinedSteps :k :v) (RenderVal :v) => :k -> SomeCombined)))
      (declare run-some-combined (SomeCombined -> String))
      (define (run-some-combined p)
        (match p
          ((PackCombined k) (render-val (run-combined-steps k)))))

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
        (define (use-two-u _) (lisp (-> :res) () (cl:error \"uncalled\"))))")
    (codegen-test-compile
     "(define-instance (KeyFD Integer Integer))
      (define-instance (DecoderFD Integer Integer)
        (define (decode-key k) (+ k 10)))
      (define-instance (RenderVal Integer)
        (define (render-val n) (into n)))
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
    (codegen-test-compile
     "(define-instance (RenderVal String)
        (define (render-val s) s))")
    (check-evaluations
     '(("42" "(run-wrapped-probe (PackWrappedProbe (the Integer 32)))")
       ("11" "(run-ground-wrapped-probe MkGroundDecoderPack (ProbeHolder (the Integer 1)))")
       (23 "(read-wrapped-probe-label (MkSomeProbeBox (ProbeHolder (the Integer 3))))")
       ("25" "(run-two-step-probe (PackTwoStepProbe (the Integer 5)))")
       ("107" "(into-format-some-val (PackShowableVal (the Integer 7)))")
       ("14" "(run-maybe-same-extra MkDecoderPack IsSame (the Integer 4))")
       ("25" "(run-two-step-instance (PackTwoStepProbe (the Integer 5)))")
       ("11" "(run-nine-wrap-probe MkReadNPack)")
       ("8" "(run-some-combined (PackCombined (the Integer 5)))")
       ("25" "(run-two-step-with-keys (the (KeyWitness Integer) HasKeyWitness)
                                      (the (KeyWitness Integer) HasKeyWitness)
                                      (PackTwoStepProbe (the Integer 5)))")
       ("18" "(run-two-step-wrap (PackTwoStepWrap (the Integer 5)))")
       (3 "(call-my-global-check (MkSomeHiddenCheck True))")
       ("108" "(run-step-pack (MkSomeStepPack (the Integer 5)))")
       ("8" "(run-two-step-wrap-b (PackTwoStepWrapB (the Integer 5)))")
       ("57" "(call-two-existentials (the (PairW1 Integer) (MkPairW1 (the Integer 7)))
                                     (the (PairW2 Integer) MkPairW2)
                                     (the Integer 7))")
       (42 "(use-big-with-dummy True (MkDummy True))")
       (10 "(test-single-pack (MkSingleHYPack (the Integer 7)) \"abc\")")
       ("99" "(call-equated-pair-witness (MkPairW3 \"k\") (the (PairW4 String) (MkPairW4 (the Integer 1))))")
       ("99" "(use-helper-witness (the (HelperWitness Integer) MkHelperWitness) (the Integer 1))")
       (t "(use-helper-box (MkHelperBox (the Integer 1)) 99)")
       ("11" "(run-hidden-decode-render (the (HiddenDecodeRenderWitness Integer) MkHiddenDecodeRender)
                                        (the Integer 1))")
       ("ok" "(run-hidden-multi (the (HiddenMultiWitness Integer) MkHiddenMulti) (the Integer 1))")
       ("77" "(run-hidden-two-step-ch (the (HiddenTwoStepChWitness Integer) MkHiddenTwoStepCh) (the Integer 1))")
       ("42" "(run-acc-foo (the (AccWitness Integer) (MkAccWitness True)) (the Integer 1))")
       ("42" "(run-coupled-foo (the (HiddenCoupledW Integer) MkHiddenCoupledW) (the Integer 1))")
       ("15" "(test-coupled-pack (MkSomeCoupledPack True))")
       ("27" "(run-gadt3-ordered (the Integer 7) (the (DummyExist2 Integer) (MkDummy2 True)))")
       ("17" "(run-partial-witness (the (BothHiddenW Integer Integer) MkBothHiddenW)
                                   (the Integer 1) (the Integer 7))")))
    (is-scheme "Integer" "(reflect-box-inside (MkSomeProbeBox (ProbeHolder (the Integer 3))))")
    (is-scheme "String" "(reflect-two-step-inside (PackTwoStepProbe (the Integer 5)))")
    (is-scheme "String" "(reflect-two-step-wrap-inside (PackTwoStepWrap (the Integer 5)))")
    (is (= 1 (length (tc:qualified-ty-predicates
                      (tc:ty-scheme-type
                       (codegen-test-eval
                        "(reflect-hidden-key (the Integer 1) (the (HelperWitness Integer) MkHelperWitness))"))))))
    (is-scheme "String" "(reflect-hidden-box (the (HiddenBoxWitness Boolean) MkHiddenBox) True)")
    (dolist (name '("reflect-discarded" "reflect-discarded-inside"))
      (is-scheme "Unit" (format nil "(~A (the (HiddenDecodeRenderWitness Integer) MkHiddenDecodeRender) (the Integer 1))"
                                name)))
    (is (= 2 (length (tc:qualified-ty-predicates
                      (tc:ty-scheme-type
                       (codegen-test-eval
                        "(reflect-with-match (the (HiddenDecodeRenderWitness Integer) MkHiddenDecodeRender) (the Integer 1))"))))))
    (is-scheme (codegen-test-eval "(match (baseline-use-two True) ((Tuple s _) s))")
               "(match (witness-use-two (the (HelperWitness Integer) MkHelperWitness) True) ((Tuple s _) s))")))

(deftest private-outputs-stay-private-in-reflections ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (RenderVal :v) (render-val (:v -> String)))
      (define-instance (RenderVal Integer)
        (define (render-val n) (into n)))")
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
    (is (string= "7" (codegen-test-eval "(inspect-any-tag12 (PackAnyTag12 True))")))))

(deftest arms-unseal-only-proven-superclass-outputs ()
  (with-codegen-test-environment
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
    (let ((alias-scheme
            (codegen-test-eval
             "(reflect-unsealed-alias13 (the (Same13 Integer Integer) Refl13) MkHasHiddenList13 (MkAnyBox13 True)
                                        (the Integer 1) (Cons (the Integer 1) Nil))"))
          (s-in13 (codegen-test-eval "(reflect-in13 (the (W13 (Wrap13 Integer) Integer) MkW13) (the Integer 1))"))
          (s-app14 (codegen-test-eval "(reflect-has-step-applied14 (the (HasStep14 Double-Float) NoStep14) 1.0d0)"))
          (s-fn14 (codegen-test-eval "(reflect-has-step-fn14 (the (HasStep14 Double-Float) NoStep14) 1.0d0)")))
      (is (null (tc:type-variables alias-scheme)))
      (is (= 1 (length (tc:ty-scheme-kinds alias-scheme))))
      (is-scheme s-in13 "(reflect-out13 (the (W13 (Wrap13 Integer) Integer) MkW13) (the Integer 1))")
      (is (= 2 (length (tc:qualified-ty-predicates (tc:ty-scheme-type s-in13)))))
      (is (= 1 (length (tc:qualified-ty-predicates (tc:ty-scheme-type s-app14)))))
      (is (= 3 (length (tc:ty-scheme-kinds s-fn14))))
      (is (= 2 (length (tc:qualified-ty-predicates (tc:ty-scheme-type s-fn14))))))
    (is (string= "bool13" (codegen-test-eval "(consume-packed-fetch13 MkPackedFetchRender13)")))
    (is (string= "bool13" (codegen-test-eval "(consume-let-packed-fetch14 MkPackedFetchRender13)")))
    ;; A private output that would expose the constructor's hidden type keeps
    ;; its own predicates, whether it is the result or feeds another method.
    (dolist (name '("reflect-get-touch13" "reflect-via-blocked14"))
      (is-scheme "((GetV13 :k :v) (Needs13 :v) => Boolean)"
                 (format nil "(~A (the (HasGetTouch13 Integer) (MkGetTouch13 True)) (the Integer 1))" name)))
    (is-scheme "(GetV13 :k :v => :v)"
               "(reflect-result-blocked14 (the (HasGetTouch13 Integer) (MkGetTouch13 True)) (the Integer 1))")
    (codegen-test-compile "(define-instance (GetV13 Char (List Boolean)) (define (get-v13 _) Nil))")
    (let ((compound (codegen-test-eval "(reflect-compound-blocked14 (MkGetListTouch14 True) #\\a)")))
      (is (null (tc:type-variables compound)))
      (is (= 2 (length (tc:qualified-ty-predicates (tc:ty-scheme-type compound))))))))

(deftest constructor-dictionaries-are-possible-suppliers-in-reflections ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Step14 :x :y (:x -> :y)) (need-step14 (:x * :y -> Unit)))
      (define-class (Lookup14 :k :v (:k -> :v)) (lookup14 (:k -> :v)))
      (define-instance (Step14 Integer Integer) (define (need-step14 _ _) Unit))
      (define-instance (Step14 Double-Float Boolean) (define (need-step14 _ _) Unit))
      (define-instance (Lookup14 Integer String) (define (lookup14 _) \"str\"))
      (define-instance (Lookup14 Boolean Integer) (define (lookup14 _) 99))")
    (codegen-test-compile
     "(define-class (Conv15 :a :b (:a -> :b)))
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
    (codegen-test-compile
     "(declare reflect-catch-input16 (coalton/types:TypeScheme))
      (define reflect-catch-input16
        (coalton:type-of (fn (p) (catch (.px15 p) (_ (progn (same-conv15 (the Integer 1) p) 0))))))
      (declare reflect-catch-in-arm18 (ConvW15 :k * :k -> coalton/types:TypeScheme))
      (define (reflect-catch-in-arm18 _w _k)
        (coalton:type-of
          (fn (x)
            (match _w
              ((MkConvW15) (catch (same-conv15 _k x) (_ Unit)))
              ((NoConvW15) Unit)))))
      (define-type BoxVia19
        (declare MkBoxVia19 (Extra15 :h => :h -> BoxVia19)))
      (declare reflect-box-via19 (:a -> coalton/types:TypeScheme))
      (define (reflect-box-via19 _a)
        (coalton:type-of
          (fn (b)
            (match b
              ((MkBoxVia19 h) (via-step15 h 1.0d0 _a))))))")
    (is-scheme "(Point15 -> Integer)" "(reflect-conv-let15 (the (ConvW15 Integer) MkConvW15) (the Integer 0))")
    (is-scheme "Integer" "(reflect-keyw-late15 (the (KeyW15 Integer) OKeyW15))")
    (dolist (name '("reflect-keyw-bo15" "reflect-keyw-ob15"))
      (is-scheme "(Act15 Boolean => Unit)" (format nil "(~A (the (KeyW15 Integer) OKeyW15))" name)))
    (is-scheme "(Step14 Integer Boolean => Integer)"
               "(reflect-pack-via15 (the (BoxVia15 Integer) OtherVia15) (the Integer 0))")
    (is-scheme "(Point15 -> Integer)" "reflect-catch-input16")
    (is-scheme "(Conv15 :k :v => :v -> Unit)" "(reflect-catch-in-arm18 (the (ConvW15 Integer) NoConvW15) (the Integer 0))")
    (is-scheme "(Step14 Double-Float :a => BoxVia19 -> Unit)" "(reflect-box-via19 (the Integer 0))")))

(deftest local-bindings-reflect-fields-fixed-by-givens ()
  ;; f2-forall23 reflects inside a rank-n callback that run-forall23 never
  ;; calls, so it is checked only by compiling.
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (GetV13 :k :v (:k -> :v)) (get-v13 (:k -> :v)))
      (define-class (Touch13 :h) (touch13 (:h -> Unit)))
      (define-class (Needs13 :v) (needs13 (:v -> Boolean)))
      (define-type (HasGetTouch13 :k)
        (declare MkGetTouch13 ((GetV13 :k :h) (Touch13 :h) => :h -> HasGetTouch13 :k)))
      (define-instance (GetV13 Integer Boolean) (define (get-v13 _) True))
      (define-instance (Touch13 Boolean) (define (touch13 _) Unit))")
    (codegen-test-compile
     "(define-class (Lookup14 :k :v (:k -> :v)) (lookup14 (:k -> :v)))
      (define-instance (Lookup14 Integer String) (define (lookup14 _) \"str\"))
      (define-instance (Lookup14 Boolean Integer) (define (lookup14 _) 99))")
    (codegen-test-compile
     "(define-struct Point15 (px15 Integer))
      (define-class (Extra15 :h))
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
               (Tuple u (Tuple (the String z) (*dyn25* Unit))))))))")
    (codegen-test-compile
     "(define-instance (FieldF18 Integer Point15) (define (field-f18 _) (Point15 42)))")
    (check-evaluations
     '((42 "(use-pack-let16 (MkPackLetRec16 \"s16\"))")
       (42 "(use-pack-nested-let16 (MkPackLetRec16 \"s16\"))")
       (42 "(use-pack-rec16 (MkPackLetRec16 \"s16\"))")
       (42 "(use-pack-rec-nested-let17 (MkPackLetRec16 \"s16\"))")
       (77 "(extract-mirror17 (the (SameBadge17 Integer Integer) MkSameBadge17))")
       (42 "(run-stage-let18 (MkPackBox18 \"s16\"))")
       (42 "(snd (demo-indexed-fn19 (MkIndexedFieldBox19 \"k\")))")
       (42 "(snd (demo-indexed-match19 (MkIndexedFieldBox19 \"k\")))")
       (42 "(snd (inferred-let20 \"k\"))")
       (42 "(fst (f1-decl-acc21 (Point15 42)))")
       (42 "(fst (f2-decl-acc21 (Point15 42)))")
       (73 "(use-pack21 (the (Pack21 Char) MkPack21) (fn (cb) (cb #\\a True)))")
       (19 "(use-pack-outer-key21 (the (Pack21 Char) MkPack21) #\\a True (fn (cb) (cb #\\a False)))")
       (42 "(f-rec-let22 (Point15 42))")
       (42 "(fst (f-rec-fd-let22 \"k\"))")
       (42 "(snd (astra4-let22 \"k\"))")
       (42 "(snd (astra4-rec22 \"k\"))")
       (42 "(snd (snd (inside-dyn-exist25 (MkAnyKey23 True) \"k\")))")))
    (is-scheme "(Lookup14 :k String => String)" "(snd (conflict-via-let17 True))")
    (dolist (name '("non-conflict-via-let17" "non-conflict-via-progn17"))
      (is-scheme "(Lookup14 :k :v => :v)" (format nil "(snd (~A True))" name)))
    (dolist (name '("reflect-decl-local17" "reflect-forall-local17" "reflect-unrelated-acc17"))
      (is (= 2 (length (tc:qualified-ty-predicates
                        (tc:ty-scheme-type
                         (codegen-test-eval
                          (format nil "(~A (the (HasGetTouch13 Integer) (MkGetTouch13 True)) (the Integer 1))" name))))))))
    (is-scheme (codegen-test-eval "(reflect-tuple-direct18 (MkPackLetRec16 \"s16\"))")
               "(reflect-tuple-let18 (MkPackLetRec16 \"s16\"))")
    (is-scheme "Integer" "(run-stage-typeof18 (MkPackBox18 \"s16\"))")
    ;; Binding order, declarations, and rec do not change what the fields
    ;; and dependencies determine, inside or outside an existential arm.
    (dolist (name '("reflect-no-preds-let18" "reflect-steps-321-21"))
      (is-scheme "(Point15 * String -> Tuple Unit (Tuple Unit Integer))" (format nil "(~A (MkPackSteps18 \"s\"))" name)))
    (dolist (name '("reflect-rec-multi-init18" "reflect-rec-vu21"))
      (is-scheme "(Point15 * String -> Tuple Unit Integer)" (format nil "(~A (MkPackSteps18 \"s\"))" name)))
    (dolist (name '("reflect-earlier-wanted18" "reflect-decl-earlier-wanted19" "reflect-fwd-decl20"
                    "reflect-earlier-wanted-ba21" "reflect-decl-wanted-ba21"))
      (is-scheme "(FieldF18 :k Point15 => :k -> Tuple Point15 Integer)" (format nil "(~A (MkPackSteps18 \"s\"))" name)))
    (dolist (name '("reflect-no-exist-let19" "reflect-no-exist-the20"))
      (is-scheme "(Point15 * :a -> Tuple Unit (Tuple Unit Integer))"
                 (format nil "(~A (the (StepWitness19 String) MkStepWitness19))" name)))
    (dolist (name '("rec-ground-order24" "rec-ground-declared25" "let-ground-order25" "let-ground-declared25" "ok-ground23"))
      (is-scheme "(FieldF18 Unit Point15 => Tuple Point15 Integer)" (format nil "(~A)" name)))
    (is-scheme "(Point15 -> Tuple Integer Point15)" "(ok-single-rec23)")
    (is-scheme "(SubField24 Unit Point15 => Tuple Unit Integer)" "(sub-let-star24 Unit)")
    (is-scheme "((FieldF18 Unit Point15) (Forward22 Unit Point15) => Integer)" "(let-star-via-ground25)")
    ;; Instances for calling the remaining probes; their schemes are already captured.
    (codegen-test-compile
     "(define-instance (Route20 Unit Boolean) (define (route20 _ _) Unit))
      (define-instance (Route20 Char String) (define (route20 _ _) Unit))
      (define-instance (Route20 Boolean Point15) (define (route20 _ _) Unit))
      (define-instance (Extra15 Boolean))
      (define-instance (Tie20 Char Boolean) (define (get-tie20 _) True))
      (define-instance (StepD18 Boolean (Wrap22 Integer)) (define (step-d18 _ _) Unit))")
    ;; A given cannot specialize a caller's type variable or expose a hidden one.
    (is-scheme "((Route20 :k Point15) (Route20 Boolean Point15) => Point15 * Boolean -> Integer)"
               "(by-arm-box20 (the (Tag20 Integer) I20) #\\a \"p\")")
    (is-scheme "((Tie20 :k :x) (Prove20 :x :e) => Unit)" "(outer-direct20 (the Integer 1) #\\a (PackTie20 True))")
    (is-scheme "((Relate21 Point15 :j) (Route20 :k Point15) => Point15 * :j * Point15 -> Tuple (Tuple Unit Integer) Point15)"
               "(check-uncommitted21 #\\a \"p\" True)")
    (is-scheme "(StepD18 :k (Wrap22 Integer) => Wrap22 Integer * :k -> Integer)"
               "(f2-22 (the (Ctx22 Boolean Integer) MkCtx22) (the Integer 0))")
    (is-scheme "(:j * Point15 * Point15 -> Tuple Unit Integer)" "(astra3-22 True)")
    ;; The opened type stays rigid rather than being generalized.
    (dolist (call '("(f2-exist23 (the (AnyCtx23 Unit) MkAnyCtx23) Unit)" "(ok-rigid23 (MkAnyKey23 True))"))
      (let ((scheme (codegen-test-eval call)))
        (is (null (tc:ty-scheme-kinds scheme)) "~A generalized ~A" call scheme)
        (is (= 1 (length (tc:qualified-ty-predicates (tc:ty-scheme-type scheme)))))))))

(deftest binding-order-does-not-change-deferred-field-types ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (Wrap15 :k) (Wrap15 :k))
      (define-struct Point15 (px15 Integer))
      (define-class (FieldF18 :k :v (:k -> :v)) (field-f18 (:k -> :v)))
      (define-instance (FieldF18 String Point15) (define (field-f18 _) (Point15 42)))")
    (codegen-test-compile
     "(define (rec-seed-list26 k)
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
      (define-class (PickU26 :k :c :t (:k -> :c)) (pick-u26 (:k * :c * :t -> Unit)))
      (define-instance (PickU26 Unit (List Boolean) :t) (define (pick-u26 _ _ _) Unit))
      (define (run-pick-decl26 tag)
        (rec go ((declare n Unit)
                 (n (pick-u26 Unit [True] tag))
                 (_m (pick-u26 Unit (Cons True Nil) tag)))
          n))
      (define-class (Key27 :k :v (:k -> :v)))
      (define-instance (Key27 Integer Integer))
      (define-instance (Key27 String (Unit * Unit -> Unit)))
      (define-instance (Key27 Char Boolean))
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
      (define-class (Anchor28 :k :v (:k -> :v)))
      (define-class (Probe28 :v) (probe-v28 (:v -> Unit)))
      (define-instance (Anchor28 Unit :v => Probe28 :v)
        (define (probe-v28 _) Unit))
      (define (demo-anchor28)
        (let ((_f (fn (x) (probe-v28 x)))
              (_u Unit))
          Unit))")
    (codegen-test-compile
     "(define-instance (Key27 Unit (List Integer)))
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
      (define-instance (Anchor28 Unit Point15))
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
      (define-class (Step2Multi30 :u :r :v (:u -> :r :v))
        (step2-multi30 (:u * :v -> :r)))
      (define-instance (Step2Multi30 Boolean Point15 String)
        (define (step2-multi30 _ _) (Point15 30)))
      (define (two-hop-multi30 a u v)
        (let ((_f (fn (q)
                    (step1-hop29 q a u)
                    (.px15 (step2-multi30 u v))))
              (_fix (the Integer a)))
          _fix))")
    (codegen-test-compile
     "(define-class (PrereqFD32 :x :y (:x -> :y))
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
          Unit))")
    (codegen-test-compile
     "(define (read-via-sibling34 v0)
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
             s))))")
    (check-evaluations
     '((42 "(snd (fst (rec-seed-list26 \"k\")))")
       (42 "(snd (fst (rec-seed-list-swapped26 \"k\")))")
       (26 "(poly-let-star26 True False)")
       (26 "(snd (nested-let-ground26 True False))")
       (26 "(relay-sink-let27 True False)")
       (42 "(fst (probe-unused27 True (Point15 42)))")
       (26 "(snd (probe-rec-body27 True))")
       (42 "(fst (probe-multi28 True (Point15 42) (Point15 1)))")
       (42 "(demo-scheme-acc28 True (Point15 42) (Point15 1))")
       (26 "(one-binding-rec28 True False)")
       (1 "(two-hop29 1 True)")
       (42 "(demo-tag29 Unit (Point15 42) (Point15 1))")
       (42 "(use-wit-probe30 (the (WitEq30 Integer) MkWitEq30) 1 1)")
       (30 "(relay-sink30 True False)")
       (9 "(two-hop-multi30 9 True \"abc\")")
       (1 "(read-via-sibling34 (Point15 1))")
       (42 "(probe-sibling-row34 (Point15 42))")))
    (dolist (call '("(run-pick-decl26 True)" "(demo-anchor28)" "(demo-multi-probe29)"))
      (is (eq coalton:Unit (codegen-test-eval call)) "~A" call))
    (is (null (tc:qualified-ty-predicates
               (tc:ty-scheme-type (codegen-test-eval "(coalton:type-of test-supplier-prereq32)")))))
    (is-scheme (codegen-test-eval "(coalton:type-of run-pq32)") "(coalton:type-of run-qp32)")
    ;; Either order of the rec bindings observes the established element type.
    (dolist (name '("deferred-rec-obs35" "direct-rec-obs35"))
      (let ((scheme (codegen-test-eval (format nil "(~A (MkExObs35 1) True)" name))))
        (is (null (tc:qualified-ty-predicates (tc:ty-scheme-type scheme))))
        (is (null (tc:ty-scheme-kinds scheme)))))))

(deftest handler-patterns-open-constrained-constructors ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (Wrap15 :k) (Wrap15 :k))
      (define-struct Point15 (px15 Integer))
      (define-type AnyKey23 (declare MkAnyKey23 (:h -> AnyKey23)))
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
          ((FallbackRes24) \"fallback\")))")
    (codegen-test-compile
     "(define-struct BoxStr25 (bs25 String))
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
      (define-class (SourceUn27 :t :k :v (:k -> :v))
        (fetch-un27 (:t * :k * :v -> :v)))
      (define-instance (SourceUn27 :t Unit Point15)
        (define (fetch-un27 _ _ p) p))
      (define-class (GetCatch27 :k :v (:k -> :v)) (get-val-catch27 (:k -> :v)))
      (define-instance (GetCatch27 Unit BoxStr25) (define (get-val-catch27 _) (BoxStr25 \"ok27\")))
      (define (probe-catch-fd27 _)
        (catch (.bs25 (get-val-catch27 Unit))
          ((WrapEx24 (MkAnyShow24 x)) (convert-ex24 x))))
      (define (probe-res-fd27 _)
        (resumable (.bs25 (get-val-catch27 Unit))
          ((WrapRes24 (MkAnyShow24 x)) (convert-ex24 x))))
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
     "(define-class (KeyAssoc29 :k :v (:k -> :v)) (check-key29 (:k * :v -> Unit)))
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
             (error \"u0\")))))")
    (codegen-test-compile
     "(define-class (PinY34 :k :y (:k -> :y))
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
              \"b3\")))))")
    (check-evaluations
     '(("int" "(catch-ex-wrap-first24 Unit)")
       ("int" "(res-wrap-first24 Unit)")
       ("picked" "(catch-constrained-first25 Unit)")
       ("picked" "(res-constrained-first25 Unit)")
       ("ok" "(catch-guarded-field25 Unit)")
       ("ok" "(res-guarded-field25 Unit)")
       ("ok26" "(read-box-catch26 False (Box26 \"ok26\") (fn (_) \"fallback\"))")
       ("ok26" "(read-box-res26 False (Box26 \"ok26\") (fn (_) \"fallback\"))")
       ("int" "(catch-exist26 (Box26 \"s\"))")
       ("int" "(res-exist26 (Box26 \"s\"))")
       ("ok27" "(probe-catch-fd27 Unit)")
       ("ok27" "(probe-res-fd27 Unit)")
       ("int" "(catch-exist-branch28 Unit)")
       ("int" "(catch-cross-fd28 True False)")
       (t "(demo-catch-pack28 Unit)")
       (t "(demo-res-pack28 Unit)")))
    (dolist (call '("(demo-catch-sup29 Unit)" "(demo-res-sup29 Unit)" "(uni-catch30 True #\\a)" "(uni-res30 True #\\a)"))
      (is (eq coalton:Unit (codegen-test-eval call)) "~A" call))
    (dolist (call '("(bi-catch-scheme30)" "(bi-res-scheme30)"))
      (is (= 2 (length (tc:qualified-ty-predicates (tc:ty-scheme-type (codegen-test-eval call)))))))
    (let ((flipped (codegen-test-eval
                    "(via-catch-2branch-flipped31 (the (Base31 (Wrap15 Boolean)) Base31) (the Integer 1) \"s\")")))
      (dolist (name '("via-catch-2branch31" "via-res-2branch31"))
        (is-scheme flipped (format nil "(~A (the (Base31 (Wrap15 Boolean)) Base31) (the Integer 1) \"s\")" name))))))

(deftest collection-defaults-agree-across-binding-groups ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Point15 (px15 Integer))
      (define-struct (Wrap22 :a) (inner22 :a))
      (define-class (Pick22 :k :c (:k -> :c)) (pick22 (:k * :c -> :c)))
      (define-instance (Pick22 Char (coalton/vector:Vector (Wrap22 Integer))) (define (pick22 _ c) c))
      (define (z2-22 key)
        (let ((n (coalton/classes:fold (fn (acc w) (+ acc (.inner22 w))) 0 (pick22 key [(Wrap22 1) (Wrap22 2)])))
              (m (the Char key)))
          (Tuple n m)))
      (define (rec-builder-order25-1)
        (coalton:type-of
          (rec go ((n (coalton/classes:fold (fn (_ r) (.px15 r)) 0 (pick22 Unit [(Point15 5)])))
                   (_xs (pick22 Unit (the (List Point15) Nil))))
            n)))
      (define (rec-builder-order25-2)
        (coalton:type-of
          (rec go ((_xs (pick22 Unit (the (List Point15) Nil)))
                   (n (coalton/classes:fold (fn (_ r) (.px15 r)) 0 (pick22 Unit [(Point15 5)]))))
            n)))")
    (codegen-test-compile
     "(define-class (PickC26 :tag :k :c (:k -> :c)) (pick-c26 (:tag * :k * :c -> :c)))
      (define-instance (PickC26 :tag Unit (List Point15)) (define (pick-c26 _ _ c) c))
      (define (pure-let-builder26 t1 t2)
        (let ((n (coalton/classes:fold (fn (_ r) (.px15 r)) 0 (pick-c26 t1 Unit [(Point15 5)])))
              (_xs (pick-c26 t2 Unit (the (List Point15) Nil))))
          n))
      (define (pure-rec-decl-builder26 t1 t2)
        (rec go ((declare n Integer)
                 (n (coalton/classes:fold (fn (_ r) (.px15 r)) 0 (pick-c26 t1 Unit [(Point15 5)])))
                 (_xs (pick-c26 t2 Unit (the (List Point15) Nil))))
          n))
      (define-class (Key27 :k :v (:k -> :v)))
      (define-instance (Key27 Integer Integer))
      (define-instance (Key27 String (Unit * Unit -> Unit)))
      (define-instance (Key27 Char Boolean))
      (define-type (Pack27 :k)
        (declare MkPack27 (Key27 :k :h => :h -> Pack27 :k)))
      (define-class (RelayC27 :tag :k :c) (relay-c27 (:tag * :k * :c -> :c)))
      (define-instance (PickC26 :tag :k :c => RelayC27 :tag :k :c)
        (define (relay-c27 tag k c) (pick-c26 tag k c)))
      (define (relay-no-acc27 t1 t2)
        (let ((n (coalton/classes:fold (fn (_ _) (the Integer 5)) 0 (relay-c27 t1 Unit [(Point15 5)])))
              (_xs (relay-c27 t2 Unit (the (List Point15) Nil))))
          n))
      (declare use-relay-no-acc27 ((PickC26 :t1 Unit (List Point15)) (PickC26 :t2 Unit (List Point15)) => :t1 * :t2 -> Integer))
      (define (use-relay-no-acc27 t1 t2) (relay-no-acc27 t1 t2))
      (define (demo-rec-builder28)
        (rec go ((b (coalton/classes:fold (fn (_ row) (.px15 row)) 0 [(Point15 28)]))
                 (_u Unit))
          b))
      (define-class (Anchor28 :k :v (:k -> :v)))
      (define-class (Probe28 :v) (probe-v28 (:v -> Unit)))
      (define-instance (Anchor28 Unit :v => Probe28 :v)
        (define (probe-v28 _) Unit))")
    (codegen-test-compile
     "(define-instance (Key27 Unit (List Integer)))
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
      (define-instance (KeyAssoc29 Unit Boolean) (define (check-key29 _ _) Unit))
      (define-type (WitEq30 :k)
        (declare MkWitEq30 (Key27 :k Integer => WitEq30 :k)))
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
             n))))")
    (codegen-test-compile
     "(define-class (Look32 :k :v (:k -> :v))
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
     "(define-class (Pin34 :k :c (:k -> :c))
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
              (progn u0 (.items33 (snd r)))))))")
    (check-evaluations
     '((3 "(fst (z2-22 #\\a))")
       (5 "(pure-let-builder26 True False)")
       (5 "(pure-rec-decl-builder26 True False)")
       (5 "(use-relay-no-acc27 True False)")
       (28 "(demo-rec-builder28)")
       (28 "(rec-1-ver29 Unit)")
       (28 "(rec-2-ver29 Unit)")
       (30 "(gadt-relay-top30 (BothEq30 (the (Pack27 Integer) (MkPack27 1)) (the (WitEq30 Integer) MkWitEq30)) True False)")
       (t "(fst (snd (test2-rec33)))")))
    (is (eq coalton:Unit (codegen-test-eval "(demo-assoc29)")))
    (is (= 1 (length (tc:qualified-ty-predicates
                      (tc:ty-scheme-type (codegen-test-eval "(coalton:type-of demo-rec-single29)"))))))
    ;; Each pair differs only in binding order, grouping, or an extra binding.
    (loop :for (left right) :in '(("(rec-builder-order25-1)" "(rec-builder-order25-2)")
                                  ("(coalton:type-of build-let-pending32)" "(coalton:type-of build-rec1-pending32)")
                                  ("(coalton:type-of build-let-pending32)" "(coalton:type-of build-rec2-pending32)")
                                  ("(coalton:type-of build-let-pending32)" "(coalton:type-of build-rec-body-pending32)")
                                  ("(coalton:type-of build-let-fn-pending32)" "(coalton:type-of build-rec-fn-pending32)")
                                  ("(plain-first33)" "(guarded-first33)")
                                  ("(coalton:type-of let-single33)" "(coalton:type-of let-multi33)")
                                  ("(coalton:type-of rec-single-no-acc33)" "(coalton:type-of rec-multi-no-acc33)")
                                  ("(single-scc34)" "(two-sccs34)"))
          :do (is-scheme (codegen-test-eval left) right))
    ;; The guard's given names (Tuple :t Unit), not (Tuple Unit :t), so it
    ;; cannot discharge the wanted from its own arm.
    (is-scheme "((Outer2-33 (List (Tuple Unit :t)) (Bag33 Boolean)) (Leaf33 (Tuple Unit :t) (Bag33 Boolean))
                 => GuardBox34 :t :a -> List Boolean)"
               "(inside-items34 Unit)")))

(deftest growing-instance-contexts-terminate ()
  ;; test-low-first29 and jump-after-grow30 cannot be called: their contexts
  ;; have no finite dictionaries. They compile only if dependency improvement
  ;; through the growing instance fixes the accessor's receiver.
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Point15 (px15 Integer))
      (define-struct (Box26 :a) (v26 :a))
      (define-class (Grow27 :a) (grow27 (:a -> Unit)))
      (define-instance ((Grow27 (List :a)) (Grow27 (Optional :a)) => Grow27 :a)
        (define (grow27 _) Unit))
      (declare f-grow27 ((Grow27 (List :v)) (Grow27 (Optional :v)) => :v -> Unit))
      (define (f-grow27 v)
        ((fn (w y) (let ((h (fn (_u) (progn (grow27 y) (.v26 w))))) (h Unit)))
         (Box26 Unit) v))
      (define-class (Key27 :k :v (:k -> :v)))
      (define-instance (Key27 Integer Integer))
      (define-instance (Key27 String (Unit * Unit -> Unit)))
      (define-instance (Key27 Char Boolean))
      (define-class (Sink27 :v) (sink27 (:v -> Integer)))
      (define-instance (Sink27 Point15) (define (sink27 p) (.px15 p)))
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
          ((MkGrowBox28 x) (grow-fn28 x))))")
    (codegen-test-compile
     "(declare outer-grow29 ((Big28 (List (List (List (List (List (List (List (List (List (List (List Unit))))))))))))
                             (Grow27 :y) => :y -> Unit))
      (define (outer-grow29 y) (rec go ((f (fn (x) (grow27 x)))) (f y)))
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
      (define-class (JumpGrow30 :a :r)
        (jump-grow30 (:a * :r -> Unit)))
      (define-instance (GrowH29 (List (List :a)) :r => JumpGrow30 :a :r)
        (define (jump-grow30 _ _) Unit))
      (define (jump-after-grow30 x y)
        (let ((_d (grow-h29 (Cons (Cons (Cons x Nil) Nil) Nil) (Point15 1)))
              (_g (grow-h29 x y))
              (_j (jump-grow30 x y)))
          (coalton:type-of (fn (_) (.px15 y)))))")
    (is (= 1 (length (tc:qualified-ty-predicates (tc:ty-scheme-type (codegen-test-eval "(g-grow28)"))))))))

(deftest existential-fields-fix-keys-through-fundeps ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Triv26 :h))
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
          ((MkPack27 x) (use-both28 x))))")
    (codegen-test-compile
     "(define-class (Step0-29 :b :u (:b -> :u))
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
      (define-instance (Key27 Unit (List Integer)))
      (define-class (Valid29 :p) (valid29 (:p -> Boolean)))
      (define-instance (Valid29 (Tuple (List :a) (Optional :a)))
        (define (valid29 _) True))
      (declare demo-nonlinear29 (Key27 :k (List Integer) => Pack27 :k -> Boolean))
      (define (demo-nonlinear29 p)
        (match p ((MkPack27 h) (valid29 (Tuple h None)))))")
    (check-evaluations
     '((1 "(test-any-fn27 (the (AnyFn27 Integer) (MkAnyFn27 (fn (x y) (== x y)))) MkWitFn27)")
       (t "(cmp27 (the (Pack27 Integer) (MkPack27 7)))")
       (t "(check-it27 (the (WithKey27 Char) (MkWith27 5)) True)")
       ("ok28" "(run-chained28 (the (Pack27 Integer) (MkPack27 1)))")
       ("ok28" "(run-both28 (the (Pack27 Integer) (MkPack27 1)))")
       ("ok29" "(run-gadt-both29 (the (Pack27 Integer) (MkPack27 1)))")
       (t "(demo-nonlinear29 (the (Pack27 Unit) (MkPack27 (Cons 1 Nil))))")))
    (dolist (call '("(valid-poly26 (MkInt26 Unit) (the Integer 1) (the Integer 2))"
                    "(valid-poly26 MkBool26 True \"hello\")"
                    "(valid-no-hidden27 (MkInt26 Unit) (the Integer 1) (the Integer 2))"
                    "(valid-no-hidden27 MkBool26 True \"hello\")"))
      (is (eq coalton:Unit (codegen-test-eval call)) "~A" call))))

(deftest sibling-arms-keep-their-evidence-local ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (Wrap15 :k) (Wrap15 :k))
      (define-struct Point15 (px15 Integer))
      (define-class (Pick31 :k :v (:k -> :v)))
      (define-class (Pick31 :k :v => Hold31 :h :k :v (:k -> :v))
        (hold31 (:h * :k -> :v)))
      (define-instance (Pick31 (Wrap15 :k) String))
      (define-class (Witness31 :h))
      (define-instance (Witness31 Unit))
      (define-type BoxedH31
        (declare MkBoxedH31 (Witness31 :h => :h -> BoxedH31))
        (declare NoBox31 BoxedH31))
      (define-instance ((Witness31 :h) (Pick31 (Wrap15 :k) :v) => Hold31 :h (Wrap15 :k) :v)
        (define (hold31 _ _) (error \"unevaluated\")))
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
         (error \"unused\")))")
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
      (declare in-sibling-branch34 (ExistWit33 :k * :k -> Integer))
      (define (in-sibling-branch34 w k)
        ((fn (x)
           (.px15 (match w
                    ((MkExist33 e) (lookup-val33 x e))
                    ((EmptyExist33) (progn (let _ = (if True x k)) (error \"empty\"))))))
         (error \"unused\")))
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
    (check-evaluations
     '(("ok33" "(snd (read-box-second33 (MkBoxedH31 Unit) True (Wrap15 True)))")
       ("str" "(f-nested-arm34 TAny34 UB34 \"str\" (fn (s) s))")
       ("str" "(noinline (probe-nested-arm34 TAny34 TInt34 \"str\"))")
       ("fallback" "(test-soundness35 (the (Tuple (MyNum35 String) (Witness35 Boolean String))
                                           (Tuple (MyNum35 \"not-a-MyInt\") OtherWitness35)))")
       ("matched-zero" "(test-soundness35 (the (Tuple (MyNum35 MyInt35) (Witness35 Boolean MyInt35))
                                               (Tuple (MyNum35 (MyInt35 0)) MkWitness35)))")
       ("ok" "(foo36-kx (Other36 Unit) Unit)")
       ("ok" "(foo36-xk (Other36 Unit) Unit)")
       ("fallback" "(run-chain36
                     (OtherChain36
                      (Wrap15 (Wrap15 (Wrap15 (the Integer 0))))
                      (Wrap15 (Wrap15 (the Integer 0)))
                      (Wrap15 (Wrap15 (the Integer 0)))
                      (Wrap15 (the Integer 0))
                      (Wrap15 (the Integer 0))
                      (the Integer 0))
                     (Wrap15 (Wrap15 (Wrap15 (the Integer 0)))))")
       (42 "(use-pack-sup-let36 (MkPackSup36 (the Integer 41)))")))))

(deftest constructor-constraints-reject-unproven-evidence ()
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
               (declare bad-pack-val (Void -> (:a * :a -> SomeEqPair)))
               (define (bad-pack-val) PackEqPair)"
              "(define-type (EqWitness :a) (declare HasEq (Eq :a => EqWitness :a)))
               (declare bad-witness (Void -> EqWitness :a))
               (define (bad-witness) HasEq)"
              "(define-type SomePair
                 (declare PackEq (Eq :a => :a * :a -> SomePair))
                 (declare PackAny (:a * :a -> SomePair)))
               (declare bad-existential-sibling (SomePair -> Boolean))
               (define (bad-existential-sibling p)
                 (match p ((PackEq x y) (== x y)) ((PackAny x y) (== x y))))"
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
  (let ((condition
          (is-tc-error ("Type mismatch")
            (check-coalton-types
             "(define-type Hidden (declare Pack (:e * (:e -> String) -> Hidden)))
              (declare bad (Hidden * Hidden -> String))
              (define (bad p q)
                (match p ((Pack x _) (match q ((Pack _ use) (use x))))))"))))
    (when condition
      (let* ((message (source:message (first (source:notes condition))))
             (names (loop :for start := (search "<existential " message)
                            :then (search "<existential " message :start2 (1+ start))
                          :while start
                          :collect (subseq message start (1+ (position #\> message :start start))))))
        (is (= 2 (length names)))
        (is (= 2 (length (remove-duplicates names :test #'string=))))))))

(defun result-proof-program (instances &rest forms)
  "Return a program defining the GADT Tag, the class Def with the instances
for the types in INSTANCES (:integer and :string), and then FORMS."
  (format nil "(define-type (Tag :a) (declare Left (Tag Integer)) (declare Right (Tag String)))
               (define-class (Def :a) (def :a))
               ~:[~;(define-instance (Def Integer) (define def 42))~]
               ~:[~;(define-instance (Def String) (define def \"s\"))~]
               ~{~A~^~%~}"
          (member ':integer instances) (member ':string instances) forms))

(deftest test-gadt-result-proof-scopes-do-not-supply-missing-evidence ()
  (dolist (rank '(nil t))
    (dolist (body '("(let ((r (match tag (_ def)))) r)"
                    "(let ((r (match tag ((Left) def) (_ def)))) r)"
                    "(let ((r (match tag ((Left) def) (_ unrelated)))) r)"
                    "(match hidden ((Pack y) (let ((r (match tag ((Left) def) (_ y)))) r)))"))
      (signals tc:tc-error
        (check-coalton-types
         (result-proof-program
          '(:integer)
          "(define-type Hidden (declare Pack (:x -> Hidden)))"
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
     (result-proof-program
      '(:integer)
      "(declare use-proof ((forall (:a :b) (Def :b => Tag :a * :b * :a -> :a)) -> Void))
       (define (use-proof _f) (values))
       (define (test y)
         (use-proof (fn (tag _b _x) (let ((r (match tag ((Left) def) (_ y)))) r))))"))))

(deftest test-rank-result-proofs-can-belong-to-the-enclosing-result ()
  (dolist (wrapper '("~A" "(let ((r ~A)) r)"))
    (check-coalton-types
     (result-proof-program
      '(:integer :string)
      (format nil "(declare call-it ((forall (:b) (:b -> :r)) -> :r))
                   (define (call-it f) (f Unit))
                   (declare test (Tag :a -> :a))
                   (define (test tag)
                     (let ((y (call-it (fn (_) ~A)))) y))"
              (format nil wrapper "(match tag ((Left) def) ((Right) def))")))))
  (dolist (given '("" "Def :a =>"))
    (let ((text
            (result-proof-program
             '()
             (format nil "(declare call-it ((forall (:b) (Def :b => :b -> :r)) -> :r))
                          (define (call-it _f) (error \"unused\"))
                          (declare test (~A Tag :a -> :a))
                          (define (test tag)
                            (let ((y (call-it (fn (_) (match tag ((Left) def) ((Right) def)))))) y))"
                     given))))
      (cond
        ((string= given "") (signals tc:tc-error (check-coalton-types text)))
        (t (check-coalton-types text))))))

(deftest test-rank-result-proof-forwarding-respects-local-generalization ()
  (dolist (wrapper '("~A" "(let ((r ~A)) r)"))
    (check-coalton-types
     (result-proof-program
      '(:integer :string)
      (format nil "(declare call-it ((forall (:b) (:b -> :r)) -> :r))
                   (define (call-it f) (f Unit))
                   (declare test (Tag :a -> Tuple Integer String))
                   (define (test tag)
                     (let ((g (fn (_u) (call-it (fn (_) ~A)))))
                       (Tuple (g Unit) (g Unit))))"
              (format nil wrapper "(match tag ((Left) def) ((Right) def))"))))))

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
    (let ((condition (is-tc-error ((first case))
                       (check-coalton-types (result-proof-program '(:integer :string) (second case))))))
      (when condition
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
    (is-tc-error ("Unknown instance" "Num String")
      (check-coalton-types program)))
  (is-tc-error ("Ambiguous predicate")
    (check-coalton-types
     "(define-class (Unchosen :a) (unchosen (:a -> Void)))
      (define (bad) (unchosen (undefined Unit)))")))

(deftest test-gadt-existentials-are-labelled-in-mismatches ()
  (dolist (variable '(":a" ":b"))
    (let ((condition
            (is-tc-error ("Type mismatch" "<existential :A>")
              (check-coalton-types
               (format nil
                       "(define-type (PolyAt :a)
                          (declare MkPolyAt ((forall (:y) (:y * :a -> :y)) -> PolyAt Integer)))
                        (declare inspect-it (PolyAt ~A * ~A -> String))
                        (define (inspect-it p x)
                          (match p ((MkPolyAt f) (f \"fixed\" (+ x 1)))))" variable variable)))))
      (when condition
        (is (search "Integer" (source:message (first (source:notes condition))))))))
  (let ((condition (is-tc-error (nil ":A")
                     (check-coalton-types
                      "(declare ordinary (forall (:a) (:a -> :a)))
                       (define (ordinary x) (the :a \"wrong\"))"))))
    (when condition
      (is (not (search "existential" (source:message (first (source:notes condition)))))))))

(deftest test-hidden-ascription-generality-diagnostic ()
  (let ((condition (is-tc-error (nil)
                     (check-coalton-types
                      "(define-type Hidden (declare Wrap (:a -> Hidden)))
                       (declare bad (forall (:b) Hidden * :b -> Boolean))
                       (define (bad p fallback)
                         (match p ((Wrap x) (let _ = (the :b x)) True)))"))))
    (when condition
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

   '("example2" . "(HasAdd :a => (Void -> :a * :a) -> :a)"))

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

   '("count-down" . "((Ring :a) (Eq :a) => :a -> Void)"))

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
   '("keyword-add" . "(Ring :a => :a &key (:y :a) -> :a)")
   '("keyword-only" . "(Ring :a => &key (:x :a) -> :a)")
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
   '("keywordy" . "(Ring :a => :a &key (:extra :a) (:timeout :a) -> :a)")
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

   '("f" . "(forall (:a (:b Values)) (Ring :a => :a -> :b))")))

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

   '("f" . "(Ring :b => :a -> Tuple :b :a)")))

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
   '("f" . "(Ring :a => (Void -> :a))")))

(deftest test-short-lambda-shorthand ()
  (check-coalton-types
   "(define short-id ƒx.x)
    (define short-zero ƒ.True)
    (define short-add ƒxy.(+ x y))
    (define short-mul ƒxy.(* x y))
    (define short-nested-add ƒx.ƒy.(+ x y))
    (define short-ignore ƒ_x_.x)"
   '("short-id" . "(:a -> :a)")
   '("short-zero" . "(Void -> Boolean)")
   '("short-add" . "(HasAdd :a => :a * :a -> :a)")
   '("short-mul" . "(HasMul :a => :a * :a -> :a)")
   '("short-nested-add" . "(HasAdd :a => :a -> :a -> :a)")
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
   '("sum-items" . "(Ring :a => Void -> :a)")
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
   '("mk-seq-below-default" . "((Ring :num) (Ord :num) => (Void -> coalton/seq:Seq :num))")
   '("mk-assoc-comprehension-default" . "(Void -> coalton/seq:Seq (Tuple Boolean Boolean))")
   '("mk-assoc-comprehension-underscore" . "(Void -> coalton/seq:Seq (Tuple Boolean Boolean))")
   '("mk-assoc-below-default" . "((Ring :num) (Ord :num) => (Void -> coalton/seq:Seq (Tuple :num :num)))")))

(deftest test-function-implicit-progn ()
  (check-coalton-types
   "(define (f a)
      (let _a = (+ a 1))
      a)"

   '("f" . "(Ring :a => :a -> :a)")))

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

   '("f" . "(HasAdd :a => :a -> :a -> :a)")))

(deftest test-rank-n-types ()
  ;; Rank-2 polymorphic function arguments with and without constraints
  (check-coalton-types
   "(declare differentiate ((forall (:a) (Num :a => (:a -> :a))) -> (F32 -> F32)))
    (define (differentiate f)
      (fn (x)
        (coalton/xmath/dual:d-x f x)))

    (declare val-and-deriv ((forall (:a) (Num :a => (:a -> :a))) -> (F32 -> Tuple F32 F32)))
    (define (val-and-deriv f)
      (fn (x)
        (Tuple (f x) (coalton/xmath/dual:d-x f x))))

    (declare differentiate-in
      (forall ((:f (Type -> Type)))
        (Functor :f => (forall (:a) (Num :a => :a -> :f :a)) * F32 -> :f F32)))
    (define (differentiate-in f x) (coalton/xmath/dual:d-x-map f x))

    (declare square (Num :a => (:a -> :a)))
    (define (square x) (* x x))

    (define d-square-var (differentiate square))
    (define d-square-fn (differentiate (fn (x) (+ (* x x) (* 2 x)))))
    (define vd-square (val-and-deriv square))
    (define d-some-square (differentiate-in (fn (x) (Some (* x x))) 3.0f0))"

   '("differentiate" . "((forall (:a) (Num :a => (:a -> :a))) -> (F32 -> F32))")
   '("val-and-deriv" . "((forall (:a) (Num :a => (:a -> :a))) -> (F32 -> Tuple F32 F32))")
   '("d-square-var" . "(F32 -> F32)")
   '("d-square-fn" . "(F32 -> F32)")
   '("vd-square" . "(F32 -> Tuple F32 F32)")
   '("d-some-square" . "(Optional F32)"))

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
      (fn (x) (* (from-int k) x)))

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
   '("early" . "(Ring :a => &key (:x :a) -> :a)")
   '("early-or-body" . "(Ring :a => &key (:x :a) -> :a)"))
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
   '("reader-sum" . "(Ring :a => :a -> :a)"))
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

(deftest test-bulk-substitution-preserves-variable-identity ()
  (let* ((vars (loop :repeat 64 :collect (tc:make-variable)))
         (a (first vars))
         (aliased (tc:push-type-alias a tc:*integer-type*))
         (rigid (tc:make-tyvar :id (tc:tyvar-id a) :kind tc:+kstar+ :rigid-p t))
         (bound (tc:make-forall-ty :binders (list a) :type (tc:qualify nil a)))
         (subs (append (loop :for (from to) :on vars :while to
                             :collect (tc:make-substitution :from from :to to))
                       (list (tc:make-substitution :from a :to tc:*string-type*)
                             (tc:make-substitution :from rigid :to tc:*boolean-type*)))))
    (destructuring-bind (chain alias skolem quantified free)
        (tc:apply-substitution subs (list vars aliased rigid bound a))
      ;; Follow each binding only once and leave the last variable alone.
      (is (equal chain (append (rest vars) (last vars))))
      (is (eq alias (second vars)))
      (is (eq skolem tc:*boolean-type*))
      (is (eq a (tc:forall-ty-body quantified)))
      (is (eq free (second vars))))))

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
    (loop :for (call type) :in '(("(numbers TInt)" "(Num :r => :r)")
                                 ("(conversions TStr \"x\")" "((Into Integer :r) (Into String :r) => :r)")
                                 ("(supplied TStr \"x\" (Hint \"y\"))" ":r")
                                 ("(items)" "(List Integer)")
                                 ("(choose (Pack (the Integer 3)) (Hint (the (List Integer) Nil)))" ":r"))
          :do (is-scheme type call))))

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
    (is-tc-error ("Unsatisfied constraint on existential type")
      (codegen-test-inspect
       "(define-type Hidden (declare Hide (:h -> Hidden)))
        (define (missing _box) (type-of (match _box ((Hide x) (project x)))))"))))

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
      ;; A predicate on a new opening must not escape the reflected operand.
      (is-tc-error ("Unsatisfied constraint on existential type")
        (codegen-test-inspect
         "(define-type Hidden (declare Hide (:h -> Hidden)))
          (declare reflect-inner (Packed * Hidden -> coalton/types:TypeScheme))
          (define (reflect-inner p _box)
            (match p ((WithCallback k)
              (k (fn (_tag _outer) (type-of (match _box ((Hide fresh) (into fresh)))))))))")))))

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
      (is-scheme "Boolean" scheme))
    (is-scheme "(Mark Integer => Boolean)" "(reflect-unrelated L 1 \"x\")")))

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
    (is-scheme "(Tuple Boolean String)" "(describe-key (the Integer 1))")))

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
      (loop :for (call type) :in '(("(outside L 1)" "String")
                                   ("(inside L 1)" "String")
                                   ("(by-super (the Integer 1))" "String")
                                   ("(by-hidden (the Integer 1))" "(Keyed :k :v => Tuple :k :v)")
                                   ("(correlated AString \"x\")" "(Tuple :k :k)")
                                   ("(independent True)" "(Keyed :k :v => Tuple :k :v)")
                                   ("(fixed-output True)" "(Keyed Integer :v => Boolean)"))
            :do (is-scheme type call :env env)))))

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
    (is-scheme "String" "(inside L (Holder 1))")))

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
      (loop :for (call type) :in '(("(forward IsInt)" "(Tuple :a :a)") ("(backward IsStr)" "(Tuple :a :a)")
                                   ("(fixed False)" "(ToKey Integer :k => Boolean)"))
            :do (is-scheme type call :env basis)))))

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
    (is-scheme "Integer" "(hidden (the Integer 1))")
    (is-scheme "String" "(two-step \"key\")")))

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
    (is-scheme "String" "(describe-child (the Integer 1))")
    ;; Base fixes the output but cannot supply the subclass dictionary.
    (is-scheme "(Via (Wrap :k) String => Tuple :k String)" "(describe-base (the Integer 1))")))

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
      (loop :for (name type) :in '(("from-child" "(Tuple :k String)")
                                   ("from-direct" "(Tuple :k String)")
                                   ("from-base" "(Via (Wrap :k) String => Tuple :k String)"))
            :do (is-scheme type (format nil "(~A \"key\")" name) :env basis)))))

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
    (is-scheme "(Tuple :v :v)" "(describe AtInt False \"x\")")))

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
      (alexandria:map-permutations
       (lambda (order)
         (let ((name (symbol-name (gensym "PROBE"))))
           (codegen-test-compile
            (format nil "(declare ~A (Tag :a -> coalton/types:TypeScheme))
                         (define (~A _tag) (type-of (match _tag ~{~A~^ ~})))" name name order))
           (is-scheme (first case) (format nil "(~A TInt)" name))))
       (rest case)))))

(deftest joint-result-choices-use-lexical-type-variables ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (Tag :k :a)
        (declare TSame (Tag :x :x)) (declare TStr (Tag :k String)) (declare TBool (Tag :k Boolean)))
      (define-class (Two :a :b) (mk-two (Tuple (Optional :a) (Optional :b))))
      (define-class (Two String :k => Supplies :k))")
    (let ((probes nil))
      (alexandria:map-permutations
       (lambda (order)
         (dolist (given '("Two String :k" "Supplies :k"))
           (let ((name (symbol-name (gensym "LEXICAL"))))
             (codegen-test-compile
              (format nil "(declare ~A (~A => Tag :k :a -> coalton/types:TypeScheme))
                           (define (~A _tag) (type-of (Tuple _tag (match _tag ~{~A~^ ~}))))" name given name order))
             (push name probes))))
       '("((TSame) mk-two)" "((TStr) (Tuple (Some \"a\") None))" "((TBool) (Tuple None (Some True)))"))
      (codegen-test-compile
       "(define-instance (Two String Integer) (define mk-two (Tuple None None))) (define-instance (Supplies Integer))")
      (dolist (name probes)
        (is-scheme "(Tuple (Tag :k :a) (Tuple (Optional String) (Optional :a)))"
                   (format nil "(~A (the (Tag Integer Boolean) TBool))" name))))))

(deftest joint-result-choices-protect-caller-types ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (Tag :k :a)
        (declare TSame (Tag :x :x)) (declare TStr (Tag :k String)) (declare TBool (Tag :k Boolean)))
      (define-class (Two :x :y) (mk-two (Unit -> Tuple :x :y)))
      (define-instance (Two (Tuple :z (Optional String)) (Optional :z))
        (define (mk-two _) (error \"evaluated operand\")))")
    (alexandria:map-permutations
     (lambda (order)
       (let ((name (symbol-name (gensym "REPEATED"))))
         (codegen-test-compile
          (format nil "(declare ~A (Tag :k :a * :k -> coalton/types:TypeScheme))
                       (define (~A _tag _k) (type-of (Tuple _tag (match _tag ~{~A~^ ~}))))" name name order))
         (is-scheme "(Tuple (Tag :k :a) (Tuple (Tuple :k (Optional String)) (Optional :a)))"
                    (format nil "(~A TBool (the Integer 0))" name))))
     '("((TSame) (mk-two Unit))" "((TStr) (Tuple (Tuple _k (Some \"a\")) None))"
       "((TBool) (Tuple (Tuple _k None) (Some True)))"))))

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
          (let ((expected (codegen-test-eval (format nil "(~A True)" plain))))
            (is (= 2 (length (tc:ty-scheme-kinds expected))) "~A" body)
            (is-scheme expected (format nil "(~A True)" hidden))))))))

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
    (loop :for (call same-as) :in '(("(discarded True)" "(type-of Unit)")
                                    ("(supplied True)" "(type-of Unit)")
                                    ("(by-arm I (the Integer 0))" "(type-of Unit)")
                                    ("(missing True)" "(plain-missing True)")
                                    ("(independent True)" "(plain-independent True)")
                                    ("(old-output True True)" "(plain-old True True)")
                                    ("(keep True)" "(plain-keep True)"))
          :do (is-scheme (codegen-test-eval same-as) call))))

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
           (qual (tc:fresh-inst expected))
           (keyword (first (tc:function-ty-keyword-input-types (tc:qualified-ty-type qual))))
           (pred (first (tc:qualified-ty-predicates qual))))
      (is (eq (intern "DEC") (tc:ty-predicate-class pred)))
      (is (tc:ty= (tc:keyword-ty-entry-type keyword) (second (tc:ty-predicate-types pred))))
      (is-scheme expected "(describe-key True)"))))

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
    ;; One captured result type, not one per use.
    (is-scheme "(Tuple (Tuple :v :v) (Tuple String Boolean))" "(good I)")))

(deftest inherited-fd-facts-respect-possible-suppliers ()
  ;; A Pick dictionary for (Wrap :k) supplies View (Wrap x) only when x is :k,
  ;; so a View reflected from an arm keeps its output open, and an earlier arm
  ;; is not evidence at a later application site. The dictionary comes from a
  ;; refined given, beside an unrelated constructor given (outer-mark), or from
  ;; a constructor (by-constructor).
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (Wrap :k) (Wrap :k)) (define-type (Base :i) Base)
      (define-type (Tag :i :k) (declare AtWrap (Tag (Wrap :k) :k)))
      (define-type (Pair :i :k :p) (declare P (Pair (Wrap (Tuple :k :p)) :k :p)))
      (declare attach (Base :i * :k * :p -> Pair :i :k :p)) (define (attach _ _ _) (error \"unevaluated\"))
      (define-class (Pick :k :v (:k -> :v)))
      (define-class (Pick :k :v => View :k :v (:k -> :v)) (view (:k -> :v)))
      (define-instance (Pick (Wrap :k) :v => View (Wrap :k) :v) (define (view _) (error \"unevaluated\")))
      (define-type (PickTag :k :v) (declare MkPickTag (Pick (Wrap :k) :v => PickTag :k :v)))
      (define-class (Mark :a)) (define-instance (Mark Boolean))
      (define-type MarkW (declare MkMarkW (Mark Boolean => MarkW)))")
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
        (type-of (let ((f (fn (x) (match _tag ((AtWrap) (Tuple (view (Wrap x)) _v)))))) f)))
      (declare outer-mark (Pick :i :v => MarkW * Tag :i :k * :v -> coalton/types:TypeScheme))
      (define (outer-mark _mw _tag _v)
        (type-of (match _mw ((MkMarkW) (fn (x) (match _tag ((AtWrap) (Tuple (view (Wrap x)) _v))))))))
      (declare by-constructor (PickTag :k :v * :k * :v -> coalton/types:TypeScheme))
      (define (by-constructor _pt _k _v)
        (type-of (let ((f (fn (pt x) (match pt ((MkPickTag) (view (Wrap x)))))))
                   (Tuple _v (Tuple (f _pt _k) (f _pt True))))))
      (declare partial (Pick :i :v => Base :i * :v -> coalton/types:TypeScheme))
      (define (partial _base _v)
        (type-of (let ((f (fn (p x) (match (attach _base True p) ((P) (view (Wrap (Tuple x p))))))))
                   (fn (q) (Tuple _v (f q True))))))
      (declare repeated (Pick :i :v => Base :i * :k * :v -> coalton/types:TypeScheme))
      (define (repeated _base _k _v)
        (type-of (let ((f (fn (p x) (match (attach _base _k p) ((P) (view (Wrap (Tuple x p))))))))
                   (let ((g (fn (p) (f p p)))) (Tuple _v (g _k))))))")
    (dolist (call '("(describe (the (Tag (Wrap Integer) Integer) AtWrap) \"v\")"
                    "(describe-outer (the (Tag (Wrap Integer) Integer) AtWrap) \"v\")"
                    "(describe-local (the (Tag (Wrap Integer) Integer) AtWrap) \"v\")"
                    "(outer-mark MkMarkW (the (Tag (Wrap Integer) Integer) AtWrap) \"v\")"))
      (is-scheme "(View (Wrap :x) :r => :x -> Tuple :r :v)" call))
    (is-scheme "(View (Wrap :k) :r => Tuple :v (Tuple :r String))"
               "(by-constructor (the (PickTag String String) MkPickTag) \"k\" \"v\")")
    ;; The refined index mentions the operand's local variables only inside P.
    (is-scheme "(View (Wrap (Tuple Boolean :q)) :r => :q -> Tuple :v :r)"
               "(partial (the (Base (Wrap Boolean)) Base) \"s\")")
    (is-scheme "(View (Wrap (Tuple :k :k)) :r => Tuple :v :r)"
               "(repeated (the (Base (Wrap Boolean)) Base) (the Integer 1) \"s\")")
    ;; A local scheme instantiates its possible suppliers at each use.
    (let ((fn "(fn (p x) (match (attach _base _k p) ((P) (view (Wrap (Tuple x p))))))"))
      (dolist (args '(("typed" "(the Integer 1)" "(View (Wrap (Tuple :k Integer)) :r => Tuple :v (Tuple :r String))")
                      ("numeric" "1" "((Num :p) (Num :q) (View (Wrap (Tuple :k :p)) :r) => Tuple :v (Tuple :r String))")))
        (destructuring-bind (label arg signature) args
          (dolist (case `(("inline" ,(format nil "(let ((a (~A ~A _k)) (b (~A ~A True))) (Tuple a b))" fn arg fn arg))
                          ("local" ,(format nil "(let ((f ~A)) (Tuple (f ~A _k) (f ~A True)))" fn arg arg))))
            (let ((name (format nil "~A-~A" (first case) label)))
              (codegen-test-compile
               (format nil "(declare ~A (Pick :i :v => Base :i * :k * :v -> coalton/types:TypeScheme))
                            (define (~A _base _k _v) (type-of (Tuple _v ~A)))" name name (second case)))
              (is-scheme signature (format nil "(~A (the (Base (Wrap Boolean)) Base) (the Integer 1) \"s\")" name)))))))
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
           ;; Unlike a callable declaration, a reflected scheme may describe a predicate-only key.
           (is-scheme "(View (Wrap :k) :r => Tuple :v (Tuple :r String))"
                      "(applied (the (Tag (Wrap Integer) Integer) AtWrap) (the Integer 0) \"v\")")
        (delete-file source)
        (delete-file fasl)))
    (is-scheme "(:x -> String)" "(type-of (fn (x) (view (Wrap x))))")))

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
      (is-scheme "Unit" call))
    (is-scheme "String" "(local-text I (the Integer 1))")))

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
    ;; An initializer without a Render dictionary is rejected.
    (is-tc-error ("Explicit type is missing inferred predicate" "Render Integer")
      (codegen-test-inspect
       "(declare missing (Fetch :k :v => Tag :k * :k -> String))
        (define (missing tag k) (match tag ((I) (let ((text (render k (fetch k)))) text))))"))
    (codegen-test-compile
     "(overlap) (define-instance (Render Integer String) (define (render _ v) v))
      (define-instance (Fetch Integer String) (define (fetch _) \"private\"))
      (define-instance (Bundle Integer))")
    (dolist (name '("implicit" "declared" "dynamic" "initial"))
      (is-scheme "String" (format nil "(reflect-~A I (the Integer 1))" name))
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
        (loop :for (name type) :in '(("applied" "(Step Integer Boolean => Integer)")
                                     ("unapplied" "((Step Integer :k) (ReadKey :k :v) => :k -> :v)"))
              :do (is-scheme type (format nil "(~A OtherTag (the Integer 1))" name) :env basis))))))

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
    (dolist (case '(("implicit" "(let ((v ~A)) v)") ("declared" "(let ((declare v Integer) (v ~A)) v)")
                    ("initial" "(rec again ((v ~A)) v)") ("dynamic" "(dynamic-bind ((*coordinate* ~A)) *coordinate*)")))
      (let ((fn (format nil "(fn (p) ~A)" (format nil (second case) "(progn (same-conv (the Integer 1) p) (.px p))"))))
        (codegen-test-compile (format nil "(declare ~A (Num :n => :n -> Integer))
                                           (define (~A _n) (~A (Point 5)))" (first case) (first case) fn))
        (is (= 5 (codegen-test-eval (format nil "(~A (the Integer 0))" (first case)))))
        (is-scheme "(Point -> Integer)" (format nil "(type-of ~A)" fn))))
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
      ;; A late application has no ReadKey dictionary from a past arm.
      (is-tc-error (nil "ReadKey Boolean String")
        (codegen-test-inspect
         (format nil "(declare ordinary (ReadKey :a String => Tag :a -> String))
                      (define (ordinary _tag) (~A True))" fn)))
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
      (loop :for (name type) :in '(("late" "(ReadKey Boolean String => String)") ("within" "String")
                                   ("late-global" "Integer") ("independent" "(Touch :y => :y -> Integer)")
                                   ("bo" "(Touch Boolean => Unit)") ("ob" "(Touch Boolean => Unit)"))
            :do (is-scheme type (format nil "(~A (the (Tag Integer) O))" name) :env basis)))))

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
      (is-scheme "(Step Integer Boolean => Integer)" call))))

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
      (loop :for (call type) :in '(("(capture True)" "(Conv Integer :p => Unit)")
                                   ("(rank-arm O (the Integer 0))" "(Step Integer Boolean => Integer)"))
            :do (is-scheme type call :env basis)))))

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
      ;; One key cannot have two outputs.
      (is-tc-error ("Context conflicts with functional dependencies")
        (codegen-test-inspect
         (format nil "(declare bad (Tag :a -> coalton/types:TypeScheme))
                      (define (bad _tag) (type-of (fn (x) ~A)))"
                 (format nil (second shape) "(the Integer (get-val x))" "(the String (get-val x))"))))
      (codegen-test-compile
       (format nil "(declare ~A (Tag :a -> coalton/types:TypeScheme))
                    (define (~A _tag) (type-of (fn (x) ~A)))" (first shape) (first shape)
               (format nil (second shape) "(the Point (get-val x))" "(.px (get-val x))")))
      ;; A wanted field determines its peer.
      (is-scheme "(Keyed :k Point => :k -> Unit)" (format nil "(~A I)" (first shape))))
    (flet ((repeated (second value)
             (format nil "(declare two (Tag :a * :p -> coalton/types:TypeScheme))
                          (define (two _tag _p) (type-of (fn (k)
                            (if True (pair-at k) (Tuple _p _p))
                            (match _tag ((I) (the (Tuple Integer ~A) (pair-at k)))
                                        ((O) (Tuple (the Integer 0) ~A))))))" second value)))
      ;; One captured type cannot be both Integer and String.
      (is-tc-error ("Context conflicts with functional dependencies")
        (codegen-test-inspect (repeated "String" "\"s\"")))
      (codegen-test-compile (repeated "Integer" "(the Integer 0)"))
      ;; The caller's type is not specialized.
      (is-scheme "((PairAt :k Integer Integer) (PairAt :k :p :p) => :k -> Tuple Integer Integer)" "(two I True)"))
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
    (loop :for (name type) :in '(("delayed" "(Keyed Boolean Point => Tuple Point Integer)")
                                 ("shared" "(Keyed :k Integer => :k * Integer -> Unit)")
                                 ("independent" "((Keyed :k Integer) (Keyed :j String) => :k * :j -> String)"))
          :do (is-scheme type (format nil "(~A I)" name)))))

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
          ;; The three wanteds are pairwise compatible but jointly inconsistent.
          (is-tc-error ("Context conflicts with functional dependencies")
            (codegen-test-inspect (program body))))
        (codegen-test-compile (program (format nil "(progn ~A ~A (if True (pair-at k) (Tuple _r (the Integer 0))) Unit)" a b)))
        ;; No trial equation escapes into the scheme.
        (is-scheme "((PairAt :k :p :p) (PairAt :k Integer :q) (PairAt :k :r Integer) => :k -> Unit)"
                   "(observe O True \"q\" #\\r)")))))

(deftest hypothetical-keys-can-disprove-but-not-improve-a-context ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Force :a :b (:a -> :b)) (force-ty (:a * :b -> Unit)))
      (define-class (Keyed :k :v (:k -> :v)) (get-val (:k -> :v)))")
    (flet ((program (first second)
             (format nil "(declare observe (:p -> coalton/types:TypeScheme))
                          (define (observe _p) (type-of (fn (x)
                            (force-ty Unit _p) ~A (force-ty Unit (the Integer 0)) ~A Unit)))" first second)))
      ;; The first dependency forces the other two keys to agree.
      (is-tc-error ("Context conflicts with functional dependencies")
        (codegen-test-inspect (program "(the String (get-val _p))" "(the Boolean (get-val (the Integer 0)))")))
      (codegen-test-compile (program "(if True x (get-val _p))" "(the Boolean (get-val (the Integer 0)))"))
      ;; A hypothetical key does not choose x.
      (is-scheme "((Force Unit :p) (Force Unit Integer) (Keyed :p :x) (Keyed Integer Boolean) => :x -> Unit)"
                 "(observe True)"))))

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
    ;; Only the receiver improves.
    (is-scheme "((Keyed :k (Tuple :p Point)) (Keyed :k (Tuple Integer Point)) => :k * Point -> Integer)"
               "(field I True)")))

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
    (is-scheme "Unit" "(outside True)")
    (is-scheme "(:p -> Unit)" "(type-of (fn (x) (accept x (fn (_q) Unit))))")))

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
    (codegen-test-compile
     "(define-instance (Keyed Integer String) (define (get-val _) \"text\"))
      (define-instance (HiddenKeyed Integer))")
    ;; The scheme keeps the link to the caller's dictionary.
    (is-scheme "((Keyed :k :v) (UseVal :v) => Unit)" "(reflect-outer (the Integer 1))")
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
    (is-scheme "Integer" "(let-cb)")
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
      ;; A field of a captured receiver cannot depend on the callback binder.
      (is-tc-error ("Ambiguous accessor")
        (codegen-test-inspect (format nil "(define (bad) ~A)" body))))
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

(deftest route-aliases-wait-for-independent-keys ()
  ;; Each probe routes the caller's key :k and a local alias d through Route
  ;; to the Point receiver x. However the uses are ordered, split into arms
  ;; or mixed with unrelated lookups, the reflected scheme keeps x a Point
  ;; and leaves the alias chain to the caller. Instances exist only after
  ;; every scheme has been captured.
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Point (px Integer)) (define-type OnlyI (declare OnlyI OnlyI))
      (define-type (Tag :a) (declare I (Tag Integer)) (declare O (Tag :a)))
      (define-class (Route :a :b (:a -> :b)) (route (:a * :b -> Unit)))
      (define-class (Noise :a :b (:a -> :b)) (noise (:a * :b -> Unit)))
      (define-class (Link :a :b (:a -> :b)) (link-at (:a * :b -> Unit)))
      (declare poly-consumer (forall (:d :u) (:d * :u -> ((forall (:q) (:q -> Tuple :d :u)) -> Unit))))
      (define (poly-consumer _ _) (fn (_) Unit))
      (declare multi-hop ((Route :k :p) (Route Unit Boolean) => :k * :p -> coalton/types:TypeScheme))
      (define (multi-hop _k _p)
        (type-of (fn (x d) (route _k x) (route Unit d) (route d x) (route True (Point 1)) (.px x))))
      (declare by-arm ((Route :k :p) (Route Unit Boolean) => Tag :a * :k * :p -> coalton/types:TypeScheme))
      (define (by-arm _tag _k _p)
        (type-of (fn (x d)
          (let ((u (route _k x))) u) (route Unit d)
          (match _tag ((I) (progn (route d x) (route True (Point 1)))) ((O) Unit))
          (.px x))))
      (declare alias-only (Route :k :p => :k * :p -> coalton/types:TypeScheme))
      (define (alias-only _k _p) (type-of (fn (x) (route _k x) x)))")
    (let ((cases
            '(("plain" "(x d)" "(route _k x) (route Unit d) (route d x) (route _j (Point 1))"
               "((Route :k Point) (Route :j Point) => Point * :j -> Integer)")
              ("together" "(x d)" "(route _k x) (route Unit d)
                                   (match OnlyI ((OnlyI) (route d x) (route _j (Point 1))))"
               "((Route :k Point) (Route :j Point) => Point * :j -> Integer)")
              ("separate" "(x d)" "(route _k x) (match OnlyI ((OnlyI) (route Unit d)))
                                   (match OnlyI ((OnlyI) (route d x) (route _j (Point 1))))"
               "((Route :k Point) (Route :j Point) => Point * :j -> Integer)")
              ("reordered" "(x d)" "(match OnlyI ((OnlyI) (route _j (Point 1)) (route d x)))
                                    (match OnlyI ((OnlyI) (route Unit d))) (route _k x)"
               "((Route :k Point) (Route :j Point) => Point * :j -> Integer)")
              ("with-noise" "(x d)" "(route _k x) (route Unit d) (route d x) (route _j (Point 1)) (noise x d)"
               "((Route :k Point) (Route :j Point) (Noise Point :j) => Point * :j -> Integer)")
              ("noise-reversed" "(x d)" "(noise x d) (route _j (Point 1)) (route d x) (route Unit d) (route _k x)"
               "((Route :k Point) (Route :j Point) (Noise Point :j) => Point * :j -> Integer)")
              ("noise-separate" "(x d)" "(match OnlyI ((OnlyI) (route _k x))) (route Unit d)
                                         (match OnlyI ((OnlyI) (route d x) (route _j (Point 1)))) (noise x d)"
               "((Route :k Point) (Route :j Point) (Noise Point :j) => Point * :j -> Integer)")
              ("chain" "(x d e)" "(route _k x) (route Unit d) (route d e) (route _j True)
                                  (route e x) (route True (Point 1)) (noise x d)"
               "((Route :k Point) (Route :j Boolean) (Route Boolean Point) (Noise Point :j) => Point * :j * Boolean -> Integer)")
              ("split-chain" "(x d e)" "(noise x d) (route e x) (route True (Point 1))
                                        (match OnlyI ((OnlyI) (route _j True) (route d e)))
                                        (route Unit d) (route _k x)"
               "((Route :k Point) (Route :j Boolean) (Route Boolean Point) (Noise Point :j) => Point * :j * Boolean -> Integer)")
              ;; Unchanged output components do not order the aliases.
              ("links" "(x d u)" "(route _k x) (route Unit d) (route d x) (route _j (Point 1))
                                  (link-at x (Tuple d u)) (link-at _p (Tuple d True))"
               "((Route :k Point) (Route :j Point) (Link Point (Tuple :j :u)) (Link :p (Tuple :j Boolean))
                 => Point * :j * :u -> Integer)")
              ("callbacks" "(x d u)" "(route _k x) (route Unit d) (route d x) (route _j (Point 1))
                                      (link-at x (poly-consumer d u)) (link-at _p (poly-consumer d True))"
               "((Route :k Point) (Route :j Point) (Link Point ((forall (:q) (:q -> Tuple :j :u)) -> Unit))
                 (Link :p ((forall (:q) (:q -> Tuple :j Boolean)) -> Unit)) => Point * :j * :u -> Integer)"))))
      (loop :for (name lambda-list body) :in cases
            :do (codegen-test-compile
                 (format nil "(declare ~A ((Route :k :p) (Route Unit :j) => :k * :p * :j -> coalton/types:TypeScheme))
                              (define (~A _k _p _j) (type-of (fn ~A ~A (.px x))))" name name lambda-list body)))
      (codegen-test-compile
       "(define-instance (Route Char String) (define (route _ _) Unit))
        (define-instance (Route Unit Boolean) (define (route _ _) Unit))")
      (loop :for (name nil nil type) :in cases
            :do (is-scheme type (format nil "(~A #\\a \"s\" True)" name)))
      ;; A supplied output alias waits for the independent wanteds.
      (dolist (call '("(multi-hop #\\a \"p\")" "(by-arm I #\\a \"p\")"))
        (is-scheme "((Route :k Point) (Route Boolean Point) => Point * Boolean -> Integer)" call))
      (is-scheme "(:p -> :p)" "(alias-only #\\a \"p\")"))))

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
    (loop :for (name type) :in '(("KEEP-INTEGERS" "(Optional Integer -> Optional Integer)")
                                 ("KEEP-INDEPENDENT" "(Optional :a -> Tuple (Tuple (Optional :a) Boolean) (Tuple (Optional :a) String))"))
          :do (is-scheme type (intern name)))
    (codegen-test-inspect "(declare *supply* (forall (:h) (Unit -> Optional :h))) (define *supply* (fn (_) None))")
    ;; A captured element type is not universally quantified.
    (is-tc-error ("Dynamic binding does not preserve variable type")
      (codegen-test-inspect
       "(define (rebind x)
          (dynamic-bind ((*supply* (fn (_) (fold (fn (acc row) (if True acc (.item row))) x [(Bin None)]))))
            Unit))"))))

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
    (loop :for (name type) :in '(("ADD-CAPTURED" "(Optional Integer -> Integer)")
                                 ("NESTED-CAPTURE" "(Optional Boolean -> Optional Boolean)")
                                 ("GROUND-KEY" "(ReadAt Unit :v => :x -> Tuple :x (Tuple (Tuple Boolean :v) (Tuple Char :v)))"))
          :do (is-scheme type (intern name)))))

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
    (codegen-test-compile
     "(define-instance (FindKey Char Boolean) (define (find-at _ _) Unit))
      (define-instance (ReadKey Boolean Point) (define (read-at _ _) Unit))
      (define-instance (FirstKey Unit String) (define (first-at _) \"left\"))
      (define-instance (SecondKey Unit Char) (define (second-at _) #\\r))")
    ;; The independent Point must not discharge either arm.
    (is-scheme "((FirstKey :v Point) (SecondKey :v Point) (Noise Point :i) => Tag :t * :v * :i -> Integer)"
               "(describe-arms #\\k True Unit \"left\" #\\r)")))

(deftest a-ready-cycle-releases-its-comparison-key-first ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Row (px Integer))
      (define-class (Route :a :b (:a -> :b)) (route (:a * :b -> Unit)))
      (declare cycle-of-three ((Route :u1 :j) (Route :u2 :q) (Route :u3 :p) => :u1 * :j * :u2 * :q * :u3 * :p -> coalton/types:TypeScheme))
      (define (cycle-of-three _u1 _j _u2 _q _u3 _p)
        (type-of (fn (d e x) (route _u1 d) (route _u2 e) (route _u3 x)
                  (route d e) (route _j True) (route e x) (route True (Row 1)) (route x d) (.px x))))")
    (codegen-test-compile
     "(define-instance (Route Unit Char) (define (route _ _) Unit))
      (define-instance (Route Char String) (define (route _ _) Unit))
      (define-instance (Route String Boolean) (define (route _ _) Unit))")
    ;; No output may be committed before its key.
    (is-scheme "((Route :u2 Boolean) (Route :u3 Row) (Route :j Boolean) (Route Boolean Row) (Route Row :j)
                 => :j * Boolean * Row -> Integer)"
               "(cycle-of-three Unit #\\j #\\a \"q\" \"k\" True)")))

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
    ;; The caller's list is neither defaulted nor generalized.
    (is-scheme "(Optional (List Integer) -> List Integer)" (intern "PREPEND-ZERO"))
    (is-scheme "(Optional (List Integer) -> Optional (List Integer))" (intern "AFTER-FIELD"))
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
    (dolist (name '("ITEMS-LAST" "ITEMS-FIRST"))
      (is-scheme "(Boolean -> Boolean)" (intern name)))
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
    (codegen-test-compile "(define-instance (Route Unit Char) (define (route _ _) Unit))
                           (define-instance (Route Char String) (define (route _ _) Unit))
                           (define-instance (Route String Integer) (define (route _ _) Unit))")
    ;; A partially known compound key must not change the public scheme.
    (is-scheme "((Route Char Boolean) (Route String Row) (Route :j Boolean) (Route Boolean Row)
                 (Route Row :j) (Route (Tuple Boolean Row) Boolean) (Route (Tuple :q :p) Boolean)
                 => :j * Boolean * Row -> Integer)"
               "(inspect-keys #\\j \"q\" (the Integer 0))")))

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
      (is-scheme (format nil "(Route ~A (List :a) => :a -> Boolean)" (second case)) (intern (first case))))
    (codegen-test-compile
     "(define-instance (Route (coalton/seq:Seq Unit) (List Integer))
        (define (route _ xs) (== xs (Cons 37 Nil))))")
    (is (codegen-test-eval "(noinline (forward (the Integer 37)))"))
    (is (not (codegen-test-eval "(backward (the Integer 0))")))))

(deftest builder-defaults-yield-to-competing-route-keys ()
  ;; A collection literal of Strings could default to Phantom Integer, but a
  ;; Route key needs its element to be the Integer 17. One builder default can
  ;; rule out a competing one, and a compound key can exclude a conflicting
  ;; builder, whichever argument holds the competing literal.
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct (Phantom :a) (n Integer))
      (define-instance (FromItemizedCollection (Phantom Integer) String (List String))
        (define (begin-collection-builder _ _) Nil)
        (define (adjoin-to-collection-builder _ acc _ s) (Cons s acc))
        (define (finalize-collection-builder _ _) (Phantom 9)))
      (define-class (Route :k :v (:k -> :v)) (route (:k * :v -> Integer)))
      (declare second-of (:f :a * :g :a * :a -> :g :a)) (define (second-of _ ys _) ys)
      (declare first-of (:g :a * :f :a * :a -> :g :a)) (define (first-of ys _ _) ys)
      (declare hold (:f :a * :a -> Unit)) (define (hold _ _) Unit)
      (declare tie (:g :a * :a -> :g :a)) (define (tie xs _) xs)")
    (dolist (case '(("left-first" "(second-of [(the Integer 17)] [\"s\"] x)")
                    ("right-first" "(first-of [\"s\"] [(the Integer 17)] x)")))
      (codegen-test-compile
       (format nil "(define (~A x k) (route (Tuple x k) (Phantom 13)) (route (Tuple (the Integer 37) k) ~A))"
               (first case) (second case))))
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
        (is-scheme scheme (intern name))))
    (codegen-test-compile
     "(define-instance (Route (Tuple Integer Char) (Phantom Integer)) (define (route _ v) (.n v)))
      (define-instance (Route (Tuple Integer (Tuple String Char)) (Phantom Integer)) (define (route _ v) (.n v)))
      (define-instance (Route (Tuple (Tuple Integer (coalton/seq:Seq Boolean)) Char) (Phantom Integer)) (define (route _ v) (.n v)))")
    (check-evaluations '((9 "(left-first (the Integer 1) #\\c)")
                         (9 "(noinline (right-first (the Integer 1) #\\c))")
                         (13 "(two-elements 1 \"s\" #\\c)")
                         (9 "(noinline (element-and-head 1 #\\c))")))))

(deftest an-association-default-can-wait-for-a-joint-key ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Route :a :b :v (:a :b -> :v)) (route (:a * :b * :v -> Boolean)))
      (declare pick (:f :a * :g :a * :a -> :g :a)) (define (pick _ ys _) ys)
      (define (backward x m) (route \"\" (coalton/seq:singleton True) (pick [\"\"] [True => \"built\"] x)) (route x [True] m))
      (define (forward x m) (route x [True] m) (route \"\" (coalton/seq:singleton True) (pick [\"\"] [True => \"built\"] x)))")
    ;; The association type belongs to the caller.
    (dolist (name '("FORWARD" "BACKWARD"))
      (is-scheme "((Route String (coalton/seq:Seq Boolean) (:g String))
                   (FromItemizedAssociation (:g String) Boolean String :s) => String * :g String -> Boolean)"
                 (intern name)))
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

(deftest a-builder-key-follows-element-equations-in-both-directions ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(declare tag-with (:f :a * :a -> :f :a)) (define (tag-with c _) c)
      (define-class (Route :k :v (:k -> :v)) (route (:k * :v -> Boolean)))
      (define (via-element x y v k)
        (tag-with [y] v) (tag-with [v] (the Integer 0))
        (route (Tuple y k) (Cons x Nil)) (route (Tuple (the Integer 0) k) [x]))")
    (is-scheme "(Route (Tuple Integer :k) (List :a) => :a * Integer * Integer * :k -> Boolean)" (intern "VIA-ELEMENT"))
    (codegen-test-compile "(define-instance (Route (Tuple Integer Char) (List String)) (define (route _ xs) (== xs [\"a\"])))")
    (is (codegen-test-eval "(noinline (via-element \"a\" 1 2 #\\k))"))
    (is (not (codegen-test-eval "(via-element \"b\" 1 2 #\\k)")))))

(deftest a-bidirectional-dependency-defaults-the-comparison-key-first ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Bi :k :v (:k -> :v) (:v -> :k)) (rel (:k * :v -> Boolean)))
      (define (forward a b) (rel [a] [b]) (rel (coalton/seq:singleton a) (Cons b Nil)))
      (define (backward a b) (rel (coalton/seq:singleton a) (Cons b Nil)) (rel [a] [b]))")
    (dolist (name '("FORWARD" "BACKWARD"))
      (is-scheme "(Bi (coalton/seq:Seq :a) (List :b) => :a * :b -> Boolean)" (intern name)))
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
    (is-scheme "(Integer * Boolean * String * Tuple Integer Boolean -> Boolean)" (intern "FORWARD"))
    (is (codegen-test-eval "(noinline (forward 1 True \"ok\" (Tuple 0 False)))"))
    (is (not (codegen-test-eval "(forward 1 True \"no\" (Tuple 0 False))")))))

(deftest literal-keys-can-determine-association-elements ()
  ;; Each association literal takes its element type from a lookup whose key
  ;; is complete only once another literal's head is chosen: directly,
  ;; through an intermediate literal head, or through a literal in a later
  ;; argument that is still pending.
  (with-codegen-test-environment
    (codegen-test-compile
     "(declare tie (:f :a * :a -> :f :a)) (define (tie c _) c)
      (define-class (Rel :k :m (:k -> :m)) (relate (:k * :m -> Unit)))
      (define (direct y k)
        (relate (Tuple [Unit] k) y)
        (relate (Tuple (coalton/seq:singleton Unit) k) True)
        (tie [\"k\" => True] y))
      (define-class (Step :m :y (:m -> :y)) (step (:m * :y -> Unit)))
      (define-instance (Step (List Boolean) Boolean) (define (step _ _) Unit))
      (declare relay ((Rel :k :m) (Step :m :y) => :k * :m * :y -> Unit))
      (define (relay k m y) (relate k m) (step m y))
      (define (intermediate y k) (relay (Tuple [Unit] k) [True] y)
        (relate (Tuple (coalton/seq:singleton Unit) k) (Cons True Nil))
        (tie [\"k\" => True] y))
      (define-class (Lookup :k :v (:k -> :v)) (lookup-at (:k * :v -> Unit)))
      (define-class (Joint :o :b :e (:o :b -> :e)) (joint (:o * :b * :e -> Unit)))
      (define-instance (Joint Boolean (coalton/seq:Seq Unit) Boolean) (define (joint _ _ _) Unit))
      (declare last-of (Unit * Unit * :a -> :a)) (define (last-of _ _ x) x)
      (define (pending o e k)
        (last-of (progn (lookup-at (Tuple [Unit] k) o) (lookup-at (Tuple (coalton/seq:singleton Unit) k) True))
                 (joint o [Unit] e) (tie [\"k\" => True] e)))")
    (loop :for (name type)
            :in '(("DIRECT" "((Rel (Tuple (coalton/seq:Seq Unit) :k) Boolean)
                              (FromItemizedAssociation (:f Boolean) String Boolean :s) => Boolean * :k -> :f Boolean)")
                  ("INTERMEDIATE" "((Rel (Tuple (coalton/seq:Seq Unit) :k) (List Boolean))
                                    (FromItemizedAssociation (:f Boolean) String Boolean :s) => Boolean * :k -> :f Boolean)")
                  ("PENDING" "((Lookup (Tuple (coalton/seq:Seq Unit) :k) Boolean)
                               (FromItemizedAssociation (:f Boolean) String Boolean :s)
                               => Boolean * Boolean * :k -> :f Boolean)"))
          :do (is-scheme type (intern name)))
    (codegen-test-compile
     "(define-struct (Slot :a) (item :a))
      (define-instance (FromItemizedAssociation (Slot Boolean) String Boolean Boolean)
        (define (begin-association-builder _ _) False)
        (define (adjoin-to-association-builder _ _ _ k b) (and (== k \"k\") b))
        (define (finalize-association-builder _ b) (Slot b)))
      (define-instance (Rel (Tuple (coalton/seq:Seq Unit) Char) Boolean) (define (relate _ _) Unit))
      (define-instance (Rel (Tuple (coalton/seq:Seq Unit) Unit) (List Boolean)) (define (relate _ _) Unit))
      (define-instance (Lookup (Tuple (coalton/seq:Seq Unit) Char) Boolean) (define (lookup-at _ _) Unit))")
    (dolist (call '("(direct False #\\c)" "(intermediate False Unit)" "(pending False False #\\a)"))
      (is (codegen-test-eval (format nil "(.item (the (Slot Boolean) (noinline ~A)))" call)) "~A" call))))

(deftest repeated-bidirectional-calls-keep-the-same-collection-types ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Bi :k :v (:k -> :v) (:v -> :k)) (rel (:k * :v -> Boolean)))
      (define (twice a b) (rel [a] [b]) (rel [a] [b]) (rel (coalton/seq:singleton a) (Cons b Nil)))
      (declare supplied (Bi (coalton/seq:Seq :a) (List :b) => :a * :b -> Boolean))
      (define (supplied a b) (rel [a] [b]) (rel [a] [b]))")
    (dolist (name '("TWICE" "SUPPLIED"))
      (is-scheme "(Bi (coalton/seq:Seq :a) (List :b) => :a * :b -> Boolean)" (intern name)))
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
    (is-scheme "((PairAt (coalton/seq:Seq :p) (coalton/seq:Seq :q) (List :z))
                 (ReadAt (coalton/seq:Seq :z) (List :y)) (ReadAt (List :z) (coalton/seq:Seq :y))
                 => :p * :q * :z * :z * :y -> Boolean)"
               (intern "READ-THROUGH"))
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

(deftest builder-outputs-can-agree-through-another-literals-element ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Bi :k :v (:k -> :v) (:v -> :k)) (rel (:k * :v -> Boolean)))
      (define-class (Sink :v :w (:v -> :w)) (sink (:v * :w -> Unit)))
      (declare tie (:f :e * :e -> :f :e)) (define (tie xs _) xs)
      (define (chained a b y z)
        (sink y (tie [a] z)) (rel [b] (Tuple [a] [a])) (rel [b] (Tuple (tie [z] y) [a]))
        (rel (Cons b Nil) (Tuple (coalton/seq:singleton a) (coalton/seq:singleton a))))")
    (is-scheme "((Sink :a (coalton/seq:Seq :a)) (Bi (List :b) (Tuple (coalton/seq:Seq :a) (coalton/seq:Seq :a)))
                 => :a * :b * :a * :a -> Boolean)"
               (intern "CHAINED"))
    (codegen-test-compile
     "(define calls (coalton/cell:new (the Integer 0)))
      (define-instance (Sink Integer (coalton/seq:Seq Integer)) (define (sink _ _) Unit))
      (define-instance (Bi (List String) (Tuple (coalton/seq:Seq Integer) (coalton/seq:Seq Integer)))
        (define (rel xs _) (coalton/cell:increment! calls) (== xs [\"ok\"])))")
    (is (codegen-test-eval "(noinline (chained (the Integer 1) \"ok\" 2 3))"))
    (is (= 3 (codegen-test-eval "(coalton/cell:read calls)")))))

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
    (is-scheme "((PairAt (coalton/seq:Seq :p) (coalton/seq:Seq :q) (Tuple (List Unit) :z))
                 (ReadAt (coalton/seq:Seq :z) (List :y)) (ReadAt (List :z) (coalton/seq:Seq :y))
                 => :p * :q * :z * :z * :y -> Boolean)"
               (intern "READ-THROUGH"))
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
    (is-scheme "((LeftAt (Tuple (coalton/seq:Seq Unit) :k1) Boolean) (RightAt (Tuple (coalton/seq:Seq Unit) :k2) String)
                 (FromItemizedCollection (:f Boolean) String :s) => String * Boolean * :k1 * :k2 -> :f Boolean)"
               (intern "BUILD"))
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
    (dolist (name '("BUILD" "BUILD-FIRST"))
      (is-scheme "((Look (Tuple (coalton/seq:Seq Unit) :k) Boolean)
                   (FromItemizedCollection (:f (Tuple String Boolean)) Boolean :s)
                   => Boolean * Tuple String Boolean * :k -> Tuple (coalton/seq:Seq (Tuple String Boolean)) (:f (Tuple String Boolean)))"
                 (intern name)))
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
    (is-scheme "((Look (Tuple (coalton/seq:Seq Unit) :k) (Wrap Boolean))
                 (FromItemizedCollection (:f (Wrap (Tuple String Boolean))) (Wrap Boolean) :s) =>
                 Wrap Boolean * Tuple String Boolean * :k -> Tuple (coalton/seq:Seq (Tuple String Boolean)) (:f (Wrap (Tuple String Boolean))))"
               (intern "BUILD"))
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
  ;; A joint builder priority outlives the last field, whether the field is
  ;; read in a plain body, a rec initializer, or a rec body.
  (let ((body "((fn (p _ _ _) p) (Tuple (tie [\"k\" => True] y) (tie [v] y)) (.n v)
                (lookup-at (Tuple [Unit] k) v) (lookup-at (Tuple (coalton/seq:singleton Unit) k) (Tag 1)))")
        (signature "((Look (Tuple (coalton/seq:Seq Unit) :k) Tag) (FromItemizedCollection (:f (Tuple String Boolean)) Tag :s)
                     => Tag * Tuple String Boolean * :k -> Tuple (coalton/seq:Seq (Tuple String Boolean)) (:f (Tuple String Boolean)))"))
    (check-coalton-types
     (format nil "(define-struct Tag (n Integer)) (define-class (Look :k :v (:k -> :v)) (lookup-at (:k * :v -> Unit)))
                  (declare tie (:f :a * :a -> :f :a)) (define (tie c _) c)
                  (define (build v y k) ~A)
                  (define (from-init v y k) (rec go ((r ~A)) r))
                  (define (from-body v y k) (rec go ((again True)) (if again (go False) ~A)))" body body body)
     (cons "build" signature) (cons "from-init" signature) (cons "from-body" signature))))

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
    (dolist (code '("(noinline (probe Refl Caller True))"
                    "(probe (the (Same String (Tuple Caller Unit)) Nope) Caller False)"
                    "(wanted-only (the (Same String (Tuple Unit Char)) Nope) Caller False)"
                    "(no-given Caller)"))
      (is-scheme "(Tuple (List String) (coalton/seq:Seq String))" code))
    (is (codegen-test-eval "(== (noinline (use-caller Caller)) (Tuple (Cons \"ok\" Nil) (coalton/seq:singleton \"ok\")))"))))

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
    (is-scheme "(Pick :m :g => Same :m (Tuple :t Unit) * :t * :u * :g -> Boolean)" "(inside)")))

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
    (codegen-test-compile "(define-instance (Route Unit Char) (define (route _ _) Unit))
                           (define-instance (Route KeyF Unit) (define (route _ _) Unit))
                           (define-instance (Route Char String) (define (route _ _) Unit))
                           (define-instance (Route String Integer) (define (route _ _) Unit))")
    ;; A partial key must not displace an enabled comparison.
    (is-scheme "((Route Char Boolean) (Route String Row) (Route Boolean Row) (Route :j Boolean)
                 (Cyc :j :i) (Cyc :i Boolean) (Cyc Row :j) (Cyc Boolean :i) (Cyc Unit :j) (Cyc :y :i)
                 (Side :j (Tuple :i Boolean)) (Side :i (Tuple :j Unit))
                 (Side (Tuple :j Row) (Tuple :i :y)) (Side (Tuple :j :p) (Tuple :i Boolean))
                 => :j * :i * Boolean * Row * Boolean * Unit * :y -> Integer)"
               "(inspect-cycle #\\j Unit \"q\" (the Integer 0))")))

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
        (is-scheme (format nil "((Route String (Box ~A)) ~A (Route (Tuple :j (Box ~A)) (Box ~A))
                                 (Route (Tuple :j :p) (Box :j)) => :j * Box ~A -> ~A)"
                           field extra field field field field)
                   (format nil "(~A #\\j (the Integer 2))" name))))))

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
    (codegen-test-compile "(define-instance (Start Char Boolean) (define (start-at _ _) Unit))
                           (define-instance (NextKey Boolean Char) (define (next-at _ _) Unit))
                           (define-instance (Alternate Char String) (define (alternate-at _ _) Unit))
                           (define-instance (Route Unit String) (define (route _ _) Unit))")
    ;; The downstream name must not be reflected too early.
    (is-scheme "((Alternate :v Char) (Route :j :w) (Route Char Boolean) (Route Boolean Point) (Route :k Point)
                 => :i * Char * Boolean * Point * :w -> Integer)"
               "(describe-path #\\u True #\\v \"j\" Unit \"p\")")))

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
    (codegen-test-compile "(define-instance (FindKey Char Boolean) (define (find-at _ _) Unit))
                           (define-instance (ReadKey Boolean Point) (define (read-at _ _) Unit))
                           (define-instance (OtherKey Char String) (define (other-at _ _) Unit))")
    ;; The unproved requirements remain.
    (is-scheme "((OtherKey :v Point) (Noise Point :i) => :i * Point -> Integer)"
               "(supplied #\\u True #\\v \"other\")")))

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
    (let ((i 0))
      (alexandria:map-permutations
       (lambda (uses)
         (let ((name (format nil "field~D" (incf i))))
           (codegen-test-compile (format nil "(declare ~A (:p -> coalton/types:TypeScheme))
                                 (define (~A _p) (type-of (fn (k x) ~{~A ~} (.px x))))" name name uses))
           (is-scheme "((Keyed :k :p) (Keyed :k Point) => :k * Point -> Integer)" (format nil "(~A True)" name))))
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
        (is-scheme signature (format nil "(~A \"opaque\")" name))))))

(deftest protected-result-trials-respect-value-arity ()
  (with-codegen-test-environment
    (codegen-test-compile "(define-class (Two :k :a :b (:k -> :a :b)) (use-two (:k * :a * :b -> Unit)))")
    (let ((given "(use-two Unit _f _f)")
          (other "(use-two Unit (fn () x) (fn () (values)))"))
      ;; One value and zero values cannot be the same result.
      (dolist (uses (list (list given other) (list other given)))
        (is-tc-error ("Context conflicts with functional dependencies")
          (codegen-test-inspect
           (format nil "(declare bad (forall ((:r Values)) ((Void -> :r) -> coalton/types:TypeScheme)))
                        (define (bad _f) (type-of (fn (x) ~{~A~^ ~})))" uses)))))))

(deftest supplied-fundeps-improve-independent-output-components ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Point (px Integer))
      (define-class (Keyed :k :v (:k -> :v)) (get-val (:k -> :v)))
      (declare given-field (Keyed :k (Tuple Integer Point) => :k * :p -> coalton/types:TypeScheme))
      (define (given-field _k _p) (type-of (fn (x) (if True (get-val _k) (Tuple _p x)) (.px x))))")
    (codegen-test-compile "(define-instance (Keyed Boolean (Tuple Integer Point))
                             (define (get-val _) (Tuple 0 (Point 1))))")
    ;; The independent field remains and the caller is not specialized.
    (is-scheme "(Keyed :k (Tuple :p Point) => Point -> Integer)" "(given-field True \"p\")")))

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
    ;; A parameter introduced by the initializer is not a captured receiver.
    (is-tc-error ("Ambiguous accessor")
      (codegen-test-inspect
       "(declare bad (Tag :a -> Integer))
        (define (bad tag) (match tag ((I) (rec again ((f (fn (u) (.px u)))) (f (Point 5)))) ((O) 0)))"))))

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
    ;; Evidence in another handler must not freeze p.
    (dolist (handler '(("catch" "Notified") ("resumable" "Retry")))
      (destructuring-bind (op ctor) handler
        (is-scheme "(Point -> Integer)"
                   (format nil "(type-of (fn (p) (~A 0 ((~A (Hidden _)) 0)
                                   ((~A (Mark)) (let ((v (progn (same-conv (the Integer 1) p) (.px p)))) v)))))" op ctor ctor))))))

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
      ;; A field on an unknown local receiver is not generalized.
      (is-tc-error ("Ambiguous accessor")
        (codegen-test-inspect (program "bad" "(let ((f (fn (u) (.px u)))) (f (Point 1)))"))))))

(deftest a-refined-index-is-not-a-caller-substitution ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (Base :i) Base)
      (define-type (Tag :i :a :p) (declare P (Tag (Tuple :a :p) Boolean :p)) (declare O (Tag :i :a :p)))
      (declare attach (Base :i * :a * :p -> Tag :i :a :p)) (define (attach _ _ _) (error \"unused\"))
      (define-class (Step :a :p (:a -> :p)) (step (:a * :p -> Unit)))
      (define-class (ReadKey :p :r (:p -> :r)) (read-key (:p -> :r)))")
    (codegen-test-compile
     "(define-instance (Step Boolean Integer) (define (step _ _) Unit))
      (define-instance (ReadKey Integer String) (define (read-key _) \"unused\"))
      (define-instance (ReadKey Boolean Integer) (define (read-key _) 99))
      (declare late (Base :i * :a -> coalton/types:TypeScheme))
      (define (late _base _a)
        (type-of (let ((f (fn (q) (match (attach _base _a q)
                                    ((P) (progn (step _a q) (read-key q))) ((O) (read-key q)))))) (f True))))")
    ;; The index mentions q only inside P.
    (is-scheme "(Step Boolean Boolean => Integer)" "(late (the (Base String) Base) False)")))

(deftest reflected-suppliers-follow-intermediate-outputs ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (Wrap :k) (Wrap :k)) (define-type (Mid :m) (Mid :m))
      (define-type (Tag :i :j :k :m) (declare AtWrap (Tag (Wrap :k) (Mid :m) :k :m)))
      (define-class (Step1 :k :m (:k -> :m)) (step1 (:k -> :m)))
      (define-class (Pick2 :m :v (:m -> :v)))
      (define-class (Pick2 :m :v => Step2 :m :v (:m -> :v)) (step2 (:m -> :v)))
      (define-instance (Pick2 (Mid :m) :v => Step2 (Mid :m) :v) (define (step2 _) (error \"unevaluated\")))")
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
    ;; Each keeps the second possible supplier.
    (dolist (name '("inside" "outside" "nested"))
      (is-scheme "((Step1 (Wrap :x) :m) (Step2 (Mid :m) :r) => :x -> Tuple :r :v)"
                 (format nil "(~A (the (Tag (Wrap Integer) (Mid Integer) Integer Integer) AtWrap) \"v\")" name)))
    ;; A fixed intermediate no longer depends on x.
    (is-scheme "(:x -> Tuple String :v)"
               "(fixed (the (Tag (Wrap Integer) (Mid Integer) Integer Integer) AtWrap) (the Integer 1) \"v\")")))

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
    ;; The two calls are reflected independently.
    (is-scheme "((Eq :s) (Bundle Integer Boolean) (Bundle Boolean Char)
                 => :s -> Tuple (Boolean -> Boolean) (Char -> Char))"
               "(describe I)")))

(deftest reflected-accessors-use-the-common-output-constructor ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct (Box :a) (amount Integer) (payload :a))
      (define-type (Wrap :k) (Wrap :k))
      (define-type (Tag :i :k) (declare AtWrap (Tag (Wrap :k) :k)))
      (define-class (Pick :k :v (:k -> :v)))
      (define-class (Fetch :k :v (:k -> :v)) (fetch (:k -> :v)))
      (define-instance (Pick :k :v => Fetch (Wrap :k) :v) (define (fetch _) (error \"unevaluated\")))")
    (codegen-test-compile
     "(define-instance (Pick (Wrap :k) (Box Boolean)))
      (declare describe (Pick :i (Box :a) => Tag :i :k * :a -> coalton/types:TypeScheme))
      (define (describe _tag _a)
        (match _tag ((AtWrap) (type-of (fn (x) (let b = (fetch (Wrap (Wrap x))))
                                               (Tuple (.amount b) (.payload b)))))))")
    (is-scheme "(Fetch (Wrap (Wrap :k)) (Box :a) => :k -> Tuple Integer :a)"
               "(describe (the (Tag (Wrap Integer) Integer) AtWrap) False)")))

(deftest missing-pattern-prerequisite-reports-the-constrained-use ()
  (with-codegen-test-environment
    (codegen-test-inspect
     "(define-class (Convert :a :b (:a -> :b)) (convert-value (:a -> :b)))
      (define-class (Conv :a :e :b (:a -> :b)) (conv (:a * :e -> :b)))
      (define-instance (Convert :a :b => Conv :a :e :b) (define (conv a _) (convert-value a)))
      (define-type Box (declare MkBox (:e -> Box)))")
    (let* ((c (is-tc-error ("Unknown instance" "Convert Integer Integer")
                (codegen-test-inspect
                 "(declare f (Box -> Integer))
                  (define (f bx) (match bx ((MkBox e) (conv (the Integer 1) e))))")))
           (location (and c (source:location (first (source:notes c))))))
      (when location
        (is (search "conv" (source:extract-source-text (source:location-source location)
                                                       (source:location-span location))))))))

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
    (dolist (name '("names-first" "hidden-first"))
      (is-scheme "(Tuple (Optional :r) :r)"
                 (format nil "(~A Refl (the Integer 1) (the (List String) Nil))" name)))))
