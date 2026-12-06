(in-package #:coalton-native-tests)

(coalton-toplevel
  (repr :transparent)
  (define-type (TransparentTypeTest :t)
    (TransparentTypeTest (coalton/lisparray:LispArray :t)))

  (declare complex-type-fn ((Complex :t) -> (Complex :t)))
  (define (complex-type-fn x) x)

  (declare complex-type-fn-1 ((Complex Double-Float) -> (Complex Double-Float)))
  (define (complex-type-fn-1 x) x)

  (declare lisp-array-fn ((coalton/lisparray:LispArray :t) -> :t))
  (define (lisp-array-fn x)
    (coalton/lisparray:aref x 0))

  (declare lisp-array-fn-1 ((coalton/lisparray:LispArray IFix) -> IFix))
  (define (lisp-array-fn-1 x)
    (coalton/lisparray:aref x 0))

  (declare transparent-type-fn ((TransparentTypeTest :t) -> :t))
  (define (transparent-type-fn (TransparentTypeTest x))
    (coalton/lisparray:aref x 0))

  (declare transparent-type-fn-1 ((TransparentTypeTest IFix) -> IFix))
  (define (transparent-type-fn-1 (TransparentTypeTest x))
    (coalton/lisparray:aref x 0))

  (repr :transparent)
  (define-type (TransparentHigherKinded :f :a)
    (TransparentHigherKinded (:f :a)))

  (declare transparent-higher-kinded-fn ((TransparentHigherKinded List :a) -> List :a))
  (define (transparent-higher-kinded-fn (TransparentHigherKinded x))
    x)

  (repr :transparent)
  (define-type (TransparentSecondParam :a :b)
    (TransparentSecondParamWrap (coalton/lisparray:LispArray :b)))

  (declare transparent-second-param-fn ((TransparentSecondParam UFix F64) -> F64))
  (define (transparent-second-param-fn (TransparentSecondParamWrap x))
    (coalton/lisparray:aref x 0))

  (define-type (LispArrayMultiTyvar :a :b))
  (declare lisp-array-multi-tyvar-fn ((coalton/lisparray:LispArray (LispArrayMultiTyvar :a :b)) -> (LispArrayMultiTyvar :a :b)))
  (define (lisp-array-multi-tyvar-fn x)
    (coalton/lisparray:aref x 0))

  (declare named-vars-fn ((Tuple :left :right) -> (Tuple :left :right)))
  (define (named-vars-fn pair)
    pair)

  (declare ordered-forall-fn (forall (:result :input) :input * :result -> :input))
  (define (ordered-forall-fn x _y)
    x)

  (declare nested-forall-fn (forall (:outer) (forall (:inner) :outer * :inner -> :outer)))
  (define (nested-forall-fn x _y)
    x)

  (define-class (NameTrackedClass :monad :state)
    (name-tracked-get (:monad :state)))

  (define-class (ExplicitMethodClass :wrapper)
    (explicit-method
      (forall (:item :result)
        ((:wrapper :item) -> (coalton/types:Proxy :item) -> (:item -> :result) -> :result))))

  (declare pretty-keyword-fn (Integer &key (:timeout Integer) (:extra Integer) -> Integer))
  (define (pretty-keyword-fn x &key (timeout 0) (extra 10))
    (+ x (+ timeout extra)))
  )

(in-package #:coalton-tests)

(defun parse-lisp-type-test-scheme (string)
  (let ((*package* (make-package "COALTON-LISP-TYPE-TEST-PACKAGE"
                                 :use '("COALTON" "COALTON-PRELUDE"))))
    (unwind-protect
         (let ((source (source:make-source-string string)))
           (with-open-stream (stream (source:source-stream source))
             (coalton-impl/typechecker:parse-ty-scheme
              (coalton-impl/parser:parse-qualified-type
               (coalton-impl/parser:with-coalton-reader-context stream
                 (eclector.concrete-syntax-tree:read stream))
               source)
              coalton-impl/entry:*global-environment*)))
      (delete-package *package*))))

(deftest test-lisp-types ()
  (let ((env coalton-impl/entry:*global-environment*))
    (labels ((coalton-type (name)
               (coalton-impl/typechecker/environment:type-entry-type
                (coalton-impl/typechecker/environment:lookup-type env name)))
             (coalton-type-of (value-name)
               (coalton-impl/typechecker/environment:lookup-value-type env value-name))
             (parsed-type (string)
               (coalton-impl/typechecker:qualified-ty-type
                (coalton-impl/typechecker:ty-scheme-type
                 (parse-lisp-type-test-scheme string))))
             (render-type (coalton-type)
               (let ((coalton-impl/settings:*coalton-print-unicode* nil))
                 (coalton-impl/typechecker:type-to-string coalton-type env)))
             (coalton-type-of-arg1 (value-name)
               (car (coalton-impl/typechecker/types:function-type-arguments
                     (coalton-type-of value-name))))
             (lisp-type (coalton-type)
               (coalton-impl/typechecker/lisp-type:lisp-type coalton-type env)))

      ;; Concrete type mappings
      (is (equal 'single-float (lisp-type (coalton-type 'coalton:F32))))
      (is (equal 'double-float (lisp-type (coalton-type 'coalton:F64))))

      ;; A few special cases
      (is (equal '(or number coalton/math/complex:complex)
                 (lisp-type (coalton-type-of-arg1 'coalton-native-tests::complex-type-fn))))
      (is (equal '(complex double-float)
                 (lisp-type (coalton-type-of-arg1 'coalton-native-tests::complex-type-fn-1))))
      (is (equal '(simple-array * (*))
                 (lisp-type (coalton-type-of-arg1 'coalton-native-tests::lisp-array-fn))))
      (is (equal '(simple-array fixnum (*))
                 (lisp-type (coalton-type-of-arg1 'coalton-native-tests::lisp-array-fn-1))))

      ;; Transparent type
      (is (equal 'function
                 (lisp-type (coalton-type-of 'coalton-native-tests::transparent-type-fn))))
      (is (equal '(simple-array * (*))
                 (lisp-type (coalton-type-of-arg1 'coalton-native-tests::transparent-type-fn))))
      (is (equal '(simple-array fixnum (*))
                 (lisp-type (coalton-type-of-arg1 'coalton-native-tests::transparent-type-fn-1))))
      (is (equal 'list
                 (lisp-type (coalton-type-of-arg1 'coalton-native-tests::transparent-higher-kinded-fn))))
      (is (equal '(simple-array double-float (*))
                 (lisp-type (coalton-type-of-arg1 'coalton-native-tests::transparent-second-param-fn))))

      ;; LispArray with multi-tyvar element type
      (is (equal '(simple-array coalton-native-tests::LispArrayMultiTyvar (*))
                 (lisp-type (coalton-type-of-arg1 'coalton-native-tests::lisp-array-multi-tyvar-fn))))

      ;; Preserved type-variable names in printed schemes
      (check-string= "named function type variables"
                     "forall :LEFT :RIGHT. #[:LEFT :RIGHT] -> #[:LEFT :RIGHT]"
                     (render-type (coalton-type-of 'coalton-native-tests::named-vars-fn)))
      (check-string= "explicit forall binder order"
                     "forall :RESULT :INPUT. :INPUT * :RESULT -> :INPUT"
                     (render-type (coalton-type-of 'coalton-native-tests::ordered-forall-fn)))
      (check-string= "nested forall binder order"
                     "forall :OUTER :INNER. :OUTER * :INNER -> :OUTER"
                     (render-type (coalton-type-of 'coalton-native-tests::nested-forall-fn)))
      (check-string= "nested applications avoid outer parentheses"
                     "List (Seq Integer) -> Result Boolean String"
                     (render-type
                      (parsed-type
                       "(List (coalton/seq:Seq Integer) -> Result Boolean String)")))
      (check-string= "fully applied tuple types print with #[]"
                     "List (Seq Integer) -> #[Boolean String]"
                     (render-type
                      (parsed-type
                       "(List (coalton/seq:Seq Integer) -> Tuple Boolean String)")))
      (check-string= "higher-arity tuple types print with #[]"
                     "#[Integer String Boolean] -> #[Integer String Boolean Char UFix F32 F64 Unit]"
                     (render-type
                      (parsed-type
                       "(Tuple3 Integer String Boolean -> Tuple8 Integer String Boolean Char UFix F32 F64 Unit)")))
      (check-string= "tuple elements parenthesize compound types without outer parens on nested tuples"
                     "List #[#[Integer (List String)] (Integer -> Boolean)]"
                     (render-type
                      (parsed-type
                       "(List #[#[Integer (List String)] (Integer -> Boolean)])")))
      (check-string= "partially applied Tuple retains named form"
                     "forall (:F ((Type -> Type) -> Type)) :A. :F (Tuple :A) -> :F (Tuple :A)"
                     (render-type
                      (parse-lisp-type-test-scheme
                       "(forall ((:f ((Type -> Type) -> Type)) :a) (:f (Tuple :a) -> :f (Tuple :a)))")))
      (check-string= "partially applied Tuple3 retains named form"
                     "forall (:F ((Type -> Type) -> Type)) :A :B. :F (Tuple3 :A :B) -> :F (Tuple3 :A :B)"
                     (render-type
                      (parse-lisp-type-test-scheme
                       "(forall ((:f ((Type -> Type) -> Type)) :a :b) (:f (Tuple3 :a :b) -> :f (Tuple3 :a :b)))")))
      (check-string= "documentation generator preserves explicit forall order"
                     "&forall; :RESULT :INPUT. :INPUT * :RESULT &rarr; :INPUT"
                     (coalton/doc/markdown::to-markdown
                      (coalton-type-of 'coalton-native-tests::ordered-forall-fn)))
      (check-string= "documentation generator preserves nested forall order"
                     "&forall; :OUTER :INNER. :OUTER * :INNER &rarr; :OUTER"
                     (coalton/doc/markdown::to-markdown
                      (coalton-type-of 'coalton-native-tests::nested-forall-fn)))
      (check-string= "class method type variables"
                     "forall (:MONAD (Type -> Type)) :STATE. NAMETRACKEDCLASS :MONAD :STATE => :MONAD :STATE"
                     (render-type (coalton-type-of 'coalton-native-tests::name-tracked-get)))
      (check-string= "explicit class method forall order"
                     "forall (:WRAPPER (Type -> Type)) :ITEM :RESULT. EXPLICITMETHODCLASS :WRAPPER => :WRAPPER :ITEM -> Proxy :ITEM -> (:ITEM -> :RESULT) -> :RESULT"
                     (render-type (coalton-type-of 'coalton-native-tests::explicit-method)))
      (check-string= "keyword arguments retain source syntax"
                     "Integer &key (:extra Integer) (:timeout Integer) -> Integer"
                     (render-type (coalton-type-of 'coalton-native-tests::pretty-keyword-fn)))
      )))

(deftest open-array-constructor-slot ()
  (dolist (annotations '(nil t))
    (with-codegen-test-environment
      (let* ((coalton-impl/settings:*emit-type-annotations* annotations)
             (form (codegen-test-inspect
                    "(define-type Storage
                       (declare Hold (coalton/lisparray:LispArray (:f F64) -> Storage)))
                     (declare hide (coalton/lisparray:LispArray (Complex F64) -> Storage))
                     (define (hide a) (Hold a))"))
             (slot (intern "_0"))
             (bound '(simple-array * (*)))
             (sample (make-array 2 :element-type '(complex double-float)
                                   :initial-element #c(0d0 1d0))))
        (is (typep sample (tc:lisp-type (first (tc:constructor-arguments (intern "HOLD")
                                                                         entry:*global-environment*))
                                       entry:*global-environment*)))
        ;; The class/struct slot is present regardless of optional annotations.
        (is (plusp (count-tree-occurrences
                    (if (coalton-impl/settings:coalton-release-p)
                        `(,slot nil :type ,bound :read-only t)
                        `(,slot :type ,bound :initarg ,slot))
                    form)))
        (is (zerop (count-tree-occurrences '(simple-array t (*)) form)))))))

(deftest transparent-constructor-representations ()
  (with-codegen-test-environment
    (flet ((repr (text)
             (let* ((source (source:make-source-string text))
                    (env entry:*global-environment*))
               (with-open-stream (stream (source:source-stream source))
                 (tc:lisp-type
                  (tc:parse-ty-scheme
                   (parser:parse-qualified-type
                    (parser:with-reader-context stream (eclector.concrete-syntax-tree:read stream))
                    source)
                   env)
                  env)))))
      (codegen-test-compile
       "(repr :transparent) (define-type (Wrap :a) (Wrap :a))
        (repr :transparent) (define-type Frame (Frame Tree))
        (define-type Tree Tip (Next Frame))")
      (codegen-test-inspect
       "(define-type-alias (ArrayOf :v) (coalton/lisparray:LispArray :v))
        (repr :transparent)
        (define-type (Deck :stamp :index)
          (declare Bundle (ArrayOf :v -> Deck Boolean (List :v))))
        (repr :transparent)
        (define-type Hidden (declare Hide ((:f F64) -> Hidden)))
        (repr :transparent)
        (define-type (Grow :a) (Grow (ArrayOf (Grow (List :a)))))")
      (let ((sample (make-array 2 :element-type 'double-float :initial-element 1d0))
            (general (make-array 2 :element-type t :initial-element 1d0)))
        (is (typep sample (repr "(Deck Boolean (List F64))")))
        (is (equal '(simple-array double-float (*)) (repr "(Wrap (Wrap (Deck Boolean (List F64))))")))
        (is (equal '(simple-array * (*)) (repr "(Deck Boolean :unknown)")))
        ;; Wrap has one erased RuntimeRepr even when its value type is closed.
        (is (equal '(simple-array t (*)) (repr "(ArrayOf (Wrap F64))")))
        (is (equal '(simple-array t (*)) (repr "(ArrayOf (Wrap Integer))")))
        (let ((array (codegen-test-eval "(coalton/lisparray:make 2 (Wrap 1.0d0))")))
          (is (eq t (array-element-type array)))
          (is (typep array (repr "(ArrayOf (Wrap F64))"))))
        (is (eq (intern "TREE") (tc:type-entry-runtime-type
                                 (tc:lookup-type entry:*global-environment* (intern "FRAME")))))
        (is (typep (make-array 1 :element-type t :displaced-to general) (repr "Hidden")))
        (is (equal '(simple-array (simple-array * (*)) (*)) (repr "(Grow F64)")))
        (is (equal '(simple-array * (*))
                   (tc:type-entry-runtime-type (tc:lookup-type entry:*global-environment*
                                                               (intern "GROW")))))
        ;; Adding an unrelated value in a separate unit cannot change Deck.
        (codegen-test-inspect "(declare Deck (String -> String)) (define (Deck s) s)")
        (is (equal '(simple-array double-float (*)) (repr "(Deck Boolean (List F64))")))))))

(deftest test-documentation-anchors-include-package-name ()
  (let* ((env coalton-impl/entry:*global-environment*)
         (hashmap-count
           (coalton/doc/model::make-coalton-value
            (coalton-impl/typechecker/environment:lookup-name env 'coalton/hashmap:count)))
         (hashtable-count
           (coalton/doc/model::make-coalton-value
            (coalton-impl/typechecker/environment:lookup-name env 'coalton/hashtable:count)))
         (explicit-method-markdown
           (coalton/doc/markdown::to-markdown
            (coalton-impl/typechecker/environment:lookup-value-type
             env
             'coalton-native-tests::explicit-method))))
    (check-string= "hashmap count anchor"
                   "coalton-hashmap-count-value"
                   (coalton/doc/model:object-aname hashmap-count))
    (check-string= "hashtable count anchor"
                   "coalton-hashtable-count-value"
                   (coalton/doc/model:object-aname hashtable-count))
    (is (not (string= (coalton/doc/model:object-aname hashmap-count)
                      (coalton/doc/model:object-aname hashtable-count))))
    (is (search "href=\"#coalton-types-proxy-type\"" explicit-method-markdown))
    (is (search "href=\"#coalton-native-tests-explicitmethodclass-class\""
                explicit-method-markdown))))

(deftest test-tyvar-source-names-do-not-affect-quantification ()
  (let* ((left (coalton-impl/typechecker:make-tyvar
                :id 0
                :kind coalton-impl/typechecker:+kstar+
                :source-name :left))
         (right (coalton-impl/typechecker:make-tyvar
                 :id 0
                 :kind coalton-impl/typechecker:+kstar+
                 :source-name :right))
         (scheme (coalton-impl/typechecker:quantify
                  (list left)
                  (coalton-impl/typechecker:qualify nil right))))
    (is (coalton-impl/typechecker:ty= left right))
    (is (= 1 (length (coalton-impl/typechecker:ty-scheme-kinds scheme))))))

(deftest test-unary-function-types-match-arrow-applications ()
  (let* ((functor-var (coalton-impl/typechecker:make-tyvar
                       :id 1000
                       :kind (coalton-impl/typechecker:make-kfun
                              :from coalton-impl/typechecker:+kstar+
                              :to coalton-impl/typechecker:+kstar+)
                       :source-name :f))
         (result-var (coalton-impl/typechecker:make-tyvar
                      :id 1001
                      :kind coalton-impl/typechecker:+kstar+
                      :source-name :result))
         (expected
           (nth-value 0
             (coalton-impl/typechecker:apply-type-argument functor-var result-var)))
         (actual
           (coalton-impl/typechecker:make-function-type
            coalton-impl/typechecker:*integer-type*
            coalton-impl/typechecker:*boolean-type*))
         (subs (coalton-impl/typechecker:match expected actual))
         (arrow-partial
           (nth-value 0
             (coalton-impl/typechecker:apply-type-argument
              coalton-impl/typechecker:*arrow-type*
              coalton-impl/typechecker:*integer-type*))))
    (is (coalton-impl/typechecker:ty=
         (coalton-impl/typechecker:apply-substitution subs functor-var)
         arrow-partial))
    (is (coalton-impl/typechecker:ty=
         (coalton-impl/typechecker:apply-substitution subs result-var)
         coalton-impl/typechecker:*boolean-type*))))

(deftest test-arrow-matching-rejects-zero-output-functions ()
  (let* ((functor-var (coalton-impl/typechecker:make-tyvar
                       :id 1002
                       :kind (coalton-impl/typechecker:make-kfun
                              :from coalton-impl/typechecker:+kstar+
                              :to coalton-impl/typechecker:+kstar+)
                       :source-name :f))
         (result-var (coalton-impl/typechecker:make-tyvar
                      :id 1003
                      :kind coalton-impl/typechecker:+kstar+
                      :source-name :result))
         (expected
           (nth-value 0
             (coalton-impl/typechecker:apply-type-argument functor-var result-var)))
         (actual
           (coalton-impl/typechecker:make-function-ty
            :positional-input-types (list coalton-impl/typechecker:*integer-type*)
            :keyword-input-types nil
            :keyword-open-p nil
            :output-types nil)))
    (handler-case
        (progn
          (coalton-impl/typechecker:match expected actual)
          (is nil))
      (coalton-impl/typechecker/type-errors:unification-error ()
        (is t)))))

(deftest test-arrow-matching-rejects-multi-output-functions ()
  (let* ((functor-var (coalton-impl/typechecker:make-tyvar
                       :id 1004
                       :kind (coalton-impl/typechecker:make-kfun
                              :from coalton-impl/typechecker:+kstar+
                              :to coalton-impl/typechecker:+kstar+)
                       :source-name :f))
         (result-var (coalton-impl/typechecker:make-tyvar
                      :id 1005
                      :kind coalton-impl/typechecker:+kstar+
                      :source-name :result))
         (expected
           (nth-value 0
             (coalton-impl/typechecker:apply-type-argument functor-var result-var)))
         (actual
           (coalton-impl/typechecker:make-function-ty
            :positional-input-types (list coalton-impl/typechecker:*integer-type*)
            :keyword-input-types nil
            :keyword-open-p nil
            :output-types (list coalton-impl/typechecker:*boolean-type*
                                coalton-impl/typechecker:*string-type*))))
    (handler-case
        (progn
          (coalton-impl/typechecker:match expected actual)
          (is nil))
      (coalton-impl/typechecker/type-errors:unification-error ()
        (is t)))))
