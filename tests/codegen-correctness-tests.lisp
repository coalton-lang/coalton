(in-package #:coalton-tests)

(defvar *codegen-events* nil)

(defmacro with-codegen-test-environment (&body body)
  `(let ((*package* (make-package (gensym "CODEGEN-")
                                  :use '("COALTON" "COALTON-PRELUDE")))
         (entry:*global-environment* entry:*global-environment*)
         (*codegen-events* nil))
     (unwind-protect
          (handler-bind ((style-warning #'muffle-warning)) ,@body)
       (delete-package *package*))))

(defun codegen-test-compile (text)
  (let ((source (source:make-source-string text)))
    (with-open-stream (stream (source:source-stream source))
      (eval (entry:compile-coalton-toplevel
             (parser:with-reader-context stream (parser:read-program stream source)))))))

(defun codegen-test-inspect (text)
  "Advance the test environment and return the generated Lisp without loading it."
  (let ((source (source:make-source-string text)))
    (with-open-stream (stream (source:source-stream source))
      (multiple-value-bind (form env)
          (entry:entry-point (parser:with-reader-context stream (parser:read-program stream source)))
        (setf entry:*global-environment* env)
        form))))

(defun codegen-test-eval (text)
  (eval (list 'coalton:coalton (read-from-string text))))

(deftest nested-patterns-share-dictionary-views ()
  (with-codegen-test-environment
    (codegen-test-inspect "(define-type (Tag :a) (declare IntTag (Tag Integer)))
                           (define-class (Wide :a :b :c :d :e :f :g :h :i :j :k :l))")
    (let* ((env entry:*global-environment*)
           (tag (tc:type-entry-type (tc:lookup-type env (intern "TAG"))))
           (a (tc:make-variable))
           (pat (tc:make-pattern-constructor
                 :name (intern "INTTAG") :patterns nil
                 :type (tc:qualify nil (tc:apply-type-argument tag tc:*integer-type*))))
           (generic (tc:make-ty-predicate :class 'coalton/classes:Eq :types (list a)))
           (concrete (tc:make-ty-predicate :class 'coalton/classes:Eq :types (list tc:*integer-type*))))
      (flet ((refine (ctx index)
               (coalton-impl/codegen/translate-expression::pattern-predicate-context
                (list pat) (list (tc:apply-type-argument tag index)) ctx env))
             (dictionary (pred ctx)
               (ast:node-variable-value (coalton-impl/codegen/resolve-instance:resolve-dict pred ctx env))))
        (let ((ctx (list (cons generic 'outer))))
          (dotimes (depth 12)
            (setf ctx (refine ctx (tc:make-variable))))
          (is (= 1 (length ctx)) "Twelve unrelated refinements produced ~D dictionary views" (length ctx)))
        (let* ((indices (loop :repeat 12 :collect (tc:make-variable)))
               (wide (tc:make-ty-predicate :class (intern "WIDE") :types indices))
               (ctx (list (cons wide 'wide-dict))))
          (dolist (index indices) (setf ctx (refine ctx index)))
          (is (= 13 (length ctx)) "Twelve independent refinements produced ~D dictionary views" (length ctx))
          (is (every (lambda (ty) (tc:ty= tc:*integer-type* ty)) (tc:ty-predicate-types (caar ctx))))
          (is (eq 'wide-dict (dictionary wide ctx))))
        ;; The second dictionary acquires a concrete view but must not take
        ;; precedence over the first. Its original spelling is still usable.
        (let* ((ctx (list (cons concrete 'first-dict) (cons generic 'second-dict)))
               (refined (refine (refine ctx a) a)))
          (is (= 3 (length refined)))
          (is (eq 'first-dict (dictionary concrete refined)))
          (is (eq 'second-dict (dictionary generic refined)))
          (is (tc:type-predicate= concrete (car (rassoc 'second-dict refined)))))))))

#+sbcl
(deftest codegen-noinline-prevents-host-constant-folding ()
  ;; Opening the inline definition here would make SBCL warn about division
  ;; by zero during compilation, even when the caller never takes the branch.
  (multiple-value-bind (fn warnings failure)
      (compile nil '(lambda (take-branch)
                      (if take-branch
                          (coalton:coalton (coalton:noinline (coalton/math/fraction:make-fraction 1 0)))
                          42)))
    (declare (ignore warnings))
    (is (not failure))
    (is (= 42 (funcall fn nil)))
    (signals division-by-zero (funcall fn t))))

(deftest forward-hidden-superclass-dictionaries ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Parent :x :value (:x -> :value))
        (parent-value (:x -> :value)))
      (define-class (Parent :x :value => LeftChild :x))
      (define-class (LeftChild :x => Indirect :x))
      (define-class (Parent :x :value => RightChild :x :tag (:x -> :tag))
        (right-value (:x -> :value)))
      (define-instance (Indirect :x => RightChild :x Boolean)
        (define (right-value x) (parent-value x)))")
    ;; The polymorphic instance is compiled before either concrete dictionary exists.
    (codegen-test-compile
     "(define-instance (Parent Unit String) (define (parent-value _) \"unit\"))
      (define-instance (Parent Boolean Integer) (define (parent-value _) 73))
      (define-instance (LeftChild Unit))
      (define-instance (LeftChild Boolean))
      (define-instance (Indirect Unit))
      (define-instance (Indirect Boolean))")
    (is (equal "unit" (codegen-test-eval "(the String (right-value Unit))")))
    (is (= 73 (codegen-test-eval "(the Integer (right-value True))")))))

(deftest inline-superclass-through-context-dictionaries ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (FnKey :f) FnKey)
      (define-type (ListKey :a) ListKey)
      (define-class (Token :t))
      (define-class (Named :k) (key-name (:k -> String)))
      (define-class (Named :k => Parent :k))
      (define-class (Parent :k => Child :k))
      (define-instance (Named (FnKey :f)) (define (key-name _) \"function\"))
      (define-instance (Named (ListKey :a)) (define (key-name _) \"list\"))
      (define-instance (coalton/types:RuntimeRepr :f => Parent (FnKey :f)))
      (define-instance (Token (List :a) => Parent (ListKey :a)))")
    ;; Compile Parent before the general Token instance so its dictionary
    ;; constructor still requires Token (List :a).
    (codegen-test-compile
     "(define-instance (Token :t))
      (define-instance (Child (FnKey (Integer * Integer -> Integer))))
      (define-instance (Child (ListKey Integer)))
      (inline)
      (declare child-name (Child :k => :k -> String))
      (define (child-name k) (key-name k))
      (declare function-name (FnKey (Integer * Integer -> Integer) -> String))
      (define (function-name k) (child-name k))
      (declare list-name (ListKey Integer -> String))
      (define (list-name k) (child-name k))")
    (is (equal "function" (codegen-test-eval "(function-name FnKey)")))
    (is (equal "list" (codegen-test-eval "(list-name ListKey)")))))

(defun codegen-test-event-recorder ()
  (codegen-test-compile
   "(declare observe (Integer -> Integer))
    (define (observe x)
      (lisp (-> Integer) (x) (cl:push x coalton-tests::*codegen-events*) x))"))

(deftest codegen-flushable-lisp ()
  (with-codegen-test-environment
    (codegen-test-event-recorder)
    (codegen-test-compile
     "(declare discard-host (Integer -> Integer))
      (define (discard-host x)
        (let y = (observe x))
        (let _unused = (lisp (:flushable t) (-> Integer) (y) (cl:abs y)))
        (let (values _a _b) = (lisp (:flushable t) (-> Integer * Integer) (y) (cl:values y y)))
        (let ((_ignored (lisp (:flushable t) (-> Integer) (y) (cl:1+ y))))
          (lisp (:flushable t) (-> Void) (y) (cl:values))
          (observe (lisp (-> Integer) (x) (cl:1+ x)))))
      (declare keep-host (Integer -> Integer * Integer))
      (define (keep-host x)
        (lisp (:flushable nil) (-> Void) (x) (cl:push x coalton-tests::*codegen-events*) (cl:values))
        (lisp (:flushable t) (-> Integer * Integer) (x) (cl:values x (cl:abs x))))")
    (flet ((flushable-forms (name)
             (let ((count 0))
               (traverse:traverse
                (coalton:lookup-code (intern name))
                (list (traverse:action (:before ast:node-lisp n)
                        (when (getf (ast:node-lisp-options n) ':flushable) (incf count))
                        (values))))
               count)))
      (is (zerop (flushable-forms "DISCARD-HOST")))
      (is (= 1 (flushable-forms "KEEP-HOST"))))
    (is (= 5 (funcall (intern "DISCARD-HOST") 4)))
    (is (equal '(4 5) (reverse *codegen-events*)))
    (is (equal '(-3 3) (multiple-value-list (funcall (intern "KEEP-HOST") -3))))
    (is (= -3 (first *codegen-events*)))))

(deftest codegen-struct-accessors ()
  (with-codegen-test-environment
    (codegen-test-event-recorder)
    (codegen-test-compile
     "(define-struct Point (x F64) (y F64))
      (define-struct (Boxed :a) (item :a))
      (define-struct Callbacks
        (unary (Integer -> Integer))
        (nullary (Void -> Integer))
        (keyed (Integer &key (:offset Integer) -> Integer)))
      (declare get-x (Point -> F64))
      (define get-x .x)
      (declare unbox (Boxed :a -> :a))
      (define (unbox box) (.item box))
      (declare get-keyed (Callbacks -> (Integer &key (:offset Integer) -> Integer)))
      (define (get-keyed callbacks) (.keyed callbacks))
      (declare add-offset (Integer &key (:offset Integer) -> Integer))
      (define (add-offset n &key (offset 1)) (+ n offset))
      (define saved-callbacks
        (Callbacks (fn (n) (+ n 1)) (fn () 42) add-offset))")
    (is (= 42.0d0 (codegen-test-eval "(get-x (Point 42.0d0 7.0d0))")))
    (is (equal '(1.0d0 3.0d0)
               (codegen-test-eval "(map .x (make-list (Point 1.0d0 2.0d0)
                                                      (Point 3.0d0 4.0d0)))")))
    (is (= 42 (codegen-test-eval "(unbox (Boxed (the Integer 42)))")))
    (is (equal "answer" (codegen-test-eval "(unbox (Boxed \"answer\"))")))
    (is (= 42.0d0 (codegen-test-eval "(.item (.item (Boxed (Boxed 42.0d0))))")))
    (is (= 42 (codegen-test-eval "((.unary saved-callbacks) 41)")))
    (is (= 42 (codegen-test-eval "((.nullary saved-callbacks))")))
    (is (= 42 (codegen-test-eval "((get-keyed saved-callbacks) 40 :offset 2)")))
    (is (= 42 (codegen-test-eval "((get-keyed saved-callbacks) 41)")))
    ;; A reader must evaluate its receiver once, before using the field.
    (is (= 42 (codegen-test-eval "(.item (Boxed (observe 42)))")))
    (is (equal '(42) *codegen-events*))
    (setf *codegen-events* nil)
    (is (= 3 (codegen-test-eval
              "((.unary (progn (observe 1) saved-callbacks)) (observe 2))")))
    (is (equal '(1 2) (reverse *codegen-events*)))))

(deftest codegen-struct-readers-are-direct-across-compilation-units ()
  (with-codegen-test-environment
    (let ((initial-env entry:*global-environment*))
      (multiple-value-bind (source-file fasl-file)
          (compile-and-load-forms
           (list `(in-package ,(package-name *package*))
                 (read-from-string
                  "(coalton-toplevel (define-struct Point (x F64) (y F64)))")))
        (unwind-protect
             (progn
               ;; Recover the reader metadata from the FASL, not the environment
               ;; that was modified when compiling the struct definition.
               (setf entry:*global-environment* initial-env)
               (load fasl-file)
               (let ((point (intern "POINT")))
                 (with-codegen-test-environment
                   (import point)
                   (codegen-test-compile
                    "(declare coordinate-sum (Point -> F64))
                     (define (coordinate-sum point) (+ (.x point) (.y point)))")
                   (let ((readers nil))
                     (traverse:traverse
                      (tc:lookup-code entry:*global-environment* (intern "COORDINATE-SUM"))
                      (list
                       (traverse:action (:after ast:node-direct-application app)
                         (push (ast:node-direct-application-rator app) readers)
                         (values))))
                     ;; FUNCALL through the reader's function-valued global hides
                     ;; its inline definition and field type from the Lisp compiler.
                     (dotimes (index 2)
                       (is (member (tc:struct-field-accessor-name point index) readers))))
                   (is (= 42.0d0 (codegen-test-eval
                                  "(coordinate-sum (Point 20.0d0 22.0d0))"))))))
          (delete-file source-file)
          (delete-file fasl-file))))))

(deftest codegen-struct-reader-metadata-redefinition ()
  (with-codegen-test-environment
    ;; Exercise compiler environment updates without redefining a live Lisp
    ;; struct, which need not support incompatible layout changes.
    (labels ((define-type (text)
               (let ((source (source:make-source-string text)))
                 (with-open-stream (stream (source:source-stream source))
                   (multiple-value-bind (form env)
                       (entry:entry-point
                        (parser:with-reader-context stream (parser:read-program stream source)))
                     (declare (ignore form))
                     (setf entry:*global-environment* env)))))
             (reader (index)
               (tc:lookup-function entry:*global-environment*
                                   (tc:struct-field-accessor-name (intern "POINT") index)
                                   :no-error t)))
      (define-type "(define-struct Point (x F64) (y F64))")
      (is (reader 0))
      (is (reader 1))
      (define-type "(define-struct Point (x F64))")
      (is (reader 0))
      (is (null (reader 1)))
      (define-type "(repr :transparent) (define-struct Point (x F64))")
      (is (null (reader 0)))
      (define-type "(define-struct Point (x F64))")
      (is (reader 0))
      (define-type "(define-type Point (Point F64))")
      (is (null (reader 0))))))

#+sbcl
(deftest codegen-block-compilation-preserves-result-arities ()
  (dolist (mode '(nil :specified t))
    (dolist (case
              '(("(declare results (Void -> Void))
                  (define (results) (values))"
                 "(results)" nil)
                ("(declare results (Void -> Integer * String))
                  (define (results) (values 42 \"answer\"))"
                 "(results)" (42 "answer"))
                ("(declare forward-results
                    (forall ((:r Values)) (Void -> :r) -> :r))
                  (define (forward-results f) (f))"
                 "(forward-results (fn () (values (the Integer 42) \"answer\")))"
                 (42 "answer"))
                ("(define-class (Sink :a) (sink (:a -> Void)))
                  (define-instance (Sink Integer) (define (sink _) (values)))"
                 "(sink (the Integer 42))" nil)))
      (with-codegen-test-environment
        (let* ((sb-ext:*block-compile-default* mode)
               (source
                 (source:make-source-string
                  (concatenate
                   'string
                   "(declare increment (F64 -> F64))
                    (define (increment x) (+ x 1.0d0))
                    (declare twice (F64 -> F64))
                    (define (twice x) (increment (increment x)))
                    "
                   (first case)))))
          (with-open-stream (stream (source:source-stream source))
            (multiple-value-bind (form env)
                (entry:entry-point
                 (parser:with-reader-context stream (parser:read-program stream source)))
              (let* ((declarations (loop :for subform :in (rest form)
                                         :when (and (consp subform) (eq (first subform) 'declaim))
                                           :append (rest subform)))
                     (expected-count (if (eq mode :specified) 1 0)))
                (is (= expected-count (count 'sb-ext:start-block declarations :key #'first)))
                (is (= expected-count (count 'sb-ext:end-block declarations :key #'first)))
                (when (eq mode :specified)
                  (is (member (intern "TWICE")
                              (rest (assoc 'sb-ext:start-block declarations))))))
              ;; EVAL alone does not exercise SBCL's file block compiler.
              (let ((*print-circle* t))
                (multiple-value-bind (source-file fasl-file)
                    (compile-and-load-forms
                     (list `(in-package ,(package-name *package*)) form))
                  (delete-file source-file)
                  (delete-file fasl-file)))
              (setf entry:*global-environment* env)
              (is (= 42.0d0 (funcall (intern "TWICE") 40.0d0))))
            (is (equal (third case)
                       (multiple-value-list (codegen-test-eval (second case)))))))))))

(deftest codegen-match-preserves-evaluation ()
  (with-codegen-test-environment
    (codegen-test-event-recorder)
    (is (= 1 (codegen-test-eval "(match (observe 1) (x (observe 2) x))")))
    (is (equal '(1 2) (reverse *codegen-events*)))
    (setf *codegen-events* nil)
    (codegen-test-compile
     "(declare delayed (Void -> (Void -> Integer)))
      (define (delayed) (match (observe 1) (x (fn () x))))")
    (let ((function (codegen-test-eval "(delayed)")))
      (is (equal '(1) *codegen-events*))
      (is (= 1 (funcall function)))
      (is (= 1 (funcall function)))
      (is (equal '(1) *codegen-events*)))
    (setf *codegen-events* nil)
    (is (= 0 (codegen-test-eval "(match (observe 3) (x (if False x 0)))")))
    (is (equal '(3) *codegen-events*))
    (setf *codegen-events* nil)
    (is (= 3 (codegen-test-eval
              "(match (Tuple (observe 1) (observe 2))
                 ((Tuple x y) (observe 3) (+ x y)))")))
    (is (equal '(1 2 3) (reverse *codegen-events*)))))

(deftest codegen-inline-preserves-argument-order ()
  (with-codegen-test-environment
    (codegen-test-event-recorder)
    (codegen-test-compile
     "(inline)
      (declare first-arg (Integer * Integer * Integer -> Integer))
      (define (first-arg x _y _z) x)
      (declare call-first (Void -> Integer))
      (define (call-first) (first-arg (observe 1) (observe 2) (observe 3)))")
    (is (= 1 (codegen-test-eval "(call-first)")))
    (is (equal '(1 2 3) (reverse *codegen-events*)))
    (setf *codegen-events* nil)
    (is (= 1 (codegen-test-eval
              "(first-arg (first-arg (observe 1) (observe 2) (observe 3))
                          (observe 4) (observe 5))")))
    (is (equal '(1 2 3 4 5) (reverse *codegen-events*)))
    (setf *codegen-events* nil)
    (codegen-test-compile
     "(declare fail-argument (Void -> Integer))
      (define (fail-argument) (lisp (-> Integer) () (cl:error \"argument failure\")))")
    (signals simple-error
      (codegen-test-eval "(first-arg (fail-argument) (observe 2) (observe 3))"))
    (is (null *codegen-events*))))

(deftest codegen-keyword-default-binding-scopes ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define x (the Integer 7))
      (declare named (&key (:x Integer) (:y Integer) (:z Integer) -> Integer))
      (define (named &key (x x) (y x) (z y)) (+ x (+ y z)))
      (define-class (KeywordDefaults :a)
        (method-defaults (:a &key (:x Integer) (:y Integer) (:z Integer) -> Integer)))
      (define-instance (KeywordDefaults Integer)
        (define (method-defaults n &key (x x) (y (+ x n)) (z y))
          (+ x (+ y z))))
      (declare closure (Void -> (&key (:x Integer) (:y Integer) (:z Integer) -> Integer)))
      (define (closure)
        (let ((x (the Integer 11)))
          (fn (&key (x x) (y x) (z y)) (+ x (+ y z)))))")
    (is (= 21 (codegen-test-eval "(named)")))
    (is (= 6 (codegen-test-eval "(named :x 2)")))
    (is (= 33 (codegen-test-eval "((closure))")))
    (is (= 6 (codegen-test-eval "((closure) :x 2)")))
    (is (= 27 (codegen-test-eval "(method-defaults (the Integer 3))")))
    (is (= 12 (codegen-test-eval "(method-defaults (the Integer 3) :x 2)")))))

(deftest codegen-static-keyword-calls ()
  (with-codegen-test-environment
    (codegen-test-event-recorder)
    (codegen-test-compile
     "(declare ordered (Tuple Integer Integer &key (:a Integer) (:b Integer) (:c Integer) -> Integer))
      (define (ordered (Tuple x y) &key (a (observe (+ x y))) (b (observe (+ a 10))) (c (observe 99)))
        (+ a (+ b c)))
      (declare early (Integer &key (:x Integer) -> Integer * Integer))
      (define (early n &key (x (return (values (observe n) 7)))) (values x 8))")
    (codegen-test-compile
     "(declare probe (Integer -> Integer))
      (define (probe n)
        (ordered (Tuple (observe n) (observe 2)) :c (observe 5) :b (observe 4)))
      (declare after-early (Integer -> Integer))
      (define (after-early n)
        (let (values a b) = (early n))
        (+ a b))
      (inline)
      (declare invoke-key ((Integer &key (:v Integer) -> Integer) * Integer -> Integer))
      (define (invoke-key f x) (f x :v 2))
      (declare closed-key (Integer -> Integer))
      (define (closed-key base)
        (let ((f (fn (x &key (v base)) (+ x v))))
          (invoke-key f base)))")
    (is (= 12 (codegen-test-eval "(probe 1)")))
    (is (equal '(1 2 5 4 3) (reverse *codegen-events*)))
    (setf *codegen-events* nil)
    (is (= 10 (codegen-test-eval "(after-early 3)")))
    (is (= 9 (codegen-test-eval "(closed-key 7)")))
    (is (equal '(5 8) (multiple-value-list (codegen-test-eval "(early 3 :x 5)"))))
    (is (equal '(3 7) (multiple-value-list (funcall (intern "EARLY") 3))))
    (is (equal '(3 3) *codegen-events*))
    (is (= 6 (codegen-test-eval
              "(let ((base (the Integer 3))
                     (go (fn (n &key (x base)) (if (== n 0) x (go (- n 1) :x (+ x 1))))))
                 (go (the Integer 3)))")))
    (when (coalton-impl/settings:coalton-release-p)
      (let ((calls nil))
        (traverse:traverse
         (tc:lookup-code entry:*global-environment* (intern "PROBE"))
         (list (traverse:action (:after ast:node-direct-application call)
                 (push (ast:node-rator-name call) calls)
                 (is (null (ast:node-keyword-rands call)))
                 nil)))
        (is (not (member (intern "ORDERED") calls)))
        (is (some (lambda (name) (search "ORDERED%POSITIONAL" (symbol-name name))) calls)))
      (flet ((check-call (node)
               (is (null (ast:node-keyword-rands node)))
               nil))
        (traverse:traverse
         (tc:lookup-code entry:*global-environment* (intern "CLOSED-KEY"))
         (list (traverse:action (:after ast:node-application) #'check-call)
               (traverse:action (:after ast:node-direct-application) #'check-call)))))))

(deftest keyword-expansions-have-distinct-lexical-bindings ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(inline)
      (declare recur (Integer &key (:a Integer) (:b Integer) -> Integer))
      (define (recur n &key (a (+ n 10)) (b (+ n 20)))
        (if (== n 0) (+ a b) (recur 0)))
      (define (invoke n) (recur n :a 999 :b 888))
      (inline)
      (declare via-pattern (Tuple Integer Integer &key (:a Integer) -> Integer))
      (define (via-pattern (Tuple x y) &key (a 0))
        (if (== x 0) (+ y a) (via-pattern (Tuple 0 (+ x 10)) :a 5)))
      (define (invoke-pattern n) (via-pattern (Tuple n 999) :a 888))
      (declare count-opt (Integer &key (:step Integer) -> Optional Integer))
      (define (count-opt n &key (step (+ n 10)))
        (if (== n 0) (Some 0)
            (match (count-opt (- n 1)) ((Some v) (Some (+ v step))) ((None) None))))
      (inline)
      (declare with-offset ((Integer -> Optional Integer) * Integer &key (:a Integer) -> Optional Integer))
      (define (with-offset k x &key (a (+ x 10)))
        (match (k a) ((Some v) (Some (+ v a))) ((None) None)))
      (define (nested n) (with-offset (fn (u) (with-offset (fn (v) (Some v)) u)) n))")
    (is (= 30 (codegen-test-eval "(invoke 1)")))
    (is (= 16 (codegen-test-eval "(invoke-pattern 1)")))
    (is (codegen-test-eval "(== (Some 100) (count-opt 1 :step 100))"))
    (is (codegen-test-eval "(== (Some 53) (nested 1))"))))

(deftest codegen-keywords-through-optimizers ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(declare keyed (Num :a => :a &key (:delta :a) -> :a))
      (define (keyed x &key (delta 2)) (+ x delta))
      (declare keyed-f32 (F32 &key (:delta F32) -> F32))
      (define (keyed-f32 x &key (delta 9.0f0)) (- x delta))
      (specialize keyed keyed-f32 (F32 &key (:delta F32) -> F32))
      (inline)
      (declare forward-keyed (Num :a => :a -> :a))
      (define (forward-keyed x) (keyed x))
      (monomorphize)
      (declare integer-probe (Integer -> Integer))
      (define (integer-probe x) (keyed x))
      (declare inline-probe (Integer -> Integer))
      (define (inline-probe x) (inline (keyed x :delta 5)))
      (declare float-probe (F32 -> F32))
      (define (float-probe x) (keyed x))
      (declare key-only (Num :a => &key (:value :a) -> :a))
      (define (key-only &key (value 1)) value)
      (declare key-only-f32 (&key (:value F32) -> F32))
      (define (key-only-f32 &key (value 3.0f0)) (+ value 1.0f0))
      (specialize key-only key-only-f32 (&key (:value F32) -> F32))
      (declare get-key-only (Void -> (&key (:value F32) -> F32)))
      (define (get-key-only) key-only)
      (declare pair-key ((Eq :a) (Eq :b) => :a * :b &key (:other :a) -> Boolean))
      (define (pair-key a b &key (other a)) (and (== a other) (== b b)))
      (monomorphize)
      (declare partial-key (Eq :b => Integer * :b -> Boolean))
      (define (partial-key a b) (pair-key a b :other a))")
    (is (= 12 (codegen-test-eval "(integer-probe 10)")))
    (is (= 15 (codegen-test-eval "(inline-probe 10)")))
    ;; The generic and specialized definitions deliberately have different defaults and bodies.
    (let* ((specialize-p (not coalton-impl/settings:*coalton-disable-specialization*))
           (keyed-default (if specialize-p 1.0f0 12.0f0))
           (key-only-supplied (if specialize-p 13.0f0 12.0f0)))
      (is (= keyed-default (codegen-test-eval "(float-probe 10.0f0)")))
      (is (= (if specialize-p 6.0f0 14.0f0) (codegen-test-eval "(keyed 10.0f0 :delta 4.0f0)")))
      (is (= keyed-default (codegen-test-eval "(forward-keyed 10.0f0)")))
      (is (= (if specialize-p 4.0f0 1.0f0) (codegen-test-eval "(the F32 (key-only))")))
      (is (= key-only-supplied (codegen-test-eval "(key-only :value 12.0f0)")))
      (is (= key-only-supplied (codegen-test-eval "((get-key-only) :value 12.0f0)"))))
    (is (codegen-test-eval "(partial-key 4 True)"))
    (when (coalton-impl/settings:coalton-release-p)
      (flet ((positional-calls (name worker-prefix)
               (remove-if-not (lambda (sym) (search worker-prefix (symbol-name sym)))
                              (ast:node-variables (tc:lookup-code entry:*global-environment* (intern name))))))
        (is (null (positional-calls "INLINE-PROBE" "KEYED%POSITIONAL")))
        (is (some (lambda (sym) (find #\# (symbol-name sym)))
                  (positional-calls "INTEGER-PROBE" "KEYED%POSITIONAL")))
        (is (some (lambda (sym) (find #\# (symbol-name sym)))
                  (positional-calls "PARTIAL-KEY" "PAIR-KEY%POSITIONAL")))))))

(deftest codegen-recursive-keyword-defaults-and-aliases ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(declare left-step (Integer &key (:x Integer) -> Integer))
      (define (left-step n &key (x (if (== n 0) 0 (right-step (- n 1))))) (+ x 1))
      (declare right-step (Integer &key (:y Integer) -> Integer))
      (define (right-step n &key (y (if (== n 0) 0 (left-step (- n 1))))) (+ y 1))
      (define left-alias left-step)
      (declare no-pos (&key (:x Integer) -> Integer))
      (define (no-pos &key (x 11)) x)
      (define no-pos-alias no-pos)")
    (is (= 51 (codegen-test-eval "(left-alias 50)")))
    (is (= 3 (codegen-test-eval "(left-alias 50 :x 2)")))
    (is (= 11 (codegen-test-eval "(no-pos-alias)")))
    (is (= 2 (codegen-test-eval "(no-pos-alias :x 2)")))
    (is (= 11 (codegen-test-eval
               "(let ((declare f (Integer &key (:v Integer) -> Integer))
                      (f (fn (n &key (v (if (== n 0) 0 (f (- n 1))))) (+ 1 v))))
                  (f 10))")))))

(deftest codegen-keyword-worker-from-fasl ()
  (with-codegen-test-environment
    (let ((initial-env entry:*global-environment*))
      (multiple-value-bind (source fasl)
          (compile-and-load-forms
           (list `(in-package ,(package-name *package*))
                 (read-from-string
                  "(coalton-toplevel
                     (declare scaled (F64 &key (:factor F64) -> F64))
                     (define (scaled x &key (factor 2.0d0)) (* x factor)))")))
        (unwind-protect
             (progn
               (setf entry:*global-environment* initial-env)
               (load fasl)
               (let ((scaled (intern "SCALED")))
                 (with-codegen-test-environment
                   (import scaled)
                   (codegen-test-compile
                    "(declare cross-file (F64 -> F64))
                     (define (cross-file x) (noinline (scaled x)))
                     (declare cross-file-loop (UFix * F64 -> Boolean))
                     (define (cross-file-loop n x)
                       (if (== n 0) (== x 1.0d0)
                           (cross-file-loop (1- n) (cross-file (* x 0.5d0)))))")
                   (is (= 8.0d0 (codegen-test-eval "(cross-file 4.0d0)")))
                   (is (= 12.0d0 (funcall scaled 4.0d0 :factor 3.0d0)))
                   (when (coalton-impl/settings:coalton-release-p)
                     (let ((targets (ast:node-variables
                                     (tc:lookup-code entry:*global-environment* (intern "CROSS-FILE")))))
                       (is (not (member scaled targets)))
                       (is (some (lambda (sym) (search "SCALED%POSITIONAL" (symbol-name sym))) targets))
                       #+sbcl
                       (when (and coalton-impl/settings:*emit-type-annotations*
                                  (coalton-impl/codegen/calling-convention::sbcl-specialized-xep-available-p))
                         (is (some (lambda (sym) (search "%UNBOXED" (symbol-name sym))) targets))
                         (let ((loop-fn (symbol-function (intern "CROSS-FILE-LOOP"))))
                           (is (funcall loop-fn 1000 1.0d0))
                           (sb-vm::close-thread-alloc-region)
                           (let ((before (sb-ext:get-bytes-consed)))
                             (dotimes (_ 100) (funcall loop-fn 1000 1.0d0))
                             (sb-vm::close-thread-alloc-region)
                             (is (zerop (- (sb-ext:get-bytes-consed) before)))))))))))
          (delete-file source)
          (delete-file fasl))))))

(defun keyword-test-calls (name)
  (let ((calls nil))
    (flet ((record (call) (push call calls) nil))
      (traverse:traverse (tc:lookup-code entry:*global-environment* (intern name))
                         (list (traverse:action (:after ast:node-application) #'record)
                               (traverse:action (:after ast:node-direct-application) #'record))))
    calls))

(defun compile-keyword-test-provider (program)
  (let ((initial-env entry:*global-environment*))
    (multiple-value-bind (source fasl)
        (compile-and-load-forms
         (list `(in-package ,(package-name *package*))
               (read-from-string (format nil "(coalton-toplevel ~A)" program))))
      (unwind-protect
           (progn
             ;; Subsequent clients may only use compiler metadata restored by LOAD.
             (setf entry:*global-environment* initial-env)
             (load fasl))
        (delete-file source)
        (delete-file fasl)))))

(deftest keyword-default-preserves-load-time-state ()
  (with-codegen-test-environment
    (compile-keyword-test-provider
     "(declare next (&key (:n Integer) -> Integer))
      (define (next &key (n (lisp (-> Integer) ()
                              (cl:incf (cl:car (cl:load-time-value (cl:list 0)))))))
        n)")
    (codegen-test-compile
     "(define (first-caller) (next))
      (define (second-caller) (next))")
    (is (= 1 (funcall (intern "FIRST-CALLER"))))
    (is (= 42 (codegen-test-eval "(next :n 42)")))
    (is (= 2 (funcall (intern "SECOND-CALLER"))))
    (is (= 3 (funcall (intern "NEXT"))))))

(deftest keyword-default-expansion-is-bounded ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(declare tree (Num :a => :a &key (:g (:a -> :a)) (:h (:a -> :a)) -> :a))
      (define (tree x &key (g tree) (h tree))
        (if (== x 0) 1 (+ (g (- x 1)) (h (- x 1)))))
      (declare use-tree (Integer -> Integer))
      (define (use-tree n) (tree n))
      (define-class (Stepper :a) (step-opt (:a &key (:a :a) (:x :a) -> Optional :a)))
      (define-instance (Stepper Integer)
        (define (step-opt n &key (a (+ n 10))
                                 (x (if (== n 0) 0 (match (step-opt (- n 1))
                                                      ((Some v) (+ v a)) ((None) 0)))))
          (Some (+ a x))))
      (declare run-step (Integer -> Optional Integer))
      (define (run-step n) (step-opt n))
      (define (k0) (the Integer 1))")
    (codegen-test-compile
     (with-output-to-string (s)
       (loop :for i :from 1 :to 8 :for prev :from 0
             :do (format s "(define (k~D &key (x (k~D)) (y (k~D))) (+ x y))~%" i prev prev))
       (write-string "(define (run-k) (k8))" s)))
    (is (= 16 (codegen-test-eval "(use-tree 4)")))
    (is (codegen-test-eval "(== (Some 56) (run-step 2))"))
    (is (= 256 (codegen-test-eval "(run-k)")))
    (when (coalton-impl/settings:coalton-release-p)
      ;; These used to grow to hundreds or thousands of worker calls. Each
      ;; caller needs just its own defaults and its final positional call.
      (dolist (name '("TREE" "USE-TREE" "RUN-STEP" "K8" "RUN-K"))
        (is (< (traverse:count-nodes (tc:lookup-code entry:*global-environment* (intern name))) 100))))))

(deftest keyword-late-specialization-and-inlining ()
  (with-codegen-test-environment
    (compile-keyword-test-provider
     "(declare keyed (Num :a => :a &key (:d :a) -> :a))
      (define (keyed x &key (d 2)) (+ x d))
      (declare floats (F32 &key (:d F32) -> F32))
      (define (floats x &key (d 9.0f0)) (- x d))
      (specialize keyed floats (F32 &key (:d F32) -> F32))
      (declare wrapper ((Num :a) (Eq :b) => :a * :b -> :a))
      (define (wrapper x y) (if (== y y) (keyed x) x))
      (monomorphize)
      (declare partial (Num :a => :a * Integer -> :a))
      (define (partial x y) (wrapper x y))
      (inline)
      (declare recur (Num :a => UFix * :a -> :a))
      (define (recur n x) (if (== n 0) x (recur (- n 1) (keyed x))))
      (inline)
      (declare factory (&key (:offset Integer) (:tag (Optional :b)) -> (Integer -> Tuple Integer Integer)))
      (define (factory &key (offset 1) (tag None))
        (match tag ((Some _) (fn (x) (Tuple x 0))) ((None) (fn (x) (Tuple x offset)))))
      (inline)
      (declare unary (Integer -> Tuple Integer Integer))
      (define unary (factory))
      (define (same-tu x) (unary x))")
    (codegen-test-compile
     "(monomorphize)
      (declare full (F32 * Integer -> F32))
      (define (full x y) (partial x y))
      (define (other-tu x) (unary x))")
    (let ((expected (if coalton-impl/settings:*coalton-disable-specialization* 12.0f0 1.0f0)))
      (is (= expected (codegen-test-eval "(full 10.0f0 1)")))
      (is (= expected (codegen-test-eval
                       "(let ((declare f (Num :a => :a -> :a)) (f (fn (y) (keyed y)))) (f 10.0f0))"))))
    (is (codegen-test-eval "(== (same-tu 3) (Tuple 3 1))"))
    (when (coalton-impl/settings:coalton-release-p)
      (is (= 1 (count (intern "RECUR") (keyword-test-calls "RECUR") :key #'ast:node-rator-name)))
      (dolist (name '("SAME-TU" "OTHER-TU"))
        (is (notany (lambda (c) (and (ast:node-rator-name c)
                                     (search "UNARY" (symbol-name (ast:node-rator-name c)))))
                    (keyword-test-calls name)))))))

(deftest keyword-forwarding-captures-and-hints ()
  (with-codegen-test-environment
    (codegen-test-event-recorder)
    (codegen-test-compile
     "(declare keyed (Num :a => :a &key (:d :a) -> :a))
      (define (keyed x &key (d 2)) (+ x d))
      (declare alias (Integer &key (:d Integer) -> Integer))
      (define alias keyed)
      (declare base (Integer &key (:x Integer) -> Integer))
      (define (base n &key (x 1)) (+ n x))
      (declare simple-alias (Integer &key (:x Integer) -> Integer))
      (define simple-alias base)
      (declare let-alias (Integer &key (:x Integer) -> Integer))
      (define let-alias (let ((g base)) g))
      (inline)
      (declare hot (Integer &key (:x Integer) -> Integer))
      (define (hot n &key (x 1)) (+ n x))
      (define hot-alias hot)
      (declare eq-key (Eq :a => :a &key (:v :a) -> Boolean))
      (define (eq-key x &key (v x)) (== x v))
      (inline)
      (declare invoke-key ((:a &key (:v :a) -> Boolean) * :a -> Boolean))
      (define (invoke-key f x) (f x :v x))
      (inline)
      (declare make-adder (Integer -> (Integer &key (:d Integer) -> Integer)))
      (define (make-adder base) (fn (x &key (d base)) (+ x d)))
      (declare add-two (Integer &key (:d Integer) -> Integer))
      (define add-two (make-adder 2))
      (declare saved-adder (Integer &key (:d Integer) -> Integer))
      (define saved-adder (make-adder (observe 8)))")
    (codegen-test-compile
     "(define (via-constrained x) (alias x :d 5))
      (define (via-constrained-inline x) (inline (alias x)))
      (define (via-let x) (let-alias x :x 3))
      (define (via-inline x) (inline (simple-alias x)))
      (define (via-noinline x) (noinline (hot-alias x)))
      (define (via-factory x) (noinline (add-two x :d 4)))
      (define (via-closure x) (let g = (make-adder (+ x 100))) (noinline (g x)))
      (declare via-eq (Optional Integer -> Boolean))
      (define (via-eq x) (invoke-key eq-key x))
      (declare captured (Integer -> Integer))
      (define (captured n)
        (let f = (make-adder (observe n)))
        (+ (f 10) (f 20 :d 1)))")
    (is (= 12 (codegen-test-eval "(via-constrained 7)")))
    (is (= 10 (codegen-test-eval "(via-let 7)")))
    (is (= 6 (codegen-test-eval "(via-factory 2)")))
    (is (= 104 (codegen-test-eval "(via-closure 2)")))
    (is (= 18 (codegen-test-eval "(+ (saved-adder 1) (saved-adder 1))")))
    (is (equal '(8) *codegen-events*))
    (setf *codegen-events* nil)
    (is (codegen-test-eval "(via-eq (Some 7))"))
    (is (= 38 (codegen-test-eval "(captured 7)")))
    (is (equal '(7) *codegen-events*))
    (when (coalton-impl/settings:coalton-release-p)
      (dolist (name '("VIA-CONSTRAINED" "VIA-LET" "VIA-EQ" "CAPTURED" "VIA-FACTORY" "VIA-CLOSURE"))
        (is (notany #'ast:node-keyword-rands (keyword-test-calls name))))
      (dolist (name '("VIA-NOINLINE" "VIA-FACTORY" "VIA-CLOSURE"))
        (is (some (lambda (c) (getf (ast:node-properties c) :noinline)) (keyword-test-calls name))))
      (flet ((worker (call) (and (ast:node-rator-name call)
                                  (search "%POSITIONAL" (symbol-name (ast:node-rator-name call))))))
        (is (notany #'worker (keyword-test-calls "VIA-INLINE")))
        (is (notany #'worker (keyword-test-calls "VIA-CONSTRAINED-INLINE")))
        (is (some #'worker (keyword-test-calls "VIA-NOINLINE")))))))

(deftest codegen-loop-snapshots-survive-updates ()
  (with-codegen-test-environment
    (dolist (loop-name '("for" "for*"))
      (dolist (binding '("(let ((snapshot i)) BODY)"
                        "(progn (let snapshot = i) BODY)"
                        "(match i (snapshot BODY))"))
        (let* ((save "(coalton/cell:write! saved
                       (Cons (fn () snapshot) (coalton/cell:read saved)))")
               (body (concatenate 'string (subseq binding 0 (search "BODY" binding))
                                  save (subseq binding (+ 4 (search "BODY" binding)))))
               (functions (codegen-test-eval
                           (format nil
                            "(let ((saved (coalton/cell:new Nil)))
                               (~A ((i (the Integer 0) (+ i 1))) :repeat 3 ~A)
                               (coalton/cell:read saved))" loop-name body))))
          (is (equal '(2 1 0) (mapcar #'funcall functions))))))))

(deftest codegen-retains-functions-imported-by-lisp ()
  (with-codegen-test-environment
    (is (= 4 (codegen-test-eval
              "(let ((f (fn (x) (+ x (the Integer 1)))))
                 (f 2)
                 (lisp (-> Integer) (f) (cl:funcall f 3)))")))
    (let ((function (codegen-test-eval
                     "(let ((f (fn (x) (+ x (the Integer 1)))))
                        (f 2)
                        (fn () (lisp (-> Integer) (f) (cl:funcall f 4))))")))
      (is (= 5 (funcall function)))
      (is (= 5 (funcall function))))))

(deftest codegen-transparent-nested-patterns ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(repr :transparent)
      (define-type IntList (IntList (List Integer)))
      (declare head-or-zero (IntList -> Integer))
      (define (head-or-zero xs)
        (match xs ((IntList (Cons x _)) x) ((IntList (Nil)) 0)))
      (repr :transparent)
      (define-type (Wrapped :a) (Wrapped (Optional (Tuple :a :a))))
      (declare first-or-zero (Wrapped Integer -> Integer))
      (define (first-or-zero x)
        (match x ((Wrapped (Some (Tuple a _))) a) ((Wrapped (None)) 0)))")
    (is (= 42 (codegen-test-eval "(head-or-zero (IntList (make-list 42 43)))")))
    (is (= 0 (codegen-test-eval "(head-or-zero (IntList Nil))")))
    (is (= 42 (codegen-test-eval "(first-or-zero (Wrapped (Some (Tuple 42 43))))")))
    (is (= 0 (codegen-test-eval "(first-or-zero (Wrapped None))")))))

(deftest codegen-inline-loop-initializer-scope ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(inline)
      (declare sequential-init (Integer -> Integer))
      (define (sequential-init n)
        (for* ((i n (+ i 1)) (j i (+ j 1))) :returns j :repeat 1 (values)))
      (inline)
      (declare recursive-init (Integer -> Integer))
      (define (recursive-init n)
        (for ((j i (+ j 1)) (i n (+ i 1))) :returns j :repeat 1 (values)))
      (inline)
      (declare shadow-init (Integer -> Integer))
      (define (shadow-init i)
        (for* ((i (+ i 1) (+ i 1)) (j i (+ j i))) :returns j :repeat 1 (values)))")
    (is (= 11 (codegen-test-eval "(sequential-init 10)")))
    (is (= 11 (codegen-test-eval "(recursive-init 10)")))
    (is (= 23 (codegen-test-eval "(shadow-init 10)")))
    (is (= 32 (codegen-test-eval "(+ (sequential-init 10) (sequential-init 20))")))))

(deftest codegen-nullary-resumption-evaluates-operand ()
  (with-codegen-test-environment
    (codegen-test-event-recorder)
    (codegen-test-compile "(define-resumption Stop)
                           (define-resumption (StopWith Integer))")
    (is (= 42 (codegen-test-eval
               "(resumable (resume-to (match (observe 7) (_ Stop)))
                  ((Stop) 42))")))
    (is (equal '(7) *codegen-events*))
    (setf *codegen-events* nil)
    (is (= 8 (codegen-test-eval
              "(resumable (resume-to (StopWith (observe 8))) ((StopWith x) x))")))
    (is (equal '(8) *codegen-events*))
    (setf *codegen-events* nil)
    (signals simple-error
      (codegen-test-eval
       "(resumable (resume-to (progn (lisp (-> Void) () (cl:error \"operand failed\")) Stop))
          ((Stop) (observe 9)))"))
    (is (null *codegen-events*))))

(deftest codegen-class-constants-initialize-once ()
  (with-codegen-test-environment
    (codegen-test-event-recorder)
    (codegen-test-compile
     "(define-class (Stamp :a) (stamp :a))
      (define-instance (Stamp Integer) (define stamp (observe 9)))
      (define-class (Counter :a) (counter (coalton/cell:Cell :a)))
      (define-instance (Counter Integer) (define counter (coalton/cell:new 0)))")
    (is (equal '(9) *codegen-events*))
    (setf *codegen-events* nil)
    (codegen-test-compile
     "(declare get-stamp (Void -> Integer))
      (define (get-stamp) stamp)
      (declare get-counter (Void -> coalton/cell:Cell Integer))
      (define (get-counter) counter)")
    (is (= 9 (codegen-test-eval "(get-stamp)")))
    (is (= 9 (codegen-test-eval "(get-stamp)")))
    (is (null *codegen-events*))
    (codegen-test-compile
     "(define-class (Callback :a) (callback (Void -> :a)))
      (define-instance (Callback Integer)
        (define callback (match (observe 7) (_ (fn () 42)))))")
    (is (equal '(7) *codegen-events*))
    (setf *codegen-events* nil)
    (is (= 42 (codegen-test-eval "(the Integer (callback))")))
    (is (= 42 (codegen-test-eval "(the Integer (callback))")))
    (is (null *codegen-events*))
    (codegen-test-eval "(coalton/cell:write! (get-counter) 42)")
    (is (= 42 (codegen-test-eval "(coalton/cell:read (get-counter))")))))

(deftest contextual-class-constants-retain-the-stored-value ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Seed :a) (seed :a))
      (define-instance (Seed Boolean) (define seed False))
      (define-class (HasCell :a)
        (shared (coalton/cell:Cell :a))
        (fresh-cell (Void -> coalton/cell:Cell :a)))
      (define-instance (Seed :a => HasCell :a)
        (define shared (coalton/cell:new seed))
        (define (fresh-cell) (coalton/cell:new seed)))
      (define-class (HasCell :a => Child :a))
      (define-instance (Child Boolean))")
    (codegen-test-compile
     "(declare direct-cell (Void -> coalton/cell:Cell Boolean))
      (define (direct-cell) shared)
      (inline)
      (declare child-cell (Child :a => :a -> coalton/cell:Cell :a))
      (define (child-cell _) shared)
      (declare inlined-cell (Void -> coalton/cell:Cell Boolean))
      (define (inlined-cell) (child-cell True))
      (declare stored-cell (Void -> coalton/cell:Cell Boolean))
      (define (stored-cell) (noinline (child-cell True)))")
    (codegen-test-eval "(coalton/cell:write! (direct-cell) True)")
    (is (eq coalton:True (codegen-test-eval "(coalton/cell:read (direct-cell))")))
    ;; Both paths start at the same Child dictionary, built in the first unit.
    (is (eq (codegen-test-eval "(stored-cell)") (codegen-test-eval "(inlined-cell)")))
    ;; An explicitly nullary method, unlike a constant, runs on every call.
    (is (not (eq (codegen-test-eval "(the (coalton/cell:Cell Boolean) (fresh-cell))")
                 (codegen-test-eval "(the (coalton/cell:Cell Boolean) (fresh-cell))"))))))

(deftest contextual-function-fields-initialize-once ()
  (dolist (inline-methods '(nil t))
    (let ((coalton-impl/codegen/inliner::*inline-methods-p* inline-methods))
      (with-codegen-test-environment
        (codegen-test-compile
         "(define-class (Seed :a) (seed :a))
          (define-instance (Seed Boolean) (define seed False))
          (define-instance (Seed String) (define seed \"s\"))
          (define-class (Latch :a)
            (exchange (:a -> :a))
            (take-seed (Void -> Optional :a))
            (pair-seeds (Seed :b => Void -> Tuple :a :b)))
          (define-instance (Seed :a => Latch :a)
            (inline)
            (define exchange
              (let ((state (coalton/cell:new seed)))
                (fn (x) (coalton/cell:swap! state x))))
            (define take-seed
              (let ((state (coalton/cell:new (Some seed))))
                (fn () (coalton/cell:swap! state None))))
            (define pair-seeds (let ((pair (Tuple seed seed))) (fn () pair))))
          (define-class (Latch :a => Child :a))
          (define-instance (Child Boolean))")
        (codegen-test-compile
         "(declare direct (Boolean -> Boolean))
          (define (direct x) (exchange x))
          (declare stored (Child :a => :a -> (:a -> :a)))
          (define (stored _) exchange)
          (declare take-once (Void -> Optional Boolean))
          (define (take-once) (take-seed))")
        (is (eq coalton:False (codegen-test-eval "(direct True)")))
        (is (eq coalton:True (codegen-test-eval "(direct True)")))
        (let ((callback (codegen-test-eval "(noinline (stored False))")))
          (coalton:call-coalton-function callback coalton:False)
          (is (eq coalton:False (coalton:call-coalton-function callback coalton:True)))
          (is (eq coalton:True (coalton:call-coalton-function callback coalton:True))))
        (is (eq coalton:True (codegen-test-eval "(== (Some False) (take-once))")))
        (is (eq coalton:True (codegen-test-eval "(== None (take-once))")))
        (is (eq coalton:True (codegen-test-eval "(== (Tuple False \"s\") (pair-seeds))")))))))

(deftest contextual-method-values-are-computed-on-first-use ()
  (with-codegen-test-environment
    (codegen-test-event-recorder)
    (codegen-test-compile
     "(define-class (Pretty :a) (pretty (:a -> String)) (pretty-line (:a -> String)))
      (define-instance (Pretty Integer) (define (pretty _) \"n\") (define (pretty-line _) \"n\"))
      (define-instance (Pretty :a => Pretty (List :a))
        (define (pretty _) \"list\")
        (define pretty-line pretty))

      (define-class (Dflt :a) (dflt :a) (dflt-alias :a) (dflt-helper :a))
      (define-instance (Dflt Integer) (define dflt 0) (define dflt-alias 0) (define dflt-helper 0))
      (declare get-dflt (Dflt :a => Unit -> :a))
      (define (get-dflt _) dflt)
      (declare dict-only (Dflt :a => :a -> Unit))
      (define (dict-only _) Unit)
      (define-instance (Dflt :a => Dflt (List :a))
        (define dflt (progn (observe 1) Nil))
        (define dflt-alias dflt)
        (define dflt-helper (noinline (get-dflt Unit))))

      (define-class (Seed :a) (seed :a))
      (define-instance (Seed Boolean) (define seed False))
      (define-class (Shared :a) (shared (coalton/cell:Cell :a)) (shared-alias (coalton/cell:Cell :a)))
      (define-instance (Seed :a => Shared :a)
        (define shared (coalton/cell:new seed))
        (define shared-alias shared))
      (declare write-read (Shared :a => :a -> :a))
      (define (write-read x)
        (coalton/cell:write! shared x)
        (coalton/cell:read shared-alias))

      (define-class (Fun :f) (fmap* ((:a -> :b) * :f :a -> :f :b)))
      (define-class (Fun :m => Mon :m) (unit* (:a -> :m :a)) (bind* (:m :a * (:a -> :m :b) -> :m :b)))
      (define-instance (Fun Optional) (define (fmap* f x) (map f x)))
      (define-instance (Mon Optional) (define (unit* x) (Some x)) (define (bind* x f) (>>= x f)))
      (declare lift-m (Mon :m => (:a -> :b) * :m :a -> :m :b))
      (define (lift-m f x) (bind* x (fn (a) (unit* (f a)))))
      (define-type (Wrap :m :a) (Wrap (:m :a)))
      (define-instance (Mon :m => Fun (Wrap :m)) (define fmap* lift-m))
      (define-instance (Mon :m => Mon (Wrap :m))
        (define (unit* x) (Wrap (unit* x)))
        (define (bind* w f) (match w ((Wrap x) (Wrap (bind* x (fn (a) (match (f a) ((Wrap y) y)))))))))
      (declare unwrap-wrap (Wrap :m :a -> :m :a))
      (define (unwrap-wrap w) (match w ((Wrap x) x)))

      (define-class (Circular :a) (left :a) (right :a))
      (define-instance (Circular Integer) (define left 0) (define right 0))
      (define-instance (Circular :a => Circular (List :a))
        (define left right)
        (define right left))")
    ;; Building a dictionary does not run its initializers, so they can use
    ;; the instance being defined, including through a superclass.
    (is (equal "list" (codegen-test-eval "(pretty-line (the (List Integer) Nil))")))
    (codegen-test-eval "(noinline (dict-only (the (List Integer) Nil)))")
    (is (null *codegen-events*))
    (is (null (codegen-test-eval "(the (List Integer) dflt-alias)")))
    (is (equal '(1) *codegen-events*))
    (is (null (codegen-test-eval "(the (List Integer) dflt-helper)")))
    (is (= 42 (codegen-test-eval "(unwrap-wrap (fmap* (fn (x) (+ x 1)) (Wrap (Some 41))))")))
    ;; An alias reads the value stored in the same dictionary.
    (is (eq coalton:True (codegen-test-eval "(write-read True)")))
    (handler-case (progn (codegen-test-eval "(the (List Integer) left)")
                         (is nil "A circular method value was computed"))
      (error (err)
        (is (search "depends on itself" (princ-to-string err)))))))

(deftest contextual-method-values-are-computed-at-each-type ()
  ;; One stored value would serve every type that callers choose for the
  ;; method's own variables, so the value is computed at each use.
  (with-codegen-test-environment
    (codegen-test-event-recorder)
    (codegen-test-compile
     "(define-class (Seed :a) (seed :a))
      (define-instance (Seed Boolean) (define seed False))
      (define-class (Slot :a) (slot (Tuple :a (coalton/cell:Cell (Optional :b)))))
      (define-instance (Seed :a => Slot :a)
        (define slot (Tuple seed (coalton/cell:new None))))
      (declare probe (Void -> Optional String))
      (define (probe)
        (let (Tuple _ ints) = (the (Tuple Boolean (coalton/cell:Cell (Optional Integer))) slot))
        (coalton/cell:write! ints (Some 5))
        (let (Tuple _ strings) = (the (Tuple Boolean (coalton/cell:Cell (Optional String))) slot))
        (coalton/cell:read strings))

      (define-class (Monad :m => Fails :m) (fail-with (String -> :m :a)))
      (define-instance (Fails Optional) (define (fail-with _) None))
      (define-instance (Fails :m => Fails (coalton/monad/statet:StateT :s :m))
        (define fail-with (progn (observe 1) (compose lift fail-with))))
      (declare attempt (Integer -> Optional (Tuple Integer String)))
      (define (attempt n)
        (coalton/monad/statet:run-stateT (fail-with \"no\") n))")
    (is (eq coalton:True (codegen-test-eval "(== None (probe))")))
    (is (eq coalton:True (codegen-test-eval "(== None (attempt 1))")))
    (is (eq coalton:True (codegen-test-eval "(== None (attempt 2))")))
    (is (equal '(1 1) *codegen-events*))))

(deftest value-methods-can-be-functions-in-an-instance ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Pick :f) (pick :f))
      (define-instance (Eq :a => Pick (:a -> Boolean)) (define (pick x) (== x x)))
      (declare use-pick (Integer -> Boolean))
      (define (use-pick n) (pick n))
      (declare use-pick-noinline (Integer -> Boolean))
      (define (use-pick-noinline n) (noinline (pick n)))
      (declare map-pick (List Integer -> List Boolean))
      (define (map-pick xs) (map pick xs))

      (define-class (Pick0 :f) (pick0 :f))
      (define-instance (Eq :a => Pick0 (Void -> List :a)) (define (pick0) Nil))
      (declare use-pick0 (Void -> List Integer))
      (define (use-pick0) ((the (Void -> List Integer) pick0)))

      (define-class (Anything :x))
      (define-instance (Anything :x))
      (define-class (Constrained :f) (constrained (Anything :f => :f)))
      (define-instance (Eq :a => Constrained (:a -> Boolean)) (define (constrained x) (== x x)))
      (declare use-constrained (Integer -> Boolean))
      (define (use-constrained n) (constrained n))
      (define-class (Global :f) (global (Anything :f => :f)))
      (define-instance (Global (String -> Boolean)) (define (global _) False))
      (declare use-global (String -> Boolean))
      (define (use-global s) (global s))")
    (is (eq coalton:True (codegen-test-eval "(use-pick 5)")))
    (is (eq coalton:True (codegen-test-eval "(use-pick-noinline 5)")))
    (is (equal (list coalton:True coalton:True) (codegen-test-eval "(map-pick (Cons 1 (Cons 2 Nil)))")))
    (is (null (codegen-test-eval "(use-pick0)")))
    (is (eq coalton:True (codegen-test-eval "(use-constrained 5)")))
    (is (eq coalton:False (codegen-test-eval "(use-global \"s\")")))))

(deftest redefined-contextual-methods-reach-old-callers ()
  ;; Release mode assumes no redefinition.
  (unless (coalton-impl/settings:coalton-release-p)
    (with-codegen-test-environment
      (codegen-test-compile
       "(define-class (Greet :a) (greet (:a -> String)))
        (define-instance (Eq :a => Greet (List :a)) (define (greet _) \"old\"))
        (define (hello) (greet (the (List Integer) Nil)))")
      (is (equal "old" (codegen-test-eval "(hello)")))
      (codegen-test-compile
       "(define-instance (Eq :a => Greet (List :a)) (define greet (const \"new\")))")
      (is (equal "new" (codegen-test-eval "(hello)"))))))

(deftest lazy-fields-are-computed-once ()
  (let* ((calls 0)
         (field (coalton-impl/runtime/lazy-field:make-lazy-field
                 (lambda (dict)
                   (incf calls)
                   (when (= calls 1)
                     (error "First attempt fails"))
                   (list dict)))))
    ;; A computation that exits without a value is tried again.
    (signals error (coalton-impl/runtime/lazy-field:field-value field 'dict))
    (let ((value (coalton-impl/runtime/lazy-field:field-value field 'dict)))
      (is (equal '(dict) value))
      (is (eq value (coalton-impl/runtime/lazy-field:field-value field 'dict)))
      (is (= 2 calls))))
  #+sb-thread
  (let* ((calls 0)
         (lock (sb-thread:make-mutex))
         (field (coalton-impl/runtime/lazy-field:make-lazy-field
                 (lambda (dict)
                   (declare (ignore dict))
                   (sb-thread:with-mutex (lock) (incf calls))
                   (sleep 0.05)
                   (list 'value))))
         (threads (loop :repeat 4
                        :collect (sb-thread:make-thread
                                  (lambda () (coalton-impl/runtime/lazy-field:field-value field nil)))))
         (values (mapcar #'sb-thread:join-thread threads)))
    ;; Concurrent first uses wait for one computation.
    (is (= 1 calls))
    (is (every (lambda (value) (eq value (first values))) values))))

(deftest codegen-dictionary-hoisting-preserves-keywords ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(declare consume-eq (Eq :a => :a * :a -> Boolean))
      (define (consume-eq x y) (== x y))
      (declare compare-key (Eq :a => :a &key (:other :a) -> Boolean))
      (define (compare-key x &key (other x))
        (consume-eq (Cons x Nil) (Cons other Nil)))")
    (is (eq coalton:True (codegen-test-eval "(compare-key (the Integer 1))")))
    (is (eq coalton:True (codegen-test-eval "(compare-key (the Integer 1) :other 1)")))
    (is (eq coalton:False (codegen-test-eval "(compare-key (the Integer 1) :other 2)")))
    (is (eq coalton:False (codegen-test-eval "(compare-key \"one\" :other \"two\")")))))

(deftest codegen-exception-constructors-as-values ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-exception Problem (EmptyProblem) (NumberProblem Integer))
      (declare raise-problem (Problem -> Integer))
      (define (raise-problem problem) (throw problem))
      (declare raise-using ((Integer -> Problem) -> Integer))
      (define (raise-using constructor) (throw (constructor 42)))")
    (is (= 1 (codegen-test-eval "(catch (throw EmptyProblem) ((EmptyProblem) 1) (_ 0))")))
    (is (= 2 (codegen-test-eval "(catch (raise-problem EmptyProblem) ((EmptyProblem) 2) (_ 0))")))
    (is (= 42 (codegen-test-eval "(catch (raise-using NumberProblem) ((NumberProblem x) x) (_ 0))")))))

(deftest exception-redefinition-keeps-exception-status ()
  ;; Redefining a type does not remove its instances, so an exception type
  ;; cannot become an ordinary type while keeping its Exception instance.
  (with-codegen-test-environment
    (codegen-test-compile "(define-exception Problem (Problem Integer))")
    (codegen-test-compile "(define-exception Problem (Problem Integer) (OtherProblem String))")
    (signals tc:tc-error
      (codegen-test-compile "(define-type Problem (Problem Integer))"))))

(deftest resumption-redefinition-keeps-resumption-status ()
  ;; Likewise for resumption types and their Resumption instances.
  (with-codegen-test-environment
    (codegen-test-compile "(define-resumption (Retry Integer))")
    (codegen-test-compile "(define-resumption (Retry Integer) \"Retry the operation.\")")
    (signals tc:tc-error
      (codegen-test-compile "(define-type Retry (Retry Integer))"))))

(deftest codegen-handler-payload-patterns ()
  (with-codegen-test-environment
    (codegen-test-event-recorder)
    (codegen-test-compile
     "(define-exception Problem (NumberProblem Integer) (ListProblem (List Integer)))
      (define-resumption (NumberResume Integer))
      (define-resumption (ListResume (List Integer)))
      (define *state* (the Integer 0))")
    (is (= 20 (codegen-test-eval
               "(catch (throw (NumberProblem 2))
                  ((NumberProblem 1) 10) ((NumberProblem _) 20))")))
    (is (= 30 (codegen-test-eval
               "(catch (catch (throw (NumberProblem 2)) ((NumberProblem 1) 10))
                  ((NumberProblem 2) 30))")))
    (is (= 2 (codegen-test-eval
              "(catch (throw (ListProblem (make-list 1 2)))
                 ((ListProblem (Nil)) 0) ((ListProblem (Cons 1 (Cons x _))) x) (_ 3))")))
    (is (= 20 (codegen-test-eval
               "(resumable (resume-to (NumberResume 2))
                  ((NumberResume 1) 10) ((NumberResume _) 20))")))
    (is (= 30 (codegen-test-eval
               "(resumable (resumable (resume-to (NumberResume 2)) ((NumberResume 1) 10))
                  ((NumberResume 2) 30))")))
    (is (= 2 (codegen-test-eval
              "(resumable (resume-to (ListResume (make-list 1 2)))
                 ((ListResume (Nil)) 0) ((ListResume (Cons 1 (Cons x _))) x))")))
    ;; Resumption bodies run outside the dynamic extent being resumed from.
    (is (= 0 (codegen-test-eval
              "(resumable (dynamic-bind ((*state* 9)) (resume-to (NumberResume 2)))
                 ((NumberResume 2) *state*))")))
    (signals simple-error
      (codegen-test-eval "(resumable (resume-to (NumberResume 2)) ((NumberResume 1) 10))"))
    (is (= 3 (codegen-test-eval "(resumable (observe 3) ((NumberResume _) (observe 1)))")))
    (is (equal '(3) *codegen-events*))))

(deftest handler-payload-comparison-requires-its-index ()
  (with-codegen-test-environment
    ;; Parcel's tag is shared by parcels with different field types. Neither
    ;; that tag nor the representations of TextView and Some prove String.
    (let* ((src (source:make-source-string
                 "(define-type (Parcel :a) (ParcelOf :a))
                  (repr :transparent) (define-type TextView (View (Parcel (Parcel (Optional String)))))
                  (define-type (Route :a)
                    (declare TextRoute (Route TextView)) (declare IntRoute (Route (Parcel (Parcel (Optional Integer))))))
                  (define-type Dispatch (declare Item (:a * Route :a -> Dispatch)))
                  (define-exception Notice (Notify Dispatch) (Nested (Optional (Optional String))))
                  (define-resumption (Use Dispatch))
                  (declare on-catch ((Void -> String) -> String))
                  (define (on-catch work) (catch (work)
                    ((Notify (Item (View (ParcelOf (ParcelOf (Some (= s \"keep\"))))) (TextRoute))) s)
                    (_ \"other\")))
                  (declare on-handle ((Void -> String) -> String))
                  (define (on-handle work) (handle (work)
                    ((Notify (Item (View (ParcelOf (ParcelOf (Some (= s \"keep\"))))) (TextRoute))) s)
                    (_ \"other\")))
                  (declare on-resume ((Void -> String) -> String))
                  (define (on-resume work) (resumable (work)
                    ((Use (Item (View (ParcelOf (ParcelOf (Some (= s \"keep\"))))) (TextRoute))) s)
                    ((Use _) \"other\")))
                  (declare nested-none ((Void -> String) -> String))
                  (define (nested-none work) (catch (work) ((Nested (Some (None))) \"yes\") (_ \"no\")))"))
           (program (with-open-stream (s (source:source-stream src))
                      (entry:entry-point (parser:with-reader-context s (parser:read-program s src))))))
      ;; Inspect only: never run the generated functions on a possibly
      ;; ill-guarded field. Count every comparison, not just the first one.
      (labels ((definition (name tree)
                 (when (consp tree)
                   (if (and (eq (first tree) 'defun) (eq (second tree) name))
                       tree
                       (some (lambda (x) (definition name x)) tree))))
               (witness-p (form)
                 (and (consp form) (eq (car form) 'typep)
                      (equal (third form) `(quote ,(intern "ROUTE/TEXTROUTE")))))
               (guarded-count (form guarded)
                 (cond ((atom form) 0)
                       ((eq (car form) 'quote) 0)
                       ((eq (car form) 'string=) (is guarded) 1)
                       ((eq (car form) 'and)
                        (loop :for test :in (rest form)
                              :sum (guarded-count test guarded)
                              :do (when (witness-p test) (setf guarded t))))
                       (t (loop :for sub :in form :sum (guarded-count sub guarded))))))
        (dolist (name '("ON-CATCH" "ON-HANDLE" "ON-RESUME"))
          (let ((fn (definition (intern name) program)))
            (is (= 1 (guarded-count fn nil)))
            (is (zerop (count-tree-occurrences 'coalton-impl/runtime:unwrap-cl-some fn)))))
        ;; The direct accessor is valid for Optional String above, but not
        ;; when the Some payload might itself be None.
        (is (plusp (count-tree-occurrences 'coalton-impl/runtime:unwrap-cl-some
                                           (definition (intern "NESTED-NONE") program))))))))

(deftest some-readers-use-coalton-representations ()
  ;; Wrap erases to Box, whose Lisp definition hasn't been evaluated yet.
  (with-codegen-test-environment
    (let ((form (codegen-test-inspect
                 "(define-type Box (Box Integer))
                  (repr :transparent) (define-type (Wrap :a) (Wrap :a))
                  (declare unbox (Optional (Wrap Box) -> Integer))
                  (define (unbox o) (match o ((Some (Wrap (Box x))) x) ((None) 0)))")))
      (is (zerop (count-tree-occurrences 'coalton-impl/runtime:unwrap-cl-some form)))
      (eval form))
    (let ((form (codegen-test-inspect
                 "(declare unnest (Optional (Wrap (Optional Integer)) -> Integer))
                  (define (unnest o) (match o ((Some (Wrap (Some x))) x) (_ 0)))")))
      (is (plusp (count-tree-occurrences 'coalton-impl/runtime:unwrap-cl-some form)))
      (eval form))
    (is (= 3 (codegen-test-eval "(unbox (Some (Wrap (Box 3))))")))
    (is (= 3 (codegen-test-eval "(unnest (Some (Wrap (Some 3))))")))
    (is (= 0 (codegen-test-eval "(unnest (Some (Wrap None)))")))))

(deftest some-readers-use-stable-native-types ()
  (with-codegen-test-environment
    (let ((form (codegen-test-inspect
                 "(declare read-cell (Optional (coalton/cell:Cell Integer) -> Integer))
                  (define (read-cell o) (match o ((Some c) (coalton/cell:read c)) ((None) 0)))")))
      ;; SUBTYPEP may decline to decide a relationship involving NOT.
      (when (subtypep 'coalton/cell::cell-internal '(not coalton-impl/runtime/optional::cl-optional))
        (is (zerop (count-tree-occurrences 'coalton-impl/runtime:unwrap-cl-some form))))
      (eval form))
    (is (= 3 (codegen-test-eval "(read-cell (Some (coalton/cell:new 3)))")))))

(deftest some-readers-distrust-user-native-types ()
  ;; The unit being generated redefines PAYLOAD-REP, so its earlier definition
  ;; in this image must not decide whether Some's field is unwrapped.
  (with-codegen-test-environment
    (eval `(deftype ,(intern "PAYLOAD-REP") () 'integer))
    (let ((*features* (cons ':coalton-lisp-toplevel *features*)))
      (codegen-test-compile
       "(lisp-toplevel () (cl:deftype payload-rep () 'cl:t))
        (repr :native payload-rep) (define-type Payload)
        (repr :transparent) (define-type (Wrap :a) (Wrap :a))
        (declare payload-none? (Optional (Wrap Payload) -> Boolean))
        (define (payload-none? o)
          (match o
            ((Some (Wrap p)) (lisp (-> Boolean) (p) (cl:eq p coalton-impl/runtime:cl-none)))
            ((None) False)))"))
    (is (eq t (codegen-test-eval
               "(payload-none? (Some (Wrap (lisp (-> Payload) () coalton-impl/runtime:cl-none))))")))))

(deftest handler-witnesses-preserve-independent-comparisons ()
  (with-codegen-test-environment
    (codegen-test-event-recorder)
    (codegen-test-compile
     "(define-type Meter (Mark Integer))
      (define-instance (Eq Meter)
        (define (== (Mark a) (Mark b)) (observe b) (== a b)))
      (define-instance (Num Meter)
        (define (+ a _) a) (define (- a _) a) (define (* a _) a) (define (fromInt n) (Mark n)))
      (define-type (Parcel :a) (ParcelOf :a))
      (repr :transparent) (define-type Measured (Measured (Parcel Meter)))
      (define-type (Route :a) (declare Wrapped (Route Measured)) (declare Plain (Route (Parcel Meter))))
      (define-type Payload (declare Item (:v * Meter * Route :v -> Payload)))
      (define-exception Notice (Notify Payload))
      (define-resumption (Use Payload))
      (define *phase* (the Integer 0))")
    (dolist (dispatch '(("catch" "throw" "Notify" 2) ("handle" "throw" "Notify" 12)
                        ("resumable" "resume-to" "Use" 2)))
      (destructuring-bind (op raise ctor expected) dispatch
        (let ((name (format nil "on-~A" op)))
          (codegen-test-compile
           (format nil "(declare ~A (Payload -> Integer))
                        (define (~A p)
                          (~A (dynamic-bind ((*phase* 10)) (~A (~A p)))
                            ((~A (Item (Measured (ParcelOf (= v 2))) 1 (Wrapped)))
                             (match v ((Mark n) (+ n *phase*))))
                            ((~A _) -1)))" name name op raise ctor ctor ctor))
          ;; The two routes have identical representations even before repair.
          ;; The independent 1 must run before the tag; the dependent 2 must
          ;; run exactly once on the tag's success edge and never on failure.
          (dolist (input '(("(Item (ParcelOf (Mark 2)) (Mark 1) Plain)" -1 (1))
                           ("(Item (Measured (ParcelOf (Mark 2))) (Mark 1) Wrapped)" :match (1 2))
                           ("(Item (Measured (ParcelOf (Mark 3))) (Mark 1) Wrapped)" -1 (1 2))))
            (setf *codegen-events* nil)
            (is (= (if (eq (second input) ':match) expected (second input))
                   (codegen-test-eval (format nil "(~A ~A)" name (first input)))))
            (is (equal (third input) (reverse *codegen-events*)))))))))

(deftest codegen-loop-function-bindings-are-assignable ()
  (with-codegen-test-environment
    (dolist (loop-name '("for" "for*"))
      (is (= 2 (codegen-test-eval
                (format nil "(~A ((f (fn () (the Integer 1)) (fn () 2)))
                               :returns (f) :repeat 1 (values))" loop-name)))))
    (is (= 11 (codegen-test-eval
               "(for ((f (fn () i) f) (i (the Integer 10) (+ i 1)))
                  :returns (f) :repeat 1 (values))")))
    (is (= 7 (codegen-test-eval
              "(for ((f (fn (x) (if (== x (the Integer 0)) 1 (f (- x 1))))
                        (fn (_) 7)))
                 :returns (f 3) :repeat 1 (values))")))))

(deftest codegen-calling-convention-attributes-and-entrypoints ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Pair64 (left U64) (right U64))

      (abi :lisp)
      (declare boxed-pair-sum (Pair64 -> U64))
      (define (boxed-pair-sum p)
        (+ (.left p) (.right p)))

      (abi :unpacked)
      (declare unpacked-pair-swap (Tuple Integer Integer -> Tuple Integer Integer))
      (define (unpacked-pair-swap (Tuple a b))
        (Tuple b a))

      (abi :unboxed)
      (declare unboxed-pair-sum (Pair64 -> U64))
      (define (unboxed-pair-sum p)
        (+ (.left p) (.right p)))

      (abi :auto)
      (declare auto-pair-sum (Pair64 -> U64))
      (define (auto-pair-sum p)
        (+ (.left p) (.right p)))

      (define-class (PairOps :a)
        (pair-combine (:a * :a -> Tuple :a :a)))

      (define-instance (PairOps U64)
        (abi :unboxed)
        (define (pair-combine x y)
          (Tuple (+ x y) (* x y))))")
    (let* ((env entry:*global-environment*)
           (boxed-entry (tc:lookup-function env (intern "BOXED-PAIR-SUM")))
           (unpacked-entry (tc:lookup-function env (intern "UNPACKED-PAIR-SWAP")))
           (unboxed-entry (tc:lookup-function env (intern "UNBOXED-PAIR-SUM"))))
      (is (eq ':lisp (tc:function-env-entry-primary-convention boxed-entry)))
      (is (null (tc:function-env-entry-entrypoints boxed-entry)))

      (is (eq ':unpacked (tc:function-env-entry-primary-convention unpacked-entry)))
      (is (= 1 (length (tc:function-env-entry-entrypoints unpacked-entry))))
      (is (fboundp (intern "UNPACKED-PAIR-SWAP")))
      (is (fboundp (intern "UNPACKED-PAIR-SWAP%UNPACKED")))

      #+sbcl
      (when (and coalton-impl/settings:*emit-type-annotations*
                 (coalton-impl/codegen/calling-convention::sbcl-specialized-xep-available-p))
        (is (eq ':unboxed (tc:function-env-entry-primary-convention unboxed-entry)))
        (is (= 2 (length (tc:function-env-entry-entrypoints unboxed-entry))))
        (is (fboundp (intern "UNBOXED-PAIR-SUM")))
        (is (fboundp (intern "UNBOXED-PAIR-SUM%UNPACKED")))
        (is (fboundp (intern "UNBOXED-PAIR-SUM%UNBOXED")))))

    (is (= 30 (codegen-test-eval "(boxed-pair-sum (Pair64 10 20))")))
    (is (eq coalton:True
            (codegen-test-eval "(== (unpacked-pair-swap (Tuple 10 20)) (Tuple 20 10))")))
    (is (= 30 (codegen-test-eval "(unboxed-pair-sum (Pair64 10 20))")))
    (is (= 30 (codegen-test-eval "(auto-pair-sum (Pair64 10 20))")))
    (is (eq coalton:True
            (codegen-test-eval "(== (pair-combine (the U64 5) (the U64 10)) (Tuple 15 50))")))

    ;; Verify portable fallback when :unboxed is disabled (simulating non-SBCL host)
    (let ((coalton-impl/codegen/calling-convention:*enable-unboxed-abi* nil))
      (codegen-test-compile
       "(abi :unboxed)
        (declare portable-pair-sum (Pair64 -> U64))
        (define (portable-pair-sum p)
          (+ (.left p) (.right p)))

        (abi :unboxed)
        (declare portable-scalar-inc (U64 -> U64))
        (define (portable-scalar-inc x)
          (+ x 1))")
      (let* ((env entry:*global-environment*)
             (pair-entry (tc:lookup-function env (intern "PORTABLE-PAIR-SUM")))
             (scalar-entry (tc:lookup-function env (intern "PORTABLE-SCALAR-INC"))))
        (is (eq ':unpacked (tc:function-env-entry-primary-convention pair-entry)))
        (is (= 1 (length (tc:function-env-entry-entrypoints pair-entry))))
        (is (eq ':lisp (tc:function-env-entry-primary-convention scalar-entry)))
        (is (null (tc:function-env-entry-entrypoints scalar-entry))))
      (is (= 30 (codegen-test-eval "(portable-pair-sum (Pair64 10 20))")))
      (is (= 42 (codegen-test-eval "(portable-scalar-inc 41)"))))

    ;; Verify optimization hint printing when *print-calling-convention-occurrences* is enabled
    (let ((output
            (with-output-to-string (*standard-output*)
              (let ((coalton-impl/settings:*print-calling-convention-occurrences* t))
                (codegen-test-compile
                 "(abi :unpacked)
                  (declare logged-swap (Tuple Integer Integer -> Tuple Integer Integer))
                  (define (logged-swap (Tuple a b))
                    (Tuple b a))

                  (declare logged-caller (Tuple Integer Integer -> Tuple Integer Integer))
                  (define (logged-caller p)
                    (logged-swap p))")))))
      (is (search "Generating :UNPACKED entrypoint" output))
      (is (search "LOGGED-SWAP%UNPACKED" output))
      (is (search "Calling" output))
      (is (search "via :UNPACKED entrypoint" output)))

    ;; Invalid abi attributes must signal parse errors
    (signals parser:parse-error
      (codegen-test-compile
       "(abi :invalid)
        (define (bad-fn x) x)"))
    (signals parser:parse-error
      (codegen-test-compile
       "(abi :lisp)
        (abi :unpacked)
        (define (dup-fn x) x)"))
    (signals parser:parse-error
      (codegen-test-compile
       "(abi :lisp)
        (define *bad-val* 42)"))
    (signals parser:parse-error
      (codegen-test-compile
       "(abi :lisp)
        (define-type BadType)"))))

(deftest codegen-calling-convention-composite-and-unboxed-correctness ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-struct Vec2 (vx F64) (vy F64))
      (define-struct SharedTag (label String))
      (define-struct TaggedVec (tag SharedTag) (vec Vec2))

      (abi :unboxed)
      (declare vec2-add (Vec2 * Vec2 -> Vec2))
      (define (vec2-add a b)
        (Vec2 (+ (.vx a) (.vx b))
              (+ (.vy a) (.vy b))))

      (abi :unboxed)
      (declare vec2-dot (Vec2 * Vec2 -> F64))
      (define (vec2-dot a b)
        (+ (* (.vx a) (.vx b))
           (* (.vy a) (.vy b))))

      (abi :unboxed)
      (declare safe-div-u64 (U64 * U64 -> Optional U64))
      (define (safe-div-u64 a b)
        (if (== b 0)
            (return None)
            (Some (coalton/math/integral:quot a b))))

      (abi :unboxed)
      (declare checked-step (U64 * U64 -> Result U64 (Tuple U64 U64)))
      (define (checked-step x limit)
        (if (>= x limit)
            (Err x)
            (Ok (Tuple (+ x 1) (* x 2)))))

      ;; Mutual recursion across unpacked/unboxed entrypoints
      (abi :unboxed)
      (declare even-accum (U64 * Tuple U64 U64 -> Tuple U64 U64))
      (define (even-accum n (Tuple a b))
        (if (== n 0)
            (Tuple a b)
            (odd-accum (- n 1) (Tuple (+ a n) b))))

      (abi :unboxed)
      (declare odd-accum (U64 * Tuple U64 U64 -> Tuple U64 U64))
      (define (odd-accum n (Tuple a b))
        (if (== n 0)
            (Tuple a b)
            (even-accum (- n 1) (Tuple a (+ b n)))))

      ;; Object identity preservation for parameters that escape as whole values
      (abi :unpacked)
      (declare retag-vec (TaggedVec * Vec2 -> TaggedVec))
      (define (retag-vec tv new-vec)
        (TaggedVec (.tag tv) (vec2-add (.vec tv) new-vec)))

      (declare same-tag? (TaggedVec * TaggedVec -> Boolean))
      (define (same-tag? a b)
        (let ((ta (.tag a))
              (tb (.tag b)))
          (lisp (-> Boolean) (ta tb) (cl:eq ta tb))))")
    (is (= 12.0d0
           (codegen-test-eval
            "(vec2-dot (vec2-add (Vec2 1.0d0 2.0d0) (Vec2 0.5d0 1.0d0))
                       (Vec2 2.0d0 3.0d0))")))
    (is (eq coalton:True
            (codegen-test-eval "(== (safe-div-u64 21 3) (Some 7))")))
    (is (eq coalton:None
            (codegen-test-eval "(safe-div-u64 21 0)")))
    (is (eq coalton:True
            (codegen-test-eval "(== (checked-step 4 10) (Ok (Tuple 5 8)))")))
    (is (eq coalton:True
            (codegen-test-eval "(== (checked-step 10 10) (Err 10))")))
    (is (eq coalton:True
            (codegen-test-eval "(== (even-accum 5 (Tuple 0 0)) (Tuple 9 6))")))
    ;; Verify physical EQ identity of SharedTag is preserved across unpacked calls
    (is (eq coalton:True
            (codegen-test-eval
             "(let ((base (TaggedVec (SharedTag \"origin\") (Vec2 1.0d0 2.0d0))))
                (same-tag? (retag-vec base (Vec2 3.0d0 4.0d0))
                           (retag-vec base (Vec2 5.0d0 6.0d0))))")))))

(deftest codegen-calling-convention-higher-order-and-interop ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(abi :unboxed)
      (declare pair-total (Tuple U64 U64 -> U64))
      (define (pair-total (Tuple a b))
        (+ a b))

      (declare apply-to-pairs ((Tuple U64 U64 -> U64) * List (Tuple U64 U64) -> List U64))
      (define (apply-to-pairs f xs)
        (map f xs))

      (declare scale-with-key (Tuple U64 U64 &key (:factor U64) -> U64))
      (define (scale-with-key p &key (factor 2))
        (* factor (pair-total p)))")
    ;; Direct call uses worker; higher-order call and call-coalton-function use :lisp wrapper
    (is (= 30 (codegen-test-eval "(pair-total (Tuple 10 20))")))
    (is (equal '(3 7 11)
               (codegen-test-eval
                "(apply-to-pairs pair-total (make-list (Tuple 1 2) (Tuple 3 4) (Tuple 5 6)))")))
    (is (= 77
           (coalton:call-coalton-function
            (symbol-function (intern "PAIR-TOTAL"))
            (coalton-prelude:Tuple 30 47))))
    (is (= 60 (codegen-test-eval "(scale-with-key (Tuple 10 20))")))
    (is (= 90 (codegen-test-eval "(scale-with-key (Tuple 10 20) :factor 3)")))))

(deftest codegen-unpacked-polymorphic-fields ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(repr :transparent)
      (define-type (Operand :kind) (Operand Integer))
      (define-instance (Eq (Operand Integer))
        (define (== (Operand a) (Operand b)) (== a b)))
      (define-instance (Eq (Operand String))
        (define (== (Operand a) (Operand b)) (== (* a a) (* b b))))
      (define-instance (Eq (Operand Boolean))
        (define (== _ _) True))
      (define-type (Check :a)
        (declare MkCheck ((forall (:x) (Eq :x => :x * :x * :a -> Boolean)) -> Check :a)))
      (define-type (CheckPair :a)
        (MkCheckPair (forall (:x) (Eq :x => :x * :x * :a -> Boolean)) :a))
      (abi :unpacked)
      (declare make-check (Integer -> Check Integer))
      (define (make-check k) (MkCheck (fn (x y n) (and (== x y) (== n k)))))
      (abi :unpacked)
      (declare make-pair (Integer -> CheckPair Integer))
      (define (make-pair k) (MkCheckPair (fn (x y n) (and (== x y) (== n k))) k))")
    (codegen-test-compile
     "(abi :unpacked)
      (declare use-check (Check Integer -> Boolean * Boolean * Boolean))
      (define (use-check (MkCheck f))
        (values (f (the (Operand String) (Operand 1)) (Operand -1) 8)
                (f (the (Operand Integer) (Operand 41)) (Operand 42) 8)
                (f (the (Operand Boolean) (Operand 1)) (Operand 2) 8)))
      (declare round-trip (Integer -> Boolean * Boolean * Boolean))
      (define (round-trip k) (use-check (make-check k)))
      (abi :unpacked)
      (declare use-pair (CheckPair Integer -> Boolean * Boolean * Boolean * Integer))
      (define (use-pair (MkCheckPair f k))
        (values (f (the (Operand String) (Operand 1)) (Operand -1) k)
                (f (the (Operand Integer) (Operand 41)) (Operand 42) k)
                (f (the (Operand Boolean) (Operand 1)) (Operand 2) (1+ k)) k))
      (declare round-trip-pair (Integer -> Boolean * Boolean * Boolean * Integer))
      (define (round-trip-pair k) (use-pair (make-pair k)))")
    ;; Nominally different Eq dictionaries share Integer storage, so a
    ;; wrongly specialized field cannot feed another representation to ==.
    (is (equal '(t nil t) (multiple-value-list (codegen-test-eval "(round-trip 8)"))))
    (is (equal '(t nil nil 8) (multiple-value-list (codegen-test-eval "(round-trip-pair 8)"))))
    ;; Exercise boxed Lisp entrypoints as well as Coalton's unpacked calls,
    ;; without depending on the names or physical layout of private workers.
    (is (equal '(t nil t)
               (multiple-value-list (funcall (intern "USE-CHECK") (funcall (intern "MAKE-CHECK") 8)))))
    (is (equal '(t nil nil 9)
               (multiple-value-list (funcall (intern "USE-PAIR") (funcall (intern "MAKE-PAIR") 9)))))))

(deftest codegen-calling-convention-redefinition ()
  (with-codegen-test-environment
    ;; 1. Same-type redefinition updates worker and wrapper entrypoints for existing callers
    (codegen-test-compile
     "(abi :unboxed)
      (declare combine-pair (Tuple U64 U64 -> U64))
      (define (combine-pair (Tuple a b))
        (+ a b))

      (declare caller (U64 * U64 -> U64))
      (define (caller x y)
        (combine-pair (Tuple x y)))")
    (is (= 15 (codegen-test-eval "(caller 5 10)")))
    (codegen-test-compile
     "(abi :unboxed)
      (declare combine-pair (Tuple U64 U64 -> U64))
      (define (combine-pair (Tuple a b))
        (* a b))")
    (is (= 50 (codegen-test-eval "(caller 5 10)")))

    ;; 2. Type-changing redefinition installs forwarding stubs on retired worker symbols
    (let ((old-unpacked-sym (intern "COMBINE-PAIR%UNPACKED")))
      (is (fboundp old-unpacked-sym))
      (let ((coalton-impl/settings:*auto-continue-redefinition* t))
        (handler-bind ((warning #'muffle-warning))
          (codegen-test-compile
           "(declare combine-pair (U64 -> U64))
            (define (combine-pair x)
              (+ x 100))")))
      (is (= 105 (codegen-test-eval "(combine-pair 5)")))
      (is (fboundp old-unpacked-sym)))))

#+sbcl
(deftest codegen-calling-convention-zero-consing ()
  (with-codegen-test-environment
    (let ((*features* (adjoin ':coalton-release *features*))
          (coalton-impl/settings:*emit-type-annotations* t)
          (coalton-impl/settings:*coalton-disable-specialization* nil)
          (sb-ext:*block-compile-default* nil))
      (multiple-value-bind (source-file fasl-file)
          (compile-and-load-forms
           (list
            `(in-package ,(package-name *package*))
            (read-from-string
             "(coalton-toplevel
                (define-struct Point2I (ix I32) (iy I32))

                (abi :unpacked)
                (declare step-point-i32 (Point2I * I32 -> Point2I))
                (define (step-point-i32 p delta)
                  (Point2I (+ (.ix p) delta)
                           (- (.iy p) delta)))

                (abi :unpacked)
                (declare maybe-step-i32 (I32 * I32 -> Optional I32))
                (define (maybe-step-i32 x limit)
                  (if (< x limit)
                      (Some (+ x 3))
                      None))

                (abi :unpacked)
                (declare loop-points-i32 (I32 * I32 * Point2I -> I32))
                (define (loop-points-i32 i n acc)
                  (match (maybe-step-i32 i n)
                    ((Some next-i)
                     (loop-points-i32 next-i n (step-point-i32 acc 2)))
                    ((None)
                     (+ (.ix acc) (.iy acc)))))

                (abi :unpacked)
                (declare run-unpacked-allocation-free-loop (I32 -> I32))
                (define (run-unpacked-allocation-free-loop n)
                  (loop-points-i32 0 n (Point2I 0 0)))

                (define-struct Point2D (px F64) (py F64))

                (abi :unboxed)
                (declare step-point (Point2D * F64 -> Point2D))
                (define (step-point p delta)
                  (Point2D (+ (.px p) delta)
                           (- (.py p) delta)))

                (abi :unboxed)
                (declare maybe-step-u64 (U64 * U64 -> Optional U64))
                (define (maybe-step-u64 x limit)
                  (if (< x limit)
                      (Some (+ x 3))
                      None))

                (abi :unboxed)
                (declare loop-points (U64 * U64 * Point2D -> F64))
                (define (loop-points i n acc)
                  (match (maybe-step-u64 i n)
                    ((Some next-i)
                     (loop-points next-i n (step-point acc 1.5d0)))
                    ((None)
                     (+ (.px acc) (.py acc)))))

                (abi :unboxed)
                (declare run-allocation-free-loop (U64 -> Boolean))
                (define (run-allocation-free-loop n)
                  ;; Consume the float before crossing the boxed Lisp boundary.
                  (== (loop-points 0 n (Point2D 0.0d0 0.0d0)) 0.0d0)))")))
        (unwind-protect
             (progn
               (let ((unpacked-fn (symbol-function (intern "RUN-UNPACKED-ALLOCATION-FREE-LOOP" *package*))))
                 (is (= 0 (funcall unpacked-fn 300)))
                 ;; Account for allocations still in the thread's open region.
                 (sb-vm::close-thread-alloc-region)
                 (let ((before (sb-ext:get-bytes-consed)))
                   (dotimes (_ 100)
                     (funcall unpacked-fn 3000))
                   (sb-vm::close-thread-alloc-region)
                   (let ((consed (- (sb-ext:get-bytes-consed) before)))
                     (is (zerop consed)))))
               (when (coalton-impl/codegen/calling-convention::sbcl-specialized-xep-available-p)
                 (let ((fn (symbol-function (intern "RUN-ALLOCATION-FREE-LOOP" *package*))))
                   ;; Warm up
                   (is (eq t (funcall fn 300)))
                   (sb-vm::close-thread-alloc-region)
                   (let ((before (sb-ext:get-bytes-consed)))
                     (dotimes (_ 100)
                       (funcall fn 3000))
                     (sb-vm::close-thread-alloc-region)
                     (let ((consed (- (sb-ext:get-bytes-consed) before)))
                       (is (zerop consed)))))))
          (delete-file source-file)
          (delete-file fasl-file))))))

(deftest codegen-rank-n-polymorphism ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(derive Eq)
      (define-type (Dual :a) (Dual :a :a))
      (define (primal-part (Dual x _)) x)
      (define (dual-part (Dual _ dx)) dx)
      (define-num (Num :a => Dual :a)
        (define (+ (Dual a da) (Dual b db)) (Dual (+ a b) (+ da db)))
        (define (- (Dual a da) (Dual b db)) (Dual (- a b) (- da db)))
        (define (* (Dual a da) (Dual b db)) (Dual (* a b) (+ (* a db) (* da b))))
        (define (from-int n) (Dual (from-int n) (from-int 0))))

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

      (define-type NumFnBox
        (NumFnBox (forall (:a) (Num :a => (:a -> :a)))))

      (declare diff-box (NumFnBox -> (F32 -> F32)))
      (define (diff-box (NumFnBox f))
        (differentiate f))

      (declare make-scaler (Integer -> (forall (:a) (Num :a => (:a -> :a)))))
      (define (make-scaler k)
        (fn (x) (* (from-int k) x)))

      (declare rank3 ((((forall (:a) (:a -> :a)) -> Tuple Integer String) -> Tuple Integer String)))
      (define (rank3 k)
        (k (fn (x) x)))

      (define gg (the (forall (:a) (Num :a => (:a -> :a))) (fn (x) (+ x 1))))

      (declare apply3 ((forall (:a) (Num :a => (:a &key (:scale :a) -> :a))) -> Integer))
      (define (apply3 f) (f 3))

      (declare apply3-scaled ((forall (:a) (Num :a => (:a &key (:scale :a) -> :a))) -> Integer))
      (define (apply3-scaled f) (f 3 :scale 10))

      (declare scale-it (Num :a => (:a &key (:scale :a) -> :a)))
      (define (scale-it x &key (scale 2)) (* x scale))

      (declare vd ((forall (:a) (Num :a => (Void -> :a))) -> Tuple Integer F64))
      (define (vd f) (Tuple (f) (f)))

      (declare three (Num :a => Void -> :a))
      (define (three) (from-int 3))

      ;; Monomorphize on a Rank-2 function with an outer Num :b constraint
      (monomorphize)
      (declare diff-at (Num :b => (forall (:a) (Num :a => (:a -> :a))) * :b -> :b))
      (define (diff-at f x)
        (dual-part (f (Dual x 1))))

      (monomorphize)
      (declare call-diff-at-f32 (F32 -> F32))
      (define (call-diff-at-f32 x)
        (diff-at square x))

      ;; Specialize on a Rank-2 function
      (declare diff-spec-generic (Num :b => (forall (:a) (Num :a => (:a -> :a))) * :b -> :b))
      (define (diff-spec-generic f x)
        (dual-part (f (Dual x 1))))

      (declare diff-spec-f32 ((forall (:a) (Num :a => (:a -> :a))) * F32 -> F32))
      (define (diff-spec-f32 f x)
        (+ 100.0f0 (dual-part (f (Dual x 1)))))

      (specialize diff-spec-generic diff-spec-f32 ((forall (:a) (Num :a => (:a -> :a))) * F32 -> F32))

      (declare call-diff-spec (F32 -> F32))
      (define (call-diff-spec x)
        (diff-spec-generic square x))

      ;; Specialize on a polymorphic function passed into an inlined Rank-2 function
      (inline)
      (declare inline-val-and-deriv ((forall (:a) (Num :a => (:a -> :a))) * F32 -> Tuple F32 F32))
      (define (inline-val-and-deriv f x)
        (Tuple (f x) (dual-part (f (Dual x 1)))))

      (declare poly-fn (Num :a => (:a -> :a)))
      (define (poly-fn x) (+ x x))

      (declare poly-fn-f32 (F32 -> F32))
      (define (poly-fn-f32 x) (+ 1000.0f0 (+ x x)))

      (specialize poly-fn poly-fn-f32 (F32 -> F32))

      (declare call-spec-in-rank2 (F32 -> Tuple F32 F32))
      (define (call-spec-in-rank2 x)
        (inline-val-and-deriv poly-fn x))

      ;; Unpacked calling convention on a product type with a Rank-2 field
      (define-type NumFnPair
        (NumFnPair (forall (:a) (Num :a => (:a -> :a))) F32))

      (abi :unpacked)
      (declare eval-num-fn-pair (NumFnPair -> F32))
      (define (eval-num-fn-pair (NumFnPair f x))
        (dual-part (f (Dual x 1))))

      (declare call-eval-pair (F32 -> F32))
      (define (call-eval-pair x)
        (eval-num-fn-pair (NumFnPair square x)))")
    (is (= 6.0f0 (codegen-test-eval "((differentiate square) 3.0f0)")))
    (is (= 12.0f0 (codegen-test-eval "((differentiate (fn (x) (+ (* x x) (* 2 x)))) 5.0f0)")))
    (is (eq t (codegen-test-eval "(== (Tuple 16.0f0 8.0f0) ((val-and-deriv square) 4.0f0))")))
    (is (= 12.0f0 (codegen-test-eval "((diff-box (NumFnBox (fn (x) (* x (* x x))))) 2.0f0)")))
    (is (= 7.0f0 (codegen-test-eval "((differentiate (make-scaler 7)) 3.0f0)")))
    (is (= 21 (codegen-test-eval "((make-scaler 7) (the Integer 3))")))
    (is (= 21.0f0 (codegen-test-eval "((make-scaler 7) (the F32 3.0f0))")))
    (is (eq t (codegen-test-eval "(== (Tuple 10 \"ten\") (rank3 (fn (f) (Tuple (f 10) (f \"ten\")))))")))
    (is (= 42 (codegen-test-eval "((the (forall (:a) (Num :a => (:a -> :a))) (fn (x) (+ x 1))) (the Integer 41))")))
    (is (= 49 (codegen-test-eval "((the (forall (:a) (Num :a => (:a -> :a))) square) (the Integer 7))")))
    (is (= 11 (codegen-test-eval "(gg (the Integer 10))")))
    (is (= 6 (codegen-test-eval "(apply3 scale-it)")))
    (is (= 30 (codegen-test-eval "(apply3-scaled scale-it)")))
    (is (eq t (codegen-test-eval "(== (Tuple 3 3.0d0) (vd (fn () (from-int 3))))")))
    (is (eq t (codegen-test-eval "(== (Tuple 3 3.0d0) (vd three))")))
    (is (= 3 (codegen-test-eval "((the (forall (:a) (Num :a => (Void -> :a))) (fn () (from-int 3))))")))
    (is (= 6.0f0 (codegen-test-eval "(call-diff-at-f32 3.0f0)")))
    (is (= (if coalton-impl/settings:*coalton-disable-specialization*
               6.0f0
               106.0f0)
           (codegen-test-eval "(call-diff-spec 3.0f0)")))
    (is (eq t (codegen-test-eval
               (if coalton-impl/settings:*coalton-disable-specialization*
                   "(== (Tuple 10.0f0 2.0f0) (call-spec-in-rank2 5.0f0))"
                   "(== (Tuple 1010.0f0 2.0f0) (call-spec-in-rank2 5.0f0))"))))
    (is (= 8.0f0 (codegen-test-eval "(call-eval-pair 4.0f0)")))))

(deftest codegen-toplevel-values-translate-to-global-variables ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(declare global-pair (Tuple Integer Integer))
      (define global-pair (Tuple 10 20))
      (declare get-global-pair (Void -> (Tuple Integer Integer)))
      (define (get-global-pair)
        global-pair)
      (declare propagated-boolean (Void -> Boolean))
      (define (propagated-boolean)
        (let ((b True))
          b))")
    (let ((body (ast:node-abstraction-subexpr
                 (tc:lookup-code entry:*global-environment*
                                 (intern "GET-GLOBAL-PAIR")))))
      (is (ast:node-global-variable-p body))
      (is (eq (intern "GLOBAL-PAIR") (ast:node-variable-value body))))
    (let ((body (ast:node-abstraction-subexpr
                 (tc:lookup-code entry:*global-environment*
                                 (intern "PROPAGATED-BOOLEAN")))))
      (is (ast:node-global-variable-p body))
      (is (eq 'coalton:True (ast:node-variable-value body)))
      (is (equal ''t
                 (coalton-impl/codegen/codegen-expression:codegen-expression
                  body
                  entry:*global-environment*))))
    (codegen-test-compile
     "(repr :enum)
      (define-type Direction North South)
      (declare propagated-direction (Void -> Direction))
      (define (propagated-direction)
        (let ((d North))
          d))")
    (let ((body (ast:node-abstraction-subexpr
                 (tc:lookup-code entry:*global-environment*
                                 (intern "PROPAGATED-DIRECTION")))))
      (is (ast:node-global-variable-p body))
      (is (eq (intern "NORTH") (ast:node-variable-value body)))
      (is (equal `(quote ,(intern "DIRECTION/NORTH"))
                 (coalton-impl/codegen/codegen-expression:codegen-expression
                  body
                  entry:*global-environment*))))
    (is (eq coalton:True (codegen-test-eval "(== (get-global-pair) (Tuple 10 20))")))
    (is (eq coalton:True (codegen-test-eval "(propagated-boolean)")))
    (is (eq (intern "DIRECTION/NORTH") (codegen-test-eval "(propagated-direction)")))))

(deftest codegen-inlines-u64-bit-specializations ()
  (with-codegen-test-environment
    (let ((coalton-impl/settings:*coalton-disable-specialization* nil))
      (codegen-test-compile
       "(declare u64-lsh (U64 * UFix -> U64))
        (define (u64-lsh x n) (coalton/math:lsh x n))
        (declare u64-rsh (U64 * UFix -> U64))
        (define (u64-rsh x n) (coalton/math:rsh x n))
        (declare u64-bit-length (U64 -> UFix))
        (define (u64-bit-length x) (coalton/bits:bit-length x))"))
    (dolist (name '("U64-LSH" "U64-RSH" "U64-BIT-LENGTH"))
      (let* ((code (tc:lookup-code entry:*global-environment* (intern name)))
             (body (ast:node-abstraction-subexpr code)))
        ;; Ignore policy wrappers; the specialization should inline to Lisp.
        (loop :while (ast:node-locally-p body)
              :do (setf body (ast:node-locally-subexpr body)))
        (is (ast:node-lisp-p body))))))

(deftest codegen-constant-propagation-bind-and-release-globals ()
  (with-codegen-test-environment
    ;; Sequential `let x = ...` (node-bind) and constant `node-lisp` forms propagate.
    (codegen-test-compile
     "(declare sequential-bind-const (Void -> Integer))
      (define (sequential-bind-const)
        (let x = 42)
        x)
      (declare constant-lisp-form (Void -> Integer))
      (define (constant-lisp-form)
        (let ((x (lisp (-> Integer) () 99)))
          x))")
    (let ((bind-body (ast:node-abstraction-subexpr
                      (tc:lookup-code entry:*global-environment*
                                      (intern "SEQUENTIAL-BIND-CONST"))))
          (lisp-body (ast:node-abstraction-subexpr
                      (tc:lookup-code entry:*global-environment*
                                      (intern "CONSTANT-LISP-FORM")))))
      (is (ast:node-literal-p bind-body))
      (is (= 42 (ast:node-literal-value bind-body)))
      (is (ast:node-lisp-p lisp-body))
      (is (equal '(99) (ast:node-lisp-form lisp-body))))
    ;; In development mode, top-level scalar bindings remain global variable reads
    ;; so interactive redefinition is observed by callers.
    (let ((*features* (remove ':coalton-release *features*)))
      (codegen-test-compile
       "(declare dev-const Integer)
        (define dev-const 7)
        (declare read-dev-const (Void -> Integer))
        (define (read-dev-const)
          dev-const)")
      (let ((body (ast:node-abstraction-subexpr
                   (tc:lookup-code entry:*global-environment*
                                   (intern "READ-DEV-CONST")))))
        (is (ast:node-global-variable-p body))))
    ;; In release mode, top-level scalar constants propagate into callers and
    ;; `lisp` variable bindings.
    (let ((*features* (cons ':coalton-release *features*)))
      (codegen-test-compile
       "(declare rel-const Integer)
        (define rel-const 7)
        (declare read-rel-const (Void -> Integer))
        (define (read-rel-const)
          rel-const)
        (declare lisp-rel-const (Integer -> Integer))
        (define (lisp-rel-const x)
          (lisp (-> Integer) (x rel-const)
            (cl:+ x rel-const)))")
      (let ((body (ast:node-abstraction-subexpr
                   (tc:lookup-code entry:*global-environment*
                                   (intern "READ-REL-CONST"))))
            (lisp-caller-body (ast:node-abstraction-subexpr
                               (tc:lookup-code entry:*global-environment*
                                               (intern "LISP-REL-CONST")))))
        (is (ast:node-literal-p body))
        (is (= 7 (ast:node-literal-value body)))
        (is (ast:node-let-p lisp-caller-body))
        (let ((binding-val (cdar (ast:node-let-bindings lisp-caller-body))))
          (is (ast:node-literal-p binding-val))
          (is (= 7 (ast:node-literal-value binding-val)))))
      (is (= 17 (codegen-test-eval "(lisp-rel-const 10)")))
      ;; Fixed-width integer constants (U64, U32, I64, etc.) fold to literals
      ;; and propagate into inline callees in release mode.
      (codegen-test-compile
       "(declare rel-u64 U64)
        (define rel-u64 #x123456789abcdef0)
        (declare rel-u32 U32)
        (define rel-u32 #x89abcdef)
        (inline)
        (declare add-rel-u64 (U64 -> U64))
        (define (add-rel-u64 x)
          (+ x rel-u64))
        (declare call-add-rel-u64 (U64 -> U64))
        (define (call-add-rel-u64 x)
          (add-rel-u64 x))
        (declare read-rel-u32 (Void -> U32))
        (define (read-rel-u32)
          rel-u32)")
      (let ((u64-const (tc:lookup-code entry:*global-environment* (intern "REL-U64")))
            (u32-body (ast:node-abstraction-subexpr
                       (tc:lookup-code entry:*global-environment* (intern "READ-REL-U32")))))
        (is (ast:node-literal-p u64-const))
        (is (= #x123456789abcdef0 (ast:node-literal-value u64-const)))
        (is (ast:node-literal-p u32-body))
        (is (= #x89abcdef (ast:node-literal-value u32-body))))
      (is (= (1+ #x123456789abcdef0)
             (codegen-test-eval "(call-add-rel-u64 1)")))
      ;; Multi-value and Void `lisp` forms with a single constant variable must
      ;; not be misclassified as scalar integer conversions, and same-named local
      ;; helpers must not be folded as standard-library overflow handlers.
      (setf (symbol-function (intern "%HANDLE-8BIT-OVERFLOW"))
            (lambda (x) (1+ x)))
      (codegen-test-compile
       "(declare const-mv-lisp (Void -> Integer * Integer))
        (define (const-mv-lisp)
          (let ((x 7))
            (lisp (-> Integer * Integer) (x)
              (cl:values x x))))
        (declare const-void-ldb (Void -> Void))
        (define (const-void-ldb)
          (let ((x 7))
            (lisp (-> Void) (x)
              (cl:ldb (cl:byte 1 0) x))))
        (declare call-local-overflow-helper (Void -> I8))
        (define (call-local-overflow-helper)
          (let ((x 7))
            (lisp (-> I8) (x)
              (%handle-8bit-overflow x))))
        (declare wrap-ufix-neg1 (Void -> UFix))
        (define (wrap-ufix-neg1)
          (the UFix -1))
        (declare from-int-ufix-neg1 (Integer -> UFix))
        (define (from-int-ufix-neg1 n)
          (from-int n))")
      (is (equal '(7 7)
                 (multiple-value-list (codegen-test-eval "(const-mv-lisp)"))))
      (is (null (multiple-value-list (codegen-test-eval "(const-void-ldb)"))))
      (is (= 8 (codegen-test-eval "(call-local-overflow-helper)")))
      (is (= most-positive-fixnum (codegen-test-eval "(wrap-ufix-neg1)")))
      (is (= most-positive-fixnum (codegen-test-eval "(from-int-ufix-neg1 -1)"))))))

(deftest codegen-calling-convention-return-from-rec-and-transparent-fn ()
  (with-codegen-test-environment
    (dolist (abi '(":unpacked" ":unboxed"))
      (codegen-test-compile
       (format nil
               "(abi ~A)
                (declare find-in-rec (U64 * U64 -> Optional U64))
                (define (find-in-rec start target)
                  (rec step ((i start))
                    (cond
                      ((> i target) None)
                      ((== i target) (return (Some (* i 10))))
                      (True (step (+ i 1))))))

                (abi ~A)
                (declare pair-from-transparent-fn (U64 -> Tuple U64 U64))
                (define (pair-from-transparent-fn x)
                  (let ((bail (fn :transparent-to-return (y)
                                (when (> y 10)
                                  (return (Tuple y (* y 2))))
                                0)))
                    (let _ = (bail x))
                    (Tuple x 1)))

                (abi ~A)
                (declare ping-unboxed (F64 -> F64))
                (abi ~A)
                (declare pong-unboxed (F64 -> F64))
                (define (ping-unboxed x)
                  (if (<= x 0.0d0) x (pong-unboxed (- x 1.0d0))))
                (define (pong-unboxed x)
                  (if (<= x 0.0d0) x (ping-unboxed (- x 1.0d0))))"
               abi abi abi abi))
      (is (eq coalton:True
              (codegen-test-eval "(== (Some 50) (find-in-rec 0 5))")))
      (is (eq coalton:True
              (codegen-test-eval "(== None (find-in-rec 6 5))")))
      (is (eq coalton:True
              (codegen-test-eval "(== (Tuple 20 40) (pair-from-transparent-fn 20))")))
      (is (eq coalton:True
              (codegen-test-eval "(== (Tuple 5 1) (pair-from-transparent-fn 5))")))
      (is (= 0.0d0 (codegen-test-eval "(ping-unboxed 4.0d0)"))))
    ;; Mutually recursive `:unboxed` functions must stay in a single SCC so that
    ;; a type-changing redefinition updates both specialized XEPs together.
    (let ((coalton-impl/settings:*auto-continue-redefinition* t))
      (handler-bind ((warning #'muffle-warning))
        (codegen-test-compile
         "(abi :unboxed)
          (declare ping-unboxed (F64 -> U64))
          (abi :unboxed)
          (declare pong-unboxed (F64 -> U64))
          (define (ping-unboxed x)
            (if (<= x 0.0d0) 11 (pong-unboxed (- x 1.0d0))))
          (define (pong-unboxed x)
            (if (<= x 0.0d0) 22 (ping-unboxed (- x 1.0d0))))")))
    (is (= 11 (codegen-test-eval "(ping-unboxed 0.0d0)")))
    (is (= 22 (codegen-test-eval "(ping-unboxed 1.0d0)")))
    (is (= 11 (codegen-test-eval "(ping-unboxed 2.0d0)")))
    ;; `typecheck-node` must reject a `node-return-from` whose expression type
    ;; disagrees with its enclosing `node-block`, including inside `node-match`,
    ;; `node-catch`, and `node-resumable` scrutinee/protected expressions.
    (let* ((blk (gensym "BLK-"))
           (bad-return (ast:make-node-return-from
                        :type tc:*integer-type*
                        :name blk
                        :expr (ast:make-node-literal
                               :type tc:*string-type*
                               :value "wrong"))))
      (dolist (body (list bad-return
                          (ast:make-node-match
                           :type tc:*integer-type*
                           :expr bad-return
                           :branches (list (ast:make-match-branch
                                            :pattern (coalton-impl/codegen/pattern:make-pattern-wildcard
                                                      :type tc:*integer-type*)
                                            :body (ast:make-node-literal :type tc:*integer-type* :value 0))))
                          (ast:make-node-catch
                           :type tc:*integer-type*
                           :in-place-p nil
                           :expr bad-return
                           :branches nil)
                          (ast:make-node-resumable
                           :type tc:*integer-type*
                           :expr bad-return
                           :branches nil)))
        (signals error
          (coalton-impl/codegen/typecheck-node:typecheck-node
           (ast:make-node-block
            :type tc:*integer-type*
            :name blk
            :body body)
           entry:*global-environment*))))))

(deftest codegen-constant-propagation-preserves-assigned-let-bindings ()
  (let ((ty tc:*integer-type*)
        (x (gensym "X")))
    (flet ((var (name) (ast:make-node-local-variable :type ty :value name))
           (int (value) (ast:make-node-literal :type ty :value value)))
      ;; X's initializer is constant either immediately or after propagating
      ;; SEED. The assignment is in a sibling initializer, not the LET body.
      (dolist (init (list (int 0) (var 'seed)))
        (let* ((node (ast:make-node-let
                      :type ty
                      :bindings (list (cons 'seed (int 0))
                                      (cons x init)
                                      (cons 'write-result
                                            (ast:make-node-setq :type ty :name x :expr (int 42))))
                      :subexpr (var x)))
               (optimized (coalton-impl/codegen/constant-propagation:propagate-constants
                           node entry:*global-environment*)))
          (is (not (assoc 'seed (ast:node-let-bindings optimized))))
          (is (= 42 (eval (coalton-impl/codegen/codegen-expression:codegen-expression
                           optimized entry:*global-environment*)))))))))

(deftest codegen-constant-propagation-do-shadowing ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(declare scalar-do (Integer -> Result String (Tuple Integer Integer)))
      (define (scalar-do n)
        (do (x <- (Ok n)) (pure 7) (y <- (Ok n)) (pure (Tuple x y))))
      (declare unit-do (Integer -> Result String (Tuple Integer Integer)))
      (define (unit-do n)
        (do (x <- (Ok n)) (pure Unit) (y <- (Ok n)) (pure (Tuple x y))))")
    (is (codegen-test-eval "(== (scalar-do 3) (Ok (Tuple 3 3)))"))
    (is (codegen-test-eval "(== (unit-do 3) (Ok (Tuple 3 3)))"))))

(deftest codegen-constant-propagation-binder-scopes ()
  (let ((ty tc:*integer-type*)
        (x (gensym "X"))
        (y (gensym "Y")))
    (labels ((var (name) (ast:make-node-local-variable :type ty :value name))
             (int (value) (ast:make-node-literal :type ty :value value))
             (opaque (value)
               (ast:make-node-lisp :type ty :vars nil :form (list `(identity ,value) value)))
             (optimize-inner (inner)
               (coalton-impl/codegen/constant-propagation:propagate-constants
                (ast:make-node-bind :type (ast:node-type inner)
                                    :name x :expr (int 7) :body inner)
                entry:*global-environment*)))
      ;; Non-recursive initializers still see the outer X.
      (let ((node (optimize-inner
                   (ast:make-node-bind :type ty :name x :expr (var x) :body (var x)))))
        (is (= 7 (ast:node-literal-value node))))
      (let ((node (optimize-inner
                   (ast:make-node-dynamic-extent
                    :type ty :name x :node (var x) :body (var x)))))
        (is (= 7 (ast:node-literal-value (ast:node-dynamic-extent-node node))))
        (is (ast:node-local-variable-p (ast:node-dynamic-extent-body node)))
        (is (= 7 (eval (coalton-impl/codegen/codegen-expression:codegen-expression
                       node entry:*global-environment*)))))
      (let ((node (optimize-inner
                   (ast:make-node-bind :type ty :name x :expr (opaque 3) :body (var x)))))
        (is (ast:node-local-variable-p (ast:node-bind-body node))))
      ;; LET initializers are mutually recursive, not in the outer scope.
      (let ((node (optimize-inner
                   (ast:make-node-let :type ty
                                      :bindings (list (cons y (var x)) (cons x (opaque 3)))
                                      :subexpr (var y)))))
        (is (ast:node-local-variable-p (cdr (assoc y (ast:node-let-bindings node)))))
        (is (= 3 (eval (coalton-impl/codegen/codegen-expression:codegen-expression
                       node entry:*global-environment*)))))
      (let ((node (optimize-inner
                   (ast:make-node-values-bind :type ty :vars (list x)
                                             :expr (var x) :body (var x)))))
        (is (= 7 (ast:node-literal-value (ast:node-values-bind-expr node))))
        (is (ast:node-local-variable-p (ast:node-values-bind-body node))))
      (let ((node (optimize-inner
                   (ast:make-node-abstraction
                    :type (tc:make-function-ty :positional-input-types (list ty) :output-types (list ty))
                    :vars (list x) :subexpr (var x)))))
        (is (ast:node-local-variable-p (ast:node-abstraction-subexpr node))))
      (dolist (supplied-p '(nil t))
        (let* ((body-type (if supplied-p tc:*boolean-type* ty))
               (node (optimize-inner
                      (ast:make-node-abstraction
                       :type (tc:make-function-ty :output-types (list body-type)
                                                  :keyword-input-types
                                                  (list (tc:make-keyword-ty-entry
                                                         :keyword :value :type ty)))
                       :vars nil
                       :keyword-params (list (ast:make-keyword-param
                                              :keyword :value
                                              :var (if supplied-p y x)
                                              :supplied-p-var (if supplied-p x y)))
                       :subexpr (ast:make-node-local-variable :type body-type :value x)))))
          (is (ast:node-local-variable-p (ast:node-abstraction-subexpr node)))))
      (let* ((pattern (coalton-impl/codegen/pattern:make-pattern-binding
                       :type ty
                       :var (coalton-impl/codegen/pattern:make-pattern-var :type ty :name x)
                       :pattern (coalton-impl/codegen/pattern:make-pattern-wildcard :type ty)))
             (match (optimize-inner
                     (ast:make-node-match
                      :type ty :expr (var x)
                      :branches (list (ast:make-match-branch :pattern pattern :body (var x))))))
             (catch (optimize-inner
                     (ast:make-node-catch
                      :type ty :in-place-p nil :expr (var x)
                      :branches (list (ast:make-catch-branch
                                       :exception-type nil :pattern pattern :body (var x))))))
             (resumable (optimize-inner
                         (ast:make-node-resumable
                          :type ty :expr (var x)
                          :branches (list (ast:make-resumable-branch
                                           :pattern pattern :body (var x)))))))
        (is (ast:node-literal-p (ast:node-match-expr match)))
        (is (ast:node-literal-p (ast:node-catch-expr catch)))
        (is (ast:node-literal-p (ast:node-resumable-expr resumable)))
        (is (ast:node-local-variable-p (ast:match-branch-body (first (ast:node-match-branches match)))))
        (is (ast:node-local-variable-p (ast:catch-branch-body (first (ast:node-catch-branches catch)))))
        (is (ast:node-local-variable-p (ast:resumable-branch-body
                                      (first (ast:node-resumable-branches resumable))))))
      (dolist (sequential-p '(nil t))
        (let* ((node (optimize-inner
                      (ast:make-node-for
                       :type ty :label :scope-test :sequential-p sequential-p
                       :bindings (list (ast:make-node-for-binding :name x :type ty
                                                                  :init (var x) :step (var x))
                                       (ast:make-node-for-binding :name y :type ty :init (var x)))
                       :body (var x) :returns (var x) :termination-kind :repeat
                       :termination-expr (var x))))
               (bindings (ast:node-for-bindings node)))
          (is (if sequential-p
                  (ast:node-literal-p (ast:node-for-binding-init (first bindings)))
                  (ast:node-local-variable-p (ast:node-for-binding-init (first bindings)))))
          (is (ast:node-local-variable-p (ast:node-for-binding-init (second bindings))))
          (is (ast:node-local-variable-p (ast:node-for-binding-step (first bindings))))
          (is (ast:node-local-variable-p (ast:node-for-body node)))
          (is (ast:node-local-variable-p (ast:node-for-returns node)))
          (is (ast:node-local-variable-p (ast:node-for-termination-expr node))))))))

(deftest codegen-constant-propagation-open-dictionary ()
  (let* ((env entry:*global-environment*)
         (d (gensym "D"))
         (saved (gensym "SAVED"))
         (eq-int (tc:make-ty-predicate :class 'coalton/classes:Eq
                                       :types (list tc:*integer-type*)))
         (eq-list (tc:make-ty-predicate
                   :class 'coalton/classes:Eq
                   :types (list (tc:apply-type-argument-list tc:*list-type*
                                                            (list tc:*integer-type*)))))
         (rhs (coalton-impl/codegen/resolve-instance:resolve-dict
               eq-list (list (cons eq-int d)) env))
         (inner-type (tc:make-function-ty :positional-input-types (list tc:*integer-type*)
                                           :output-types (list (ast:node-type rhs))))
         (node (ast:make-node-abstraction
                :type (tc:make-function-ty
                       :positional-input-types
                       (list (coalton-impl/codegen/resolve-instance:pred-type eq-int env))
                       :output-types (list inner-type))
                :vars (list d)
                :subexpr (ast:make-node-let
                          :type inner-type :bindings (list (cons saved rhs))
                          :subexpr (ast:make-node-abstraction
                                    :type inner-type :vars (list d)
                                    :subexpr (ast:make-node-local-variable
                                              :type (ast:node-type rhs) :value saved)))))
         (optimized (coalton-impl/codegen/constant-propagation:propagate-constants node env))
         (body (ast:node-abstraction-subexpr optimized)))
    (is (ast:node-let-p body))
    (is (eq saved (ast:node-variable-value
                   (ast:node-abstraction-subexpr (ast:node-let-subexpr body)))))
    (let* ((function (eval (coalton-impl/codegen/codegen-expression:codegen-expression optimized env)))
           (evidence (eval (coalton-impl/codegen/codegen-expression:codegen-expression
                            (coalton-impl/codegen/resolve-instance:resolve-dict eq-int nil env) env)))
           (result (funcall (funcall function evidence) 3)))
      (is (typep result (tc:lisp-type (ast:node-type rhs) env))))
    (dolist (closed-rhs
              (list (coalton-impl/codegen/resolve-instance:resolve-dict eq-list nil env)
                    (ast:make-node-direct-application
                     :type (ast:node-type rhs) :properties nil
                     :rator-type (ast:node-type (ast:node-application-rator rhs))
                     :rator (ast:node-variable-value (ast:node-application-rator rhs))
                     :rands (list (coalton-impl/codegen/resolve-instance:resolve-dict eq-int nil env)))))
      (let ((closed-let (ast:make-node-let :type (ast:node-type closed-rhs)
                                          :bindings (list (cons saved closed-rhs))
                                          :subexpr (ast:make-node-local-variable
                                                    :type (ast:node-type closed-rhs) :value saved))))
        (is (not (ast:node-let-p
                  (coalton-impl/codegen/constant-propagation:propagate-constants closed-let env))))))
    (let* ((f (gensym "F"))
           (arg (gensym "ARG"))
           (evidence (coalton-impl/codegen/resolve-instance:resolve-dict eq-int nil env))
           (function-type (tc:make-function-ty :positional-input-types (list tc:*integer-type*)
                                             :output-types (list (ast:node-type evidence))))
           (call (ast:make-node-direct-application
                  :type (ast:node-type evidence) :properties nil :rator-type function-type
                  :rator f :rands (list (ast:make-node-literal :type tc:*integer-type* :value 0))))
           (dict (ast:make-node-application
                  :type (ast:node-type rhs) :properties nil
                  :rator (ast:node-application-rator rhs) :rands (list call)))
           (node (ast:make-node-bind
                  :type (ast:node-type rhs) :name f
                  :expr (ast:make-node-abstraction :type function-type :vars (list arg) :subexpr evidence)
                  :body (ast:make-node-let
                         :type (ast:node-type rhs) :bindings (list (cons saved dict))
                         :subexpr (ast:make-node-bind
                                   :type (ast:node-type rhs) :name f
                                   :expr (ast:make-node-abstraction
                                          :type function-type :vars (list arg)
                                          :subexpr (ast:make-node-lisp
                                                    :type (ast:node-type evidence) :vars nil
                                                    :form '((throw :captured nil))))
                                   :body (ast:make-node-local-variable
                                          :type (ast:node-type rhs) :value saved)))))
           (optimized (coalton-impl/codegen/constant-propagation:propagate-constants node env)))
      (dolist (tree (list node optimized))
        (is (typep (catch :captured
                     (eval (coalton-impl/codegen/codegen-expression:codegen-expression tree env)))
                   (tc:lisp-type (ast:node-type rhs) env)))))))

(deftest codegen-binding-list-nonrecursive-initializers ()
  (let* ((ty tc:*integer-type*)
         (x (gensym "X"))
         (var (ast:make-node-local-variable :type ty :value x)))
    (dolist (node (list (ast:make-node-bind :type ty :name x :expr var :body var)
                       (ast:make-node-dynamic-extent :type ty :name x :node var :body var)))
      (let ((scopes nil))
        (traverse:traverse-with-binding-list
         node
         (list (traverse:action (:before ast:node-local-variable node bound)
                 (declare (ignore node))
                 (push (not (null (member x bound))) scopes)
                 (values))))
        (is (equal '(t nil) scopes))))))

(deftest codegen-constant-propagation-lisp-shadowing ()
  (with-codegen-test-environment
    (let ((*features* (cons ':coalton-release *features*)))
      (codegen-test-compile "(declare shared Integer) (define shared 7)")
      (let* ((name (intern "SHARED"))
             (ty tc:*integer-type*)
             (node (ast:make-node-abstraction
                    :type (tc:make-function-ty :positional-input-types (list ty) :output-types (list ty))
                    :vars (list name)
                    :subexpr (ast:make-node-lisp
                              :type ty :vars (list (cons 'input name)) :form '(input))))
             (optimized (coalton-impl/codegen/constant-propagation:propagate-constants
                         node entry:*global-environment*)))
        (is (= 3 (funcall (eval (coalton-impl/codegen/codegen-expression:codegen-expression
                                optimized entry:*global-environment*)) 3)))))))

(defun count-tree-occurrences (target form)
  (cond
    ((equal target form) 1)
    ((consp form)
     (+ (count-tree-occurrences target (car form))
        (count-tree-occurrences target (cdr form))))
    (t 0)))

(deftest codegen-refined-variable-substitution ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (SameType :a :b) (declare SameProof (SameType :x :x)))
      (inline)
      (declare call-proven (SameType :a (Integer -> String) * :a -> String))
      (define (call-proven proof f) (match proof ((SameProof) (f 42))))
      (declare caller (SameType :b (Integer -> String) * :b -> String))
      (define (caller proof f) (call-proven proof f))
      (declare call-default (SameType :a (Integer -> String) * :a -> String))
      (define (call-default proof f) (match proof ((SameProof) (f 42))))
      (declare default-caller (SameType :b (Integer -> String) * :b -> String))
      (define (default-caller proof f) (call-default proof f))
      (declare local-twice (SameType :a (Integer -> Integer) * :a -> Tuple Integer Integer))
      (define (local-twice w f)
        (let go = (the (SameType :x (Integer -> Integer) * :x * Integer -> Integer)
                       (fn (w2 f2 n) (match w2 ((SameProof) (f2 n))))))
        (Tuple (go w f 1) (go w f 2)))")
    (is (string= "first" (codegen-test-eval "(caller SameProof (fn (_) \"first\"))")))
    (is (string= "second" (codegen-test-eval "(caller SameProof (fn (_) \"second\"))")))
    (is (string= "default" (codegen-test-eval "(default-caller SameProof (fn (_) \"default\"))")))
    (is (codegen-test-eval
         "(== (local-twice SameProof (fn (n) (+ n 40))) (Tuple 41 42))"))
    (is (codegen-test-eval
         "(== (local-twice SameProof (fn (n) (* n 3))) (Tuple 3 6))"))
    (is (zerop (codegen-test-call-count "CALLER" "CALL-PROVEN")))
    (signals source:source-error
      (codegen-test-compile "(define bad-call (caller SameProof \"not a function\"))"))))

(deftest codegen-unwrapped-indexed-match ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (Tagged :a)
        (declare IntValue (Integer -> Tagged Integer))
        (declare StrValue (String -> Tagged String)))
      (define-type AnyTag (declare HideTag (Tagged :a -> AnyTag)))
      (declare unwrap-known (Tagged Integer -> Integer))
      (define (unwrap-known input)
        (match (HideTag input)
          ((HideTag (IntValue n)) n)
          ((HideTag (StrValue _)) 99)))
      (declare unwrap-unknown (AnyTag -> Integer))
      (define (unwrap-unknown input)
        (match input
          ((HideTag (IntValue n)) n)
          ((HideTag (StrValue _)) 99)))")
    (is (= 42 (codegen-test-eval "(unwrap-known (IntValue 42))")))
    (is (= 17 (codegen-test-eval "(unwrap-unknown (HideTag (IntValue 17)))")))
    (is (= 99 (codegen-test-eval "(unwrap-unknown (HideTag (StrValue \"text\")))")))
    (is (zerop (codegen-test-call-count "UNWRAP-KNOWN" "HIDETAG")))))

(deftest codegen-chained-indexed-witnesses ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (SameType :a :b) (declare SameProof (SameType :x :x)))
      (define-type (View :a) (declare IntView (View Integer)) (declare TextView (View String)))
      (inline)
      (declare use-tag (SameType :a :b * View :b * :a -> Integer))
      (define (use-tag (SameProof) tag x)
        (match tag ((IntView) (+ x 7)) ((TextView) 0)))
      (declare string-caller (SameType String :b * View :b -> Integer))
      (define (string-caller w tag) (use-tag w tag \"hello\"))
      (declare integer-caller (SameType Integer :b * View :b -> Integer))
      (define (integer-caller w tag) (use-tag w tag 35))
      (declare use-default (SameType :a :b * View :b * :a -> Integer))
      (define (use-default (SameProof) tag x)
        (match tag ((IntView) (+ x 7)) ((TextView) 0)))
      (declare default-caller (SameType String :b * View :b -> Integer))
      (define (default-caller w tag) (use-default w tag \"hello\"))")
    (is (= 0 (codegen-test-eval "(string-caller SameProof TextView)")))
    (is (= 42 (codegen-test-eval "(integer-caller SameProof IntView)")))
    (is (= 0 (codegen-test-eval "(default-caller SameProof TextView)")))
    (dolist (function '("STRING-CALLER" "INTEGER-CALLER"))
      (is (zerop (codegen-test-call-count function "USE-TAG"))))))

(deftest codegen-specialize-constructor-openings ()
  (with-codegen-test-environment
    ;; A dead String operation can pass Coalton's IR check but still make
    ;; the host report compile-file failure. Exercise the real file compiler.
    (uiop:with-temporary-file (:stream s :pathname src :suffix "lisp" :direction :output)
      (format s "(cl:in-package ~S)~%(named-readtables:in-readtable coalton:coalton)~%"
              (package-name *package*))
      (write-string
       "(coalton-toplevel
          (define-type (View :i)
            (declare Whole (View Integer))
            (declare Letters (View String))
            (declare Items (View :e -> View (List :e))))
          (define-type Packed (declare Pack (View :x * :x -> Packed)))
          (declare render (View :i * :i -> String))
          (define (render w x) (match w ((Whole) (into x)) ((Letters) x) ((Items _) \"list\")))
          (declare known (View Integer -> String))
          (define (known tag)
            (let (Pack w x) = (Pack tag 41))
            (render w (match w ((Whole) (+ x 1)) ((Letters) (<> x \"text-only\")) ((Items _) x))))
          (declare independent (View Integer * Packed -> String))
          (define (independent tag other)
            (match (Pack tag 40)
              ((Pack w x)
               (match other
                 ((Pack u y)
                  (<> (render w x)
                      (match u ((Whole) (into (+ y 2))) ((Letters) (<> y \"?\")) ((Items _) \"list\"))))))))
          (inline)
          (declare step-first (View :a * :a -> :a))
          (define (step-first t x)
            (match t
              ((Items inner)
               (match x
                 ((Cons y ys) (Cons (match inner ((Whole) (+ y 1)) ((Letters) (<> y \"suffix\")) ((Items _) y)) ys))
                 ((Nil) Nil)))
              ((Whole) (+ x 1))
              ((Letters) (<> x \"!\"))))
          (declare list-ints (View (List Integer) * List Integer -> List Integer))
          (define (list-ints tag xs) (step-first tag xs))
          (declare pick (Unit -> View Integer)) (define (pick _) Whole)
          (define (example) (step-first (Items (pick Unit)) [41 50]))
          (inline)
          (declare step-all (View :a * :a -> :a))
          (define (step-all w x)
            (match w ((Whole) (+ x 1)) ((Letters) (<> x \"!\"))
                     ((Items inner) (map (fn (y) (step-all inner y)) x))))
          (define (nested) (step-all (Items (Items Whole)) [[1 2] [3]])))" s)
      :close-stream
      (uiop:with-temporary-file (:pathname out :type (pathname-type (compile-file-pathname src)))
        (multiple-value-bind (fasl warnings failed) (compile-file src :output-file out :verbose nil :print nil)
          (declare (ignore warnings))
          (is (not failed))
          (unless failed
            (load fasl)
            (is (zerop (codegen-test-call-count "KNOWN" "PACK")))
            (is (zerop (codegen-test-call-count "LIST-INTS" "STEP-FIRST")))
            (is (string= "42" (codegen-test-eval "(known Whole)")))
            (is (equal '(42 50) (codegen-test-eval "(example)")))
            (is (equal '((2 3) (4)) (codegen-test-eval "(nested)")))
            (is (equal '(6) (codegen-test-eval "(list-ints (Items Whole) (Cons 5 Nil))")))
            (is (equal '("xsuffix") (codegen-test-eval "(step-first (Items Letters) (Cons \"x\" Nil))")))
            (is (string= "409" (codegen-test-eval "(independent Whole (Pack Whole 7))")))
            (is (string= "40s?" (codegen-test-eval "(independent Whole (Pack Letters \"s\"))")))))))))

(deftest codegen-nested-witness-specialization-scope ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (Same :a :b) (declare Refl (Same :x :x)))
      (define-type (View :a) (declare Whole (View Integer)) (declare Letters (View String)))
      (inline)
      (declare step (View :a * :a -> :a))
      (define (step tag x) (match tag ((Whole) (+ x 1)) ((Letters) (<> x \"!\"))))
      (declare nested (View :a * Same :a :b * View :b * :a -> :a))
      (define (nested outer proof inner x)
        (match outer
          ((Whole) (match proof ((Refl) (step inner x))))
          ((Letters) (match proof ((Refl) (step inner x))))))
      (declare unconstrained (Same :a :b * View :b * :a -> :b))
      (define (unconstrained proof inner x)
        (match proof ((Refl) (step inner x))))")
    (is (eql 42 (codegen-test-eval "(nested Whole Refl Whole 41)")))
    (is (string= "text!" (codegen-test-eval "(nested Letters Refl Letters \"text\")")))
    (is (eql 8 (codegen-test-eval "(unconstrained Refl Whole 7)")))
    (is (string= "other!" (codegen-test-eval "(unconstrained Refl Letters \"other\")")))))

(deftest specialized-impossible-rows-keep-comparisons ()
  (with-codegen-test-environment
    (codegen-test-event-recorder)
    (codegen-test-compile
     "(define-type (View :a) (declare Whole (View Integer)) (declare Letters (View String))
                             (declare Items (View :e -> View (List :e))))
      (define-type Meter (Mark Integer))
      (define-instance (Eq Meter) (define (== (Mark a) (Mark b)) (observe b) (== a b)))
      (define-instance (Num Meter)
        (define (+ a _b) a) (define (- a _b) a) (define (* a _b) a) (define (fromInt n) (Mark n)))
      (inline)
      (declare choose (View :a * :a * Meter -> Integer))
      (define (choose tag xs m)
        (match tag
          ((Items inner)
           (match xs
             ((Cons y _) (match (Tuple3 m inner m)
                           ((Tuple3 1 (Letters) _) (into (coalton/string:length y)))
                           ((Tuple3 _ (Letters) 2) (into (coalton/string:length y)))
                           (_ 20)))
             ((Nil) 21)))
          (_ 30)))
      (declare ints (View (List Integer) * List Integer * Meter -> Integer))
      (define (ints tag xs m) (choose tag xs m))
      (declare known (Meter -> Integer))
      (define (known m) (choose (Items Whole) (Cons 41 Nil) m))")
    (let ((tag (codegen-test-eval "(Items Whole)"))
          (meter (codegen-test-eval "(Mark 1)")))
      (dolist (name '("CHOOSE" "INTS" "KNOWN"))
        (setf *codegen-events* nil)
        (is (= 20 (if (string= name "KNOWN") (funcall (intern name) meter)
                      (funcall (intern name) tag '(41) meter))))
        (is (equal '(1) *codegen-events*))))
    (setf *codegen-events* nil)
    (is (= 3 (codegen-test-eval "(choose (Items Letters) (Cons \"abc\" Nil) (Mark 2))")))
    (is (equal '(1 2) (reverse *codegen-events*)))))

(deftest codegen-match-decision-dag ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(repr :enum)
      (define-type RBColor RBRed RBBlack)
      (define-type (RBTree :a)
        RBEmpty
        (RBNode RBColor (RBTree :a) :a (RBTree :a)))
      (declare rb-classify (RBTree Integer -> Integer))
      (define (rb-classify t)
        (match t
          ((RBNode (RBBlack) (RBNode (RBRed) (RBNode (RBRed) _ x _) y _) z _)
           (+ x (+ y z)))
          ((RBNode (RBBlack) (RBNode (RBRed) _ x (RBNode (RBRed) _ y _)) z _)
           (+ x (+ y z)))
          ((RBNode (RBBlack) _ x (RBNode (RBRed) (RBNode (RBRed) _ y _) z _))
           (+ x (+ y z)))
          ((RBNode (RBBlack) _ x (RBNode (RBRed) _ y (RBNode (RBRed) _ z _)))
           (+ x (+ y z)))
          ((RBNode (RBBlack) (RBNode (RBBlack) _ x _) y (RBNode (RBBlack) _ z _))
           (+ x (+ y z)))
          ((RBNode _ _ x _)
           x)
          ((RBEmpty)
           0)))")
    (let* ((node (tc:lookup-code entry:*global-environment* (intern "RB-CLASSIFY")))
           (lisp-form (coalton-impl/codegen/codegen-expression:codegen-expression
                       (ast:node-abstraction-subexpr node)
                       entry:*global-environment*))
           (rbnode-class (intern "RBTREE/RBNODE"))
           (slot-0-reader (intern "RBTREE/RBNODE-_0")))
      ;; The root constructor test and root color reader are emitted only once,
      ;; and the right-child Red-Red DAG subtree is shared across left-child
      ;; failure paths rather than duplicated across all 7 branches.
      (is (= 8 (count-tree-occurrences `(quote ,rbnode-class) lisp-form)))
      (is (= 8 (count-tree-occurrences slot-0-reader lisp-form))))
    (is (= 0 (codegen-test-eval "(rb-classify RBEmpty)")))
    (is (= 90 (codegen-test-eval
               "(let ((b (RBNode RBBlack RBEmpty 10 RBEmpty))
                      (r (RBNode RBRed RBEmpty 20 RBEmpty)))
                  (rb-classify (RBNode RBBlack (RBNode RBRed r 30 b) 40 b)))")))
    (is (= 90 (codegen-test-eval
               "(let ((b (RBNode RBBlack RBEmpty 10 RBEmpty))
                      (r (RBNode RBRed RBEmpty 20 RBEmpty)))
                  (rb-classify (RBNode RBBlack (RBNode RBRed b 30 r) 40 b)))")))
    ;; When the left child is Red with Black children, the match must still test
    ;; the right child for Red-Red violations via the shared DAG join node.
    (is (= 110 (codegen-test-eval
                "(let ((b (RBNode RBBlack RBEmpty 10 RBEmpty))
                       (r (RBNode RBRed RBEmpty 20 RBEmpty)))
                   (rb-classify (RBNode RBBlack (RBNode RBRed b 30 b) 40 (RBNode RBRed r 50 b))))")))
    (is (= 110 (codegen-test-eval
                "(let ((b (RBNode RBBlack RBEmpty 10 RBEmpty))
                       (r (RBNode RBRed RBEmpty 20 RBEmpty)))
                   (rb-classify (RBNode RBBlack (RBNode RBRed b 30 b) 40 (RBNode RBRed b 50 r))))")))
    (is (= 60 (codegen-test-eval
               "(let ((b (RBNode RBBlack RBEmpty 10 RBEmpty)))
                  (rb-classify (RBNode RBBlack b 40 b)))")))
    (is (= 40 (codegen-test-eval
               "(let ((b (RBNode RBBlack RBEmpty 10 RBEmpty)))
                  (rb-classify (RBNode RBRed b 40 b)))")))))

(deftest test-print-case-downcase-codegen-and-types ()
  "Reader functions, type specifiers, instance symbols, and type rendering must
not depend on *PRINT-CASE*."
  (with-codegen-test-environment
    ;; Define types, structs, exceptions, resumptions, and classes under :UPCASE,
    ;; then compile and run code using them under :DOWNCASE (and vice versa).
    (let ((*print-case* ':upcase))
      (codegen-test-compile
       "(define-type (Box :a) (MakeBox :a))
        (define-struct Pair (first Integer) (second Integer))
        (define-exception Boom (BoomWith Integer))
        (define-resumption (ResumeWith Integer))
        (define-class (BaseClass :a) (base-val (:a -> Integer)))
        (define-class (BaseClass :a => SubClass :a) (sub-val (:a -> Integer)))"))

    (let ((*print-case* ':downcase))
      ;; Direct codegen-pattern check: type specifier and reader symbol must match
      ;; the constructor's class and reader names.
      (let* ((env entry:*global-environment*)
             (ctor-sym (find-symbol "MAKEBOX" *package*))
             (box-sym (find-symbol "BOX" *package*))
             (ctor-entry (tc:lookup-constructor env ctor-sym))
             (classname (tc:constructor-entry-classname ctor-entry))
             (expected-reader (find-symbol "BOX/MAKEBOX-_0" *package*))
             (box-int-ty (tc:apply-type-argument
                          (tc:type-entry-type (tc:lookup-type env box-sym))
                          tc:*integer-type*))
             (pat (coalton-impl/codegen/pattern:make-pattern-constructor
                   :type box-int-ty
                   :name ctor-sym
                   :patterns (list (coalton-impl/codegen/pattern:make-pattern-var
                                    :type tc:*integer-type*
                                    :name 'x)))))
        (multiple-value-bind (pred bindings)
            (coalton-impl/codegen/codegen-match:codegen-pattern
             pat 'scrutinee box-int-ty env)
          (is (equal `(typep scrutinee ',classname) pred))
          (is (equal `((x (,expected-reader scrutinee))) bindings))))

      ;; Compile instances, pattern matches, struct readers, exception handlers,
      ;; and resumption handlers while *PRINT-CASE* is :DOWNCASE.
      (codegen-test-compile
       "(define-type (DownBox :a) (MakeDownBox :a))
        (define-struct DownPair (left Integer) (right Integer))
        (define-exception DownBoom (DownBoomWith Integer))
        (define-resumption (DownResumeWith Integer))
        (define-instance (BaseClass Integer)
          (define (base-val x) x))
        (define-instance (SubClass Integer)
          (define (sub-val x) (+ x 1)))
        (declare use-super (SubClass :a => :a -> Integer))
        (define (use-super x) (+ (base-val x) (sub-val x)))
        (declare unbox (Box Integer -> Integer))
        (define (unbox (MakeBox x)) x)
        (declare sum-pair (Pair -> Integer))
        (define (sum-pair p) (+ (.first p) (.second p)))")

      (let* ((env entry:*global-environment*)
             (base-sym (find-symbol "BASECLASS" *package*))
             (pred (tc:make-ty-predicate :class base-sym :types (list tc:*integer-type*)))
             (inst (tc:lookup-class-instance env pred)))
        (is (string= "INSTANCE/BASECLASS INTEGER"
                     (symbol-name (tc:ty-class-instance-codegen-sym inst)))))

      (is (= 42 (codegen-test-eval "(unbox (MakeBox 42))")))
      (is (= 30 (codegen-test-eval "(sum-pair (Pair 10 20))")))
      (is (= 21 (codegen-test-eval "(use-super (the Integer 10))")))
      (is (= 7 (codegen-test-eval "(catch (throw (BoomWith 7)) ((BoomWith n) n))")))
      (is (= 9 (codegen-test-eval "(resumable (resume-to (ResumeWith 9)) ((ResumeWith n) n))")))

      (let ((coalton-impl/settings:*coalton-print-unicode* nil)
            (scheme (tc:lookup-value-type entry:*global-environment*
                                          (find-symbol "USE-SUPER" *package*))))
        (is (string= "forall :A. SubClass :A => :A -> Integer"
                     (tc:type-to-string scheme entry:*global-environment*)))))

    ;; Definitions compiled under :DOWNCASE must also work when accessed under :UPCASE.
    (let ((*print-case* ':upcase))
      (is (= 11 (codegen-test-eval "(match (MakeDownBox 11) ((MakeDownBox x) x))")))
      (is (= 15 (codegen-test-eval "(let ((p (DownPair 7 8))) (+ (.left p) (.right p)))")))
      (is (= 13 (codegen-test-eval "(catch (throw (DownBoomWith 13)) ((DownBoomWith n) n))")))
      (is (= 17 (codegen-test-eval "(resumable (resume-to (DownResumeWith 17)) ((DownResumeWith n) n))"))))))

(deftest codegen-match-requires-the-column-witness ()
  (with-codegen-test-environment
    (let ((source
            (source:make-source-string
             "(define-type (Same :a :b) (declare Refl (Same :x :x)))
              (repr :transparent) (define-type (Wrapped :a) (Wrap :a))
              (define-type Inner (One Integer) (Two Integer))
              (define-type (Box :a) (declare Packed (Inner -> Box Integer)))
              (define-type-alias IntBox (Box Integer))
              (define-type (Tag :a) (declare BoxTag (Tag IntBox)) (declare CountTag (Tag Integer)))
              (declare classify (Tuple3 :b :a (Wrapped (Same :a (Tag :b))) -> Integer))
              (define (classify p)
                (match p
                  ((Tuple3 (Packed (One n)) (= _tag (BoxTag)) (Wrap (Refl))) (1+ n))
                  ((Tuple3 (Packed (Two n)) (BoxTag) (Wrap (Refl))) (+ n 2))
                  ((Tuple3 n (CountTag) (Wrap (Refl))) n)))
              (declare known (IntBox -> Inner))
              (define (known p) (match p ((Packed x) x)))")))
      ;; Inspect the emitted functions without loading them. Counting the
      ;; reader alone would miss an unsafe hoist into the scrutinee LET.
      (with-open-stream (s (source:source-stream source))
        (let* ((program (entry:entry-point (parser:with-reader-context s (parser:read-program s source))))
               (reader (intern "BOX/PACKED-_0"))
               (class (intern "BOX/PACKED"))
               (tag (intern "TAG/BOXTAG")))
          (labels ((definition (name form)
                     (when (consp form)
                       (if (and (eq (car form) 'defun) (eq (second form) name))
                           form
                           (some (lambda (sub) (definition name sub)) form))))
                   (box-test-p (x)
                     (and (consp x) (eq (first x) 'typep)
                          (member (third x) (list `',class `',tag) :test #'equal)))
                   (walk-form (x guarded)
                     (when (consp x)
                       (case (first x)
                         (quote)
                         (cond (loop :for (test . body) :in (rest x)
                                     :do (walk-form test guarded)
                                         (dolist (b body) (walk-form b (or guarded (box-test-p test))))))
                         (if (walk-form (second x) guarded)
                             (walk-form (third x) (or guarded (box-test-p (second x))))
                             (walk-form (fourth x) guarded))
                         (otherwise (when (eq reader (first x)) (is guarded))
                                    (dolist (form x) (walk-form form guarded)))))))
            (let ((classify (definition (intern "CLASSIFY") program))
                  (known (definition (intern "KNOWN") program)))
              (is (= 1 (count-tree-occurrences reader classify)))
              (walk-form classify nil)
              ;; Only annotated release code omits the tag check for a known
              ;; single-constructor input; otherwise it retains the fallback.
              (is (= 1 (count-tree-occurrences reader known)))
              (is (= (if (and (coalton-impl/settings:coalton-release-p)
                              coalton-impl/settings:*emit-type-annotations*)
                         0
                         1)
                     (count-tree-occurrences `(quote ,class) known))))))))))

(deftest codegen-sunk-literal-match-refines-its-dictionary ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (NumTag :a) (declare IntTag (NumTag Integer)) (declare FixTag (NumTag IFix)))
      (declare zero-after? (Num :a => NumTag :a * :a -> Boolean))
      (define (zero-after? tag x)
        (match (match tag ((IntTag) (- x 1)) ((FixTag) (+ x 1)))
          (0 True) (_ False)))")
    (is (codegen-test-eval "(zero-after? IntTag 1)"))
    (is (not (codegen-test-eval "(zero-after? FixTag 0)")))
    (is (codegen-test-eval "(zero-after? FixTag -1)"))))

(deftest codegen-correlated-positional-patterns ()
  (with-codegen-test-environment
    (codegen-test-event-recorder)
    (codegen-test-compile
     "(define-type (ValueTag :a)
        (declare IntValue (Integer -> ValueTag Integer))
        (declare StrValue (String -> ValueTag String)))
      (define-type (EqualTo :a :b) (declare Here (EqualTo :t :t)))
      (define-type (Shell :a) (Enclose :a))
      (abi :unpacked)
      (declare last-proof (Shell :t * EqualTo :t (ValueTag Integer) -> Integer))
      (define (last-proof (Enclose (IntValue n)) (Here)) n)
      (declare first-proof (EqualTo :t (ValueTag Integer) * Shell :t &key (:delta Integer) -> Integer))
      (define (first-proof (Here) (Enclose (IntValue n)) &key (delta n)) (+ delta n))
      (declare last-lambda (Integer -> (Shell :t * EqualTo (Shell :t) (Shell (ValueTag Integer)) -> Integer)))
      (define (last-lambda k) (fn ((Enclose (IntValue n)) (Here)) (+ n k)))
      (declare first-lambda (Integer -> (EqualTo :t (ValueTag String) * Shell :t -> Tuple Integer String)))
      (define (first-lambda k) (fn ((Here) (Enclose (StrValue s))) (Tuple k s)))
      (declare crossed (Tuple :a (EqualTo :b (ValueTag String)) *
                        Tuple :b (EqualTo :a (ValueTag Integer)) -> Tuple Integer String))
      (define (crossed (Tuple (IntValue n) (Here)) (Tuple (StrValue s) (Here))) (Tuple n s))")
    (is (fboundp (intern "LAST-PROOF%UNPACKED")))
    (is (= 31 (codegen-test-eval "(last-proof (Enclose (IntValue 31)) Here)")))
    (is (= 62 (codegen-test-eval "(first-proof Here (Enclose (IntValue 31)))")))
    (is (= 35 (codegen-test-eval "(first-proof (progn (observe 1) Here)
                                   (progn (observe 2) (Enclose (IntValue 31))) :delta (observe 4))")))
    (is (equal '(1 2 4) (reverse *codegen-events*)))
    (is (= 8 (codegen-test-eval "((last-lambda 5) (Enclose (IntValue 3)) Here)")))
    (is (codegen-test-eval "(== ((first-lambda 4) Here (Enclose (StrValue \"s\"))) (Tuple 4 \"s\"))"))
    ;; Neither whole parameter can be matched before the other.
    (is (codegen-test-eval "(== (crossed (Tuple (IntValue 7) Here) (Tuple (StrValue \"t\") Here))
                                (Tuple 7 \"t\"))"))
    ;; Giving another parameter the requested head doesn't license the projection.
    (signals tc:tc-error
      (codegen-test-compile
       "(declare unrelated (Shell :a * EqualTo :b (ValueTag Integer) -> Integer))
        (define (unrelated (Enclose (IntValue n)) (Here)) n)"))))

(deftest codegen-match-opens-existential-literal-operands ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type (Scale :unit) (Scale Integer))
      (define-instance (Eq (Scale :u)) (define (== (Scale x) (Scale y)) (== x y)))
      (define-instance (Num (Scale :u))
        (define (+ (Scale x) (Scale y)) (Scale (+ x y)))
        (define (- (Scale x) (Scale y)) (Scale (- x y)))
        (define (* (Scale x) (Scale y)) (Scale (* x y)))
        (define (fromInt n) (Scale n)))
      (define-type Reading (declare Scan (Scale :hidden -> Reading)))
      (inline)
      (declare is-two (Reading -> Boolean))
      (define (is-two r) (match r ((Scan 2) True) (_ False)))
      (declare both (Reading * Reading -> Boolean))
      (define (both a b) (and (is-two a) (is-two b)))
      (define-type (Kind :u) (declare Count (Kind Integer)) (declare Text (Kind String)))
      (define-type Sample (declare Meter (Scale :u * Kind :u * :u -> Sample)))
      (declare classify (Tuple Sample Sample -> Integer))
      (define (classify p)
        (match p
          ((Tuple (Meter 2 (Count) n) (Meter 3 (Text) _)) n)
          ((Tuple (Meter 2 (Text) _) (Meter 3 (Count) m)) m)
          (_ 0)))")
    (is (codegen-test-eval "(both (Scan (the (Scale Boolean) 2)) (Scan (the (Scale String) 2)))"))
    (is (not (codegen-test-eval "(both (Scan (the (Scale Boolean) 2)) (Scan (the (Scale String) 3)))")))
    (is (zerop (codegen-test-call-count "BOTH" "IS-TWO")))
    ;; Each occurrence of Meter opens a different package even on one path.
    (is (= 43 (codegen-test-eval "(classify (Tuple (Meter 2 Count 43) (Meter 3 Text \"ok\")))")))
    (is (= 51 (codegen-test-eval "(classify (Tuple (Meter 2 Text \"ok\") (Meter 3 Count 51)))")))
    (is (= 0 (codegen-test-eval "(classify (Tuple (Meter 2 Count 43) (Meter 3 Count 51)))")))
    ;; An unrelated opening has exactly the same shape and does not refine.
    (signals tc:tc-error
      (codegen-test-compile
       "(declare wrong (Tuple Sample Sample -> Integer))
        (define (wrong p) (match p ((Tuple (Meter 2 (Count) _) (Meter 3 _ y)) y) (_ 0)))"))))

(deftest codegen-match-ordered-comparisons ()
  (with-codegen-test-environment
    (codegen-test-event-recorder)
    (codegen-test-compile
     "(define-type Ticket (Stamp Integer) Blank)
      (define-instance (Eq Ticket)
        (define (== x y)
          (observe 9)
          (match (Tuple x y)
            ((Tuple (Stamp a) (Stamp b)) (== a b))
            (_ False))))
      (define-instance (Num Ticket)
        (define (+ x _) x) (define (- x _) x) (define (* x _) x)
        (define (fromInt n) (observe n) (Stamp 0)))
      (declare ordered (Tuple Ticket Boolean -> Integer))
      (define (ordered p)
        (match p
          ((Tuple 1 (True)) 10)
          ((Tuple 1 (True)) 20)
          ((Tuple 2 (False)) 30)
          (_ 40)))
      (define-type (Witness :a) (declare IsInt (Witness Integer)) (declare IsText (Witness String)))
      (declare known-before-witness (Tuple Ticket (Witness :a) -> Integer))
      (define (known-before-witness p)
        (match p ((Tuple 1 (IsText)) 1) (_ 0)))
      (declare independent-between (Tuple3 :a Ticket (Witness :a) -> Integer))
      (define (independent-between p)
        (match p ((Tuple3 \"x\" 1 (IsText)) 1) (_ 0)))
      (define-type (Link :a :b) (declare EqualTag (Link :x :x)) (declare AnyTag (Link :x :y)))
      (inline)
      (declare compare-linked (Num :a => Tuple :b (Link :a :b) -> Boolean))
      (define (compare-linked p) (match p ((Tuple 1 (EqualTag)) True) (_ False)))
      (declare compare-tickets (Tuple Ticket (Link Ticket Ticket) -> Boolean))
      (define (compare-tickets p) (compare-linked p))
      (define-class (Column :k :x (:k -> :x)))
      (define-class ((Column :k :x) (Num :x) => HasNumber :k))
      (define-class (Column :k :x => NamesColumn :k :x))
      (declare compare-column ((HasNumber :q) (NamesColumn :k :x) => :x * Link :q :k -> Boolean))
      (define (compare-column x link)
        (match (Tuple x link) ((Tuple 1 (EqualTag)) True) (_ False)))
      (define-instance (Column Unit Ticket))
      (define-instance (HasNumber Unit))
      (define-instance (NamesColumn Unit Ticket))
      (declare pivot (Tuple Ticket Boolean -> Integer))
      (define (pivot p)
        (match p
          ((Tuple _ (True)) 10)
          ((Tuple 1 (True)) 20)
          (_ 30)))
      (declare literal-first (Tuple Ticket Boolean -> Integer))
      (define (literal-first p)
        (match p ((Tuple 1 (True)) 10) ((Tuple (Stamp n) (False)) (+ 20 n)) (_ 40)))
      (declare constructor-first (Tuple Ticket Boolean -> Integer))
      (define (constructor-first p)
        (match p ((Tuple (Stamp n) (False)) (+ 20 n)) ((Tuple 1 (True)) 10) (_ 40)))")
    ;; Different literal spellings can denote the same value. Identical ones
    ;; still call fromInt and == once for each attempted row.
    (is (= 30 (codegen-test-eval "(ordered (Tuple (Stamp 0) False))")))
    (is (equal '(1 9 1 9 2 9) (reverse *codegen-events*)))
    (setf *codegen-events* nil)
    (is (= 0 (codegen-test-eval "(known-before-witness (Tuple (Stamp 0) IsInt))")))
    (is (equal '(1 9) (reverse *codegen-events*)))
    (setf *codegen-events* nil)
    ;; Only the string test awaits IsText. Don't jump over the intervening
    ;; independent comparison even if the witness or the string rejects.
    (dolist (fields '("5 (Stamp 0) IsInt" "\"y\" (Stamp 0) IsText"))
      (is (= 0 (codegen-test-eval (format nil "(independent-between (Tuple3 ~A))" fields))))
      (is (equal '(1 9) (reverse *codegen-events*)))
      (setf *codegen-events* nil))
    ;; The operand's type is abstract on both sides. The *dictionary* needs
    ;; EqualTag. Specializing both indices to Ticket makes the call type-safe
    ;; even on the other path, but not unobservable.
    (is (not (codegen-test-eval "(compare-tickets (Tuple (Stamp 0) AnyTag))")))
    (is (null *codegen-events*))
    (is (codegen-test-eval "(compare-tickets (Tuple (Stamp 0) EqualTag))"))
    (is (equal '(1 9) (reverse *codegen-events*)))
    (setf *codegen-events* nil)
    ;; HasNumber itself need not change type; its hidden Num field needs the witness.
    (is (not (codegen-test-eval "(compare-column (Stamp 0) (the (Link Unit Unit) AnyTag))")))
    (is (null *codegen-events*))
    (is (codegen-test-eval "(compare-column (Stamp 0) (the (Link Unit Unit) EqualTag))"))
    (is (equal '(1 9) (reverse *codegen-events*)))
    (setf *codegen-events* nil)
    ;; Factoring the Boolean in the first row must not suppress the earlier
    ;; observable comparison in the second row on its failure path.
    (is (= 30 (codegen-test-eval "(pivot (Tuple (Stamp 0) False))")))
    (is (equal '(1 9) (reverse *codegen-events*)))
    ;; The literal and constructor both match (Stamp 0). Failure in the
    ;; Boolean column must continue to the next source row in either order.
    (dolist (matcher '("literal-first" "constructor-first"))
      (setf *codegen-events* nil)
      (is (= 10 (codegen-test-eval (format nil "(~A (Tuple (Stamp 0) True))" matcher))))
      (is (equal '(1 9) (reverse *codegen-events*)))
      (setf *codegen-events* nil)
      (is (= 20 (codegen-test-eval (format nil "(~A (Tuple (Stamp 0) False))" matcher))))
      (is (equal (when (string= matcher "literal-first") '(1 9))
                 (reverse *codegen-events*)))
      (is (= 40 (codegen-test-eval (format nil "(~A (Tuple Blank False))" matcher)))))))

(deftest constructor-constraints-supply-their-own-dictionaries ()
  ;; Compile generic producers and consumers before any concrete instances exist.
  ;; All PhantomInt variants erase to Integer at runtime, so selecting the
  ;; unrelated caller dictionary in scope fails visibly by returning 999.
  (with-codegen-test-environment
    (codegen-test-compile
     "(repr :transparent)
      (define-type (PhantomInt :tag) (PhantomInt Integer))
      (define-class (Badge :a) (badge (:a -> Integer)))
      (define-class (Scale :a) (scale (:a -> Integer)))
      (define-class (Badge :a => SuperBadge :a))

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

      (define-class (DefVal :a) (def-val :a))
      (define-type (DefWitness :a)
        (declare HasDefVal (DefVal :a => DefWitness :a)))

      (declare read-def-witness (DefVal :b => DefWitness :a * :b -> :a))
      (define (read-def-witness w _unrelated)
        (let ((r (match w ((HasDefVal) def-val))))
          r))

      (declare repack-eq-optional (SomeEqPair -> SomeEqPair))
      (define (repack-eq-optional p)
        (match p
          ((PackEqPair x y) (PackEqPair (Some x) (Some y)))))

      (define-type SomeOrdPair (declare PackOrdPair (Ord :a => :a * :a -> SomeOrdPair)))
      (inline)
      (declare helper-eq-twice (Eq :a => :a * :a -> Tuple SomeEqPair Boolean))
      (define (helper-eq-twice x y)
        (Tuple (PackEqPair (Some x) (Some y)) (== x y)))
      (declare caller-ord (SomeOrdPair -> Tuple SomeEqPair Boolean))
      (define (caller-ord p)
        (match p
          ((PackOrdPair x y) (helper-eq-twice x y))))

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
      (define-instance (DefVal (PhantomInt Integer))
        (define def-val (PhantomInt 77)))
      (define-instance (DefVal (PhantomInt Boolean))
        (define def-val (PhantomInt 888)))")
    (loop :for (expected call)
            :in '((123 "(eval-badged-pair
                          (pack-badged (the (PhantomInt Integer) (PhantomInt 3))
                                       (the (PhantomInt Integer) (PhantomInt 2)))
                          (the (PhantomInt Boolean) (PhantomInt 0)))")
                  (504 "(eval-badged-pair
                          (pack-badged-higher-order (the (PhantomInt String) (PhantomInt 4))
                                                    (the (PhantomInt String) (PhantomInt 3)))
                          (the (PhantomInt Boolean) (PhantomInt 0)))")
                  (107 "(eval-badge-witness (make-badge-witness) (the (PhantomInt Integer) (PhantomInt 7))
                                            (the (PhantomInt Boolean) (PhantomInt 0)))")
                  (109 "(eval-super-badge-witness HasSuperBadge (the (PhantomInt Integer) (PhantomInt 9))
                                                  (the (PhantomInt Boolean) (PhantomInt 0)))")
                  (205 "(eval-badge-witness-param HasBadge (the (PhantomInt String) (PhantomInt 5))
                                                  (the (PhantomInt Boolean) (PhantomInt 0)))")
                  (77 "(match (read-def-witness (the (DefWitness (PhantomInt Integer)) HasDefVal)
                                                (the (PhantomInt Boolean) (PhantomInt 0)))
                         ((PhantomInt n) n))")
                  (t "(same-elements (repack-eq-optional (pack-pair (the Integer 4) 4)))")
                  (nil "(same-elements (repack-eq-optional (pack-pair (the Integer 4) 5)))")
                  (t "(snd (caller-ord (PackOrdPair (the Integer 4) 4)))")
                  (123 "(catch-badged-pair
                          (pack-badged (the (PhantomInt Integer) (PhantomInt 3))
                                       (the (PhantomInt Integer) (PhantomInt 2)))
                          (the (PhantomInt Boolean) (PhantomInt 0)))")
                  (133 "(handle-badged-pair
                          (pack-badged (the (PhantomInt Integer) (PhantomInt 3))
                                       (the (PhantomInt Integer) (PhantomInt 3)))
                          (the (PhantomInt Boolean) (PhantomInt 0)))"))
          :do (is (equal expected (codegen-test-eval call)) "~A" call))
    (let ((pair-val (codegen-test-eval "(pack-pair (the Integer 4) (the Integer 5))"))
          (witness-val (codegen-test-eval "(the (EqWitness Integer) HasEq)")))
      (is (search "PACKEQPAIR" (write-to-string pair-val :escape t :readably nil)))
      (is (search "HASEQ" (write-to-string witness-val :escape t :readably nil)))
      (signals print-not-readable
        (let ((*read-eval* t))
          (write-to-string pair-val :readably t)))
      (signals print-not-readable
        (let ((*read-eval* t))
          (write-to-string witness-val :readably t))))))

(deftest constructor-constraints-check-literal-patterns ()
  ;; A numeric literal pattern compares with the Num dictionary that the
  ;; constructor captured, including one reached through a refined index or
  ;; a hidden superclass.
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-type SomeNum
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
          (_ False)))")
    (codegen-test-compile
     "(define-instance (ColKey String String))
      (define-instance (HasColKey String))
      (define-instance (ColKey MyNum MyNum))
      (define-instance (HasColKey MyNum))
      (define-instance (NumColKey MyNum MyNum))
      (define-instance (ColVal String String))
      (define-instance (HiddenColVal String String))
      (define-instance (ColVal MyNum MyNum))
      (define-instance (HiddenColVal MyNum MyNum))
      (define-instance (HiddenNumColVal MyNum MyNum))")
    (loop :for (expected call)
            :in '((t "(packed-zero? (PackNum (the Integer 0)))")
                  (nil "(packed-zero? (PackNum (the Integer 3)))")
                  (t "(call-inlined-packed-zero? 0)")
                  (nil "(call-inlined-packed-zero? 3)")
                  (nil "(guarded-num-zero? (the (GuardedNumPack String)
                                                (MkGuardedNumPack \"hello\" (the (MaybeSame MyNum String) NotSame))))")
                  (t "(guarded-num-zero? (MkGuardedNumPack (MkMyNum 0) IsSame))")
                  (10 "(shared-join-packed-num (Tuple (PackNum (the Integer 1)) True))")
                  (30 "(shared-join-packed-num (Tuple (PackNum (the Integer 1)) False))")
                  (20 "(shared-join-packed-num (Tuple (PackNum (the Integer 2)) False))")
                  (t "(witnessed-zero? (the Integer 0) HasNum)")
                  (nil "(witnessed-zero? (the Integer 5) HasNum)")
                  (15 "(param-witness-add (the Integer 7) (the Integer 8) HasNum)")
                  (t "(abstract-head-witness-zero? (Tuple3 HasNum (the Integer 0) IsSame))")
                  (nil "(abstract-head-witness-zero? (Tuple3 HasNum (the Integer 5) IsSame))")
                  (nil "(col-env-one? (the (ColEnv String MyNum)
                                           (MkColEnv \"text\" (the (MaybeSame String MyNum) NotSame))))")
                  (t "(col-env-one? (the (ColEnv MyNum MyNum) (MkColEnv (MkMyNum 1) IsSame)))")
                  (nil "(hidden-col-env-one? (the (HiddenColEnv String MyNum)
                                                  (MkHiddenColEnv \"text\" (the (MaybeSame String MyNum) NotSame))))")
                  (t "(hidden-col-env-one? (the (HiddenColEnv MyNum MyNum) (MkHiddenColEnv (MkMyNum 1) IsSame)))"))
          :do (is (equal expected (codegen-test-eval call)) "~A" call))))
