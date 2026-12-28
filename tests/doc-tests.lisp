(in-package #:coalton-tests)

(deftest test-doc-instance-overlap-badges ()
  (let* ((class (coalton/doc/model::make-coalton-class
                 (tc:lookup-class entry:*global-environment* 'coalton/classes:Into)))
         (instances (coalton/doc/model:object-instances class))
         (marked (find-if #'tc:ty-class-instance-overlap-p instances))
         (unmarked (find-if-not #'tc:ty-class-instance-overlap-p instances)))
    (is (not (null marked)))
    (is (not (null unmarked)))
    ;; Types and structs use the same instance renderer. A marked singleton
    ;; must still advertise overlap even without any competing instance.
    (dolist (object (list class
                         (make-instance 'coalton/doc/model:coalton-type
                                        :instances (list marked))
                         (make-instance 'coalton/doc/model:coalton-struct
                                        :instances (list unmarked))))
      (dolist (output (list (coalton/doc/html::instances-html object)
                           (with-output-to-string (stream)
                             ;; Hugo delegates its instance lists to Markdown.
                             (coalton/doc/markdown::write-instances
                              (coalton/doc/base:make-backend :markdown stream)
                              object))))
        (is (= (count-if #'tc:ty-class-instance-overlap-p
                         (coalton/doc/model:object-instances object))
               (length (cl-ppcre:all-matches-as-strings
                        "class=.?instance-overlap-badge" output))))
        (dolist (instance (coalton/doc/model:object-instances object))
          (let* ((signature (coalton/doc/markdown::to-markdown instance))
                 (signature-end (search (concatenate 'string signature "</code>") output)))
            (is (not (null signature-end)))
            (when (tc:ty-class-instance-overlap-p instance)
              (let ((suffix (subseq output (+ signature-end (length signature) 7))))
                (is (search "instance-overlap-badge" suffix))
                (is (search "/manual/operators/overlap/" suffix))
                (is (search "Declared with (overlap)" suffix))
                ;; The badge follows the closing code tag, not the type text.
                (is (= 0 (search "<a " suffix)))))))))))

(defun parse-doc-test-scheme (string)
  (let ((*package* (make-package "COALTON-DOC-TEST-PACKAGE"
                                 :use '("COALTON" "COALTON-PRELUDE"))))
    (unwind-protect
         (let ((source (source:make-source-string string)))
           (with-open-stream (stream (source:source-stream source))
             (tc:parse-ty-scheme
              (parser:parse-qualified-type
               (parser:with-reader-context stream
                 (eclector.concrete-syntax-tree:read stream))
               source)
              entry:*global-environment*)))
      (delete-package *package*))))

(deftest test-doc-kind-binder-rendering ()
  (let ((coalton-impl/settings:*coalton-print-unicode* nil))
    (dolist (example
              '(("(forall ((:r Values)) ((Void -> :r) -> :r))"
                 . "forall (:R Values). (Void -> :R) -> :R")
                ("(forall ((:a Type)) ((Void -> :a) -> :a))"
                 . "forall :A. (Void -> :A) -> :A")
                ("(forall ((:f (Type -> Type)) :a) ((:f :a) -> (:f :a)))"
                 . "forall (:F (Type -> Type)) :A. :F :A -> :F :A")
                ("(forall ((:h ((Type -> Type) -> Type)))
                    ((:h List) -> (:h List)))"
                 . "forall (:H ((Type -> Type) -> Type)). :H List -> :H List")))
      (is (string= (cdr example)
                   (coalton-impl/typechecker/type-string:type-to-string
                    (parse-doc-test-scheme (car example))
                    entry:*global-environment*))))))

(deftest test-doc-keyword-type-rendering ()
  (let* ((keyword-type
           (tc:qualified-ty-type
            (tc:ty-scheme-type
             (parse-doc-test-scheme
              "(Integer &key (:timeout Integer) (:extra Integer) -> Integer)"))))
         (keyword-only-type
           (tc:qualified-ty-type
            (tc:ty-scheme-type
             (parse-doc-test-scheme
              "(&key (:x Integer) -> Integer)"))))
         (empty-keyword-type
           (tc:qualified-ty-type
            (tc:ty-scheme-type
             (parse-doc-test-scheme
              "(&key -> Integer)"))))
         (nested-application-type
           (tc:qualified-ty-type
            (tc:ty-scheme-type
             (parse-doc-test-scheme
              "(List (coalton/seq:Seq Integer) -> Result Boolean String)"))))
         (nested-tuple-type
           (tc:qualified-ty-type
            (tc:ty-scheme-type
             (parse-doc-test-scheme
              "(List (coalton/seq:Seq Integer) -> Tuple Boolean String)"))))
         (string-render
           (coalton/doc/model:object-name keyword-type))
         (keyword-only-render
           (coalton/doc/model:object-name keyword-only-type))
         (empty-render
           (coalton/doc/model:object-name empty-keyword-type))
         (nested-application-render
           (coalton/doc/model:object-name nested-application-type))
         (nested-tuple-render
           (coalton/doc/model:object-name nested-tuple-type))
         (markdown-render
           (coalton/doc/markdown::to-markdown keyword-type))
         (nested-markdown-render
           (coalton/doc/markdown::to-markdown nested-application-type))
         (nested-tuple-markdown-render
           (coalton/doc/markdown::to-markdown nested-tuple-type)))
    (is (string= "Integer &key (:extra Integer) (:timeout Integer) -> Integer"
                 string-render))
    (is (string= "&key (:x Integer) -> Integer"
                 keyword-only-render))
    (is (string= "Void -> Integer"
                 empty-render))
    (is (string= "List (Seq Integer) -> Result Boolean String"
                 nested-application-render))
    (is (string= "List (Seq Integer) -> #[Boolean String]"
                 nested-tuple-render))
    (is (not (search "&key ->" empty-render)))
    (is (search "&key" markdown-render))
    (is (search "(:extra" markdown-render))
    (is (search "(:timeout" markdown-render))
    (is (string=
         "<a href=\"#coalton-list-type\">List</a> (<a href=\"#coalton-seq-seq-type\">Seq</a> <a href=\"#coalton-integer-type\">Integer</a>) &rarr; <a href=\"#coalton-classes-result-type\">Result</a> <a href=\"#coalton-boolean-type\">Boolean</a> <a href=\"#coalton-string-type\">String</a>"
         nested-markdown-render))
    (is (string=
         "<a href=\"#coalton-list-type\">List</a> (<a href=\"#coalton-seq-seq-type\">Seq</a> <a href=\"#coalton-integer-type\">Integer</a>) &rarr; #[<a href=\"#coalton-boolean-type\">Boolean</a> <a href=\"#coalton-string-type\">String</a>]"
         nested-tuple-markdown-render))))

(deftest test-doc-private-parser-instances ()
  (let* ((class (tc:lookup-class entry:*global-environment* 'coalton/classes:Alternative))
         (instances (coalton/doc/environment:class-instances class))
         (coalton/doc/base:*local* (namestring (asdf:system-source-directory "coalton"))))
    ;; The compiler must retain the internal instances used by FORMAT.
    (is (some (lambda (instance)
                (member 'coalton/format::Parser
                        (tc:type-constructors (tc:ty-predicate-types
                                               (tc:ty-class-instance-predicate instance)))))
              (tc:lookup-class-instances entry:*global-environment* 'coalton/classes:Alternative)))
    (is (not (some (lambda (instance)
                     (member 'coalton/format::Parser
                             (tc:type-constructors (tc:ty-predicate-types
                                                    (tc:ty-class-instance-predicate instance)))))
                   instances)))
    (is (some (lambda (instance)
                (member 'coalton:Optional
                        (tc:type-constructors (tc:ty-predicate-types
                                               (tc:ty-class-instance-predicate instance)))))
              instances))
    (dolist (backend '(:markdown :html :hugo))
      (let ((output
              (with-output-to-string (stream)
                (coalton/doc/base:write-packages
                 (coalton/doc/base:make-backend backend stream)
                 (list (coalton/doc/model::make-coalton-package
                        (find-package "COALTON/CLASSES")))))))
        (is (not (search "Parser" output)))
        (is (search "Optional" output))))))

(deftest test-doc-instance-type-visibility ()
  (let ((*package* (make-package "COALTON-DOC-INSTANCE-TEST-PACKAGE"
                                :use '("COALTON" "COALTON-PRELUDE"))))
    (unwind-protect
         (let ((source
                 (source:make-source-string
                  "(define-type Public Public)
                   (define-type Private Private)
                   (define-class (DocClass :a))
                   (define-class (DocMultiClass :a :b))
                   (define-instance (DocClass Public))
                   (define-instance (DocClass Private))
                   (define-instance (DocClass (List Public)))
                   (define-instance (DocClass (List Private)))
                   (define-instance (DocClass (Optional :a)))
                   (define-instance (DocMultiClass Public Private))
                   (define-instance (DocMultiClass Private Public))
                   (define-instance (DocMultiClass Public Public))")))
           (with-open-stream (stream (source:source-stream source))
             (let ((program (parser:with-reader-context stream
                              (parser:read-program stream source))))
               (multiple-value-bind (program env) (entry:entry-point program)
                 (declare (ignore program))
                 (export (mapcar (lambda (name) (find-symbol name *package*))
                                 '("PUBLIC" "DOCCLASS" "DOCMULTICLASS")))
                 (let* ((entry:*global-environment* env)
                        (objects (coalton/doc/model:find-objects :package *package*))
                        (class (find "DocClass" objects :test #'string=
                                                       :key #'coalton/doc/model:object-name))
                        (multi-class (find "DocMultiClass" objects :test #'string=
                                                                  :key #'coalton/doc/model:object-name))
                        (public-type (find "Public" objects :test #'string=
                                                           :key #'coalton/doc/model:object-name))
                        (private (find-symbol "PRIVATE" *package*)))
                   (flet ((instance-names (object)
                            (mapcar #'coalton/doc/model:object-name
                                    (coalton/doc/model:sort-objects
                                     (coalton/doc/model:object-instances object)))))
                     (is (equal '("DocClass (List Public)"
                                  "DocClass (Optional :A)"
                                  "DocClass Public")
                                (instance-names class)))
                     (is (equal '("DocMultiClass Public Public")
                                (instance-names multi-class)))
                     ;; Type documentation must use the same visibility rules.
                     (is (member "DocClass Public" (instance-names public-type) :test #'string=))
                     (is (member "DocMultiClass Public Public" (instance-names public-type) :test #'string=)))
                   (is (not (some (lambda (instance)
                                    (member private
                                            (tc:type-constructors
                                             (tc:ty-predicate-types
                                              (tc:ty-class-instance-predicate instance)))))
                                  (coalton/doc/model:object-instances public-type)))))))))
      (delete-package *package*))))

(deftest test-doc-gadt-constructor-rendering ()
  (let ((*package* (make-package "COALTON-DOC-GADT-TEST-PACKAGE"
                                 :use '("COALTON" "COALTON-PRELUDE")))
        (coalton-impl/settings:*coalton-print-unicode* nil)
        (coalton/doc/base:*local* (namestring (asdf:system-source-directory "coalton"))))
    (unwind-protect
         (let ((source
                 (source:make-source-string
                  "(define-type Packed
                     (declare Pack (:e * (:e -> String) -> Packed)))
                   (define-type SomeEqPair
                     (declare PackEqPair (Eq :a => :a * :a -> SomeEqPair)))
                   (define-type (Expr :a)
                     (declare ZeroInt (Expr Integer))
                     (declare LitInt (Integer -> Expr Integer))
                     (declare PairExpr (:x * :y -> Expr (Tuple :x :y))))
                   (define-type (Same :a :b)
                     (declare Refl (Same :x :x)))
                   (define-type (Simple :a)
                     EmptySimple
                     (OneSimple :a)
                     (PairSimple :a String))
                   (define-type (Outcome :bad :good)
                     (Failure :bad)
                     (Success :good))")))
           (with-open-stream (stream (source:source-stream source))
             (let ((program (parser:with-reader-context stream
                              (parser:read-program stream source))))
               (multiple-value-bind (program env) (entry:entry-point program)
                 (declare (ignore program))
                 (export (mapcar (lambda (name) (find-symbol name *package*))
                                 '("PACKED" "PACK"
                                   "SOMEEQPAIR" "PACKEQPAIR"
                                   "EXPR" "ZEROINT" "LITINT" "PAIREXPR"
                                   "SAME" "REFL"
                                   "SIMPLE" "EMPTYSIMPLE" "ONESIMPLE" "PAIRSIMPLE"
                                   "OUTCOME" "FAILURE" "SUCCESS")))
                 (let* ((entry:*global-environment* env)
                        (pkg (coalton/doc/model::make-coalton-package *package*))
                        (objects (coalton/doc/model:find-objects :package *package*))
                        (packed-type (find "Packed" objects :test #'string=
                                                            :key #'coalton/doc/model:object-name))
                        (some-eq-pair-type (find "SomeEqPair" objects :test #'string=
                                                                      :key #'coalton/doc/model:object-name))
                        (expr-type (find "Expr" objects :test #'string=
                                                        :key #'coalton/doc/model:object-name))
                        (same-type (find "Same" objects :test #'string=
                                                        :key #'coalton/doc/model:object-name))
                        (simple-type (find "Simple" objects :test #'string=
                                                            :key #'coalton/doc/model:object-name))
                        (outcome-type (find "Outcome" objects :test #'string=
                                                              :key #'coalton/doc/model:object-name)))
                   (flet ((ctor-names (type-obj)
                            (mapcar #'coalton/doc/model:object-name
                                    (coalton/doc/model:coalton-type-constructors type-obj)))
                          (render (backend)
                            (with-output-to-string (out)
                              (coalton/doc/base:write-packages
                               (coalton/doc/base:make-backend backend out)
                               (list pkg)))))
                     (is (equal '("Pack :: forall :E. :E * (:E -> String) -> Packed")
                                (ctor-names packed-type)))
                     (is (equal '("PackEqPair :: forall :A. Eq :A => :A * :A -> SomeEqPair")
                                (ctor-names some-eq-pair-type)))
                     (is (equal '("LitInt :: Integer -> Expr Integer"
                                  "PairExpr :: forall :X :Y. :X * :Y -> Expr #[:X :Y]"
                                  "ZeroInt :: Expr Integer")
                                (ctor-names expr-type)))
                     (is (equal '("Refl :: forall :X. Same :X :X")
                                (ctor-names same-type)))
                     (is (equal '("EmptySimple"
                                  "(OneSimple :A)"
                                  "(PairSimple :A String)")
                                (ctor-names simple-type)))
                     (is (equal '("(Failure :BAD)"
                                  "(Success :GOOD)")
                                (ctor-names outcome-type)))
                     (dolist (backend '(:markdown :html :hugo))
                       (let ((output (render backend)))
                         ;; Existential / hidden binder and its relation across fields
                         (is (search "Pack :: &forall; :E. :E * (:E &rarr; <a href=\"#coalton-string-type\">String</a>) &rarr; <a href=\"#coalton-doc-gadt-test-package-packed-type\">Packed</a>"
                                     output))
                         ;; Specialized nullary and non-nullary result indices
                         (is (search "ZeroInt :: <a href=\"#coalton-doc-gadt-test-package-expr-type\">Expr</a> <a href=\"#coalton-integer-type\">Integer</a>"
                                     output))
                         (is (search "LitInt :: <a href=\"#coalton-integer-type\">Integer</a> &rarr; <a href=\"#coalton-doc-gadt-test-package-expr-type\">Expr</a> <a href=\"#coalton-integer-type\">Integer</a>"
                                     output))
                         (is (search "PairExpr :: &forall; :X :Y. :X * :Y &rarr; <a href=\"#coalton-doc-gadt-test-package-expr-type\">Expr</a> #[:X :Y]"
                                     output))
                         ;; Equality witness repeated result index
                         (is (search "Refl :: &forall; :X. <a href=\"#coalton-doc-gadt-test-package-same-type\">Same</a> :X :X"
                                     output))
                         ;; Ordinary ADT output preserved
                         (is (search "<code>EmptySimple</code>" output))
                         (is (search "<code>(OneSimple :A)</code>" output))
                         (is (search "<code>(PairSimple :A <a href=\"#coalton-string-type\">String</a>)</code>"
                                     output))
                         (is (search "<code>(Failure :BAD)</code>" output))
                         (is (search "<code>(Success :GOOD)</code>" output))))))))))
      (delete-package *package*))))

(deftest test-doc-function-parameter-destructuring ()
  (let ((*package* (make-package "COALTON-DOC-PARAM-TEST-PACKAGE"
                                 :use '("COALTON" "COALTON-PRELUDE")))
        (coalton/doc/base:*local* (namestring (asdf:system-source-directory "coalton"))))
    (unwind-protect
         (let ((source
                 (source:make-source-string
                  "(define-type Box (%PrivateBox Integer))
                   (define (unwrap-box (%PrivateBox x)) x)
                   (define (add-pairs #[a b] #[c d]) (+ (+ a b) (+ c d)))
                   (define (mixed idx (%PrivateBox x) _) (+ idx x))
                   (define (bound (= box (%PrivateBox _)) x) (Tuple box x))
                   (define (with-unit (Unit) x) x)
                   (define (collide-before arg1 (%PrivateBox x)) (+ arg1 x))
                   (define (collide-after (%PrivateBox x) arg1) (+ x arg1))
                   (define (keep-wildcard x _) x)")))
           (with-open-stream (stream (source:source-stream source))
             (let ((program (parser:with-reader-context stream
                              (parser:read-program stream source))))
               (multiple-value-bind (program env) (entry:entry-point program)
                 (declare (ignore program))
                 (export (mapcar (lambda (name) (find-symbol name *package*))
                                 '("BOX" "UNWRAP-BOX" "ADD-PAIRS" "MIXED"
                                   "BOUND" "WITH-UNIT" "COLLIDE-BEFORE"
                                   "COLLIDE-AFTER" "KEEP-WILDCARD")))
                 (let* ((entry:*global-environment* env)
                        (pkg (coalton/doc/model::make-coalton-package *package*))
                        (objects (coalton/doc/model:find-objects :package *package*)))
                   (flet ((value-name (sym-name)
                            (let* ((sym (find-symbol sym-name *package*))
                                   (obj (find sym objects
                                              :key (lambda (o)
                                                     (when (typep o 'coalton/doc/model:coalton-value)
                                                       (tc:name-entry-name
                                                        (coalton/doc/model::name-entry o)))))))
                              (coalton/doc/model:object-name obj)))
                          (render (backend)
                            (with-output-to-string (out)
                              (coalton/doc/base:write-packages
                               (coalton/doc/base:make-backend backend out)
                               (list pkg)))))
                     (is (string= "(UNWRAP-BOX ARG1)" (value-name "UNWRAP-BOX")))
                     (is (string= "(ADD-PAIRS ARG1 ARG2)" (value-name "ADD-PAIRS")))
                     (is (string= "(MIXED IDX ARG1 _)" (value-name "MIXED")))
                     (is (string= "(BOUND BOX X)" (value-name "BOUND")))
                     (is (string= "(WITH-UNIT ARG1 X)" (value-name "WITH-UNIT")))
                     (is (string= "(COLLIDE-BEFORE ARG1 ARG2)" (value-name "COLLIDE-BEFORE")))
                     (is (string= "(COLLIDE-AFTER ARG2 ARG1)" (value-name "COLLIDE-AFTER")))
                     (is (string= "(KEEP-WILDCARD X _)" (value-name "KEEP-WILDCARD")))
                     (dolist (backend '(:markdown :html :hugo))
                       (let ((output (render backend)))
                         (is (not (search "%PRIVATEBOX" output)))
                         (is (not (search "#[A B]" output)))
                         (is (not (search "(UNIT)" output)))
                         (is (search "(UNWRAP-BOX ARG1)" output))
                         (is (search "(ADD-PAIRS ARG1 ARG2)" output))
                         (is (search "(MIXED IDX ARG1 _)" output))
                         (is (search "(BOUND BOX X)" output))
                         (is (search "(WITH-UNIT ARG1 X)" output))
                         (is (search "(COLLIDE-BEFORE ARG1 ARG2)" output))
                         (is (search "(COLLIDE-AFTER ARG2 ARG1)" output))
                         (is (search "(KEEP-WILDCARD X _)" output))))))))))
      (delete-package *package*)))
  ;; Verify real stdlib functions with destructured and wildcard arguments.
  (flet ((stdlib-value-name (symbol)
           (coalton/doc/model:object-name
            (coalton/doc/model::make-coalton-value
             (tc:lookup-name entry:*global-environment* symbol)))))
    (is (string= "(COUNT ARG1)" (stdlib-value-name 'coalton/ordmap:count)))
    (is (string= "(INDEX-UNSAFE IDX ARG1)" (stdlib-value-name 'coalton/slice:index-unsafe)))
    (is (string= "(FST ARG1)" (stdlib-value-name 'coalton/tuple:fst)))
    (is (string= "(AS-PROXY-OF X _)" (stdlib-value-name 'coalton/types:as-proxy-of)))))
