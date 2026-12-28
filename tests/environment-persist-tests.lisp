(in-package #:coalton-tests)

(defun environment-slots ()
  (loop :with package := (find-package '#:coalton-impl/typechecker/environment)
        :for slot :in '(:value-environment :type-environment :constructor-environment
                        :type-alias-environment :struct-environment :class-environment
                        :fundep-environment :instance-environment :function-environment
                        :name-environment :method-inline-environment :code-environment
                        :specialization-environment :source-name-environment)
        :collect (cons slot (util:mksym package "ENVIRONMENT-" slot))))

(deftest test-environment-copy-with ()
  (let* ((env (tc:make-default-environment))
         (replacement (tc:make-default-environment))
         (slots (environment-slots))
         (accessors (mapcar #'cdr slots))
         (copy (env::update-environment env)))
    (is (not (eq copy env)))
    (dolist (accessor accessors)
      (is (eq (funcall accessor copy) (funcall accessor env))))
    (loop :for (slot . accessor) :in slots
          :for value := (funcall accessor replacement)
          :for updated := (env::update-environment env slot value)
          :do (dolist (other accessors)
                (is (eq (funcall other updated)
                        (if (eq accessor other)
                            value
                            (funcall other env))))))
    (is (tc:lookup-type env 'coalton:Boolean))
    (is (tc:lookup-constructor env 'coalton:True))
    (signals util::coalton-bug
      ;; Exercise the missing-slot error at run time, not during compilation.
      (locally (declare (notinline env::make-environment))
        (env::make-environment)))))

(defun check-environment-maps (env)
  (labels ((check (map)
             (etypecase map
               (algo:immutable-map
                (check-invariants (algo:immutable-map-data map)))
               (algo:immutable-listmap
                (check-invariants (algo:immutable-listmap-data map)))
               (tc:instance-environment
                (check (tc:instance-environment-instances map))
                (check (env::instance-environment-selections map))
                (check (env::instance-environment-codegen-syms map))))))
    (loop :for (nil . accessor) :in (environment-slots)
          :do (check (funcall accessor env)))
    (mapc #'check (algo:immutable-map-values (tc:environment-fundep-environment env)))))

(deftest test-environment-delete-package ()
  (let ((entry:*global-environment* entry:*global-environment*)
        (coalton-impl/global-lexical::*top-level-environment*
          (coalton-impl/global-lexical::make-global-environment))
        (lisptype (tc:lookup-type entry:*global-environment* 'coalton/types:LispType))
        (name (gensym "ZZZ-FIXTURE-"))
        (colours nil))
    (uiop:with-temporary-file (:stream out :pathname source :type "lisp")
      (write-string "(named-readtables:in-readtable coalton:coalton)
                     (coalton-toplevel
                       (define-type Colour Red Green)
                       (declare paint (Colour -> Integer))
                       (define (paint c) (match c ((Red) 1) (_ 2))))" out)
      :close-stream
      (loop :repeat 30
            :for package := (make-package name :use '("COALTON" "COALTON-PRELUDE"))
            :do (unwind-protect
                     (let ((*package* package))
                       (load source :verbose nil)
                       (push (find-symbol "COLOUR" package) colours))
                  (delete-package package))
                (is (eq lisptype (tc:lookup-type entry:*global-environment* 'coalton/types:LispType)))))
    (dolist (colour colours)
      (is (eq colour (tc:type-entry-name (tc:lookup-type entry:*global-environment* colour)))))
    (check-environment-maps entry:*global-environment*)
    (with-open-stream (*standard-output* (make-broadcast-stream))
      (finishes (coalton:print-type-db))
      (finishes (coalton:print-value-db)))))

(deftest test-environment-rename-and-unintern ()
  (with-codegen-test-environment
    (codegen-test-inspect "(define-type Palette OldColour)")
    (let* ((name (find-symbol "PALETTE"))
           (original (tc:lookup-type entry:*global-environment* name)))
      (rename-package *package* (gensym "AAA-RENAMED-"))
      (check-environment-maps entry:*global-environment*)
      (is (eq original (tc:lookup-type entry:*global-environment* name)))
      (is (unintern name))
      (let ((fresh (intern "PALETTE")))
        (is (null (tc:lookup-type entry:*global-environment* fresh :no-error t)))
        (codegen-test-inspect "(define-type Palette NewColour)")
        (is (eq original (tc:lookup-type entry:*global-environment* name)))
        (is (eq fresh (tc:type-entry-name (tc:lookup-type entry:*global-environment* fresh)))))
      (check-environment-maps entry:*global-environment*))))

(deftest test-environment-update-log ()
  (let ((env (tc:make-default-environment))
        (updates nil))
    (let* ((tc:*update-hook* (lambda (name args)
                              (push (cons name args) updates)))
           (updated (tc:set-code env 'test-code '(test-code))))
      (is (equal '((tc:set-code test-code (test-code))) updates))
      (is (null (tc:lookup-code env 'test-code :no-error t)))
      (is (equal '(test-code) (tc:lookup-code updated 'test-code)))
      (env::update-environment updated)
      (is (= 1 (length updates))))))

(deftest shared-types-across-compiled-files ()
  (with-codegen-test-environment
    (flet ((compile-and-load (text)
             (uiop:with-temporary-file (:stream out :pathname source :type "lisp")
               (format out "(coalton-toplevel ~A)" text)
               :close-stream
               (uiop:with-temporary-file (:pathname fasl :type (pathname-type (compile-file-pathname source)))
                 (let ((entry:*global-environment* entry:*global-environment*))
                   (is (not (nth-value 2 (compile-file source :output-file fasl :verbose nil :print nil)))))
                 (load fasl :verbose nil))))
           (signature (name)
             (tc:qualified-ty-type
              (tc:ty-scheme-type (tc:lookup-value-type entry:*global-environment* (intern name))))))
      ;; Other tests may have left the bounded cache one entry from eviction.
      (let ((coalton-impl/typechecker/types::*type-constants* nil))
        (compile-and-load
         "(define-type (Holder :a) (Hold :a))
          (declare pass-a (Holder :a -> Holder :a)) (define (pass-a x) x)")
        (compile-and-load
         "(declare pass-b (Holder :b -> Holder :b)) (define (pass-b x) x)
          (define-type-alias Flag Boolean)
          (declare flags (List Boolean -> List Boolean)) (define (flags x) x)
          (declare aliases (List Flag -> List Flag)) (define (aliases x) x)"))
      (let ((a (tc:function-type-from (signature "PASS-A")))
            (b (tc:function-type-from (signature "PASS-B"))))
        (is (eq (tc:tapp-from a) (tc:tapp-from b)))
        (is (eq tc:+kstar+ (tc:kind-of a)))
        (is (eq ':a (tc:tgen-source-name (tc:tapp-to a))))
        (is (eq ':b (tc:tgen-source-name (tc:tapp-to b)))))
      (let* ((sig (signature "FLAGS"))
             (plain (tc:function-type-from sig))
             (aliased (tc:function-type-from (signature "ALIASES"))))
        (is (eq sig (ast:node-type (tc:lookup-code entry:*global-environment* (intern "FLAGS")))))
        (is (eq plain (tc:function-type-to sig)))
        (is (eq tc:*boolean-type* (tc:tapp-to plain)))
        (is (tc:ty= plain aliased))
        (is (null (tc:ty-alias (tc:tapp-to plain))))
        (is (eq (intern "FLAG") (tc:tycon-name (first (tc:ty-alias (tc:tapp-to aliased))))))))))

(deftest shared-types-preserve-open-function-origins ()
  (tc:with-shared-metadata ()
    (flet ((open-function (origin)
             (tc:share-type (tc:make-function-ty :keyword-open-p t :origin origin))))
      (let* ((a (tc:make-variable))
             (b (tc:make-variable))
             (left (open-function a))
             (right (open-function b))
             (closed (tc:make-function-type tc:*integer-type* tc:*boolean-type*))
             (subs (list (tc:make-substitution :from a :to closed))))
        (is (tc:ty= left right))
        (is (tc:ty= closed (tc:apply-substitution subs left)))
        (is (eq b (tc:function-ty-origin (tc:apply-substitution subs right))))))))

(deftest replay-reserves-type-variables-in-code ()
  (let* ((entry:*global-environment* (tc:make-default-environment))
         (var (tc:make-variable))
         (updater (entry::with-environment-updates log
                    (tc:set-code entry:*global-environment* 'test-code
                                 (ast:make-node-global-variable :value 'x :type var))
                    (entry::make-environment-updater log)))
         (tc:*next-variable-id* 0))
    (eval updater)
    (let ((fresh (tc:make-variable)))
      (is (> (tc:tyvar-id fresh) (tc:tyvar-id var)))
      (eval updater)
      (is (> (tc:tyvar-id (tc:make-variable)) (tc:tyvar-id fresh))))))

(deftest replay-freshens-specializations-apart ()
  (let ((entry:*global-environment* (tc:make-default-environment)))
    (flet ((updater (name input)
             (entry::with-environment-updates log
               (tc:add-specialization
                entry:*global-environment*
                (tc:make-specialization-entry
                 :from 'original :to name
                 :to-ty (tc:make-function-type* (list input) tc:*integer-type*)))
               (entry::make-environment-updater log))))
      (let* ((general (updater 'general (tc:make-variable)))
             ;; An imported variable can be ahead of the compiling image's counter.
             (var (tc:make-tyvar :id (1+ tc:*next-variable-id*) :kind tc:+kstar+))
             (specific (updater 'specific (tc:apply-type-argument tc:*list-type* var)))
             (tc:*next-variable-id* (tc:tyvar-id var)))
        (eval general)
        ;; Reusing VAR while freshening GENERAL would turn the overlap
        ;; check into a spurious occurs check against (List VAR).
        (signals tc:overlapping-specialization-error (eval specific))))))

(deftest replay-independently-compiled-instances ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (Branch :a :b) (branch-tag (:a * :b -> Integer)))")
    (let ((base entry:*global-environment*)
          (start tc:*next-variable-id*)
          (class (find-symbol "BRANCH"))
          (fasl-type (pathname-type (compile-file-pathname "branch.lisp"))))
      (flet ((compile-sibling (fasl type tag)
               (let ((entry:*global-environment* base)
                     (tc:*next-variable-id* start))
                 (uiop:with-temporary-file (:stream out :pathname source :type "lisp")
                   (format out "(coalton-toplevel
                                  (define-instance (Branch :x ~A)
                                    (define (branch-tag _ _) ~D)))" type tag)
                   :close-stream
                   (is (not (nth-value 2 (compile-file source :output-file fasl :verbose nil :print nil)))))))
             (check-order (first second)
               (let ((entry:*global-environment* base)
                     (tc:*next-variable-id* start))
                 (load first :verbose nil)
                 (let ((between (tc:tyvar-id (tc:make-variable))))
                   (load second :verbose nil)
                   ;; Each sibling bound its own :x with the same ID.
                   (destructuring-bind (id1 id2)
                       (loop :for instance :in (tc:lookup-class-instances entry:*global-environment* class)
                             :for head := (tc:ty-class-instance-predicate instance)
                             :collect (tc:tyvar-id (first (tc:ty-predicate-types head))))
                     (is (= id1 id2))
                     (is (> between id1)))
                   (is (> (tc:tyvar-id (tc:make-variable)) between)))
                 (is (= 1 (codegen-test-eval "(branch-tag True (the Integer 0))")))
                 (is (= 2 (codegen-test-eval "(branch-tag True False)"))))))
        (uiop:with-temporary-file (:pathname integers :type fasl-type)
          (uiop:with-temporary-file (:pathname booleans :type fasl-type)
            (compile-sibling integers "Integer" 1)
            (compile-sibling booleans "Boolean" 2)
            (check-order integers booleans)
            (check-order booleans integers)))))))

(deftest gadt-evidence-redefinition ()
  ;; Inspect compiler environments only. In particular, never call code
  ;; compiled against one version after accepting an incompatible version.
  (with-codegen-test-environment
    (let* ((base entry:*global-environment*)
           (original
             "(repr :enum)
              (define-type (Tag :a :b)
                (declare Same (Tag :x :x)) (declare MixedTag (Tag Integer String)))")
           (changed
             "(repr :enum)
              (define-type (Tag :a :b)
                (declare Same (Tag :x :y)) (declare MixedTag (Tag Integer String)))"))
      (codegen-test-inspect original)
      (codegen-test-inspect
       "(declare cast-tagged (Tag :a :b * :a -> Optional :b))
        (define (cast-tagged tag x) (match tag ((Same) (Some x)) ((MixedTag) None)))")
      (codegen-test-inspect
       "(define-type-alias TextIndex String)
        (repr :enum)
        (define-type (Tag :left :right)
          (declare MixedTag (Tag Integer TextIndex)) (declare Same (Tag :same :same)))")
      (unless (coalton-impl/settings:coalton-release-p)
        (let ((old entry:*global-environment*))
          (dolist (invalid
                    (list changed
                          "(define-type Other (Same String))"
                          "(repr :enum) (define-type (Tag :a :b) (declare Same (Tag :x :x)))"
                          "(repr :enum) (define-type (Tag :a :b) (declare Same (Tag :x :x))
                             (declare MixedTag (Tag Integer String)) (declare BothTag (Tag Integer Integer)))"))
            (signals coalton-impl/redef-detection:incompatible-gadt-redefinition
              (codegen-test-inspect invalid)))
          (is (eq ':aborted
                  (restart-case
                      (handler-bind ((coalton-impl/redef-detection:incompatible-redefinition
                                       (lambda (c)
                                         (invoke-restart (find-restart
                                                          'coalton-impl/redef-detection:abort-redefinition c)))))
                        (codegen-test-inspect changed))
                    (abort () ':aborted))))
          (is (eq old entry:*global-environment*))
          (finishes (codegen-test-inspect
                     "(declare still-same (Tag String String)) (define still-same Same)"))
          ;; Replay updates compiled in a different environment. Do not eval
          ;; any program forms: the updater alone must enforce the contract.
          (let ((updater
                  (entry::with-environment-updates log
                    (let ((entry:*global-environment* base)) (codegen-test-inspect changed))
                    (entry::make-environment-updater log))))
            (signals coalton-impl/redef-detection:incompatible-gadt-redefinition (eval updater))
            (let ((warned nil)
                  (coalton-impl/settings:*auto-continue-redefinition* t))
              (handler-bind ((warning (lambda (c) (setf warned t) (muffle-warning c))))
                (eval updater))
              (is warned)
              (finishes (codegen-test-inspect
                         "(declare now-unrelated (Tag String Integer)) (define now-unrelated Same)"))))))
      (codegen-test-inspect "(define-type (Boxed :a) (declare Pack (:x -> Boxed :x)))")
      (unless (coalton-impl/settings:coalton-release-p)
        (codegen-test-inspect
         "(define-type (Signal :a) (declare Raised (IFix -> Signal Boolean)) (declare Cleared (Signal Boolean)))
          (define-type Packed (declare Packed-A (forall (:a :b) (:a * :b -> Packed))))")
        (finishes (codegen-test-inspect
                   "(define-type Packed (declare Packed-A (forall (:x :y) (:x * :y -> Packed))))"))
        (dolist (changed
                  '("(define-type (Signal :a) (declare Cleared (Signal Boolean)) (declare Raised (IFix -> Signal Boolean)))"
                    "(define-type Packed (declare Packed-A (forall (:b :a) (:a * :b -> Packed))))"))
          (signals coalton-impl/redef-detection:incompatible-gadt-redefinition
            (codegen-test-inspect changed)))
        (signals coalton-impl/redef-detection:incompatible-gadt-redefinition
          (codegen-test-inspect
           "(repr :transparent) (define-type (Boxed :a) (declare Pack (:x -> Boxed :x)))"))
        (handler-bind ((coalton-impl/redef-detection:incompatible-gadt-redefinition
                         (lambda (c)
                           (invoke-restart (find-restart 'coalton-impl/redef-detection:continue-anyway c))))
                       (warning #'muffle-warning))
          (codegen-test-inspect
           "(define-type (Boxed :a) (declare Pack (:hidden -> Boxed Integer)))"))
        (finishes (codegen-test-inspect
                   "(declare pack-string (String -> Boxed Integer)) (define (pack-string s) (Pack s))")))
      ;; Ordinary ADTs have no GADT evidence contract to invalidate.
      (codegen-test-inspect "(define-type Plain (Item Integer))")
      (finishes (codegen-test-inspect "(define-type Plain (Item String))"))
      ;; Changing or reordering constructor constraints invalidates the GADT contract.
      (codegen-test-inspect
       "(define-class (C1 :a) (m1 (:a -> Integer)))
        (define-class (C2 :a) (m2 (:a -> Integer)))
        (define-type ConstrainedBox
          (declare PackConstrained ((C1 :a) (C2 :a) => :a -> ConstrainedBox)))")
      (unless (coalton-impl/settings:coalton-release-p)
        (dolist (invalid
                  '("(define-type ConstrainedBox
                       (declare PackConstrained (C1 :a => :a -> ConstrainedBox)))"
                    "(define-type ConstrainedBox
                       (declare PackConstrained ((C2 :a) (C1 :a) => :a -> ConstrainedBox)))"))
          (signals coalton-impl/redef-detection:incompatible-gadt-redefinition
            (codegen-test-inspect invalid)))))))

(deftest test-persist-value ()
  "Test that the value environment persists across loads and fasl loads"
  (let ((test-expr
          '((in-package #:coalton-native-tests)
            (coalton-toplevel
             (define (test-id a) a)))))

    ;; Write out our test program to a temporary file
    (uiop:with-temporary-file (:stream f
                               :pathname input-file
                               :suffix "lisp"
                               :direction :output)

      (dolist (expr test-expr)
        (write-string (princ-to-string expr) f))

      ;; Close the file so we can start testing
      :close-stream

      ;; Create a temp output fasl file
      (uiop:with-temporary-file (:pathname output-file
                                 :type (pathname-type (compile-file-pathname input-file)))
        (handler-bind
            ;; Tell the compiler to be quiet
            ((style-warning (lambda (c)
                              (declare (ignore c))
                              (invoke-restart 'muffle-warning))))
          (let ((entry:*global-environment* (tc:make-default-environment)))
            ;; Be sure that the environment is clean
            (is (null (tc:lookup-value-type entry:*global-environment* 'coalton-native-tests::test-id :no-error t)))

            ;; Load our coalton code and check for function availability
            (load input-file :verbose nil)

            ;; Be sure that we have the correct function type
            (is (tc:lookup-value-type entry:*global-environment* 'coalton-native-tests::test-id :no-error t))

            ;; Ok, now clean the environment
            (setf entry:*global-environment* (tc:make-default-environment))
            (is (null (tc:lookup-value-type entry:*global-environment* 'coalton-native-tests::test-id :no-error t)))

            ;; And compile the file
            (compile-file input-file :output-file output-file :verbose nil :print nil)

            ;; After compiling we should have the function available
            (is (not (null (tc:lookup-value-type entry:*global-environment* 'coalton-native-tests::test-id :no-error t))))
            ;; Clean
            (setf entry:*global-environment* (tc:make-default-environment))
            (is (null (tc:lookup-value-type entry:*global-environment* 'coalton-native-tests::test-id :no-error t)))

            ;; Now load the fasl
            (load output-file :verbose nil)

            ;; Now we should have our function
            (is (not (null (tc:lookup-value-type entry:*global-environment* 'coalton-native-tests::test-id :no-error t))))

            t))))))

(deftest test-persist-expression-instance-selection ()
  (with-codegen-test-environment
    (codegen-test-compile
     "(define-class (PersistSelection :a)
        (persist-selection (:a -> Integer)))
      (define-instance (PersistSelection (List :a))
        (define (persist-selection _) 42))")
    (let ((base entry:*global-environment*)
          (class (find-symbol "PERSISTSELECTION" *package*)))
      (flet ((selections ()
               (algo:immutable-listmap-lookup
                (env::instance-environment-selections
                 (tc:environment-instance-environment entry:*global-environment*))
                class :no-error t)))
        (uiop:with-temporary-file (:stream out :pathname input :type "lisp")
          (write-string "(cl:defun probe () (coalton (persist-selection Nil)))" out)
          :close-stream
          (uiop:with-temporary-file (:pathname output :type (pathname-type (compile-file-pathname input)))
            (compile-file input :output-file output)
            (setf entry:*global-environment* base)
            (is (null (selections)))
            (let ((tc:*next-variable-id* 0))
              (load output)
              (let* ((selection (find-if #'tc:ty-predicate-p (selections) :key #'first))
                     (var (first (tc:type-variables (first selection)))))
                (is var)
                (is (> (tc:tyvar-id (tc:make-variable)) (tc:tyvar-id var)))))))))))

#+sbcl
(deftest test-compiled-instance-interface ()
  (let* ((provider (asdf:system-relative-pathname "coalton" "tests/instance-interface/provider.lisp"))
         (client (asdf:system-relative-pathname "coalton" "tests/instance-interface/client.lisp"))
         (fasl-type (pathname-type (compile-file-pathname provider)))
         ;; Use the same checkouts and dependencies in the fresh Lisp, without
         ;; relying on the user's init file or a particular Quicklisp install.
         (directories (remove-duplicates
                       (loop :for name :in (asdf:already-loaded-systems)
                             :for path := (asdf:system-source-file name)
                             :when path :collect (uiop:pathname-directory-pathname path))
                       :test #'equal)))
    (uiop:with-temporary-file (:pathname provider-fasl :type fasl-type)
      (let ((entry:*global-environment* entry:*global-environment*))
        (is (not (nth-value 2 (compile-file provider :output-file provider-fasl)))))
      (uiop:with-temporary-file (:pathname client-fasl :type fasl-type)
        (uiop:with-temporary-file (:stream out :pathname script :type "lisp")
          (with-standard-io-syntax
            (dolist (form `((require :asdf)
                            ,@(when asdf:*output-translations-parameter*
                                `((asdf:initialize-output-translations ',asdf:*output-translations-parameter*)))
                            (asdf:initialize-source-registry
                             '(:source-registry ,@(loop :for dir :in directories :collect `(:directory ,dir))
                               :ignore-inherited-configuration))
                            ,@(when (coalton-impl/settings:coalton-release-p)
                                '((pushnew :coalton-release *features*)))
                            (asdf:load-system "coalton")
                            (load ,provider-fasl)
                            (assert (not (nth-value 2 (compile-file ,client :output-file ,client-fasl))))
                            (load ,client-fasl)))
              (print form out)))
          :close-stream
          (uiop:run-program (list (namestring sb-ext:*runtime-pathname*) "--noinform" "--no-userinit"
                                  "--no-sysinit" "--script" (namestring script))
                            :output *standard-output* :error-output *error-output*))))))
