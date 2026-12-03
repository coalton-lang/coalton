(defpackage #:coalton-impl/codegen/optimizer
  (:use
   #:cl
   #:coalton-impl/codegen/pattern
   #:coalton-impl/codegen/ast)
  (:import-from
   #:coalton-impl/algorithm
   #:immutable-map-data
   #:do-immutable-map)
  (:import-from
   #:coalton-impl/codegen/typecheck-node
   #:typecheck-node)
  (:import-from
   #:coalton-impl/codegen/resolve-instance
   #:pred-type
   #:resolve-static-dict)
  (:import-from
   #:coalton-impl/codegen/hoister
   #:hoister
   #:hoist-definition
   #:make-hoister
   #:pop-hoist-point
   #:push-hoist-point
   #:pop-final-hoist-point)
  (:import-from
   #:coalton-impl/codegen/monomorphize
   #:monomorphize
   #:make-candidate-manager)
  (:import-from
   #:coalton-impl/codegen/intrinsic-applications
   #:transform-intrinsic-applications)
  (:import-from
   #:coalton-impl/codegen/traverse
   #:action
   #:*traverse*
   #:traverse
   #:traverse-with-binding-list)
  (:import-from
   #:coalton-impl/codegen/transformations
   #:node-free-p
   #:rename-type-variables)
  (:import-from
   #:coalton-impl/codegen/ast-substitutions
   #:apply-ast-substitution
   #:make-ast-substitution)
  (:import-from
   #:coalton-impl/codegen/constant-propagation
   #:propagate-constants)
  (:import-from
   #:coalton-impl/codegen/inliner
   #:*inline-exclusions*
   #:inline-code-from-application
   #:small-default-p
   #:inline-applications)
  (:import-from
   #:coalton-impl/codegen/keyword-calls
   #:*lower-polymorphic-keywords*
   #:prepare-keyword-bindings
   #:prepare-local-keyword-bindings
   #:lift-keyword-closure
   #:keyword-forwarding-abstraction
   #:lower-keyword-calls)
  (:import-from
   #:coalton-impl/codegen/lawnmower
   #:lawnmow)
  (:import-from
   #:coalton-impl/codegen/scalar-replacement
   #:scalar-replace)
  (:import-from
   #:coalton-impl/codegen/calling-convention
   #:best-function-entrypoint
   #:compute-function-entrypoints
   #:refine-scc-function-entrypoints
   #:rewrite-callsite-entrypoints
   #:synthesize-worker-abstraction)
  (:import-from
   #:coalton-impl/codegen/specializer
   #:apply-specializations)
  (:local-nicknames
   (#:settings #:coalton-impl/settings)
   (#:util #:coalton-impl/util)
   (#:parser #:coalton-impl/parser)
   (#:tc #:coalton-impl/typechecker))
  (:export
   #:direct-application
   #:make-function-table
   #:optimize-bindings
   #:optimize-expression-node
   #:optimize-node))

(in-package #:coalton-impl/codegen/optimizer)

(defun update-function-env (bindings inline-p-table env &optional calling-convention-table)
  (declare (type binding-list bindings)
           (type tc:environment env)
           (type (or null hash-table) calling-convention-table)
           (values tc:environment &optional))
  (multiple-value-bind (toplevel-functions toplevel-values)
      (loop :for (name . node) :in bindings
            :if (and (node-abstraction-p node)
                     (not (util:dynamic-variable-name-p name)))
              :collect (list name
                             (length (node-abstraction-vars node))
                             node)
                :into functions
            :else
              :collect name :into variables
            :finally (return (values functions variables)))
    (loop :for (name arity node) :in toplevel-functions
          :for requested-conv := (and calling-convention-table
                                      (gethash name calling-convention-table))
          :do
             (multiple-value-bind (primary-convention entrypoints)
                 (compute-function-entrypoints name node env requested-conv)
               (setf env
                     (tc:set-function
                      env
                      name
                      (tc:make-function-env-entry
                       :name name
                       :arity arity
                       :inline-p (and (gethash name inline-p-table) t)
                       :keyword-template
                       (or (alexandria:when-let ((old (tc:lookup-function env name :no-error t)))
                             (tc:function-env-entry-keyword-template old))
                           ;; Simplification, dictionary hoisting or pointfree
                           ;; expansion can expose a forwarding closure.
                           (and (settings:coalton-release-p) (not (eq requested-conv :lisp))
                                (node-abstraction-keyword-params node)
                                node))
                       :primary-convention primary-convention
                       :entrypoints entrypoints)))))
    (dolist (name toplevel-values)
      (when (tc:lookup-function env name :no-error t)
        (setf env (tc:unset-function env name)))))
  env)

(defun make-function-table (env)
  "Create a function table from ENV. A \"function table\" is a hash table
mapping known function names to their arity."
  (declare (type tc:environment env)
           (values hash-table &optional))
  (let ((table (make-hash-table))
        (fun-env (tc:environment-function-environment env)))
    (do-immutable-map (name entry fun-env)
      (setf (gethash name table) (tc:function-env-entry-arity entry)))
    table))

(defun update-binding-env (bindings inline-p-table env &optional calling-convention-table)
  (declare (type binding-list bindings)
           (type hash-table inline-p-table)
           (type tc:environment env)
           (type (or null hash-table) calling-convention-table)
           (values tc:environment &optional))
  (loop :for (name . node) :in bindings
        :do (setf env (tc:set-code env name node)))
  (update-function-env bindings inline-p-table env calling-convention-table))

(defun finalize-keyword-calls (node env)
  "Commit still-polymorphic calls only after normal optimization has exposed
their available type and dictionary information."
  (let ((*lower-polymorphic-keywords* t))
    (multiple-value-bind (lowered changed) (lower-keyword-calls node env)
      (if changed (values (optimize-node lowered env) t) (values node nil)))))

(defun optimize-expression-node (node env)
  "Optimize a standalone Coalton expression NODE, including direct-application,
calling-convention entrypoint selection, and scalar replacement."
  (declare (type node node)
           (type tc:environment env)
           (values node &optional))
  (let* ((node (if (settings:coalton-release-p) (prepare-local-keyword-bindings node) node))
         (node (optimize-node node env))
         (node (if (settings:coalton-release-p) (finalize-keyword-calls node env) node))
         (node (direct-application node (make-function-table env)))
         (node (lawnmow-to-fixpoint
                (rewrite-callsite-entrypoints
                 node
                 env
                 :print-rewrites settings:*print-calling-convention-occurrences*)
                env))
         (node (if (settings:coalton-release-p)
                   (lawnmow-to-fixpoint (scalar-replace node env) env)
                   node)))
    (typecheck-node node env)
    node))

(defun optimize-bindings (bindings monomorphize-table inline-p-table package env
                          &optional calling-convention-table offsets)
  (declare (type binding-list bindings)
           (type hash-table monomorphize-table)
           (type hash-table inline-p-table)
           (type package package)
           (type tc:environment env)
           (type (or null hash-table) calling-convention-table)
           (values binding-list tc:environment))

  (when (settings:coalton-release-p)
    (multiple-value-setq (bindings env)
      (prepare-keyword-bindings bindings env inline-p-table monomorphize-table
                                calling-convention-table offsets)))

  (let* ((scc-table (make-hash-table))
         (bindings
          ;; Optimize each dependency SCC once, publishing completed SCCs into
          ;; the environment before optimizing later SCCs. This enables
          ;; same-translation-unit inlining and specialization without exposing
          ;; mutually recursive groups to each other during optimization.
          (loop :with initial-bindings := bindings
                :for scc :in (node-binding-sccs initial-bindings)
                :for scc-bindings := (loop :for binding :in initial-bindings
                                          :when (member (car binding) scc)
                                            :collect binding)
                :for optimized-scc := (optimize-bindings-initial scc-bindings package env offsets
                                                                 calling-convention-table inline-p-table monomorphize-table)
                :for members := (mapcar #'car optimized-scc)
                :do (dolist (name members) (setf (gethash name scc-table) members))
                    (setf env (update-binding-env optimized-scc inline-p-table env calling-convention-table))
                :append optimized-scc)))

    (let* ((resolve-table (when (plusp (hash-table-count monomorphize-table))
                            (alexandria:alist-hash-table bindings)))
           (reusable-code (make-hash-table))

           (bindings
             (loop :with function-table := (make-function-table env)
                   :for (name . node) :in bindings
                   :collect (cons name (pointfree node function-table env)))))

      (loop :for (nil . node) :in bindings :do (typecheck-node node env))
      (setf env (update-binding-env bindings inline-p-table env calling-convention-table))

      ;; Run the monomorphizer
      (let ((hoister (make-hoister)))
        (labels ((optimize-candidate (node env origin)
                   (let ((*inline-exclusions* (or (gethash origin scc-table) (list origin))))
                     (optimize-node node env)))
                 (finalize (name node origin)
                   (let ((*inline-exclusions* (or (gethash origin scc-table) (list origin))))
                     (multiple-value-bind (lowered changed) (finalize-keyword-calls node env)
                       (cond
                         (changed
                          ;; A later clone may learn more than this clone did.
                          ;; Retain a callable body, never its pre-eta initializer.
                          (when (and (node-abstraction-p node) (node-abstraction-p lowered))
                            (unless (gethash name reusable-code)
                              (setf (gethash name reusable-code) node)))
                          (static-dict-lift lowered name hoister package env))
                         (t node))))))
          (when resolve-table
            (setf bindings
                  (loop :with manager := (make-candidate-manager)
                        :for (name . node) :in bindings
                        :if (gethash name monomorphize-table)
                          :append (let ((*inline-exclusions* (gethash name scc-table)))
                                    (optimize-bindings-initial
                                     (monomorphize name manager package resolve-table inline-p-table
                                                   #'optimize-candidate env (when (settings:coalton-release-p) #'finalize))
                                     package env))
                        :else :collect (cons name node))))
          (when (settings:coalton-release-p)
            (setf bindings (loop :for (name . node) :in bindings
                                 :collect (cons name (finalize name node name)))))
          (setf bindings (append bindings (pop-final-hoist-point hoister)))))
      (setf env (update-binding-env bindings inline-p-table env calling-convention-table))

      (let ((function-table (make-function-table env)))

        (setf bindings
              (loop :for (name . node) :in bindings
                    :collect (cons name (direct-application node function-table))))

        (setf bindings
              (loop :for (name . node) :in bindings
                    :collect (cons name (lawnmow-to-fixpoint node env))))

        ;; Refine calling-convention entrypoints now that direct applications
        ;; are exposed, ensuring no worker unpacks an input parameter that
        ;; would need to be re-boxed inside the worker body.
        (setf env (refine-scc-function-entrypoints bindings inline-p-table env calling-convention-table reusable-code))

        ;; Select specialized calling-convention entrypoints at direct call sites
        (setf bindings
              (loop :for (name . node) :in bindings
                    :collect (cons name
                                   (lawnmow-to-fixpoint
                                    (rewrite-callsite-entrypoints
                                     node
                                     env
                                     :print-rewrites settings:*print-calling-convention-occurrences*)
                                    env))))

        (when (or (settings:coalton-release-p)
                  (and calling-convention-table
                       (plusp (hash-table-count calling-convention-table))))
          (setf bindings
                (loop :for (name . node) :in bindings
                      :collect (cons name
                                     (lawnmow-to-fixpoint
                                      (scalar-replace node env)
                                      env)))))

        ;; Update code db and synthesize worker entrypoints
        (loop :for (name . node) :in bindings
              :do (typecheck-node node env)
              :do (setf env (tc:set-code env name node))
              :when (node-abstraction-p node)
                :do (let* ((entry (tc:lookup-function env name :no-error t))
                           (primary-spec (and entry (best-function-entrypoint entry))))
                      (when primary-spec
                        (when settings:*print-calling-convention-occurrences*
                          (with-standard-io-syntax
                            (format t "~&;; Generating ~S entrypoint ~S :: ~A~%"
                                    (tc:entrypoint-spec-convention primary-spec)
                                    (tc:entrypoint-spec-symbol primary-spec)
                                    (tc:type-to-string
                                     (tc:entrypoint-spec-function-type primary-spec)
                                     env))))
                        (let ((worker-node
                                (lawnmow-to-fixpoint
                                 (synthesize-worker-abstraction node primary-spec env)
                                 env)))
                          (typecheck-node worker-node env)
                          (setf env
                                (tc:set-code env
                                             (tc:entrypoint-spec-symbol primary-spec)
                                             worker-node))))))

        (values bindings env)))))

(defun direct-application (node table)
  "Rewrite NODE to use DIRECT-APPLICATIONs when possible. A rewrite is
possible when the name of the operator of an application is known and
when the number of operands equals the arity of the known function
name.

The TABLE argument is a hash table mapping function names to their
arity. TABLE will be mutated with additional entries."
  (declare (type node node)
           (type hash-table table)      ; Name -> Integer
           (values node &optional))
  (labels ((rewrite-direct-application (node)
             (when (typep (node-application-rator node)
                          '(or node-local-variable node-global-variable))
               (let ((name (node-variable-value (node-application-rator node))))
                 (when (and (gethash name table)
                            (= (gethash name table)
                               (length (node-application-rands node))))
                   (return-from rewrite-direct-application
                     (make-node-direct-application
                      :type (node-type node)
                      :properties (node-properties node)
                      :rator-type (node-type (node-application-rator node))
                      :rator name
                      :rands (node-application-rands node)
                      :keyword-rands (node-application-keyword-rands node)))))))

           (add-local-funs (node)
             (loop :for (name . node) :in (node-let-bindings node)
                   :when (node-abstraction-p node) :do
                     (setf (gethash name table) (length (node-abstraction-vars node)))))

           (add-bind-fun (node)
             (when (node-abstraction-p (node-bind-expr node))
               (setf (gethash (node-bind-name node) table) (length (node-abstraction-vars (node-bind-expr node)))))
             nil))

    (traverse
     node
     (list
      (action (:after node-application) #'rewrite-direct-application)
      (action (:before node-let) #'add-local-funs)
      (action (:before node-bind) #'add-bind-fun)))))

(defun optimize-bindings-initial (bindings package env &optional offsets abi-table inline-table mono-table)
  (declare (type binding-list bindings)
           (type package package)
           (type tc:environment env)
           (values binding-list &optional))
  (let ((hoister (make-hoister)))
    (append
     (loop :for (name . node) :in bindings
           :for optimized := (static-dict-lift (optimize-node node env) name hoister package env)
           :append (multiple-value-bind (fn lifted)
                       (if (and (settings:coalton-release-p) (not (util:dynamic-variable-name-p name))
                                (not (and abi-table (eq :lisp (gethash name abi-table)))))
                           (lift-keyword-closure name optimized package abi-table inline-table mono-table)
                           optimized)
                     (when offsets
                       (dolist (binding lifted) (setf (gethash (car binding) offsets) (gethash name offsets 0))))
                     (acons name fn lifted)))
     (pop-final-hoist-point hoister))))

(declaim (type (integer 0) *maximum-optimization-passes*))
(defvar *maximum-optimization-passes* 8
  "The maximum number of times the optimizer may re-optimize.")

(defun lawnmow-to-fixpoint (node &optional env)
  (declare (type node node)
           (type (or null tc:environment) env)
           (values node &optional))
  (loop :repeat *maximum-optimization-passes*
        :do
           (multiple-value-bind (new-node changed?) (lawnmow node env)
             (setf node new-node)
             (unless changed?
               (return node)))
        :finally
           (return node)))

(defun simplify-default-call (call fn env)
  "A generic default such as (fromInt dict 10) can become a literal with the
caller's dictionary. Try only small positional expressions, inline only leaf
bodies, and commit only a small result with no remaining Coalton calls."
  (let ((body (node-abstraction-subexpr fn)))
    (cond
      ((small-default-p body) (inline-code-from-application call fn env))
      ((and (small-default-p body :allow-calls t)
            (every (lambda (n) (typep n '(or node-variable node-literal))) (node-rands call)))
       (loop :with expr := (inline-code-from-application call fn env)
             :repeat 3
             :while (small-default-p expr :allow-calls t)
             :do (setf expr (propagate-constants expr env)
                       expr (apply-specializations expr env)
                       expr (inline-applications expr env :leaves-only t)
                       expr (lawnmow expr env))
                 (when (small-default-p expr) (return expr)))))))

(defun optimize-node (node env)
  "Perform a series of optimizations on NODE in the environment
ENV. Return a new node which is optimized."
  (declare (type node node)
           (type tc:environment env)
           (values node &optional))

  (prog ((runs 0)
         (redo? nil))
   :REDO
     (incf runs)
     (setf redo? nil)
     (when (and settings:*print-optimization-passes*
                (> runs 1))
       (format t "~&;; Optimizing again, attempt #~D~%" runs))
     (setf node (transform-intrinsic-applications node))
     (setf node (propagate-constants node env))
     (setf node (apply-specializations node env))
     (setf node (resolve-static-superclass node env))
     (when (settings:coalton-release-p)
       (multiple-value-bind (new-node lowered?) (lower-keyword-calls node env)
         (setf redo? lowered?
               node new-node)))
     (multiple-value-bind (new-node inlined?) (inline-applications node env :simplify-default #'simplify-default-call)
       (setf redo? (or redo? inlined?))
       (setf node new-node))
     (multiple-value-bind (new-node lawnmowed?) (lawnmow node env)
       (setf redo? (or redo? lawnmowed?))
       (setf node new-node))

     (when (and redo? (< runs *maximum-optimization-passes*))
       (go :REDO)))
  (setf node (match-dynamic-extent-lift node env))
  ;; Return the node.
  node)

(defun node-abstraction-bound-variables (node)
  (declare (type node-abstraction node)
           (values parser:identifier-list &optional))
  (append
   (node-abstraction-vars node)
   (loop :for param :in (node-abstraction-keyword-params node)
         :append (list (keyword-param-var param)
                       (keyword-param-supplied-p-var param)))))

(defun pattern-bound-variables-escape-p (variables body)
  "Return true if VARIABLES are used in BODY outside immediate call position."
  (declare (type parser:identifier-list variables)
           (type node body)
           (values boolean &optional))
  (let ((escaped? nil))
    (labels ((tracked-variable-p (node bound-variables)
               (and (node-local-variable-p node)
                    (member (node-variable-value node) variables :test #'eq)
                    (not (member (node-variable-value node)
                                 bound-variables
                                 :test #'eq))))
             (mark-escaping-variables (node bound-variables)
               (when (intersection variables
                                   (set-difference (node-variables node)
                                                   bound-variables
                                                   :test #'eq)
                                   :test #'eq)
                 (setf escaped? t)))
             (traverse-keyword-rands (keyword-rands bound-variables)
               (loop :for rand :in keyword-rands
                     :do
                        (funcall *traverse*
                                 (node-application-keyword-arg-value rand)
                                 bound-variables)
                        (alexandria:when-let ((supplied-p (node-application-keyword-arg-supplied-p rand)))
                          (funcall *traverse* supplied-p bound-variables)))))
      (unless (null variables)
        (traverse-with-binding-list
         body
         (list
          (action (:after node-local-variable node bound-variables)
            (when (tracked-variable-p node bound-variables)
              (setf escaped? t))
            (values))
          (action (:after node-lisp node bound-variables)
            (loop :for (_ . name) :in (node-lisp-vars node)
                  :when (and (member name variables :test #'eq)
                             (not (member name bound-variables :test #'eq)))
                    :do (setf escaped? t))
            (values))
          (action (:traverse node-application node bound-variables)
            (unless (tracked-variable-p (node-application-rator node)
                                        bound-variables)
              (funcall *traverse*
                       (node-application-rator node)
                       bound-variables))
            (loop :for rand :in (node-application-rands node)
                  :do (funcall *traverse* rand bound-variables))
            (traverse-keyword-rands (node-application-keyword-rands node)
                                    bound-variables)
            node)
          (action (:traverse node-abstraction node bound-variables)
            ;; A reference captured by a nested lambda may outlive the match
            ;; branch, so treat it as escaping.
            (mark-escaping-variables
             (node-abstraction-subexpr node)
             (append (node-abstraction-bound-variables node)
                     bound-variables))
            node)))))
    escaped?))

(defun pointfree (node table env)
  "Given a node NODE, a function table TABLE, and an environment ENV,
when applicable, produce a new node which is not point-free. Roughly
speaking, the following kinds of transformations happen:

    (+ 1) ==> (fn (x) (+ 1 x))
    +     ==> (fn (x y) (+ x y))
 "
  (declare (type node node)
           (type hash-table table)
           (type tc:environment env)
           (values node &optional))

  (let (function args num-params)
    (cond
      ;; Node must be a variable of type function
      ((typep node '(or node-local-variable node-global-variable))
       (unless (tc:function-type-p (node-type node))
         (return-from pointfree node))
       (setf function node)
       (setf num-params (length (tc:function-type-arguments (node-type node)))))

      ;; Or an application on a function
      ((node-application-p node)
       (unless (typep (node-application-rator node)
                      '(or node-local-variable node-global-variable))
         (return-from pointfree node))

       ;; The application must be on a known function
       (unless (gethash (node-variable-value (node-application-rator node)) table)
         (return-from pointfree node))

       ;; The function must take more arguments than it is currently applied with
       (unless (> (gethash (node-variable-value (node-application-rator node)) table)
                  (length (node-application-rands node)))
         (return-from pointfree node))

       (labels ((valid-pointfree-argument (node)
                  (declare (type node node)
                           (values boolean))
                  (cond
                    ;; Valid pointfree arguments are instances dictionaries
                    ((node-global-variable-p node)
                     (and (tc:lookup-instance-by-codegen-sym env (node-variable-value node) :no-error t) t))

                    ;; And expressions that build instance dictionaries
                    ((node-application-p node)
                     (and (valid-pointfree-argument (node-application-rator node))
                          (every #'valid-pointfree-argument
                                 (node-application-rands node))
                          t))

                    (t
                     nil))))

         ;; The applications arguments must all be valid
         (unless (every #'valid-pointfree-argument
                        (node-application-rands node))
           (return-from pointfree node))

         (setf function (node-application-rator node))
         (setf args (node-application-rands node))
         (setf num-params (- (gethash (node-variable-value (node-application-rator node)) table)
                             (length (node-application-rands node))))))

      (t
       (return-from pointfree node)))

    ;; If there are no positional parameters left to synthesize, NODE is
    ;; already a first-class function value. Wrapping it in a nullary thunk is
    ;; redundant and breaks keyword-bearing nullary functions by forcing an
    ;; extra application step.
    (when (zerop num-params)
      (return-from pointfree node))

    (let* ((orig-param-names (tc:lookup-function-source-parameter-names env (node-variable-value function)))

           (param-names (loop :for i :from 0 :below num-params
                              :if orig-param-names
                                :collect (let ((param (nth (+ i (length args)) orig-param-names)))
                                           (if (parser:pattern-var-p param)
                                               (gensym (concatenate 'string
                                                                     (symbol-name (parser:pattern-var-name param))
                                                                     "-"))
                                               (gensym)))
                              :else
                                :collect (gensym)))

           (param-types (subseq (tc:function-type-arguments (node-type function)) (length args)))

           (param-nodes (loop :for name :in param-names
                              :for ty :in param-types
                              :collect (make-node-local-variable
                                        :type ty
                                        :value name)))

           (new-args (append args param-nodes)))

      (if (and (typep (node-type node) 'tc:function-ty)
               (tc:function-ty-keyword-input-types (node-type node)))
          (keyword-forwarding-abstraction (node-type node) param-names function new-args)
          (make-node-abstraction
           :type (node-type node)
           :vars param-names
           :subexpr (make-node-application
                     :type (tc:function-remove-arguments
                            (node-type function)
                            (length new-args))
                     :properties '()
                     :rator function
                     :rands new-args))))))

(defun static-dict-lift (node name hoister package env)
  (declare (type node node)
           (type symbol name)
           (type hoister hoister)
           (type package package)
           (type tc:environment env)
           (values node &optional))
  (labels ((lift-static-dict (node)
             (unless (and
                      ;; The function is a variable
                      (node-global-variable-p (node-application-rator node))

                      ;; The function constructs a typeclass dictionary
                      (tc:lookup-instance-by-codegen-sym
                       env
                       (node-variable-value (node-application-rator node))
                       :no-error t))
               (return-from lift-static-dict nil))

             ;; Don't lift a function in itself
             (when (eq name (node-variable-value (node-application-rator node)))
               (return-from lift-static-dict nil))

             (hoist-definition node package hoister))

           (handle-push-hoist-point (node)
             (push-hoist-point (node-abstraction-bound-variables node) hoister)
             nil)

           (handle-pop-hoist-point (node)
             ;; If definitions were hoisted to this lambda
             ;; then add them to the ast
             (let ((hoisted (pop-hoist-point hoister)))
               (if hoisted
                   (make-node-abstraction
                    :type (node-type node)
                    :vars (node-abstraction-vars node)
                    :keyword-params (node-abstraction-keyword-params node)
                    :subexpr (make-node-let
                              :type (node-type (node-abstraction-subexpr node))
                              :bindings hoisted
                              :subexpr (node-abstraction-subexpr node)))

                   node)))

           (wrap-with-hoisted (subexpr hoisted)
             (if hoisted
                 (make-node-let
                  :type (node-type subexpr)
                  :bindings hoisted
                  :subexpr subexpr)
                 subexpr))

           (lift-in-scope (bound-vars subexpr)
             (if (null bound-vars)
                 (funcall *traverse* subexpr)
                 (progn
                   (push-hoist-point bound-vars hoister)
                   (let ((new-subexpr (funcall *traverse* subexpr))
                         (hoisted (pop-hoist-point hoister)))
                     (wrap-with-hoisted new-subexpr hoisted)))))

           (lift-pattern-and-body (pattern body)
             (let ((pat-vars (pattern-variables pattern)))
               (if (null pat-vars)
                   (values (map-pattern pattern :test-function *traverse*)
                           (funcall *traverse* body))
                   (let ((new-pattern
                           (map-pattern
                            pattern
                            :test-function
                            (lambda (test)
                              (push-hoist-point pat-vars hoister)
                              (let ((new-test (funcall *traverse* test))
                                    (hoisted (pop-hoist-point hoister)))
                                (cond
                                  ((null hoisted) new-test)
                                  ((typep new-test 'node-abstraction)
                                   (make-node-abstraction
                                    :type (node-type new-test)
                                    :vars (node-abstraction-vars new-test)
                                    :keyword-params (node-abstraction-keyword-params new-test)
                                    :subexpr (wrap-with-hoisted (node-abstraction-subexpr new-test) hoisted)))
                                  (t (wrap-with-hoisted new-test hoisted))))))))
                     (values new-pattern
                             (lift-in-scope pat-vars body)))))))

    (traverse
     node
     (list
      (action (:after node-application) #'lift-static-dict)
      (action (:before node-abstraction) #'handle-push-hoist-point)
      (action (:after node-abstraction) #'handle-pop-hoist-point)
      (action (:traverse node-let node)
        (let ((bound-vars (mapcar #'car (node-let-bindings node))))
          (push-hoist-point bound-vars hoister)
          (let ((new-bindings
                  (loop :for (bname . bnode) :in (node-let-bindings node)
                        :collect (cons bname (funcall *traverse* bnode))))
                (new-subexpr (funcall *traverse* (node-let-subexpr node)))
                (hoisted (pop-hoist-point hoister)))
            (make-node-let
             :type (node-type node)
             :bindings new-bindings
             :subexpr (wrap-with-hoisted new-subexpr hoisted)))))
      (action (:traverse node-bind node)
        (make-node-bind
         :type (node-type node)
         :name (node-bind-name node)
         :expr (funcall *traverse* (node-bind-expr node))
         :body (lift-in-scope (list (node-bind-name node)) (node-bind-body node))))
      (action (:traverse node-values-bind node)
        (make-node-values-bind
         :type (node-type node)
         :vars (node-values-bind-vars node)
         :expr (funcall *traverse* (node-values-bind-expr node))
         :body (lift-in-scope (node-values-bind-vars node) (node-values-bind-body node))))
      (action (:traverse node-dynamic-extent node)
        (make-node-dynamic-extent
         :type (node-type node)
         :name (node-dynamic-extent-name node)
         :node (funcall *traverse* (node-dynamic-extent-node node))
         :body (lift-in-scope (list (node-dynamic-extent-name node)) (node-dynamic-extent-body node))))
      (action (:traverse node-for node)
        (let ((bound-vars (mapcar #'node-for-binding-name (node-for-bindings node)))
              (new-inits (loop :for b :in (node-for-bindings node)
                               :collect (funcall *traverse* (node-for-binding-init b)))))
          (push-hoist-point bound-vars hoister)
          (let* ((new-steps (loop :for b :in (node-for-bindings node)
                                  :collect (and (node-for-binding-step b)
                                                (funcall *traverse* (node-for-binding-step b)))))
                 (new-returns (and (node-for-returns node)
                                   (funcall *traverse* (node-for-returns node))))
                 (new-term (and (node-for-termination-expr node)
                                (funcall *traverse* (node-for-termination-expr node))))
                 (new-body (funcall *traverse* (node-for-body node)))
                 (hoisted (pop-hoist-point hoister))
                 (for-node
                   (make-node-for
                    :type (node-type node)
                    :label (node-for-label node)
                    :bindings (loop :for b :in (node-for-bindings node)
                                    :for init :in new-inits
                                    :for step :in new-steps
                                    :collect (make-node-for-binding
                                              :name (node-for-binding-name b)
                                              :type (node-for-binding-type b)
                                              :init init
                                              :step step))
                    :sequential-p (node-for-sequential-p node)
                    :returns new-returns
                    :termination-kind (node-for-termination-kind node)
                    :termination-expr new-term
                    :body (wrap-with-hoisted new-body hoisted))))
            (if (and hoisted (or new-steps new-returns new-term))
                (make-node-for
                 :type (node-type for-node)
                 :label (node-for-label for-node)
                 :bindings (loop :for b :in (node-for-bindings for-node)
                                 :collect (make-node-for-binding
                                           :name (node-for-binding-name b)
                                           :type (node-for-binding-type b)
                                           :init (node-for-binding-init b)
                                           :step (and (node-for-binding-step b)
                                                      (wrap-with-hoisted (node-for-binding-step b) hoisted))))
                 :sequential-p (node-for-sequential-p for-node)
                 :returns (and (node-for-returns for-node)
                               (wrap-with-hoisted (node-for-returns for-node) hoisted))
                 :termination-kind (node-for-termination-kind for-node)
                 :termination-expr (and (node-for-termination-expr for-node)
                                        (wrap-with-hoisted (node-for-termination-expr for-node) hoisted))
                 :body (node-for-body for-node))
                for-node))))
      (action (:traverse node-match node)
        (make-node-match
         :type (node-type node)
         :expr (funcall *traverse* (node-match-expr node))
         :branches (mapcar
                    (lambda (branch)
                      (multiple-value-bind (new-pat new-body)
                          (lift-pattern-and-body (match-branch-pattern branch)
                                                 (match-branch-body branch))
                        (make-match-branch
                         :index-equalities (match-branch-index-equalities branch)
                         :pattern new-pat
                         :body new-body)))
                    (node-match-branches node))))
      (action (:traverse node-catch node)
        (make-node-catch
         :type (node-type node)
         :in-place-p (node-catch-in-place-p node)
         :expr (funcall *traverse* (node-catch-expr node))
         :branches (mapcar
                    (lambda (branch)
                      (multiple-value-bind (new-pat new-body)
                          (lift-pattern-and-body (catch-branch-pattern branch)
                                                 (catch-branch-body branch))
                        (make-catch-branch
                         :exception-type (catch-branch-exception-type branch)
                         :pattern new-pat
                         :body new-body)))
                    (node-catch-branches node))))
      (action (:traverse node-resumable node)
        (make-node-resumable
         :type (node-type node)
         :expr (funcall *traverse* (node-resumable-expr node))
         :branches (mapcar
                    (lambda (branch)
                      (multiple-value-bind (new-pat new-body)
                          (lift-pattern-and-body (resumable-branch-pattern branch)
                                                 (resumable-branch-body branch))
                        (make-resumable-branch
                         :pattern new-pat
                         :body new-body)))
                    (node-resumable-branches node))))))))

(defun resolve-compount-superclass (node env)
  (declare (type (or node-application node-direct-application node-global-variable) node)
           (type tc:environment env))

  (when (node-global-variable-p node)
    (let ((instance (tc:lookup-instance-by-codegen-sym env (node-variable-value node) :no-error t)))
      (cond
        ((null instance)
         (return-from resolve-compount-superclass
           (resolve-compount-superclass (tc:lookup-code env (node-variable-value node)) env)))
        (t
         (return-from resolve-compount-superclass
           (tc:fresh-pred (tc:ty-class-instance-predicate instance)))))))

  (let ((rator (node-rator-name node)))
    (unless rator
      (util:coalton-bug "Expected rator to be a symbol."))

    (let* (;; Lookup the instance
           (instance (tc:lookup-instance-by-codegen-sym env rator))

           (signature (tc:fresh-preds (tc:instance-dictionary-signature instance)))
           (pred (car signature))
           (constraints (cdr signature))
           (subs nil)

           (args
             (loop :for arg :in (node-rands node)
                   :collect (resolve-compount-superclass arg env))))

      (unless (= (length constraints)
                 (length args))
        (util:coalton-bug "Expected the number of arguments (~D) to match the number of constraints (~D)."
                     (length args)
                     (length constraints)))

      ;; Match the instances constraints against the dictionary's arguments
      (loop :for arg :in args
            :for constraint :in constraints
            :do (setf subs (tc:predicate-match constraint arg subs)))

      (tc:apply-substitution subs pred))))

(defun resolve-static-superclass (node env)
  (declare (type node node)
           (type tc:environment env)
           (values node &optional))
  (labels ((get-named-superclass (class name)
             (cdr (assoc name (tc:ty-class-superclass-map class) :test #'equal)))

           (handle-static-superclass (node bound-variables)
             (declare (type util:symbol-list bound-variables))

             (unless (or (node-global-variable-p (node-field-dict node))
                         (node-application-p (node-field-dict node))
                         (node-direct-application-p (node-field-dict node)))
               (return-from handle-static-superclass))

             (unless (node-free-p (node-field-dict node) bound-variables)
               (return-from handle-static-superclass))

             (let* (;; Resolve the predicate
                    (pred (resolve-compount-superclass (node-field-dict node) env))

                    ;; Lookup the predicate's class
                    (class (tc:lookup-class env (tc:ty-predicate-class pred)))

                    ;; Find the class's superclasses
                    (superclass-dict (tc:ty-class-superclass-dict class))

                    ;; Map the accessor to a named superclass
                    (superclass-name (get-named-superclass class (node-field-name node)))

                    ;; Find the predicate of the accessed superclass
                    (superclass-pred (car (find superclass-name superclass-dict :key #'cdr)))

                    ;; Match the class's predicate against the instance
                    (subs (tc:predicate-match (tc:ty-class-predicate class) pred))

                    (superclass-pred (tc:apply-substitution subs superclass-pred)))

               ;; A superclass field carries the evidence chosen when its
               ;; enclosing dictionary was built. Overlap makes that choice
               ;; observable, so it cannot be reconstructed from its type.
               (unless (or (tc:class-has-overlap-p env (tc:ty-predicate-class pred))
                           (tc:class-has-overlap-p env (tc:ty-predicate-class superclass-pred)))
                 (resolve-static-dict superclass-pred nil env)))))

    (traverse-with-binding-list
     node
     (list
      (action (:after node-field) #'handle-static-superclass)))))

(defun match-dynamic-extent-lift (node env)
  "Transform NODE within ENV so that MATCH arguments are stack allocated
when possible."
  (declare (type node node)
           (type tc:environment env)
           (values node &optional))

  ;; CLOS classes generated in development mode cannot be stack
  ;; allocated
  (unless (settings:coalton-release-p)
    (return-from match-dynamic-extent-lift node))

  (labels ((apply-lift (node)

             ;; If the constructed value, or any field of it, escapes the
             ;; match branch scope, then it cannot be safely stack allocated.
             ;; Immediate calls of captured functions are fine; returning or
             ;; closing over them is not.
             (loop :for branch :in (node-match-branches node)
                   :for pattern := (match-branch-pattern branch)
                   :for variables := (pattern-variables pattern)
                   :when (pattern-bound-variables-escape-p
                          variables
                          (match-branch-body branch))
                     :do (return-from apply-lift nil))

             (let ((expr (node-match-expr node)))
               (unless (or (node-direct-application-p expr)
                           (node-application-p expr))
                 (return-from apply-lift nil))

               (let ((expr-name (node-rator-name expr)))
                 (unless expr-name
                   (return-from apply-lift nil))

                 (let ((expr-ctor (tc:lookup-constructor env expr-name :no-error t)))
                   (unless expr-ctor
                     (return-from apply-lift nil))


                   (let ((ty (tc:lookup-type env (tc:constructor-entry-constructs expr-ctor))))
                     (when (tc:type-entry-newtype ty)
                       (return-from apply-lift nil))

                     (let ((name (gensym)))
                       (make-node-dynamic-extent
                        :type (node-type node)
                        :name name
                        :node (node-match-expr node)
                        :body (make-node-match
                               :type (node-type node)
                               :expr (make-node-local-variable :type (node-type (node-match-expr node)) :value name)
                               :branches (node-match-branches node))))))))))

    (traverse
     node
     (list
      (action (:after node-match) #'apply-lift)))))
