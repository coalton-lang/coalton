(defpackage #:coalton-impl/codegen/inliner
  (:use #:cl)
  (:local-nicknames
   (#:a #:alexandria)
   (#:ast #:coalton-impl/codegen/ast)
   (#:traverse #:coalton-impl/codegen/traverse)
   (#:transformations #:coalton-impl/codegen/transformations)
   (#:substitutions #:coalton-impl/codegen/ast-substitutions)
   (#:pattern #:coalton-impl/codegen/pattern)
   (#:settings #:coalton-impl/settings)
   (#:parser #:coalton-impl/parser)
   (#:tc #:coalton-impl/typechecker)
   (#:util #:coalton-impl/util))
  (:export
   #:*inliner-max-depth*                ; VARIABLE
   #:*inliner-max-unroll*               ; VARIABLE
   #:inline-code-from-application       ; FUNCTION
   #:inline-applications                ; FUNCTION
   #:small-default-p                    ; FUNCTION
   #:*inline-exclusions*
   #:function-declared-inline-p         ; FUNCTION
   ))

(in-package #:coalton-impl/codegen/inliner)

;;; Public Settings for Optimization

(defparameter *inliner-max-unroll* 3
  "Limit depth to unroll recursive functions to.")
(defparameter *inliner-max-depth*  16
  "Limit total inliner stack depth.")

;;; Private Settings for Debugging

(defvar *print-extra-debugging-info* nil
  "Print additional information to help debug the inliner.")
(defvar *inline-methods-p* t
  "Allow inlining of methods.")
(defvar *inline-globals-p* t
  "Allow inlining of known global functions.")
(defvar *inline-lambdas-p* t
  "Allow inlining of lambdas.")

(defvar *inline-exclusions* nil
  "Bindings in the SCC currently being optimized; do not inline it into itself.")

(defvar *simplify-default* nil
  "Optional hook for calls to keyword default helpers. It takes the call node,
the callee's abstraction, and the compiler environment. It returns a replacement
node, or NIL to keep the original call.")

(defvar *inline-leaves-only* nil
  "When true, inline only function bodies that are small and contain no Coalton
calls or nested lambdas. Default simplification uses this restriction to avoid
copying entire call chains into the caller.")

;;; Dynamic Variable

(declaim (type list *functions-inlined*))
(defvar *functions-inlined* nil
  "Any functions or methods that are inlined have their names pushed to this.
Then it is returned from `inline-applications' to tell the optimizer if it needs
to rerun optimizations.")

(defun debug! (fmt &rest args)
  "Convenience function to print debug info."
  (when *print-extra-debugging-info*
    (fresh-line)
    (apply #'format t fmt args)))

(defun print-inline-success! (fmt &rest args)
  "Convenience function to print when there's an inlining success,
controlled by `settings:*print-inlining-occurences*' is enabled."
  (when (or settings:*print-inlining-occurrences*
            *print-extra-debugging-info*)
    (fresh-line)
    (apply #'format t fmt args)))

;;; Utilities

(defun unrolling-forbidden-p (application stack)
  "Determine if the inliner has fully unrolled a recursive call."
  (declare (type (or ast:node-application ast:node-direct-application) application)
           (type list stack)
           (values boolean &optional))

  (a:if-let ((name (ast:node-rator-name application)))
    (<= *inliner-max-unroll* (count name stack))
    nil))

(defun stack-reached-max-depth-p (stack)
  "Determine if the inliner is at its maximum depth, by default this is 16."
  (declare (type list stack)
           (values boolean &optional))

  (<= *inliner-max-depth* (length stack)))

(defun lookup-global-application-body (application env)
  "Try to lookup the code of a globally known function, returns null or abstraction."
  (declare (type (or ast:node-application ast:node-direct-application) application)
           (values (or null ast:node-abstraction) &optional))

  (a:if-let ((name (ast:node-rator-name application)))
    (let ((abstraction (tc:lookup-reusable-code env name :no-error t)))
      (if (ast:node-abstraction-p abstraction) abstraction nil))
    nil))

(defun lookup-anonymous-application-body (application)
  "Try to lookup the code of an anonymous application, returns null or abstraction."
  (declare (type ast:node-application application)
           (values (or null ast:node-abstraction) &optional))

  (let ((abstraction (ast:node-application-rator application)))
    (if (ast:node-abstraction-p abstraction) abstraction nil)))

(defun function-declared-inline-p (name env)
  "Check if a function is declared inlinable at its definition."
  (declare (type symbol name)
           (type tc:environment env)
           (values boolean &optional))

  (a:if-let ((entry (and (not (util:dynamic-variable-name-p name))
                         (tc:lookup-function env name :no-error t))))
    (tc:function-env-entry-inline-p entry)
    nil))

(defun application-saturates-abstraction-p (application abstraction)
  "Check if an an application node constitutes a fully applied abstraction."
  (declare (type (or ast:node-application ast:node-direct-application) application)
           (type ast:node-abstraction abstraction)
           (values boolean &optional))

  (and (null (ast:node-abstraction-keyword-params abstraction))
       (null (etypecase application
               (ast:node-application
                (ast:node-application-keyword-rands application))
               (ast:node-direct-application
                (ast:node-direct-application-keyword-rands application))))
       (= (length (ast:node-abstraction-vars abstraction))
          (length (ast:node-rands application)))))

(defun call-marked-for-inline-p (application)
  "Check if the the application ought to be inlined at the callsite."
  (declare (type (or ast:node-application ast:node-direct-application) application)
           (values t &optional))

  (getf (ast:node-properties application) ':inline))

(defun call-marked-for-noinline-p (application)
  "Check if the the application ought to be prevented from being inlined at the callsite."
  (declare (type (or ast:node-application ast:node-direct-application) application)
           (values t &optional))

  (getf (ast:node-properties application) ':noinline))

(defconstant +keyword-default-inline-budget+ 24
  "Maximum combined count of AST nodes and embedded Lisp cons cells for a
keyword default to be considered small enough to inline.")

(defun small-default-p (expr &key allow-calls)
  "Bound duplicated code, including after a later pass resolves more calls.
A call-free default cannot in turn expand another keyword template."
  (let ((budget +keyword-default-inline-budget+))
    (labels ((spend ()
               (when (minusp (decf budget)) (return-from small-default-p nil)))
             (count-form (form)
               (when (consp form)
                 (spend)
                 (count-form (car form))
                 (count-form (cdr form)))))
      (traverse:traverse
       expr
       (list (traverse:action (:before ast:node n)
               (spend)
               (typecase n
                 (ast:node-abstraction (return-from small-default-p nil))
                 ((or ast:node-application ast:node-direct-application)
                  (unless (and allow-calls (null (getf (ast:node-properties n) :inline-default))
                               (not (ast:keyword-invocation-p n)))
                    (return-from small-default-p nil)))
                 (ast:node-lisp
                  (unless (getf (ast:node-lisp-options n) ':clonable)
                    (return-from small-default-p nil))
                  (count-form (ast:node-lisp-form n))))
               (values))))
      t)))

;;; Inlining

(defun pattern-contains-gadt-constructor-p (pat env)
  "Return T when PAT contains a GADT constructor."
  (declare (type pattern:pattern pat)
           (type tc:environment env)
           (values boolean))
  (etypecase pat
    ((or pattern:pattern-var
         pattern:pattern-wildcard
         pattern:pattern-literal)
     nil)

    (pattern:pattern-binding
     (pattern-contains-gadt-constructor-p
      (pattern:pattern-binding-pattern pat)
      env))

    (pattern:pattern-constructor
     (let ((ctor (tc:lookup-constructor env
                                        (pattern:pattern-constructor-name pat)
                                        :no-error t)))
       (or (and ctor
                (tc:constructor-entry-gadt-p ctor))
           (some (lambda (subpat)
                   (pattern-contains-gadt-constructor-p subpat env))
                 (pattern:pattern-constructor-patterns pat)))))))

(defun match-needs-gadt-pruning-p (node env)
  "Returns T when NODE is a match containing a GADT constructor pattern
that needs pruning.

Inlining can make a previously valid GADT branch impossible by specializing
the scrutinee."
  (declare (type ast:node-match node)
           (type tc:environment env)
           (values boolean))
  (some (lambda (branch)
          (pattern-contains-gadt-constructor-p
           (ast:match-branch-pattern branch)
           env))
        (ast:node-match-branches node)))

(defun pattern-compatible-with-type-p (pat expr-type env)
  "Return T if PAT can match an expression of EXPR-TYPE.

This is a codegen-AST check. It is used after inlining has
specialized a previously-valid GADT match."
  (declare (type pattern:pattern pat)
           (type tc:ty expr-type)
           (type tc:environment env)
           (values boolean))

  (etypecase pat
    ;; Variables, wildcards, and literals do not refine constructor shape.
    ;; They are compatible exactly when their pattern type can be unified
    ;; with the specialized scrutinee type.
    ((or pattern:pattern-var
         pattern:pattern-wildcard
         pattern:pattern-literal)
     (nth-value 1
                (tc:try-unify nil
                                 (pattern:pattern-type pat)
                                 expr-type)))

    ;; A binding pattern has its own outer pattern type, plus an inner
    ;; pattern being bound. Both must remain compatible with the narrowed
    ;; expression type.
    (pattern:pattern-binding
     (and
      (nth-value 1
                 (tc:try-unify nil
                                  (pattern:pattern-type pat)
                                  expr-type))
      (pattern-compatible-with-type-p
       (pattern:pattern-binding-pattern pat)
       expr-type
       env)))

    ;; A constructor pattern is compatible only if the constructor's result
    ;; type can unify with the narrowed scrutinee type. If it can, apply that
    ;; substitution to the constructor argument types and recursively check
    ;; each subpattern against its corresponding constructor argument.
    (pattern:pattern-constructor
     (let* ((ctor-name
              (pattern:pattern-constructor-name pat))
            (ctor-type
              (tc:qualified-ty-type
               (tc:fresh-inst
                (tc:lookup-value-type env ctor-name )))))
       (multiple-value-bind (subs unifies-p)
           (tc:try-unify nil
                            (tc:function-return-type ctor-type)
                            expr-type)
         (and unifies-p
              (let* ((ctor-type
                       (tc:apply-substitution subs ctor-type))
                     (arg-types
                       (tc:function-type-arguments ctor-type))
                     (subpatterns
                       (pattern:pattern-constructor-patterns pat)))
                (and (= (length arg-types)
                        (length subpatterns))
                     (loop :for subpat :in subpatterns
                           :for arg-type :in arg-types
                           :always
                           (pattern-compatible-with-type-p
                            subpat
                            arg-type
                            env))))))))))

(defun prune-impossible-match-branches (node env)
  "Remove GADT match branches whose pattern cannot unify with the scrutinee type.

This should only be used on copied/specialized code, such as after inlining.
The source typechecker is still responsible for rejecting impossible branches
in written code."
  (declare (type ast:node node)
           (type tc:environment env)
           (values ast:node))
  (traverse:traverse
   node
   (list
    (traverse:action (:after ast:node-match node)
      (if (not (match-needs-gadt-pruning-p node env))
          node
          (let* ((expr-type (ast:node-type (ast:node-match-expr node)))
                 (branches (remove-if-not (lambda (branch)
                                            (pattern-compatible-with-type-p
                                             (ast:match-branch-pattern branch)
                                             expr-type
                                             env))
                                          (ast:node-match-branches node))))

            ;; If something has gone very wrong, do not turn the match
            ;; into an empty match and mask the real compiler error.
            (if branches
                (ast:make-node-match
                 :type (ast:node-type node)
                 :expr (ast:node-match-expr node)
                 :branches branches)
                node)))))))

(defun inline-code-from-application (application abstraction env &key forwarded-variables)
  "Bind call arguments sequentially before evaluating the inlined function body."
  (declare (type (or ast:node-application ast:node-direct-application) application)
           (type ast:node-abstraction abstraction)
           (type tc:environment env)
           (values ast:node &optional))

  (let* ((fresh-abstraction
           (transformations:rename-type-variables abstraction))
         (bindings nil)
         (substitutions nil)
         (new-substitutions nil)
         (expected-arg-types
           (tc:function-type-arguments (ast:node-type fresh-abstraction))))
    (loop :for var :in (ast:node-abstraction-vars fresh-abstraction)
          :for val :in (ast:node-rands application)
          :for expected-type :in expected-arg-types
          :for new-var := (gensym (symbol-name var))
          :do
             (let* ((expected-type (tc:apply-substitution new-substitutions expected-type))
                    (actual-type (tc:apply-substitution new-substitutions (ast:node-type val)))
                    (binding-type actual-type))
               ;; Higher-order keyword-bearing function values use a subset-compatible
               ;; interface in the typechecker. Preserve that rule while inlining so
               ;; inlining does not make valid calls ill-typed.
               (cond
                 ((typep expected-type 'tc:forall-ty)
                  (setf binding-type expected-type))
                 ((and (typep expected-type 'tc:function-ty)
                       (typep actual-type 'tc:function-ty))
                  (multiple-value-bind (subs visible-expected-type)
                      (coalton-impl/typechecker/define::coerce-function-value-type
                       actual-type
                       expected-type
                       new-substitutions)
                    (setf new-substitutions subs
                          binding-type visible-expected-type)))
                 (t
                  (setf new-substitutions
                        (tc:unify new-substitutions expected-type actual-type))
                  (setf binding-type
                        (tc:apply-substitution new-substitutions expected-type))))
               ;; An optional raw CL argument is not necessarily a value of
               ;; its declared type until its supplied-p test succeeds. Alias
               ;; these immutable forwarding slots; never eagerly load them.
               (cond
                 ((member var forwarded-variables)
                  (assert (ast:node-local-variable-p val))
                  (setf new-var (ast:node-variable-value val)))
                 (t
                  (push (cons new-var (tc:apply-substitution new-substitutions val))
                        bindings)))
               (push (substitutions:make-ast-substitution
                      :from var
                      :to (ast:make-node-local-variable
                           :type binding-type
                           :value new-var))
                     substitutions)))
    (setf bindings (nreverse bindings)
          substitutions (nreverse substitutions))
    (let ((return-type (tc:apply-substitution
                        new-substitutions
                        (tc:function-return-type
                         (ast:node-type fresh-abstraction))))
          (app-type (tc:apply-substitution
                     new-substitutions
                     (ast:node-type application))))
      (unless (or (typep return-type 'tc:forall-ty)
                  (typep app-type 'tc:forall-ty))
        (setf new-substitutions
              (tc:unify new-substitutions return-type app-type))))
    (let* ((new-subexpr
             (substitutions:apply-ast-substitution
              substitutions
              (ast:node-abstraction-subexpr fresh-abstraction)
              t)))
      ;; Call operands have an evaluation order; a recursive LET group does not.
      (loop :with body := (prune-impossible-match-branches
                           (tc:apply-substitution new-substitutions new-subexpr)
                           env)
            :for (name . expr) :in (reverse bindings)
            :do (setf body (ast:make-node-bind
                           :type (ast:node-type application)
                           :name name
                           :expr (tc:apply-substitution new-substitutions expr)
                           :body body))
            :finally (return body)))))

(defun try-inline-application (application env stack noinline-functions)
  "Try to inline an application node, checking internal traversal stack
and user-supplied inline declarations to determine if it is appropriate."
  (declare (type (or ast:node-application ast:node-direct-application) application)
           (type tc:environment env)
           (type list stack)
           (type parser:identifier-list noinline-functions)
           (values ast:node &optional))

  (let ((name (ast:node-rator-name application)))
    (cond
      ((or (and (ast:node-application-p application)
                (ast:node-application-keyword-rands application))
           (and (ast:node-direct-application-p application)
                (ast:node-direct-application-keyword-rands application)))
       application)
      ((find name noinline-functions)
       (debug! ";; Locally noinline reached ~a" name)
       application)

      ((unrolling-forbidden-p application stack)
       (debug! ";; Fully unrolled ~a" name)
       (ast:make-node-locally
        :type (ast:node-type application)
        :noinline-functions (list name)
        :subexpr application))

      ((stack-reached-max-depth-p stack)
       (debug! ";; Max depth reached ~a" name)
       application)

      ((and *simplify-default* (getf (ast:node-properties application) :inline-default))
       (let* ((fn (or (lookup-global-application-body application env)
                      (and (ast:node-application-p application) (lookup-anonymous-application-body application))))
              (result (and fn (application-saturates-abstraction-p application fn)
                           (not (call-marked-for-noinline-p application))
                           (funcall *simplify-default* application fn env))))
         (cond
           (result (push name *functions-inlined*) result)
           (t application))))

      ;; Case #1: (f e1 ... en) where f is global, known, and arity n.
      ((let ((abstraction (lookup-global-application-body application env)))
         (and *inline-globals-p*
              abstraction
              (not (call-marked-for-noinline-p application))
              (application-saturates-abstraction-p application abstraction)
              (or (not *inline-leaves-only*) (small-default-p (ast:node-abstraction-subexpr abstraction)))
              (or (call-marked-for-inline-p application)
                  (and (getf (ast:node-properties application) :inline-default)
                       (small-default-p (ast:node-abstraction-subexpr abstraction)))
                  (function-declared-inline-p name env))))
       (print-inline-success! ";; Inlining global function ~a" name)
       (push name *functions-inlined*)
       (inline-applications*
        (inline-code-from-application
         application
         (lookup-global-application-body application env)
         env)
        env
        stack
        noinline-functions))

      ;; Case #2: ((fn (x1 ... xn) ...) e1 ... en)
      ((and *inline-lambdas-p*
            (ast:node-application-p application)
            (let ((abstraction (lookup-anonymous-application-body application)))
              (and abstraction
                   (not (call-marked-for-noinline-p application))
                   (application-saturates-abstraction-p application abstraction)
                   (or (not *inline-leaves-only*) (small-default-p (ast:node-abstraction-subexpr abstraction)))
                   (or (call-marked-for-inline-p application)
                       (and (getf (ast:node-properties application) :inline-default)
                            (small-default-p (ast:node-abstraction-subexpr abstraction)))))))
       (print-inline-success! ";; Inlining anonymous function")
       (push name *functions-inlined*)
       (inline-applications*
        (inline-code-from-application
         application
         (lookup-anonymous-application-body application)
         env)
        env
        stack
        noinline-functions))

      (t
       (cond
         ((null name)
          (debug! ";; Failed to inline anonymous application"))
         (t
          (debug! ";; Failed to inline ~A" name)))
       application))))

(defun extract-dict (rands &optional env)
  (declare (type ast:node-list rands)
           (values (or null parser:identifier) ast:node-list &optional))
  (labels ((unwrap (dict-node tail-rands)
             (cond
               ((ast:node-global-variable-p dict-node)
                (values (ast:node-variable-value dict-node)
                        tail-rands))

               ((and env (ast:node-local-variable-p dict-node))
                (let ((code (tc:lookup-code env (ast:node-variable-value dict-node) :no-error t)))
                  (when (and code (not (eq code dict-node)))
                    (unwrap code tail-rands))))

               ((and (ast:node-application-p dict-node)
                     (ast:node-global-variable-p (ast:node-application-rator dict-node)))
                (values (ast:node-variable-value (ast:node-application-rator dict-node))
                        (append (ast:node-application-rands dict-node) tail-rands)))

               ((ast:node-direct-application-p dict-node)
                (values (ast:node-direct-application-rator dict-node)
                        (append (ast:node-direct-application-rands dict-node) tail-rands)))

               (t
                (values nil nil)))))
    (unwrap (first rands) (rest rands))))

(defun inline-nullary-method-target (method-name result-type properties env direct-p)
  (declare (type symbol method-name)
           (type tc:ty result-type)
           (type list properties)
           (type tc:environment env)
           (type boolean direct-p)
           (values ast:node &optional))
  (labels ((make-nullary-call (rator)
             (if (and direct-p
                      (ast:node-global-variable-p rator))
                 (ast:make-node-direct-application
                  :type result-type
                  :properties properties
                  :rator-type (ast:node-type rator)
                  :rator (ast:node-variable-value rator)
                  :rands nil)
                 (ast:make-node-application
                  :type result-type
                  :properties properties
                  :rator rator
                  :rands nil))))
  (let ((code (tc:lookup-code env method-name :no-error t)))
    (cond
      ;; After dictionary application, the source expression may still denote a
      ;; first-class function value. In that case we want the resolved method
      ;; binding itself, not a call to it.
      ((tc:function-type-p result-type)
       (ast:make-node-global-variable
        :type result-type
        :value method-name))

      ;; Class constants and other value methods are stored in dictionaries as
      ;; plain values, not as nullary function entries.
      ((and code (not (ast:node-abstraction-p code)))
       (if (tc:function-type-p (ast:node-type code))
           (make-nullary-call
            (ast:make-node-global-variable :type (ast:node-type code) :value method-name))
           (ast:make-node-global-variable :type result-type :value method-name)))

      (t
       (make-nullary-call
        (ast:make-node-global-variable
         :type (tc:make-function-type* nil result-type)
         :value method-name)))))))

(defun keyword-method-application (node method-name inner-rands)
  (let ((type (ast:node-rator-type node)))
    (when (and (settings:coalton-release-p) (ast:keyword-invocation-p node))
      (ast:make-node-application
       :type (ast:node-type node) :properties (ast:node-properties node)
       :rator (ast:make-node-global-variable
               :type (tc:make-function-ty
                      :positional-input-types (mapcar #'ast:node-type inner-rands)
                      :keyword-input-types (tc:function-ty-keyword-input-types type)
                      :output-types (tc:function-ty-output-types type))
               :value method-name)
       :rands inner-rands :keyword-rands (ast:node-keyword-rands node)))))

(defun inline-method (node env)
  (declare (type ast:node-application node)
           (type tc:environment env)
           (values ast:node &optional))

  (unless *inline-methods-p*
    (return-from inline-method
      node))

  (when (and (ast:node-application-keyword-rands node) (not (settings:coalton-release-p)))
    (return-from inline-method node))

  (let ((rator (ast:node-application-rator node))
        (rands (ast:node-application-rands node)))
    (multiple-value-bind (dict inner-rands) (extract-dict rands env)
      (if (or (null dict) (not (ast:node-global-variable-p rator)))
          node
          (let* ((method-name (tc:lookup-method-inline env (ast:node-variable-value rator) dict :no-error t))
                 (keyword-call (and method-name (keyword-method-application node method-name inner-rands))))
            (cond
              ((null method-name)
               node)

              (keyword-call
               (push method-name *functions-inlined*)
               keyword-call)

              ((null inner-rands)
               (print-inline-success! ";; Inlining method to nullary application ~a" method-name)
               (push method-name *functions-inlined*)
               (inline-nullary-method-target
                method-name
                (ast:node-type node)
                (ast:node-properties node)
                env
                nil))

              (t
               (print-inline-success! ";; Inlining method to application ~a" method-name)
               (push method-name *functions-inlined*)
               (ast:make-node-application
                :type (ast:node-type node)
                :properties (ast:node-properties node)
                :rator (ast:make-node-global-variable
                        :type (tc:make-function-type*
                               (mapcar #'ast:node-type inner-rands)
                               (ast:node-type node))
                        :value method-name)
                :rands inner-rands))))))))

(defun inline-direct-method (node env)
  (declare (type ast:node-direct-application node)
           (type tc:environment env)
           (values ast:node &optional))

  (unless *inline-methods-p*
    (return-from inline-direct-method
      node))

  (when (and (ast:node-direct-application-keyword-rands node) (not (settings:coalton-release-p)))
    (return-from inline-direct-method node))

  (let ((rands (ast:node-direct-application-rands node)))
    (multiple-value-bind (dict inner-rands) (extract-dict rands env)
      (if (null dict)
          node
          (let* ((method-name (tc:lookup-method-inline env (ast:node-direct-application-rator node) dict :no-error t))
                 (keyword-call (and method-name (keyword-method-application node method-name inner-rands))))
            (cond
              ((null method-name)
               node)

              (keyword-call
               (push method-name *functions-inlined*)
               keyword-call)

              ((null inner-rands)
               (print-inline-success! ";; Inlining direct method to nullary application ~a" method-name)
               (push method-name *functions-inlined*)
               (inline-nullary-method-target
                method-name
                (ast:node-type node)
                (ast:node-properties node)
                env
                t))

              (t
               (print-inline-success! ";; Inlining direct method to application ~a" method-name)
               (push method-name *functions-inlined*)
               (ast:make-node-application
                :type (ast:node-type node)
                :properties (ast:node-properties node)
                :rator (ast:make-node-global-variable
                        :type (tc:make-function-type*
                               (mapcar #'ast:node-type inner-rands)
                               (ast:node-type node))
                        :value method-name)
                :rands inner-rands))))))))

(defun inline-applications* (node env stack noinline-functions)
  (declare (type ast:node node)
           (type tc:environment env)
           (type list stack)
           (type parser:identifier-list noinline-functions)
           (values ast:node &optional))

  (traverse:traverse
   node
   (list
    (traverse:action (:before ast:node-locally node)
      (dolist (sym (ast:node-locally-noinline-functions node))
        (push sym noinline-functions))
      node)

    (traverse:action (:before ast:node-application node)
      (push (ast:node-rator-name node) stack)
      node)

    (traverse:action (:before ast:node-direct-application node)
      (push (ast:node-rator-name node) stack)
      node)

    (traverse:action (:after ast:node-locally node)
      (dolist (sym (ast:node-locally-noinline-functions node))
        (pop noinline-functions))
      node)

    (traverse:action (:after ast:node-application node)
      (prog1 (let ((methods-inlined (inline-method node env)))
               (etypecase methods-inlined
                 ((or ast:node-application ast:node-direct-application)
                  (try-inline-application methods-inlined env stack noinline-functions))
                 (ast:node
                  methods-inlined)))
        (pop stack)))

    (traverse:action (:after ast:node-direct-application node)
      (prog1 (let ((methods-inlined (inline-direct-method node env)))
               (etypecase methods-inlined
                 ((or ast:node-application ast:node-direct-application)
                  (try-inline-application methods-inlined env stack noinline-functions))
                 (ast:node
                  methods-inlined)))
        (pop stack))))))

(defun inline-applications (node env &key simplify-default leaves-only)
  "Traverse node, inlining methods, functions, and lambdas where possible."
  (declare (type ast:node node)
           (type tc:environment env)
           (values ast:node list &optional))

  (let ((*functions-inlined* '())
        (*simplify-default* simplify-default)
        (*inline-leaves-only* leaves-only))
    (values
     (inline-applications* node env nil (cons 'coalton:cons *inline-exclusions*))
     *functions-inlined*)))
