(defpackage #:coalton-impl/codegen/lawnmower
  (:documentation
   "The lawnmower removes administrative AST forms left behind by earlier
optimization passes. It performs small, structural rewrites such as eliminating
identity LETs and pushing immediate applications through expression wrappers so
later passes and Lisp compilers see simpler code.")
  (:use
   #:cl
   #:coalton-impl/codegen/pattern
   #:coalton-impl/codegen/ast)
  (:import-from
   #:coalton-impl/codegen/transformations
   #:node-mutated-variables
   #:node-variables
   #:inlined-some-operand
   #:inlined-cons-operands
   #:specialize-match
   #:open-known-constructor
   #:unwrap-known-constructor-branch
   #:specialize-node
   #:rename-type-variables)
  (:import-from
   #:coalton-impl/codegen/ast-substitutions
   #:apply-ast-substitution)
  (:import-from #:coalton-impl/codegen/effects #:traverse-with-effects)
  (:import-from
   #:coalton-impl/codegen/inliner
   #:small-default-p)
  (:import-from
   #:coalton-impl/codegen/traverse
   #:action
   #:count-nodes
   #:traverse
   #:traverse-with-binding-list)
  (:local-nicknames
   (#:parser #:coalton-impl/parser)
   (#:tc #:coalton-impl/typechecker))
  (:export
   #:freshen-abstraction
   #:lawnmow))

(in-package #:coalton-impl/codegen/lawnmower)

(defvar *rewrite-environment* nil)

(defvar *mutated-variables* nil
  "Identifiers assigned in the current lawnmower traversal.
Reading one takes a snapshot, not an immutable alias.")

(defun stable-alias-target-p (node)
  (and (typep node '(or node-local-variable node-global-variable))
       (not (member (node-variable-value node) *mutated-variables* :test #'eq))))

(defun identifiers-disjoint-p (left right)
  (declare (type parser:identifier-list left right)
           (values boolean &optional))
  (null (intersection left right :test #'eq)))

(defun keyword-arg-variables (arg)
  (declare (type node-application-keyword-arg arg)
           (values parser:identifier-list &optional))
  (append
   (node-variables (node-application-keyword-arg-value arg))
   (alexandria:when-let ((supplied-p (node-application-keyword-arg-supplied-p arg)))
     (node-variables supplied-p))))

(defun application-argument-variables (node)
  (declare (type (or node-application node-direct-application) node)
           (values parser:identifier-list &optional))
  (remove-duplicates
   (append
    (mapcan #'node-variables
            (copy-list (node-rands node)))
    (mapcan #'keyword-arg-variables
            (copy-list (node-keyword-rands node))))
   :test #'eq))

(defun application-with-rator (node rator)
  (declare (type (or node-application node-direct-application) node)
           (type node rator)
           (values node-application &optional))
  (make-node-application
   :type (node-type node)
   :properties (node-properties node)
   :rator rator
   :rands (node-rands node)
   :keyword-rands (node-keyword-rands node)))

(defun let-bound-names (node)
  (declare (type node-let node)
           (values parser:identifier-list &optional))
  (mapcar #'car (node-let-bindings node)))

(defun application-can-enter-let-p (application let-node)
  "Return true when ((let BINDINGS F) ARGS...) can become (let BINDINGS (F ARGS...))."
  (declare (type node-application application)
           (type node-let let-node)
           (values boolean &optional))
  (identifiers-disjoint-p (let-bound-names let-node)
                          (application-argument-variables application)))

(defun application-can-enter-match-p (application match-node)
  "Return true when ((match EXPR BRANCHES...) ARGS...) can push into BRANCHES."
  (declare (type node-application application)
           (type node-match match-node)
           (values boolean &optional))
  (let ((argument-vars (application-argument-variables application)))
    (every (lambda (branch)
             (identifiers-disjoint-p
              (pattern-variables (match-branch-pattern branch))
              argument-vars))
           (node-match-branches match-node))))

(defun match-branch-free-variables (branch)
  (declare (type match-branch branch)
           (values parser:identifier-list &optional))
  (set-difference (node-variables (match-branch-body branch))
                  (pattern-variables (match-branch-pattern branch))
                  :test #'eq))

(defun match-free-variables (node)
  (declare (type node-match node)
           (values parser:identifier-list &optional))
  (remove-duplicates
   (mapcan #'match-branch-free-variables
           (copy-list (node-match-branches node)))
   :test #'eq))

(defun match-scope-variables (node)
  "Return variables whose scope could collide if MATCH moves under a binder."
  (declare (type node-match node)
           (values parser:identifier-list &optional))
  (remove-duplicates
   (append
    (match-free-variables node)
    (mapcan (lambda (branch)
              (pattern-variables (match-branch-pattern branch)))
            (copy-list (node-match-branches node))))
   :test #'eq))

(defun match-with-expr (node expr)
  (declare (type node-match node)
           (type node expr)
           (values node-match &optional))
  (specialize-match node expr *rewrite-environment*))

(defun match-can-enter-let-p (match let-node)
  "Return true when (match (let BINDINGS X) BRANCHES...) can become
(let BINDINGS (match X BRANCHES...))."
  (declare (type node-match match)
           (type node-let let-node)
           (values boolean &optional))
  (identifiers-disjoint-p (let-bound-names let-node)
                          (match-scope-variables match)))

(defun match-can-enter-match-p (outer-match inner-match)
  "Return true when (match (match X BRANCHES...) OUTER-BRANCHES...) can
push OUTER-BRANCHES into the inner match branches."
  (declare (type node-match outer-match inner-match)
           (values boolean &optional))
  (let ((outer-scope-vars (match-scope-variables outer-match)))
    (every (lambda (branch)
             (identifiers-disjoint-p
              (pattern-variables (match-branch-pattern branch))
              outer-scope-vars))
           (node-match-branches inner-match))))

(defun alias-binding-target (binding)
  "Return the target variable node for a LET binding of the form (ALIAS TARGET)."
  (declare (type cons binding)
           (values (or null node-local-variable node-global-variable) &optional))
  (let ((name (car binding))
        (expr (cdr binding)))
    (when (and (not (member name *mutated-variables* :test #'eq))
               (stable-alias-target-p expr)
               (not (eq name (node-variable-value expr))))
      expr)))

(defun resolve-alias-target (name aliases)
  "Resolve NAME through ALIASES, returning NIL for cyclic alias chains."
  (declare (type parser:identifier name)
           (type list aliases)
           (values (or null node-local-variable node-global-variable) &optional))
  (labels ((resolve (name seen)
             (let ((target (cdr (assoc name aliases :test #'eq))))
               (when target
                 (let ((target-name (node-variable-value target)))
                   (cond
                     ((member target-name seen :test #'eq)
                      nil)
                     ((assoc target-name aliases :test #'eq)
                      (resolve target-name (cons target-name seen)))
                     (t
                      target)))))))
    (resolve name (list name))))

(defun let-alias-substitutions (bindings)
  "Return resolvable variable alias substitutions from BINDINGS."
  (declare (type binding-list bindings)
           (values list &optional))
  (let ((aliases
          (loop :for binding :in bindings
                :for target := (alias-binding-target binding)
                :when target
                  :collect (cons (car binding) target))))
    (loop :for alias :in aliases
          :for name := (car alias)
          :for target := (resolve-alias-target name aliases)
          :when target
            :collect (cons name target))))

(defun alias-substitution-target (name aliases)
  (declare (type parser:identifier name)
           (type list aliases)
           (values (or null node-local-variable node-global-variable) &optional))
  (cdr (assoc name aliases :test #'eq)))

(defun substitute-aliases (node aliases)
  "Replace references to variable aliases in NODE.

The replacement is skipped inside nested binders for the same name."
  (declare (type node node)
           (type list aliases)
           (values node &optional))
  (traverse-with-binding-list
   node
   (list
    (action (:after node-local-variable node bound-variables)
      (let ((name (node-variable-value node)))
        (unless (member name bound-variables :test #'eq)
          (alexandria:when-let ((target (alias-substitution-target name aliases)))
            (copy-node target (node-type node))))))
    (action (:after node-setq node bound-variables)
      (let ((name (node-setq-name node)))
        (unless (member name bound-variables :test #'eq)
          (alexandria:when-let ((target (alias-substitution-target name aliases)))
            (when (node-local-variable-p target)
              (make-node-setq
               :type (node-type node)
               :name (node-variable-value target)
               :expr (node-setq-expr node)))))))
    (action (:after node-lisp node bound-variables)
      (let ((new-vars
              (loop :for (lisp-var . coalton-var) :in (node-lisp-vars node)
                    :for target := (and (not (member coalton-var bound-variables :test #'eq))
                                        (alias-substitution-target coalton-var aliases))
                    :collect (cons lisp-var
                                   (if target
                                       (node-variable-value target)
                                       coalton-var)))))
        (unless (equal new-vars (node-lisp-vars node))
          (make-node-lisp
           :options (node-lisp-options node)
           :type (node-type node)
           :vars new-vars
           :form (node-lisp-form node))))))))

(defun alias-bind-safe-p (name target body)
  (declare (type parser:identifier name target)
           (type node body)
           (values boolean &optional))
  (let ((unsafe? nil))
    (traverse-with-binding-list
     body
     (list
      (action (:after node-local-variable node bound-variables)
        (when (and (eq name (node-variable-value node))
                   (not (member name bound-variables :test #'eq))
                   (member target bound-variables :test #'eq))
          (setf unsafe? t))
        (values))
      (action (:after node-lisp node bound-variables)
        (when (and (member target bound-variables :test #'eq)
                   (loop :for (_ . coalton-var) :in (node-lisp-vars node)
                         :thereis (and (eq name coalton-var)
                                       (not (member name bound-variables :test #'eq)))))
          (setf unsafe? t))
        (values))))
    (not unsafe?)))

(defun wrap-node-bindings (bindings body)
  (declare (type binding-list bindings)
           (type node body)
           (values node &optional))
  (loop :with out := body
        :for (name . expr) :in (reverse bindings) :do
          (setf out
                (make-node-bind
                 :type (node-type body)
                 :name name
                 :expr expr
                 :body out))
        :finally (return out)))

(defun let-node-with-bindings (node bindings subexpr)
  (declare (type node-let node)
           (type binding-list bindings)
           (type node subexpr)
           (values node &optional))
  (if bindings
      (make-node-let
       :type (node-type node)
       :bindings bindings
       :subexpr subexpr)
      (copy-node subexpr (node-type node))))

(defun try-node-rewrites (node rewrites)
  (declare (type node node)
           (type list rewrites)
           (values node boolean &optional))
  (dolist (rewrite rewrites (values node nil))
    (multiple-value-bind (new-node changed?) (funcall rewrite node)
      (when changed?
        (return (values new-node t))))))

(defun single-value-node-p (node)
  (declare (type node node)
           (values boolean &optional))
  (= 1 (tc:multiple-value-output-arity (node-type node))))

(defun single-value-function-p (node)
  (declare (type node node)
           (values boolean &optional))
  (= 1 (tc:multiple-value-output-arity
        (tc:function-return-type (node-type node)))))

(defun abstraction-application-inlineable-p (application abstraction)
  (declare (type node-application application)
           (type node-abstraction abstraction)
           (values boolean &optional))
  (and (null (node-abstraction-keyword-params abstraction))
       (null (node-application-keyword-rands application))
       (not (getf (node-properties application) :noinline))
       (not (getf (node-properties application) :keyword-worker))
       (or (not (getf (node-properties application) :inline-default))
           (small-default-p (node-abstraction-subexpr abstraction)))
       (single-value-node-p application)
       (= (length (node-abstraction-vars abstraction))
          (length (node-application-rands application)))
       (identifiers-disjoint-p (node-abstraction-vars abstraction)
                               (application-argument-variables application))))

(defun specialize-inlined-abstraction (application abstraction)
  "Specialize polymorphic type variables in ABSTRACTION to APPLICATION's operand
and result types before beta-reducing."
  (declare (type node-application application)
           (type node-abstraction abstraction)
           (values node-abstraction &optional))
  (let ((subs nil)
        (param-types (tc:function-type-arguments (node-type abstraction))))
    (handler-case
        (progn
          (loop :for param-ty :in param-types
                :for rand :in (node-application-rands application)
                :do (setf subs (tc:unify subs param-ty (node-type rand))))
          (setf subs (tc:unify subs
                               (tc:function-return-type (node-type abstraction))
                               (node-type application)))
          (if subs
              (specialize-node abstraction subs *rewrite-environment*)
              abstraction))
      (tc:coalton-internal-type-error ()
        abstraction))))

(defun inline-abstraction-application (application abstraction)
  (declare (type node-application application)
           (type node-abstraction abstraction)
           (values node &optional))
  (let ((abstraction (specialize-inlined-abstraction application abstraction)))
    ;; ((fn (x...) body) args...) -> (let ((x arg)...) body)
    (wrap-node-bindings
     (mapcar #'cons
             (node-abstraction-vars abstraction)
             (node-application-rands application))
     (copy-node (node-abstraction-subexpr abstraction)
                (node-type application)))))

(defun known-constructor-application-p (name arity env)
  (declare (type parser:identifier name)
           (type fixnum arity)
           (type (or null tc:environment) env)
           (values boolean &optional))
  (or (and env
           (let ((ctor (tc:lookup-constructor env name :no-error t)))
             (and ctor
                  (= arity (tc:constructor-physical-arity ctor env))
                  t)))
      (and (zerop arity)
           (member name '(coalton:None coalton:Nil coalton:True coalton:False coalton:Unit)
                   :test #'eq)
           t)
      (and (= 1 arity)
           (member name '(coalton:Some) :test #'eq)
           t)
      (and (= 2 arity)
           (member name '(coalton:Cons) :test #'eq)
           t)))

(defun node-known-application (node &optional env)
  (declare (type node node)
           (type (or null tc:environment) env)
           (values (or null parser:identifier) node-list boolean boolean &optional))
  (typecase node
    ((or node-application node-direct-application)
     (let ((name (node-rator-name node)))
       (if (and name (null (node-keyword-rands node)))
           (let ((rands (node-rands node)))
             (values name
                     rands
                     t
                     (known-constructor-application-p name (length rands) env)))
           (values nil nil nil nil))))
    ((or node-local-variable node-global-variable)
     (let ((name (node-variable-value node)))
       (if (known-constructor-application-p name 0 env)
           (values name nil t t)
           (values nil nil nil nil))))
    (node-lisp
     (alexandria:if-let ((some-arg (inlined-some-operand node)))
       (values 'coalton:Some (list some-arg) t t)
       (multiple-value-bind (cons-args cons-p) (inlined-cons-operands node)
         (if cons-p
             (values 'coalton:Cons cons-args t t)
             (values nil nil nil nil)))))
    (t
     (values nil nil nil nil))))

(defun literal-values-match-p (pattern-value node-value)
  (declare (values boolean &optional))
  (if (and (stringp pattern-value)
           (stringp node-value))
      (string= pattern-value node-value)
      (eql pattern-value node-value)))

(defun node-seq-2 (first second)
  (declare (type node first second)
           (values node-seq &optional))
  (make-node-seq
   :type (node-type second)
   :nodes (list first second)))

(defun force-value-binding-node (node)
  (declare (type node node)
           (values node &optional))
  (if (node-abstraction-p node)
      (make-node-locally
       :type (node-type node)
       :noinline-functions nil
       :type-check nil
       :subexpr node)
      node))

(defun bind-known-pattern-variable (name value body)
  "Evaluate VALUE before BODY, even if NAME has only one syntactic use."
  (declare (type parser:identifier name)
           (type node value body)
           (values node &optional))
  ;; An immediate call evaluates its operator in exactly the binding's place.
  ;; Other uses may be delayed, repeated, or preceded by effects.
  (alexandria:if-let ((application (immediate-bound-application-p name body)))
    (application-with-rator application value)
    (make-node-bind
     :type (node-type body)
     :name name
     :expr (force-value-binding-node value)
     :body body)))

(defun rewrite-known-pattern-match (pattern value body &optional env)
  "Rewrite a match of known VALUE against PATTERN.

Returns a status keyword and a replacement body. Status is one of:

  :MATCH    PATTERN is known to match VALUE, and the replacement body is valid.
  :NO-MATCH PATTERN is known not to match VALUE.
  :UNKNOWN  The result depends on runtime tests."
  (declare (type pattern pattern)
           (type node value body)
           (type (or null tc:environment) env)
           (values keyword (or null node) &optional))
  (typecase pattern
    (pattern-var
     (values ':match
             (bind-known-pattern-variable
              (pattern-var-name pattern)
              value
              body)))

    (pattern-wildcard
     (multiple-value-bind (name rands known? constructor?)
         (node-known-application value env)
       (declare (ignore name))
       (if (and known? constructor?)
           (if (null rands)
               (values ':match body)
               (values ':match
                       (make-node-seq
                        :type (node-type body)
                        :nodes (append rands (list body)))))
           (values ':match (node-seq-2 value body)))))

    (pattern-literal
     (if (and (not (pattern-literal-test pattern))
              (node-literal-p value))
         (if (literal-values-match-p (pattern-literal-value pattern)
                                     (node-literal-value value))
             (values ':match body)
             (values ':no-match nil))
         (values ':unknown nil)))

    (pattern-constructor
     (multiple-value-bind (name rands known? constructor?)
         (node-known-application value env)
       (cond
         ((and (not known?)
               (typep value '(or node-local-variable node-global-variable))
               (null (pattern-constructor-patterns pattern))
               (eq (node-variable-value value)
                   (pattern-constructor-name pattern)))
          (values ':match body))

         ((not known?)
          (values ':unknown nil))

         ((not (eq name (pattern-constructor-name pattern)))
          (if constructor?
              (values ':no-match nil)
              (values ':unknown nil)))

         ((/= (length rands)
              (length (pattern-constructor-patterns pattern)))
          (values ':unknown nil))

         (t
          (multiple-value-bind (children out opened) (open-known-constructor pattern rands body env)
            (unless opened (return-from rewrite-known-pattern-match (values ':unknown nil)))
            (loop :for subpattern :in (reverse children)
                  :for rand :in (reverse rands) :do
                    (multiple-value-bind (status new-out)
                        (rewrite-known-pattern-match subpattern rand out env)
                      (ecase status
                        (:match (setf out new-out))
                        (:no-match
                         ;; A later field's mismatch is not permission to
                         ;; skip an earlier user comparison. Let the ordered
                         ;; matcher handle this constructor's fields.
                         (return-from rewrite-known-pattern-match
                           (values (if (pattern-has-user-test-p pattern) ':unknown ':no-match) nil)))
                        (:unknown (return-from rewrite-known-pattern-match (values ':unknown nil)))))
                  :finally (return (values ':match out))))))))

    (pattern-binding
     (values ':unknown nil))

    (t
     (values ':unknown nil))))

(defun maybe-reduce-known-match (node &optional env)
  (declare (type node-match node)
           (type (or null tc:environment) env)
           (values node boolean &optional))
  (let ((expr (node-match-expr node)))
    (loop :for branch :in (node-match-branches node)
          :for rest-branches :on (node-match-branches node) :do
      (multiple-value-bind (status body)
          (rewrite-known-pattern-match (match-branch-pattern branch)
                                       expr
                                       (match-branch-body branch)
                                       env)
        (ecase status
          (:match
           (return-from maybe-reduce-known-match
             (values (copy-node body (node-type node)) t)))
          (:no-match
           nil)
          (:unknown
           (multiple-value-bind (name rands known? constructor?)
               (node-known-application expr env)
             (when (and known? constructor? (= 1 (length rands)))
               (let* ((rand0 (first rands))
                      (unwrapped
                        (loop :for rem-branch :in rest-branches
                              :for rem-pat := (match-branch-pattern rem-branch)
                              :for rem-body := (match-branch-body rem-branch)
                              :if (pattern-wildcard-p rem-pat)
                                :collect (make-match-branch
                                          :index-equalities (match-branch-index-equalities rem-branch)
                                          :pattern (make-pattern-wildcard
                                                    :type (node-type rand0))
                                          :body rem-body)
                                :and :do (loop-finish)
                              :else :if (and (pattern-constructor-p rem-pat)
                                             (not (eq name (pattern-constructor-name rem-pat))))
                                      :do (progn)
                              :else :if (and (pattern-constructor-p rem-pat)
                                             (eq name (pattern-constructor-name rem-pat))
                                             (= 1 (length (pattern-constructor-patterns rem-pat))))
                                      :collect (or (unwrap-known-constructor-branch rem-branch rands env)
                                                   (return nil))
                              :else
                                :do (return nil))))
                 (when unwrapped
                   (return-from maybe-reduce-known-match
                     (values (specialize-match
                              (make-node-match
                               :type (node-type node)
                               :expr rand0
                               :branches unwrapped)
                              rand0 env)
                             t))))))
           (return-from maybe-reduce-known-match
             (values node nil))))))
    (values node nil)))

(defun maybe-sink-match-into-expr (node)
  (declare (type node-match node)
           (values node boolean &optional))
  (let ((expr (node-match-expr node)))
    (typecase expr
      (node-application
       (let ((rator (node-application-rator expr)))
         (if (and (node-abstraction-p rator)
                  (abstraction-application-inlineable-p expr rator)
                  (identifiers-disjoint-p (node-abstraction-vars rator)
                                          (match-free-variables node)))
             ;; (match ((fn (x...) body) args...) branches...)
             ;; -> (let ((x arg)...) (match body branches...))
             (let ((rator (specialize-inlined-abstraction expr rator)))
               (values
                (wrap-node-bindings
                 (mapcar #'cons
                         (node-abstraction-vars rator)
                         (node-application-rands expr))
                 (match-with-expr node (node-abstraction-subexpr rator)))
                t))
             (values node nil))))

      (node-let
       ;; (match (let bindings x) branches...) -> (let bindings (match x branches...))
       (if (match-can-enter-let-p node expr)
           (values
            (make-node-let
             :type (node-type node)
             :bindings (node-let-bindings expr)
             :subexpr (match-with-expr node (node-let-subexpr expr)))
            t)
           (values node nil)))

      (node-match
       ;; (match (match x (p y)...) branches...)
       ;; -> (match x (p (match y branches...))...)
       (if (match-can-enter-match-p node expr)
           (values
            (make-node-match
             :type (node-type node)
             :expr (node-match-expr expr)
             :branches
             (loop :for branch :in (node-match-branches expr)
                   :collect
                   (make-match-branch
                    :index-equalities (match-branch-index-equalities branch)
                    :pattern (match-branch-pattern branch)
                    :body (match-with-expr node (match-branch-body branch)))))
            t)
           (values node nil)))

      (node-bind
       ;; (match (bind x e y) branches...) -> (bind x e (match y branches...))
       (if (not (member (node-bind-name expr) (match-free-variables node) :test #'eq))
           (values
            (make-node-bind
             :type (node-type node)
             :name (node-bind-name expr)
             :expr (node-bind-expr expr)
             :body (match-with-expr node (node-bind-body expr)))
            t)
           (values node nil)))

      (node-values-bind
       ;; (match (values-bind (x...) e y) branches...)
       ;; -> (values-bind (x...) e (match y branches...))
       (if (identifiers-disjoint-p (node-values-bind-vars expr)
                                   (match-free-variables node))
           (values
            (make-node-values-bind
             :type (node-type node)
             :vars (node-values-bind-vars expr)
             :expr (node-values-bind-expr expr)
             :body (match-with-expr node (node-values-bind-body expr)))
            t)
           (values node nil)))

      (node-seq
       ;; (match (progn e... x) branches...) -> (progn e... (match x branches...))
       (let ((nodes (node-seq-nodes expr)))
         (if (endp nodes)
             (values node nil)
             (values
              (make-node-seq
               :type (node-type node)
               :nodes (append (butlast nodes)
                              (list (match-with-expr node (car (last nodes))))))
              t))))

      (node-locally
       ;; (match (locally decls x) branches...) -> (locally decls (match x branches...))
       (if (null (node-locally-noinline-functions expr))
           (values
            (make-node-locally
             :type (node-type node)
             :noinline-functions (node-locally-noinline-functions expr)
             :type-check (node-locally-type-check expr)
             :subexpr (match-with-expr node (node-locally-subexpr expr)))
            t)
           (values node nil)))

      (t
       (values node nil)))))

(defun maybe-simplify-match (node &optional env)
  (declare (type node-match node)
           (type (or null tc:environment) env)
           (values node boolean &optional))
  (multiple-value-bind (new-node changed?)
      (maybe-reduce-known-match node env)
    (if changed?
        (values new-node t)
        (maybe-sink-match-into-expr node))))

(defun let-bound-match-scrutinee-p (name subexpr)
  (declare (type parser:identifier name)
           (type node subexpr)
           (values (or null node-match) &optional))
  (when (and (typep subexpr 'node-match)
             (node-local-variable-p (node-match-expr subexpr))
             (eq name (node-variable-value (node-match-expr subexpr)))
             (not (member name (match-free-variables subexpr) :test #'eq)))
    subexpr))

(defun binding-name-used-in-bindings-p (name bindings)
  (declare (type parser:identifier name)
           (type binding-list bindings)
           (values boolean &optional))
  (loop :for (_ . expr) :in bindings
        :thereis (not (null (member name (node-variables expr) :test #'eq)))))

(defun node-name-occurrence-count (node name)
  (declare (type node node)
           (type parser:identifier name)
           (values (integer 0) &optional))
  (let ((count 0))
    (traverse
     node
     (list
      (action (:after node-local-variable node)
        (when (eq name (node-variable-value node))
          (incf count))
        (values))
      (action (:after node-lisp node)
        (incf count (count name (node-lisp-vars node) :key #'cdr :test #'eq))
        (values))
      (action (:after node-direct-application node)
        (when (eq name (node-direct-application-rator node))
          (incf count))
        (values))))
    count))

(defun direct-application-occurrence-count (node name abstraction)
  "Count direct calls eligible for local beta reduction."
  (declare (type node node)
           (type parser:identifier name)
           (type node-abstraction abstraction)
           (values (integer 0) &optional))
  (let ((count 0))
    (flet ((count-call (call)
             (when (and (eq name (node-rator-name call))
                        (not (getf (node-properties call) ':noinline))
                        (not (getf (node-properties call) ':keyword-worker))
                        (or (not (getf (node-properties call) ':inline-default))
                            (small-default-p (node-abstraction-subexpr abstraction))))
               (incf count))
             (values)))
      (traverse node (list ;; Keep the lexical function's safety and inlining policy.
                           (action (:traverse node-locally n)
                             (unless (or (node-locally-type-check n) (node-locally-noinline-functions n))
                               (funcall coalton-impl/codegen/traverse:*traverse* (node-locally-subexpr n)))
                             n)
                           (action (:after node-application) #'count-call)
                           (action (:after node-direct-application) #'count-call))))
    count))

(defun freshen-abstraction (abstraction)
  "Return a copy of ABSTRACTION with fresh type variables and lexical binders."
  (declare (type node-abstraction abstraction)
           (values node-abstraction &optional))
  (apply-ast-substitution nil (rename-type-variables abstraction) t))

(defun replace-direct-applications (node name rator &key (freshen-p nil))
  (declare (type node node rator)
           (type parser:identifier name)
           (type boolean freshen-p)
           (values node &optional))
  (traverse
   node
   (list
    (action (:after node-application node)
      (when (eq name (node-rator-name node))
        (application-with-rator node
                                (if (and freshen-p (node-abstraction-p rator))
                                    (freshen-abstraction rator)
                                    rator))))
    (action (:after node-direct-application node)
      (when (eq name (node-rator-name node))
        (application-with-rator node
                                (if (and freshen-p (node-abstraction-p rator))
                                    (freshen-abstraction rator)
                                    rator)))))))

(defun maybe-inline-single-use-local-function (node)
  (declare (type node-let node)
           (values node boolean &optional))
  (let ((bindings (node-let-bindings node))
        (subexpr (node-let-subexpr node)))
    (loop :for binding :in bindings
          :for name := (car binding)
          :for expr := (cdr binding)
          :when (and (node-abstraction-p expr)
                     (single-value-function-p expr)
                     (not (member name (node-variables expr) :test #'eq))
                     (= 1 (direct-application-occurrence-count subexpr name expr))
                     (= 1 (node-name-occurrence-count subexpr name))
                     (not (binding-name-used-in-bindings-p
                           name
                           (remove name bindings :key #'car :test #'eq))))
            :do
               (let ((remaining-bindings
                       (remove name bindings :key #'car :test #'eq))
                     (new-subexpr
                       (replace-direct-applications subexpr name expr)))
                 ;; (let ((f (fn ...)) ...) body[(f args...)])
                 ;; -> (let (...) body[((fn ...) args...)])
                 (return
                   (values
                    (let-node-with-bindings node remaining-bindings new-subexpr)
                    t)))
          :finally (return (values node nil)))))

(defun maybe-inline-let-bound-match-scrutinee (node)
  (declare (type node-let node)
           (values node boolean &optional))
  (let ((bindings (node-let-bindings node))
        (subexpr (node-let-subexpr node)))
    (unless (and (typep subexpr 'node-match)
                 (node-local-variable-p (node-match-expr subexpr)))
      (return-from maybe-inline-let-bound-match-scrutinee
        (values node nil)))
    (let* ((name (node-variable-value (node-match-expr subexpr)))
           (binding (assoc name bindings :test #'eq)))
      (unless (and binding
                   (let-bound-match-scrutinee-p name subexpr)
                   (not (member name (node-variables (cdr binding)) :test #'eq)))
        (return-from maybe-inline-let-bound-match-scrutinee
          (values node nil)))
      (let ((remaining-bindings
              (remove name bindings :key #'car :test #'eq)))
        (when (binding-name-used-in-bindings-p name remaining-bindings)
          (return-from maybe-inline-let-bound-match-scrutinee
            (values node nil)))
        ;; (let ((f ...) (x e)) (match x branches...))
        ;; -> (let ((f ...)) (match e branches...))
        (let ((new-subexpr (match-with-expr subexpr (cdr binding))))
          (values
           (let-node-with-bindings node remaining-bindings new-subexpr)
           t))))))

(defun maybe-inline-let-bound-match-application (node)
  (declare (type node-let node)
           (values node boolean &optional))
  (let ((bindings (node-let-bindings node))
        (subexpr (node-let-subexpr node)))
    (unless (and (typep subexpr 'node-match)
                 (typep (node-match-expr subexpr)
                        '(or node-application node-direct-application))
                 (node-rator-name (node-match-expr subexpr)))
      (return-from maybe-inline-let-bound-match-application
        (values node nil)))
    (let* ((application (node-match-expr subexpr))
           (name (node-rator-name application))
           (binding (assoc name bindings :test #'eq)))
      (unless (and binding
                   (single-value-node-p application)
                   (node-abstraction-p (cdr binding))
                   (not (member name (node-variables (cdr binding)) :test #'eq))
                   (not (member name (application-argument-variables application) :test #'eq))
                   (not (member name (match-free-variables subexpr) :test #'eq)))
        (return-from maybe-inline-let-bound-match-application
          (values node nil)))
      (let ((remaining-bindings
              (remove name bindings :key #'car :test #'eq)))
        (when (binding-name-used-in-bindings-p name remaining-bindings)
          (return-from maybe-inline-let-bound-match-application
            (values node nil)))
        ;; (let ((f (fn ...)) ...) (match (f args...) branches...))
        ;; -> (let (...) (match ((fn ...) args...) branches...))
        (let ((new-subexpr
                (match-with-expr
                 subexpr
                 (application-with-rator application (cdr binding)))))
          (values
           (let-node-with-bindings node remaining-bindings new-subexpr)
           t))))))

(defun immediate-bound-application-p (name subexpr)
  (declare (type parser:identifier name)
           (type node subexpr)
           (values (or null node-application node-direct-application) &optional))
  (when (and (typep subexpr '(or node-application node-direct-application))
             (eq name (node-rator-name subexpr))
             (not (member name
                          (application-argument-variables subexpr)
                          :test #'eq)))
    subexpr))

(defun captured-keyword-function-p (node)
  (and (typep node '(or node-bind node-let))
       (typep (node-type node) 'tc:function-ty)
       (tc:function-ty-keyword-input-types (node-type node))))

(defun expose-function-captures (expr continuation)
  "Keep captures at the point of closure creation, but give direct callers
lexical access to them. Never duplicate a capture at a use of the closure."
  (labels ((walk (expr)
             (typecase expr
               (node-bind
                (let ((tail (walk (node-bind-body expr))))
                  (make-node-bind :type (node-type tail) :name (node-bind-name expr)
                                  :expr (node-bind-expr expr) :body tail)))
               (node-let
                (let ((tail (walk (node-let-subexpr expr))))
                  (make-node-let :type (node-type tail) :bindings (node-let-bindings expr) :subexpr tail)))
               (t (funcall continuation expr)))))
    (walk (apply-ast-substitution nil expr t))))

(defun maybe-collapse-bind (node)
  (declare (type node-bind node)
           (values node boolean &optional))
  (let ((name (node-bind-name node))
        (expr (node-bind-expr node))
        (body (node-bind-body node)))
    (cond
      ((captured-keyword-function-p expr)
       (values (expose-function-captures
                expr (lambda (fn) (make-node-bind :type (node-type body) :name name :expr fn :body body)))
               t))
      ;; (bind x e x) -> e
      ((and (node-local-variable-p body)
            (eq name (node-variable-value body))
            (not (member name (node-variables expr) :test #'eq)))
       (values (copy-node expr (node-type node)) t))

      ;; (bind x y body[x]) -> body[y]
      ((and (not (member name *mutated-variables* :test #'eq))
            (stable-alias-target-p expr)
            (not (eq name (node-variable-value expr)))
            (alias-bind-safe-p name (node-variable-value expr) body))
       (values
        (substitute-aliases body (list (cons name expr)))
        t))

      ;; (bind x e (match x branches...)) -> (match e branches...)
      ((let-bound-match-scrutinee-p name body)
       (values (match-with-expr body expr) t))

      ;; (bind f (fn (...) body) ... (f args...) ...) -> ... ((fn (...) body) args...) ...
      ((and (node-abstraction-p expr)
            (null (node-abstraction-keyword-params expr))
            (single-value-function-p expr)
            (not (member name (node-variables expr) :test #'eq))
            (null (intersection (node-variables expr) *mutated-variables* :test #'eq))
            (let ((direct-count (direct-application-occurrence-count body name expr))
                  (total-count (node-name-occurrence-count body name)))
              (and (plusp direct-count)
                   (= direct-count total-count)
                   (or (= 1 direct-count)
                       (<= (count-nodes expr) 16)))))
       (values (replace-direct-applications
                body
                name
                expr
                :freshen-p (> (direct-application-occurrence-count body name expr) 1))
               t))

      (t
       (values node nil)))))

(defun maybe-collapse-values-bind (node)
  (declare (type node-values-bind node)
           (values node boolean &optional))
  (let ((vars (node-values-bind-vars node))
        (expr (node-values-bind-expr node))
        (body (node-values-bind-body node)))
    (cond
      ;; (values-bind (v1 ... vk) expr (values v1 ... vk)) -> expr
      ((and (node-values-p body)
            (= (length vars) (length (node-values-nodes body)))
            (every (lambda (var subnode)
                     (and (node-local-variable-p subnode)
                          (eq var (node-variable-value subnode))))
                   vars
                   (node-values-nodes body))
            (identifiers-disjoint-p vars (node-variables expr)))
       (values (copy-node expr (node-type node)) t))

      (t
       (values node nil)))))

(defun maybe-collapse-empty-let (node)
  (declare (type node-let node)
           (values node boolean &optional))
  (let ((bindings (node-let-bindings node))
        (subexpr (node-let-subexpr node)))
    ;; (let () body) -> body
    (if (null bindings)
        (values (copy-node subexpr (node-type node)) t)
        (values node nil))))

(defun maybe-collapse-single-binding-identity-let (node)
  (declare (type node-let node)
           (values node boolean &optional))
  (let ((bindings (node-let-bindings node))
        (subexpr (node-let-subexpr node)))
    ;; (let ((x e)) x) -> e
    (cond
      ((and (null (cdr bindings))
             (node-local-variable-p subexpr)
             (eq (caar bindings)
                 (node-variable-value subexpr))
             (not (member (caar bindings)
                          (node-variables (cdar bindings))
                          :test #'eq)))
       (values (copy-node (cdar bindings) (node-type node)) t))
      ((and (= 1 (length bindings)) (captured-keyword-function-p (cdar bindings))
            (not (member (caar bindings) (node-variables (cdar bindings)))))
       (values (expose-function-captures
                (cdar bindings)
                (lambda (fn) (make-node-bind :type (node-type node) :name (caar bindings) :expr fn :body subexpr)))
               t))
      (t (values node nil)))))

(defun maybe-collapse-let-alias-chain (node)
  (declare (type node-let node)
           (values node boolean &optional))
  (let* ((bindings (node-let-bindings node))
         (aliases (let-alias-substitutions bindings)))
    (if aliases
        ;; (let ((x e) (y x) (z y)) body[z]) -> (let ((x e)) body[x])
        (values
         (let-node-with-bindings
          node
          (loop :for binding :in bindings
                :unless (assoc (car binding) aliases :test #'eq)
                  :collect (cons (car binding)
                                 (substitute-aliases (cdr binding) aliases)))
          (substitute-aliases (node-let-subexpr node) aliases))
         t)
        (values node nil))))

(defun maybe-collapse-alias-let (node)
  (declare (type node-let node)
           (values node boolean &optional))
  (try-node-rewrites
   node
   '(maybe-collapse-empty-let
     maybe-collapse-single-binding-identity-let
     maybe-inline-let-bound-match-scrutinee
     maybe-inline-let-bound-match-application
     maybe-inline-single-use-local-function
     maybe-collapse-let-alias-chain)))

(defun maybe-sink-application-into-rator (node)
  (declare (type node-application node)
           (values node boolean &optional))
  (let ((rator (node-application-rator node)))
    (cond
      ((and (node-abstraction-p rator)
            (abstraction-application-inlineable-p node rator))
       (values (inline-abstraction-application node rator) t))

      (t
       (typecase rator
         (node-bind
          (when (captured-keyword-function-p rator)
            (return-from maybe-sink-application-into-rator
              (values (expose-function-captures rator (lambda (fn) (application-with-rator node fn))) t)))
          (values node nil))
         (node-let
          ;; ((let bindings f) args...) -> (let bindings (f args...))
          (if (application-can-enter-let-p node rator)
              (values
               (make-node-let
                :type (node-type node)
                :bindings (node-let-bindings rator)
                :subexpr (application-with-rator node (node-let-subexpr rator)))
               t)
              (values node nil)))

         (node-seq
          ;; ((progn e... f) args...) -> (progn e... (f args...))
          (let ((nodes (node-seq-nodes rator)))
            (if (endp nodes)
                (values node nil)
                (values
                 (make-node-seq
                  :type (node-type node)
                  :nodes (append (butlast nodes)
                                 (list (application-with-rator node (car (last nodes))))))
                 t))))

         (node-match
          ;; ((match x (p f)...) args...) -> (match x (p (f args...))...)
          (if (application-can-enter-match-p node rator)
              (values
               (make-node-match
                :type (node-type node)
                :expr (node-match-expr rator)
                :branches
                (loop :for branch :in (node-match-branches rator)
                      :collect
                      (make-match-branch
                       :index-equalities (match-branch-index-equalities branch)
                       :pattern (match-branch-pattern branch)
                       :body (application-with-rator node (match-branch-body branch)))))
               t)
              (values node nil)))

         (t
          (values node nil)))))))

(defun lawnmow (node &optional env)
  "Simplify administrative AST forms left behind by optimization passes."
  (declare (type node node)
           (type (or null tc:environment) env)
           (values node boolean &optional))
  (let ((changed? nil)
        (*rewrite-environment* env)
        (*mutated-variables* (node-mutated-variables node)))
    (flet ((rewrite (fn n &rest args)
             (multiple-value-bind (new changed) (apply fn n args)
               (when changed (setf changed? t) new))))
      (multiple-value-bind (new discarded?)
          (traverse-with-effects
           node
           (list (action (:after node-let n scope)
                   (declare (ignore scope)) (rewrite #'maybe-collapse-alias-let n))
                 (action (:after node-bind n scope)
                   (declare (ignore scope)) (rewrite #'maybe-collapse-bind n))
                 (action (:after node-values-bind n scope)
                   (declare (ignore scope)) (rewrite #'maybe-collapse-values-bind n))
                 (action (:after node-match n scope)
                   (declare (ignore scope)) (rewrite #'maybe-simplify-match n env))
                 (action (:after node-application n scope)
                   (declare (ignore scope)) (rewrite #'maybe-sink-application-into-rator n)))
           *mutated-variables*)
        (values new (or changed? discarded?))))))
