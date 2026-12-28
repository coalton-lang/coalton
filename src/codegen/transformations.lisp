(defpackage #:coalton-impl/codegen/transformations
  (:use
   #:cl
   #:coalton-impl/codegen/pattern
   #:coalton-impl/codegen/ast
   #:coalton-impl/codegen/traverse)
  (:local-nicknames
   (#:parser #:coalton-impl/parser)
   (#:rt #:coalton-impl/runtime)
   (#:tc #:coalton-impl/typechecker))
  (:export
   #:rename-type-variables
   #:compact-code
   #:pred-type
   #:prune-impossible-match-branches
   #:specialize-node
   #:specialize-match
   #:open-known-constructor
   #:unwrap-known-constructor-branch
   #:unwrap-unary-constructor-match
   #:pattern-contains-gadt-p
   #:inlined-some-operand
   #:inlined-cons-operands
   #:node-variables
   #:node-dynamic-variables
   #:node-mutated-variables
   #:node-free-p
   #:node-abstraction-bound-variables
   #:small-inlineable-body-p
   #:inline-cell-writer-p
   #:non-capturing-higher-order-rator-p
   #:local-functions-escape-in-node-p
   #:non-escaping-bind-function-p
   #:non-escaping-let-function-names))

(in-package #:coalton-impl/codegen/transformations)

(defun pred-type (pred env)
  "Returns a type representation of PRED"
  (declare (type tc:ty-predicate pred)
           (values tc:ty tc::ksubstitution-list &optional))
  (let* ((class-entry (tc:lookup-class env (tc:ty-predicate-class pred)))
         (pred-kind tc:+kstar+))
    (loop :for type :in (reverse (tc:ty-predicate-types pred)) :do
      (setf pred-kind (tc:make-kfun :from (tc:kind-of type) :to pred-kind)))
    (tc:apply-type-argument-list
     (tc:make-tycon
      :name (tc:ty-class-codegen-sym class-entry)
      :kind pred-kind)
     (tc:ty-predicate-types pred))))

(defun pattern-contains-gadt-p (pat env)
  (typecase pat
    (pattern-binding (pattern-contains-gadt-p (pattern-binding-pattern pat) env))
    (pattern-constructor
     (or (tc:constructor-entry-gadt-p (tc:lookup-constructor env (pattern-constructor-name pat)))
         (some (lambda (child) (pattern-contains-gadt-p child env))
               (pattern-constructor-patterns pat))))))

(defun specialized-branch-substitutions (branch scrutinee env subs)
  "Return the equations that hold if this already-typed row matches, or NIL
as the second value if they contradict each other. These facts describe the
success edge; they are not evidence for reordering tests within the row."
  (declare (type match-branch branch)
           (type tc:ty scrutinee)
           (type tc:environment env)
           (type tc:substitution-list subs)
           (values tc:substitution-list boolean &optional))
  (labels ((equate (left right)
             (handler-case (setf subs (tc:unify-given subs left right ':all))
               (tc:coalton-internal-type-error ()
                 (return-from specialized-branch-substitutions (values nil nil)))))
           (walk (pat expected)
             (typecase pat
               (pattern-binding (walk (pattern-binding-pattern pat) expected))
               (pattern-constructor
                (let* ((scheme (tc:lookup-value-type env (pattern-constructor-name pat)))
                       (args (tc:ty-scheme-instantiation-types scheme)))
                  ;; Use this occurrence's names for the opened arguments.
                  ;; Otherwise a concrete result index constrains only a
                  ;; throwaway fresh variable, not the field used by the body.
                  (loop :for (index . var) :in (pattern-constructor-openings pat)
                        :do (setf (nth index args) var))
                  (let* ((qual-ty (tc:fresh-inst scheme args))
                         (ctor (tc:qualified-ty-type qual-ty))
                         (fields (append (loop :for pred :in (tc:qualified-ty-predicates qual-ty)
                                               :collect (pred-type pred env))
                                         (tc:function-type-arguments ctor))))
                    (equate (tc:function-return-type ctor) expected)
                    (mapc #'walk (pattern-constructor-patterns pat) fields)))))))
    (loop :for (left right) :on (match-branch-index-equalities branch) :by #'cddr
          :do (equate left right))
    (walk (match-branch-pattern branch) scrutinee)
    (values subs t)))

(defun specialize-match (match expr env)
  "Move the alternatives of MATCH to EXPR, retaining only feasible cases."
  (let* ((from (node-type (node-match-expr match)))
         (to (node-type expr))
         (moved (make-node-match :type (node-type match) :expr expr
                                 :branches (node-match-branches match))))
    ;; On this path EXPR supplies the original scrutinee. For example,
    ;; sinking into a GADT alternative can expose Integer where the parent
    ;; returned :A. Transport the patterns, their dictionaries and the body
    ;; together; the literal's type isn't evidence about its operand.
    (let ((subs (unless (tc:ty= from to) (tc:unify-given nil from to ':all))))
      (specialize-node moved subs env))))

(defun open-known-constructor (pattern fields body env)
  "For a known constructor application, open PATTERN using its producer's
operand types. Return (VALUES SUBPATTERNS BODY SUCCESS BINDINGS). If physical
operand types don't identify the binders (e.g. a lowered forall), keep the match."
  (let ((openings (pattern-constructor-openings pattern))
        (children (pattern-constructor-patterns pattern)))
    (unless openings (return-from open-known-constructor (values children body t)))
    (unless env (return-from open-known-constructor (values nil nil nil)))
    (let* ((scheme (tc:lookup-value-type env (pattern-constructor-name pattern)))
           (args (tc:ty-scheme-instantiation-types scheme))
           (ctor (tc:fresh-inst scheme args))
           (formal-types (append (loop :for pred :in (tc:qualified-ty-predicates ctor)
                                       :collect (pred-type pred env))
                                 (tc:function-type-arguments (tc:qualified-ty-type ctor))))
           (subs (handler-case
                     (tc:match-list (mapcar #'node-type fields)
                                    formal-types)
                   (tc:coalton-internal-type-error ()
                     (return-from open-known-constructor (values nil nil nil)))))
           (bindings (loop :for (index . var) :in openings
                           :for formal := (nth index args)
                           :for sub := (find formal subs :key #'tc:substitution-from :test #'tc:ty=)
                           :unless sub :do (return-from open-known-constructor (values nil nil nil))
                           :collect (tc:make-substitution :from var :to (tc:substitution-to sub)))))
      (values (loop :for child :in children
                    :collect (map-pattern child
                                          :type-function (lambda (ty) (tc:apply-substitution bindings ty))
                                          :test-function (lambda (test) (specialize-node test bindings env))))
              (specialize-node body bindings env) t bindings))))

(defun unwrap-known-constructor-branch (branch fields env)
  (multiple-value-bind (children body opened bindings)
      (open-known-constructor (match-branch-pattern branch) fields (match-branch-body branch) env)
    (when opened
      (make-match-branch :index-equalities (tc:apply-substitution bindings (match-branch-index-equalities branch))
                         :pattern (first children) :body body))))

(defun unwrap-unary-constructor-match (match branches name fields env &key allow-unused-vars)
  "Match the sole field of known constructor NAME against the remaining BRANCHES.
Return NIL if a relevant branch cannot be opened or needs the whole scrutinee."
  (let ((field (first fields))
        (unwrapped nil))
    (dolist (branch branches)
      (let ((pat (match-branch-pattern branch)))
        (cond
          ((or (pattern-wildcard-p pat)
               (and allow-unused-vars (pattern-var-p pat)
                    (node-free-p (match-branch-body branch) (list (pattern-var-name pat)))))
           (push (rebuild-match-branch branch :pattern (make-pattern-wildcard :type (node-type field)))
                 unwrapped)
           (return))
          ((not (pattern-constructor-p pat))
           (return-from unwrap-unary-constructor-match nil))
          ((eq name (pattern-constructor-name pat))
           (push (or (and (= 1 (length (pattern-constructor-patterns pat)))
                          (unwrap-known-constructor-branch branch fields env))
                     (return-from unwrap-unary-constructor-match nil))
                 unwrapped)))))
    (when unwrapped
      (specialize-match (make-node-match :type (node-type match) :expr field :branches (nreverse unwrapped))
                        field env))))

(defun prune-impossible-match-branches (node env &optional givens)
  "Remove match bodies ruled out by GIVENS, keeping any observable tests."
  (traverse
   node
   (list
    (action (:traverse node-match match subs)
      (let ((expr (funcall *traverse* (node-match-expr match) subs)))
        (make-node-match
         :type (node-type match)
         :expr expr
         :branches
         (loop :for branch :in (node-match-branches match)
               :append
               (multiple-value-bind (branch-subs possible-p)
                   (specialized-branch-substitutions branch (node-type expr) env subs)
                 ;; Even an impossible row can run a comparison to the left
                 ;; of its refuting witness. Keep its tests, not its body.
                 (when (or possible-p (pattern-has-user-test-p (match-branch-pattern branch)))
                   (list (rebuild-match-branch
                          branch
                          :pattern (map-pattern
                                    (match-branch-pattern branch)
                                    :test-function (lambda (test) (funcall *traverse* test subs)))
                          :body (if possible-p
                                    (funcall *traverse* (match-branch-body branch) branch-subs)
                                    (make-node-lisp :type (node-type match) :vars nil
                                                    :form '((error "Reached an impossible match alternative.")))))))))))))
   givens))

(defun specialize-node (node subs env)
  "Copy NODE at SUBS without retyping operations in impossible alternatives.
Without ENV, alternatives cannot be checked and are all kept."
  (let ((live (if env (prune-impossible-match-branches node env subs) node)))
    (if subs (tc:apply-substitution subs live) live)))

(defmethod tc:apply-substitution (subs (node node))
  "Substitute type variables in the tree of `node` with other types
specified in `subs`."
  (declare (type tc:substitution-list subs)
           (values node &optional))
  (substitute-node-types node subs #'identity))

(defun substitute-node-types (node subs binder-function)
  ;; Only an alpha-renaming rewrites a constructor's existential binders.
  (map-node-types node (lambda (type) (tc:apply-substitution subs type)) #'copy-node binder-function))

(defun compact-code (node)
  "Share type annotations and typed variable references in the published IR."
  (flet ((compact (node type)
           (let ((typed (if (eq type (node-type node)) node (copy-node node type))))
             (if (typep typed 'node-variable)
                 (tc:share-metadata typed)
                 typed))))
    (map-node-types node #'tc:share-type #'compact #'identity)))

(defun map-node-types (node type-function copy-function binder-function)
  "Transform type annotations, passing each node and its new type to COPY-FUNCTION."
  (traverse
   node
   (list
    (action (:after node node)
      (funcall copy-function node (funcall type-function (node-type node))))
    (action (:after node-direct-application node)
      (make-node-direct-application
       :type (node-type node)
       :properties (node-properties node)
       :rator-type (funcall type-function (node-direct-application-rator-type node))
       :rator (node-direct-application-rator node)
       :rands (node-direct-application-rands node)
       :keyword-rands (node-direct-application-keyword-rands node)))
    (action (:after node-match node)
      (make-node-match
       :type (node-type node)
       :expr (node-match-expr node)
       :branches (mapcar
                  (lambda (branch)
                    (make-match-branch
                     :index-equalities (mapcar type-function (match-branch-index-equalities branch))
                     ;; Embedded tests have already been visited by TRAVERSE.
                     :pattern (map-pattern (match-branch-pattern branch)
                                           :binder-function binder-function
                                           :type-function type-function)
                     :body (match-branch-body branch)))
                  (node-match-branches node)))))))

(defmethod tc:type-variables ((node node))
  "Collect all type variables from nodes and patterns in the tree of `node`."
  (declare (values tc:tyvar-list &optional))
  (let ((tyvars nil))
    (traverse
     node
     (list
      (action (:after node node)
        (alexandria:unionf tyvars
                           (tc:type-variables (node-type node)))
        (values))
      (action (:after node-direct-application node)
        (alexandria:unionf tyvars
                           (tc:type-variables (node-direct-application-rator-type node)))
        (values))
      (action (:after node-match node)
        (dolist (branch (node-match-branches node))
          (alexandria:unionf tyvars
                             (tc:type-variables (match-branch-pattern branch)))
          (alexandria:unionf tyvars
                             (tc:type-variables (match-branch-index-equalities branch))))
        (values))))
    tyvars))

(defun rename-type-variables (node &optional (renamer #'tc:fresh-type-renamer))
  "Rename the type variables of `node` and its subnodes according to the
function `renamer`, returning the new node tree."
  (declare (type node     node)
           (type function renamer)
           (values node &optional))
  (alexandria:if-let ((old-type-variables (tc:type-variables node)))
    (let ((subs (loop :for var :in old-type-variables
                      :collect (tc:make-substitution :from var :to (funcall renamer var)))))
      (substitute-node-types node subs (lambda (var) (tc:apply-substitution subs var))))
    node))

(defun constructor-wrapper-shape-p (node type-name binding-count)
  "Return true if NODE is an embedded Lisp node with BINDING-COUNT variable
bindings and a result type of the form (TYPE-NAME element-type). This checks
only the shape; callers must check the Lisp body to identify the constructor."
  (declare (type node node)
           (type symbol type-name)
           (type unsigned-byte binding-count)
           (values boolean &optional))
  (let ((type (node-type node)))
    (and (node-lisp-p node)
         (= binding-count (length (node-lisp-vars node)))
         (tc:tapp-p type)
         (tc:tycon-p (tc:tapp-from type))
         (eq type-name (tc:tycon-name (tc:tapp-from type))))))

(defun inlined-some-operand (node)
  "Recognize an inlined `coalton:Some` whose entire Lisp body is (rt:cl-some arg).
Return the Coalton local variable node bound to ARG, or NIL if NODE does not match."
  (declare (type node node)
           (values (or null node-local-variable) &optional))
  (unless (constructor-wrapper-shape-p node 'coalton:Optional 1)
    (return-from inlined-some-operand nil))
  (destructuring-bind ((arg . var)) (node-lisp-vars node)
    (when (equal (node-lisp-form node) `((rt:cl-some ,arg)))
      (make-node-local-variable :type (tc:tapp-to (node-type node)) :value var))))

(defun inlined-cons-operands (node)
  "Recognize an inlined `coalton:Cons` whose entire Lisp body is (cl:cons head tail).
Return the list of Coalton local variable nodes for HEAD and TAIL, in that order,
and T as a second value. Return (VALUES NIL NIL) if NODE does not match."
  (declare (type node node)
           (values list boolean &optional))
  (unless (constructor-wrapper-shape-p node 'coalton:List 2)
    (return-from inlined-cons-operands (values nil nil)))
  (destructuring-bind ((head . head-var) (tail . tail-var)) (node-lisp-vars node)
    (unless (equal (node-lisp-form node) `((cl:cons ,head ,tail)))
      (return-from inlined-cons-operands (values nil nil)))
    (values (list (make-node-local-variable :type (tc:tapp-to (node-type node)) :value head-var)
                  (make-node-local-variable :type (node-type node) :value tail-var))
            t)))

(defun node-variables (node &key (variable-namespace-only nil))
  "Return a deduplicated list of identifiers representing variables in
both CL namespaces appearing in `node`"
  (declare (type node    node)
           (type boolean variable-namespace-only)
           (values parser:identifier-list &optional))
  (let ((node-vars nil))
    (flet ((collect-variable (node)
             (setf node-vars
                   (adjoin (node-variable-value node) node-vars))
             (values)))
      (traverse
       node
       (list
        (action (:after node-local-variable) #'collect-variable)
        (action (:after node-global-variable) #'collect-variable)
        (action (:after node-dynamic-variable) #'collect-variable)
        (action (:after node-setq node)
          (setf node-vars
                (adjoin (node-setq-name node) node-vars))
          (values))
        (action (:after node-direct-application node)
          (unless variable-namespace-only
            (setf node-vars
                  (adjoin (node-direct-application-rator node) node-vars)))
          (values))
        (action (:after node-lisp node)
          (alexandria:unionf node-vars
                             (mapcar #'cdr (node-lisp-vars node)))
          (values)))))
    node-vars))

(defun node-dynamic-variables (node)
  "Return a deduplicated list of dynamically scoped variables read by NODE."
  (declare (type node node)
           (values parser:identifier-list &optional))
  (let ((dynamic-vars nil))
    (traverse
     node
     (list
      (action (:after node-dynamic-variable node)
        (setf dynamic-vars
              (adjoin (node-variable-value node) dynamic-vars))
        (values))))
    dynamic-vars))

(defun node-mutated-variables (node)
  "Return lexical identifiers assigned anywhere in NODE, including nested
functions. A SETQ or a non-identity loop step makes a binding mutable even if
its initializer is constant."
  (declare (type node node)
           (values parser:identifier-list &optional))
  (let ((mutated nil))
    (traverse
     node
     (list
      (action (:before node-for node)
        (dolist (binding (node-for-bindings node))
          (let ((step (node-for-binding-step binding)))
            (when (and step
                       (not (and (node-local-variable-p step)
                                 (eq (node-for-binding-name binding)
                                     (node-variable-value step)))))
              (pushnew (node-for-binding-name binding) mutated :test #'eq))))
        (values))
      (action (:before node-setq node)
        (pushnew (node-setq-name node) mutated :test #'eq)
        (values))))
    mutated))

(defun node-free-p (node bound-variables)
  "Return true if every variable in `node` is free with respect to
`bound-variables`"
  (declare (type node                   node)
           (type parser:identifier-list bound-variables)
           (values boolean &optional))
  (null (intersection (node-variables node) bound-variables)))

(defun node-abstraction-bound-variables (node)
  "Return all parameter and supplied-p identifiers bound by NODE."
  (declare (type node-abstraction node)
           (values parser:identifier-list &optional))
  (append
   (node-abstraction-vars node)
   (loop :for param :in (node-abstraction-keyword-params node)
         :append (list (keyword-param-var param)
                       (keyword-param-supplied-p-var param)))))

(defun small-inlineable-body-p (expr budget &key allow-calls)
  "Bound duplication by counting both AST nodes and embedded Lisp conses.
Reject nested functions and, by default, all Coalton calls."
  (declare (type node expr)
           (type unsigned-byte budget)
           (type boolean allow-calls)
           (values boolean &optional))
  (labels ((spend ()
             (when (zerop budget) (return-from small-inlineable-body-p nil))
             (decf budget))
           (count-form (form)
             (when (consp form)
               (spend)
               (count-form (car form))
               (count-form (cdr form)))))
    (traverse
     expr
     (list (action (:before node n)
             (spend)
             (typecase n
               (node-abstraction (return-from small-inlineable-body-p nil))
               ((or node-application node-direct-application)
                (unless (and allow-calls (null (getf (node-properties n) ':inline-default))
                             (not (keyword-invocation-p n)))
                  (return-from small-inlineable-body-p nil)))
               (node-lisp
                (unless (getf (node-lisp-options n) ':clonable)
                  (return-from small-inlineable-body-p nil))
                (count-form (node-lisp-form n))))
             (values))))
    t))

(defun writes-captured-variable-p (fn)
  (declare (type node-abstraction fn)
           (values boolean &optional))
  (traverse-with-binding-list
   fn
   (list (action (:before node-setq assignment bound)
           (unless (member (node-setq-name assignment) bound :test #'eq)
             (return-from writes-captured-variable-p t))
           (values))))
  nil)

(defconstant +cell-writer-inline-budget+ 64
  "Allow several primitive updates, including their inlined arithmetic.")

(defun inline-cell-writer-p (name fn scope)
  "Can a non-escaping local function update a scalar-replaced cell inline?"
  (declare (type parser:identifier name)
           (type node-abstraction fn)
           (type node scope)
           (values boolean &optional))
  (unless (and (small-inlineable-body-p (node-abstraction-subexpr fn) +cell-writer-inline-budget+)
               (writes-captured-variable-p fn))
    (return-from inline-cell-writer-p nil))
  ;; SBCL only honors INLINE/NOTINLINE on local functions at the binding.
  ;; Require direct calls throughout, with no call-site opt-outs.
  (traverse
   scope
   (list (action (:before node-local-variable ref)
           (when (eq name (node-variable-value ref))
             (return-from inline-cell-writer-p nil))
           (values))
         (action (:before node-direct-application call)
           (when (and (eq name (node-direct-application-rator call))
                      (getf (node-properties call) ':noinline))
             (return-from inline-cell-writer-p nil))
           (values))
         (action (:before node-locally n)
           (when (member name (node-locally-noinline-functions n) :test #'eq)
             (return-from inline-cell-writer-p nil))
           (values))))
  t)

(defun non-capturing-higher-order-rator-p (name)
  "Return true when NAME is a primitive higher-order operator that calls its
first argument immediately without capturing it."
  (declare (type (or null symbol) name)
           (values boolean &optional))
  (alexandria:when-let ((pkg (and name (find-package "COALTON/CELL"))))
    (or (eq name (find-symbol "UPDATE!" pkg))
        (eq name (find-symbol "UPDATE-SWAP!" pkg)))))

(defvar *non-escaping-local-functions* nil
  "Local function identifiers already proven not to escape in the active traversal.")

(defun local-functions-escape-in-node-p (fn-names node
                                         &optional known-non-escaping-fns
                                                   initial-bound-variables)
  "Return true if any function in FN-NAMES escapes in NODE."
  (declare (type parser:identifier-list fn-names known-non-escaping-fns initial-bound-variables)
           (type node node)
           (values boolean &optional))
  (when (null fn-names)
    (return-from local-functions-escape-in-node-p nil))
  (let ((escaped? nil)
        (*non-escaping-local-functions* known-non-escaping-fns)
        (start-bound (set-difference initial-bound-variables fn-names :test #'eq)))
    (labels ((tracked-variable-p (subnode bound-variables)
               (and (node-local-variable-p subnode)
                    (member (node-variable-value subnode) fn-names :test #'eq)
                    (not (member (node-variable-value subnode)
                                 bound-variables
                                 :test #'eq))))
             (mark-escaping-variables (subnode bound-variables)
               (when (intersection fn-names
                                   (set-difference (node-variables subnode)
                                                   bound-variables
                                                   :test #'eq)
                                   :test #'eq)
                 (setf escaped? t)))
             (traverse-keyword-rands (keyword-rands bound-variables)
               (loop :for rand :in keyword-rands
                     :do (funcall *traverse*
                                  (node-application-keyword-arg-value rand)
                                  bound-variables)
                         (alexandria:when-let ((supplied-p (node-application-keyword-arg-supplied-p rand)))
                           (funcall *traverse* supplied-p bound-variables))))
             (traverse-call-rands (rator-name rands keyword-rands bound-variables)
               (cond
                 ((and (non-capturing-higher-order-rator-p rator-name)
                       (null keyword-rands)
                       (= 2 (length rands)))
                  (let ((fn-arg (first rands)))
                    (cond
                      ((tracked-variable-p fn-arg bound-variables)
                       nil)
                      ((node-abstraction-p fn-arg)
                       (funcall *traverse*
                                (node-abstraction-subexpr fn-arg)
                                (append (node-abstraction-bound-variables fn-arg)
                                        bound-variables)))
                      (t
                       (funcall *traverse* fn-arg bound-variables))))
                  (funcall *traverse* (second rands) bound-variables))
                 (t
                  (loop :for rand :in rands
                        :do (funcall *traverse* rand bound-variables))))
               (traverse-keyword-rands keyword-rands bound-variables)))
      (traverse
       node
       (append
        (list
         (action (:after node-local-variable subnode bound-variables)
           (when (tracked-variable-p subnode bound-variables)
             (setf escaped? t))
           (values))
         (action (:after node-lisp subnode bound-variables)
           (loop :for (_ . name) :in (node-lisp-vars subnode)
                 :when (and (member name fn-names :test #'eq)
                            (not (member name bound-variables :test #'eq)))
                   :do (setf escaped? t))
           (values))
         (action (:after node-setq subnode bound-variables)
           (when (and (member (node-setq-name subnode) fn-names :test #'eq)
                      (not (member (node-setq-name subnode) bound-variables :test #'eq)))
             (setf escaped? t))
           (values))
         (action (:traverse node-direct-application subnode bound-variables)
           (traverse-call-rands (node-direct-application-rator subnode)
                                (node-direct-application-rands subnode)
                                (node-direct-application-keyword-rands subnode)
                                bound-variables)
           subnode)
         (action (:traverse node-application subnode bound-variables)
           (let ((rator (node-application-rator subnode)))
             (cond
               ((tracked-variable-p rator bound-variables)
                nil)
               ((node-abstraction-p rator)
                (funcall *traverse*
                         (node-abstraction-subexpr rator)
                         (append (node-abstraction-bound-variables rator)
                                 bound-variables)))
               (t
                (funcall *traverse* rator bound-variables))))
           (traverse-call-rands (node-rator-name subnode)
                                (node-application-rands subnode)
                                (node-application-keyword-rands subnode)
                                bound-variables)
           subnode)
         (action (:traverse node-bind subnode bound-variables)
           (let* ((bind-name (node-bind-name subnode))
                  (bind-expr (node-bind-expr subnode))
                  (bind-body (node-bind-body subnode))
                  (new-bound (cons bind-name bound-variables)))
             (cond
               ((and (node-abstraction-p bind-expr)
                     (or (member bind-name *non-escaping-local-functions* :test #'eq)
                         (non-escaping-bind-function-p
                          subnode
                          *non-escaping-local-functions*
                          bound-variables)))
                (let ((*non-escaping-local-functions*
                        (adjoin bind-name *non-escaping-local-functions* :test #'eq)))
                  (funcall *traverse*
                           (node-abstraction-subexpr bind-expr)
                           (append (node-abstraction-bound-variables bind-expr)
                                   new-bound))
                  (funcall *traverse* bind-body new-bound)))
               (t
                (funcall *traverse* bind-expr new-bound)
                (funcall *traverse* bind-body new-bound)))
             subnode))
         (action (:traverse node-let subnode bound-variables)
           (let* ((new-bound (append (mapcar #'car (node-let-bindings subnode))
                                     bound-variables))
                  (let-non-escaping (non-escaping-let-function-names
                                     subnode
                                     *non-escaping-local-functions*
                                     bound-variables))
                  (*non-escaping-local-functions*
                    (append let-non-escaping *non-escaping-local-functions*)))
             (loop :for (b-name . b-node) :in (node-let-bindings subnode)
                   :do (if (and (node-abstraction-p b-node)
                                (member b-name *non-escaping-local-functions* :test #'eq))
                           (funcall *traverse*
                                    (node-abstraction-subexpr b-node)
                                    (append (node-abstraction-bound-variables b-node)
                                            new-bound))
                           (funcall *traverse* b-node new-bound)))
             (funcall *traverse* (node-let-subexpr subnode) new-bound)
             subnode))
         (action (:traverse node-abstraction subnode bound-variables)
           ;; Any remaining node-abstraction (anonymous lambda or escaping
           ;; local function) may outlive the defining scope.
           (mark-escaping-variables
            (node-abstraction-subexpr subnode)
            (append (node-abstraction-bound-variables subnode)
                    bound-variables))
           subnode))
        (coalton-impl/codegen/traverse::make-binding-list-actions))
       start-bound))
    escaped?))

(defun non-escaping-bind-function-p (node &optional known-non-escaping-fns initial-bound-variables)
  "Return true when NODE binds a local function that does not escape its body."
  (declare (type node-bind node)
           (type parser:identifier-list known-non-escaping-fns initial-bound-variables)
           (values boolean &optional))
  (let ((name (node-bind-name node))
        (expr (node-bind-expr node)))
    (and (node-abstraction-p expr)
         (not (local-functions-escape-in-node-p
               (list name)
               (node-bind-body node)
               known-non-escaping-fns
               initial-bound-variables)))))

(defun non-escaping-let-function-names (node &optional known-non-escaping-fns initial-bound-variables)
  "Return the function binding names in NODE that do not escape NODE."
  (declare (type node-let node)
           (type parser:identifier-list known-non-escaping-fns initial-bound-variables)
           (values parser:identifier-list &optional))
  (let* ((bindings (node-let-bindings node))
         (sccs (node-binding-sccs bindings))
         (bound-without-let
           (remove-if (lambda (var)
                        (assoc var bindings :test #'eq))
                      initial-bound-variables))
         (non-escaping nil))
    (dolist (scc (reverse sccs))
      (let ((scc-bindings
              (remove-if-not (lambda (binding)
                               (member (car binding) scc :test #'eq))
                             bindings)))
        (when (and scc-bindings
                   (every #'node-abstraction-p (mapcar #'cdr scc-bindings)))
          (let* ((known (append non-escaping known-non-escaping-fns))
                 (other-bindings
                   (remove-if (lambda (binding)
                                (member (car binding) scc :test #'eq))
                              bindings))
                 (scc-bound
                   (append (loop :for (name . _) :in bindings
                                 :unless (member name scc :test #'eq)
                                   :collect name)
                           bound-without-let))
                 (escaped-p
                   (or (loop :for (_ . fn-node) :in scc-bindings
                             :thereis (local-functions-escape-in-node-p
                                       scc
                                       (node-abstraction-subexpr fn-node)
                                       known
                                       (append (node-abstraction-bound-variables fn-node)
                                               scc-bound)))
                       (loop :for (other-name . other-node) :in other-bindings
                             :thereis (if (and (node-abstraction-p other-node)
                                               (member other-name known :test #'eq))
                                          (local-functions-escape-in-node-p
                                           scc
                                           (node-abstraction-subexpr other-node)
                                           known
                                           (append (node-abstraction-bound-variables other-node)
                                                   scc-bound))
                                          (local-functions-escape-in-node-p
                                           scc
                                           other-node
                                           known
                                           scc-bound)))
                       (local-functions-escape-in-node-p
                        scc
                        (node-let-subexpr node)
                        known
                        scc-bound))))
            (unless escaped-p
              (setf non-escaping (append scc non-escaping)))))))
    non-escaping))
