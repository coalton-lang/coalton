(defpackage #:coalton-impl/codegen/keyword-calls
  (:documentation
   "Lower release-mode calls to known keyword functions into calls to positional
workers. The caller evaluates supplied arguments in source order, then omitted
defaults in declaration order. The public Lisp entry point still accepts &KEY.")
  (:use #:cl #:coalton-impl/codegen/ast #:coalton-impl/codegen/pattern)
  (:import-from #:coalton-impl/codegen/inliner #:inline-code-from-application #:small-default-p #:function-declared-inline-p)
  (:import-from #:coalton-impl/codegen/ast-substitutions
                #:apply-ast-substitution #:make-ast-substitution #:ast-substitution-to)
  (:import-from #:coalton-impl/codegen/intrinsic-applications #:transform-intrinsic-applications)
  (:import-from #:coalton-impl/codegen/specializer #:apply-specializations)
  (:import-from #:coalton-impl/codegen/translate-expression
                #:block-return-target-used-p #:make-keyword-forwarders #:keyword-forwarding-properties)
  (:import-from #:coalton-impl/codegen/traverse #:action #:traverse #:*traverse*)
  (:local-nicknames (#:tc #:coalton-impl/typechecker)
                    (#:util #:coalton-impl/util))
  (:export #:prepare-keyword-bindings
           #:prepare-local-keyword-bindings
           #:lift-keyword-closure
           #:keyword-forwarding-abstraction
           #:*lower-polymorphic-keywords*
           #:lower-keyword-calls))

(in-package #:coalton-impl/codegen/keyword-calls)

(defvar *lower-polymorphic-keywords* nil
  "Lower even calls whose target specialization might change after inlining or cloning.")

(defvar *refinable-keyword-types* nil
  "Type variables bound by enclosing functions that a later clone could instantiate.")

(defun pattern-inputs (pattern)
  (typecase pattern
    (pattern-var
     (list (make-node-local-variable :value (pattern-var-name pattern)
                                     :type (pattern-type pattern))))
    (pattern-binding
     (append (pattern-inputs (pattern-binding-var pattern))
             (pattern-inputs (pattern-binding-pattern pattern))))
    (pattern-constructor
     (mapcan #'pattern-inputs (pattern-constructor-patterns pattern)))))

(defun return-scope (block type node)
  (if (and block (block-return-target-used-p node block))
      (make-node-block :name block :type type :body node)
      node))

(defun outline-default (expr name args block local-p)
  "Return a positional call and its shared binding. An early return still
targets this invocation, not the helper. A thunk preserves arbitrary return
packs and evaluates the operand before control leaves the default."
  (let* ((helper (if local-p (gensym "KEYWORD-DEFAULT-")
                     (gentemp (format nil "~A%DEFAULT-" (symbol-name name)) (or (symbol-package name) *package*))))
         (used (node-variables expr))
         (inputs (remove-if-not (lambda (arg) (member (node-variable-value arg) used)) args))
         (actuals (copy-list inputs))
         (body
           (if (and block (block-return-target-used-p expr block))
               (traverse
                expr
                (list (action (:traverse node-block n)
                        (if (eq block (node-block-name n)) n
                            (make-node-block :name (node-block-name n) :type (node-type n)
                                             :body (funcall *traverse* (node-block-body n)))))
                      (action (:after node-return-from n)
                        (when (eq block (node-return-from-name n))
                          (let* ((operand (node-return-from-expr n))
                                 (thunk-type (tc:make-function-type* nil (node-type operand)))
                                 (thunk (make-node-local-variable :type thunk-type :value (gensym "RETURN-VALUES-")))
                                 (escape-type (tc:make-function-type* (list thunk-type) (node-type n)))
                                 (escape (make-node-local-variable :type escape-type :value (gensym "ESCAPE-"))))
                            (push escape inputs)
                            (push (make-node-abstraction
                                   :type escape-type :vars (list (node-variable-value thunk))
                                   :subexpr (make-node-return-from
                                             :type (node-type n) :name block
                                             :expr (make-node-application :type (node-type operand)
                                                                          :rator thunk :properties nil :rands nil)))
                                  actuals)
                            (make-node-application
                             :type (node-type n) :rator escape :properties nil
                             :rands (list (make-node-abstraction :type thunk-type :vars nil :subexpr operand))))))))
               expr))
         (type (tc:make-function-type* (mapcar #'node-type inputs) (node-type body))))
    (values (make-node-application
             :type (node-type body) :rands actuals :properties '(:inline-default t)
             :rator (funcall (if local-p #'make-node-local-variable #'make-node-global-variable)
                             :type type :value helper))
            (cons helper (apply-ast-substitution
                          nil (make-node-abstraction :type type :vars (mapcar #'node-variable-value inputs)
                                                     :subexpr body) t)))))

(defun split-keyword-function (abstraction name worker-name local-p)
  "Outline the body after the last default binding. The public wrapper is also
the template for static calls: it contains the original patterns, return scope
and default expressions, but not a copy of the user's function body."
  (let* ((params (node-abstraction-keyword-params abstraction))
         (inputs (mapcar (lambda (var ty) (make-node-local-variable :value var :type ty))
                         (node-abstraction-vars abstraction)
                         (tc:function-type-arguments (node-type abstraction))))
         (output (tc:function-return-type (node-type abstraction)))
         (aliased-sources nil)
         (worker nil)
         (helpers nil))
    ;; An eta-expanded alias forwards presence to another function; its
    ;; defaults belong to that function, not to the alias.
    (unless (every #'keyword-param-name params)
      (return-from split-keyword-function (values abstraction nil)))
    (labels ((split (node remaining args block)
               (cond
                 ((null remaining)
                  (let* ((unused (and aliased-sources (set-difference aliased-sources (node-variables node))))
                         (args (if unused (remove-if (lambda (arg) (member (node-variable-value arg) unused)) args) args))
                         (type (tc:make-function-type* (mapcar #'node-type args) output))
                         (rator (funcall (if local-p #'make-node-local-variable
                                             #'make-node-global-variable)
                                         :value worker-name :type type)))
                    (setf worker
                          (apply-ast-substitution
                           nil (make-node-abstraction
                                :type type :vars (mapcar #'node-variable-value args)
                                :subexpr (return-scope block output node)) t))
                    (make-node-application :type output
                                           :properties (list :keyword-worker (keyword-param-supplied-p-var (first params)))
                                           :rator rator :rands args)))
                 ((typep node 'node-block)
                  (return-scope (node-block-name node) (node-type node)
                                (split (node-block-body node) remaining args (node-block-name node))))
                 ((typep node 'node-match)
                  ;; A positional parameter pattern is evaluated exactly once,
                  ;; before defaults. Pass its bindings, not the scrutinee, to
                  ;; the worker (defaults may already have observed its fields).
                  (let* ((branch (first (node-match-branches node)))
                         (pattern (match-branch-pattern branch))
                         (name (node-variable-value (node-match-expr node))))
                    (assert (null (rest (node-match-branches node))))
                    (make-node-match
                     :type output :expr (node-match-expr node)
                     :branches (list (make-match-branch
                                      :pattern pattern
                                      :index-equalities (match-branch-index-equalities branch)
                                      :body (split (match-branch-body branch) remaining
                                                   (append (remove name args :key #'node-variable-value)
                                                           (pattern-inputs pattern))
                                                   block))))))
                 ((and (node-bind-p node)
                       (eq (node-bind-name node) (keyword-param-name (first remaining))))
                  (let* ((selection (node-bind-expr node))
                         (branches (node-match-branches selection))
                         (missing (second branches))
                         (default (match-branch-body missing))
                         (var (make-node-local-variable :value (node-bind-name node) :type (node-type selection))))
                    (unless (small-default-p default)
                      (multiple-value-bind (call helper) (outline-default default name args block local-p)
                        (push helper helpers)
                        (setf selection (make-node-match
                                         :type (node-type selection) :expr (node-match-expr selection)
                                         :branches (list (first branches)
                                                         (make-match-branch :pattern (match-branch-pattern missing)
                                                                            :index-equalities (match-branch-index-equalities missing)
                                                                            :body call))))))
                    (make-node-bind
                     :type output :name (node-bind-name node) :expr selection
                     :body (split (node-bind-body node) (rest remaining)
                                  (append args (list var)) block))))
                 ((and (node-bind-p node) (node-local-variable-p (node-bind-expr node)))
                  ;; A joint positional pattern names its fields only after all
                  ;; witnesses have matched. Keep that scope for defaults and
                  ;; pass the refined alias, not just its raw field, to the worker.
                  (let* ((value (node-bind-expr node))
                         (alias (make-node-local-variable :value (node-bind-name node) :type (node-type value))))
                    (push (node-variable-value value) aliased-sources)
                    (make-node-bind :type output :name (node-bind-name node) :expr value
                                    :body (split (node-bind-body node) remaining (append args (list alias)) block))))
                 (t
                  (util:coalton-bug "Missing default binding for ~S in ~S"
                                    (keyword-param-keyword (first remaining)) node)))))
      (values (make-node-abstraction :type (node-type abstraction)
                                     :vars (node-abstraction-vars abstraction)
                                     :keyword-params params
                                     :subexpr (split (node-abstraction-subexpr abstraction)
                                                     params inputs nil))
              worker (nreverse helpers)))))

(defun static-keyword-call (call template env &optional declared-inline)
  "Select defaults before inlining the wrapper. No absent value, supplied-p
flag, or runtime keyword test is passed to the positional worker."
  (let* ((params (node-abstraction-keyword-params template))
         (keys (node-keyword-rands call))
         (type (node-type template))
         (key-types (tc:function-ty-keyword-input-types type)))
    (unless (and (= (length (node-rands call)) (length (node-abstraction-vars template)))
                 (or (not (typep (node-rator-type call) 'tc:function-ty))
                     (null (tc:function-ty-keyword-input-types (node-rator-type call)))
                     (keyword-invocation-p call))
                 (every (lambda (arg)
                          (or (not (node-application-keyword-arg-supplied-p arg))
                              (node-local-variable-p (node-application-keyword-arg-value arg))))
                        keys))
      (return-from static-keyword-call nil))
    (labels ((parameter (arg)
               (find (node-application-keyword-arg-keyword arg) params :key #'keyword-param-keyword))
             (flag-parameter (node)
               (when (node-local-variable-p node)
                 (find (node-variable-value node) params :key #'keyword-param-supplied-p-var)))
             (supplied (param)
               (find (keyword-param-keyword param) keys :key #'node-application-keyword-arg-keyword))
             (select-arguments (node)
               (let ((changed nil)
                     (args nil))
                 (dolist (arg (node-keyword-rands node))
                   (let ((param (flag-parameter (node-application-keyword-arg-supplied-p arg))))
                     (cond
                       ((null param) (push arg args))
                       (t
                        (setf changed t)
                        (alexandria:when-let ((actual (supplied param)))
                          (push (make-node-application-keyword-arg
                                 :keyword (node-application-keyword-arg-keyword arg)
                                 :value (node-application-keyword-arg-value arg)
                                 :supplied-p (and (node-application-keyword-arg-supplied-p actual)
                                                  (node-application-keyword-arg-supplied-p arg)))
                                args))))))
                 (let ((worker (eq (getf (node-properties node) :keyword-worker)
                                   (keyword-param-supplied-p-var (first params)))))
                   (when (or changed worker)
                     (let ((props (cond
                                    ((not worker) (node-properties node))
                                    ((or (not declared-inline) (getf (node-properties call) :noinline)
                                         (getf (node-properties call) :inline))
                                     (node-properties call))
                                    (t (list* :inline t (node-properties call))))))
                       (etypecase node
                         (node-application
                          (make-node-application :type (node-type node) :properties props
                                                 :rator (node-application-rator node)
                                                 :rands (node-rands node) :keyword-rands (nreverse args)))
                         (node-direct-application
                          (make-node-direct-application
                           :type (node-type node) :properties props :rator (node-rator-name node)
                           :rator-type (node-rator-type node) :rands (node-rands node)
                           :keyword-rands (nreverse args))))))))))
      (let* ((body (traverse
                    (node-abstraction-subexpr template)
                    (list (action (:after node-block node)
                            (return-scope (node-block-name node) (node-type node) (node-block-body node)))
                          (action (:after node-match node)
                            (alexandria:when-let ((param (flag-parameter (node-match-expr node))))
                              (let ((actual (supplied param)))
                                (unless (and actual (node-application-keyword-arg-supplied-p actual))
                                  (match-branch-body
                                   (if actual (first (node-match-branches node))
                                       (second (node-match-branches node))))))))
                          (action (:after node-application) #'select-arguments)
                          (action (:after node-direct-application) #'select-arguments))))
             ;; Give the inliner the supplied arguments in *source* order.
             ;; Its sequential bindings evaluate them all before any defaults.
             (vars nil) (types nil) (args nil) (forwarded nil))
        (dolist (arg keys)
          (let* ((param (parameter arg))
                 (key-type (find (keyword-param-keyword param) key-types :key #'tc:keyword-ty-entry-keyword)))
            (alexandria:when-let ((flag (node-application-keyword-arg-supplied-p arg)))
              (push (keyword-param-supplied-p-var param) vars)
              (push tc:*boolean-type* types)
              (push flag args)
              (push (keyword-param-var param) forwarded))
            (push (keyword-param-var param) vars)
            (push (tc:keyword-ty-entry-type key-type) types)
            (push (node-application-keyword-arg-value arg) args)))
        (let ((fn (make-node-abstraction
                   :type (tc:make-function-type* (append (tc:function-type-arguments type) (nreverse types))
                                                 (tc:function-return-type type))
                   :vars (append (node-abstraction-vars template) (nreverse vars))
                   :subexpr body)))
          (inline-code-from-application
           (make-node-application :type (node-type call) :rator fn :properties (node-properties call)
                                  :rands (append (node-rands call) (nreverse args)))
           fn env :forwarded-variables forwarded))))))

(defun keyword-abstraction-p (node)
  (and (node-abstraction-p node) (node-abstraction-keyword-params node)))

(defun keyword-forwarding-abstraction (type vars rator args)
  (multiple-value-bind (params keys) (make-keyword-forwarders type)
    (make-node-abstraction
     :type type :vars vars :keyword-params params
     :subexpr (make-node-application :type (tc:function-return-type type) :properties (keyword-forwarding-properties keys)
                                     :rator rator :rands args :keyword-rands keys))))

(defun prepare-named-keyword-function (name expr local-p)
  (let ((worker-name (when (every #'keyword-param-name (node-abstraction-keyword-params expr))
                       (if local-p (gensym (symbol-name name))
                           (gentemp (format nil "~A%POSITIONAL-" (symbol-name name))
                                    (or (symbol-package name) *package*))))))
    (multiple-value-bind (template worker helpers) (split-keyword-function expr name worker-name local-p)
      (values template (and worker (cons worker-name worker)) helpers))))

(defun prepare-local-keyword-bindings (node &key binding-p)
  "Split lexical functions bottom up, keeping each worker in the same scope
as its closure. Later inlining can expose new calls to these local wrappers."
  (declare (type node node) (values node &optional))
  (let ((root (transform-intrinsic-applications node)))
    (labels ((walk-function (fn)
               (make-node-abstraction :type (node-type fn) :vars (node-abstraction-vars fn)
                                      :keyword-params (node-abstraction-keyword-params fn)
                                      :subexpr (funcall *traverse* (node-abstraction-subexpr fn))))
             (prepare (bindings)
               (loop :for (name . init) :in bindings
                     :for expr := (if (node-abstraction-p init) (walk-function init) (funcall *traverse* init))
                     :if (keyword-abstraction-p expr)
                       :append (multiple-value-bind (template worker helpers)
                                   (prepare-named-keyword-function name expr t)
                                 (append (when worker (list worker)) helpers (list (cons name template))))
                     :else :collect (cons name expr))))
      (traverse
       root
       (list
        (action (:traverse node-let node)
          (make-node-let :type (node-type node) :bindings (prepare (node-let-bindings node))
                         :subexpr (funcall *traverse* (node-let-subexpr node))))
        (action (:traverse node-bind node)
          (loop :with body := (funcall *traverse* (node-bind-body node))
                :for (var . value) :in (reverse (prepare (list (cons (node-bind-name node) (node-bind-expr node)))))
                :do (setf body (make-node-bind :type (node-type body) :name var :expr value :body body))
                :finally (return body)))
        (action (:traverse node-abstraction fn)
          (let ((value (walk-function fn)))
            (cond
              ((and (keyword-abstraction-p fn) (not (and binding-p (eq fn root))))
               (multiple-value-bind (template worker helpers)
                   (prepare-named-keyword-function (gensym "LAMBDA-") value t)
                 (if worker
                     (make-node-let :type (node-type value) :bindings (cons worker helpers) :subexpr template)
                     template)))
              (t value)))))))))

(defun inherit-worker-attributes (name worker tables)
  (dolist (table tables)
    (when table
      (multiple-value-bind (value found) (gethash name table)
        (when found (setf (gethash worker table) value))))))

(defun template-worker-name (wrapper)
  (let ((token (keyword-param-supplied-p-var (first (node-abstraction-keyword-params wrapper)))))
    (flet ((check (call)
             (when (eq token (getf (node-properties call) :keyword-worker))
               (return-from template-worker-name (node-rator-name call)))
             (values)))
      (traverse wrapper (list (action (:before node-application) #'check)
                              (action (:before node-direct-application) #'check)))))
  nil)

(defun lift-keyword-closure (name node package &rest attribute-tables)
  "A factory can reduce to closed local workers and their public wrapper.
Publish the workers alongside the resulting top-level function. Do not lift
value initializers: their effects and capture time belong to the factory."
  (labels ((peel (expr bindings)
             (typecase expr
               (node-let
                (when (every #'node-abstraction-p (mapcar #'cdr (node-let-bindings expr)))
                  (peel (node-let-subexpr expr) (append (node-let-bindings expr) bindings))))
               (node-bind
                (when (node-abstraction-p (node-bind-expr expr))
                  (peel (node-bind-body expr) (acons (node-bind-name expr) (node-bind-expr expr) bindings))))
               (node-abstraction (when (keyword-abstraction-p expr) (values expr bindings))))))
    (multiple-value-bind (wrapper bindings) (peel node nil)
      (unless bindings (return-from lift-keyword-closure (values node nil)))
      (let ((worker (template-worker-name wrapper))
            (subs (loop :for (var . fn) :in bindings
                        :collect (make-ast-substitution
                                  :from var :renaming-p t :to (make-node-global-variable
                                                 :type (node-type fn)
                                                 :value (gentemp (format nil "~A%LOCAL-" (symbol-name name)) package))))))
        (values (apply-ast-substitution subs wrapper)
                (loop :for (var . fn) :in bindings :for sub :in subs
                      :for target := (node-variable-value (ast-substitution-to sub))
                      :when (eq var worker) :do (inherit-worker-attributes name target attribute-tables)
                      :collect (cons target (apply-ast-substitution subs fn))))))))

(defun prepare-keyword-bindings (bindings env inline-table mono-table abi-table offsets)
  (declare (type binding-list bindings) (type tc:environment env)
           (type hash-table inline-table mono-table) (type (or null hash-table) abi-table offsets)
           (values binding-list tc:environment))
  (let ((result nil))
    (loop :for (name . node) :in bindings
          :for expr := (cond
                         ((and (node-global-variable-p node)
                               (typep (node-type node) 'tc:function-ty)
                               (tc:function-ty-keyword-input-types (node-type node))
                               (tc:function-ty-positional-input-types (node-type node)))
                          (let ((args (loop :for ty :in (tc:function-type-arguments (node-type node))
                                            :collect (make-node-local-variable :type ty :value (gensym "ARG")))))
                            (keyword-forwarding-abstraction (node-type node) (mapcar #'node-variable-value args)
                                                            node args)))
                         (t (prepare-local-keyword-bindings node :binding-p t)))
          :do (cond
                ((and (keyword-abstraction-p expr) (not (util:dynamic-variable-name-p name))
                      (not (and abi-table (eq :lisp (gethash name abi-table)))))
                 (multiple-value-bind (template worker helpers)
                     (prepare-named-keyword-function name expr nil)
                   (when worker
                     (push worker result)
                     (inherit-worker-attributes name (car worker) (list inline-table mono-table abi-table offsets)))
                   (dolist (helper helpers)
                     (when offsets (setf (gethash (car helper) offsets) (gethash name offsets)))
                     (push helper result))
                   (push (cons name template) result)
                   (setf env (tc:set-function
                              env name (tc:make-function-env-entry
                                        :name name :arity (length (node-abstraction-vars expr))
                                        :inline-p (not (null (gethash name inline-table)))
                                        :keyword-template template)))))
                (t (push (cons name expr) result))))
    (values (nreverse result) env)))

(defun lower-keyword-calls (node env)
  (declare (type node node) (type tc:environment env) (values node boolean &optional))
  (let ((changed nil)
        (*refinable-keyword-types* nil))
    (labels ((global-template (name seen)
               (when (and name (not (member name seen)))
                 (let ((entry (tc:lookup-function env name :no-error t)))
                   (cond
                     (entry (values (tc:function-env-entry-keyword-template entry) name))
                     (t
                      (let ((code (tc:lookup-code env name :no-error t)))
                        (when (node-global-variable-p code)
                          (global-template (node-variable-value code) (cons name seen)))))))))
             (local-template (name locals seen)
               (unless (member name seen)
                 (let ((expr (cdr (assoc name locals))))
                   (cond
                     ((keyword-abstraction-p expr) (values expr name))
                     ((node-local-variable-p expr)
                      (local-template (node-variable-value expr) locals (cons name seen)))
                     ((node-global-variable-p expr) (global-template (node-variable-value expr) nil))))))
             (lower (call expanding locals)
               (multiple-value-bind (template owner)
                   (cond
                     ((and (node-rator-name call) (assoc (node-rator-name call) locals))
                      (local-template (node-rator-name call) locals nil))
                     ((or (node-direct-application-p call) (node-global-variable-p (node-application-rator call)))
                      (global-template (node-rator-name call) nil))
                     ((keyword-abstraction-p (node-application-rator call))
                      (node-application-rator call)))
                 (when (and template (not (member template expanding))
                            (or *lower-polymorphic-keywords*
                                (and (or (null owner) (assoc owner locals))
                                     (every #'keyword-param-name (node-abstraction-keyword-params template)))
                                ;; A variable belonging only to an omitted key
                                ;; cannot be refined by a caller of this binding.
                                (not (intersection (tc:type-variables (node-rator-type call))
                                                   *refinable-keyword-types* :test #'tc:ty=))))
                   ;; Resolving an alias can expose a specialization. Select it
                   ;; before committing to the aliased definition's defaults.
                   (when (and owner (not (eq owner (node-rator-name call)))
                              (not (assoc owner locals)))
                     (setf changed t)
                     (return-from lower
                       (funcall *traverse*
                                (apply-specializations
                                 (make-node-application
                                  :type (node-type call) :properties (node-properties call)
                                  :rator (make-node-global-variable :type (node-rator-type call) :value owner)
                                  :rands (node-rands call) :keyword-rands (node-keyword-rands call))
                                 env)
                                expanding locals)))
                   (alexandria:when-let ((result (static-keyword-call
                                                  call template env
                                                  (and owner (not (assoc owner locals))
                                                       (function-declared-inline-p owner env)))))
                     (setf changed t)
                     ;; Defaults can themselves contain arbitrarily deep chains
                     ;; of calls. Select their (possibly specialized) targets
                     ;; without relying on the optimizer's fixed pass limit.
                     (funcall *traverse* (apply-specializations result env) (cons template expanding) locals))))))
      (values (traverse
               node
               (list
                (action (:traverse node-abstraction fn expanding locals)
                  (let ((*refinable-keyword-types*
                          (append (tc:type-variables (node-type fn)) *refinable-keyword-types*)))
                    (make-node-abstraction
                     :type (node-type fn) :vars (node-abstraction-vars fn)
                     :keyword-params (node-abstraction-keyword-params fn)
                     :subexpr (funcall *traverse* (node-abstraction-subexpr fn) expanding locals))))
                (action (:traverse node-let form expanding locals)
                  (let ((scope (append (node-let-bindings form) locals)))
                    (make-node-let
                     :type (node-type form)
                     :bindings (loop :for (name . expr) :in (node-let-bindings form)
                                     :collect (cons name (funcall *traverse* expr expanding scope)))
                     :subexpr (funcall *traverse* (node-let-subexpr form) expanding scope))))
                (action (:traverse node-bind form expanding locals)
                  (let ((value (funcall *traverse* (node-bind-expr form) expanding locals)))
                    (make-node-bind :type (node-type form) :name (node-bind-name form) :expr value
                                    :body (funcall *traverse* (node-bind-body form) expanding
                                                   (acons (node-bind-name form) value locals)))))
                (action (:after node-application) #'lower)
                (action (:after node-direct-application) #'lower))
               nil nil)
              changed))))
