(defpackage #:coalton-impl/analysis/shadowing
  (:documentation "Static analysis pass that warns when lexical bindings shadow global
bindings in the Coalton value environment.")
  (:use
   #:cl)
  (:local-nicknames
   (#:parser #:coalton-impl/parser)
   (#:source #:coalton-impl/source)
   (#:tc #:coalton-impl/typechecker))
  (:export
   #:find-global-shadowing))

(in-package #:coalton-impl/analysis/shadowing)

(defun global-binding-kind (name scheme env)
  "Return a human-readable kind string (`\"constructor\"`, `\"method\"`,
`\"function\"`, or `\"value\"`) for the global binding NAME with optional
type scheme SCHEME in ENV."
  (declare (type symbol name)
           (type (or null tc:ty-scheme) scheme)
           (type tc:environment env)
           (values string &optional))
  (let ((entry (tc:lookup-name env name :no-error t)))
    (cond
      ((or (tc:lookup-constructor env name :no-error t)
           (and entry (eq ':constructor (tc:name-entry-type entry))))
       "constructor")
      ((and entry (eq ':method (tc:name-entry-type entry)))
       "method")
      ((and scheme
            (tc:function-type-p (tc:qualified-ty-type (tc:ty-scheme-type scheme))))
       "function")
      (t
       "value"))))

(defun format-global-name (name)
  "Format the global symbol NAME for diagnostic notes, qualifying it with
its home package when NAME is not interned directly in `*package*`."
  (declare (type symbol name)
           (values string &optional))
  (let ((pkg (symbol-package name)))
    (cond
      ((or (null pkg)
           (eq pkg *package*))
       (symbol-name name))
      (t
       (multiple-value-bind (sym status)
           (find-symbol (symbol-name name) pkg)
         (declare (ignore sym))
         (format nil "~A~A~A"
                 (package-name pkg)
                 (if (eq status ':external) ":" "::")
                 (symbol-name name)))))))

(defun check-binding (name location lexical-env env &key skip-constructor-p)
  "Signal `coalton:shadowing-warning' at LOCATION if NAME is not already
present in LEXICAL-ENV and resolves to a global binding in ENV.

When SKIP-CONSTRUCTOR-P is true, constructors are skipped so match
patterns already diagnosed by `Pattern warning' do not emit a duplicate
warning."
  (declare (type symbol name)
           (type source:location location)
           (type list lexical-env)
           (type tc:environment env)
           (type boolean skip-constructor-p)
           (values null &optional))
  (unless (member name lexical-env :test #'eq)
    (let ((scheme (tc:lookup-value-type env name :no-error t))
          (ctor (tc:lookup-constructor env name :no-error t)))
      (when (and (or scheme ctor)
                 (not (and skip-constructor-p ctor)))
        (source:shadowing-warn
         "Shadowed global variable"
         (source:note location
                      "lexical binding shadows global ~A ~A"
                      (global-binding-kind name scheme env)
                      (format-global-name name))))))
  nil)

(defun check-pattern-bindings (pattern lexical-env env &key skip-match-constructors-p)
  "Check every pattern variable bound by PATTERN (or list of patterns)
against ENV and LEXICAL-ENV, returning the extended lexical environment."
  (declare (type t pattern)
           (type list lexical-env)
           (type tc:environment env)
           (type boolean skip-match-constructors-p)
           (values list &optional))
  (let ((bound nil))
    (labels ((walk (pat skip-ctor-p)
               (etypecase pat
                 (null nil)
                 (list
                  (dolist (elem pat)
                    (walk elem skip-ctor-p)))
                 (parser:pattern-var
                  (let ((name (parser:pattern-var-orig-name pat)))
                    (check-binding name
                                   (source:location pat)
                                   lexical-env
                                   env
                                   :skip-constructor-p skip-ctor-p)
                    (push name bound)))
                 (parser:pattern-binding
                  ;; Pattern-exhaustiveness analysis collapses binding
                  ;; patterns before constructor-name checks, so check
                  ;; the outer alias variable even inside match branches.
                  (walk (parser:pattern-binding-var pat) nil)
                  (walk (parser:pattern-binding-pattern pat) skip-ctor-p))
                 (parser:pattern-constructor
                  (walk (parser:pattern-constructor-patterns pat) skip-ctor-p))
                 ((or parser:pattern-literal parser:pattern-wildcard)
                  nil))))
      (walk pattern skip-match-constructors-p))
    (nreconc bound lexical-env)))

(defun check-keyword-params (keyword-params lexical-env env skip-match-constructors-p)
  "Walk default expressions and check binders for KEYWORD-PARAMS left to
right, returning the extended lexical environment."
  (declare (type parser:keyword-param-list keyword-params)
           (type list lexical-env)
           (type tc:environment env)
           (type boolean skip-match-constructors-p)
           (values list &optional))
  (let ((current-lexical lexical-env))
    (dolist (param keyword-params current-lexical)
      (walk-node (parser:keyword-param-default param)
                 current-lexical
                 env
                 skip-match-constructors-p)
      (let* ((binder (parser:keyword-param-binder param))
             (name (parser:node-variable-name binder)))
        (check-binding name (source:location binder) current-lexical env)
        (push name current-lexical)))))

(defun walk-builder-clauses (clauses lexical-env env skip-match-constructors-p)
  "Walk comprehension CLAUSES sequentially, checking each clause's
expression and binder and returning the final lexical environment."
  (declare (type parser:builder-clause-list clauses)
           (type list lexical-env)
           (type tc:environment env)
           (type boolean skip-match-constructors-p)
           (values list &optional))
  (let ((current-lexical lexical-env))
    (dolist (clause clauses current-lexical)
      (etypecase clause
        (parser:builder-with-clause
         (walk-node (parser:builder-with-clause-expr clause)
                    current-lexical env skip-match-constructors-p)
         (let* ((binder (parser:builder-with-clause-binder clause))
                (name (parser:node-variable-name binder)))
           (check-binding name (source:location binder) current-lexical env)
           (push name current-lexical)))
        (parser:builder-for-clause
         (walk-node (parser:builder-for-clause-expr clause)
                    current-lexical env skip-match-constructors-p)
         (let* ((binder (parser:builder-for-clause-binder clause))
                (name (parser:node-variable-name binder)))
           (check-binding name (source:location binder) current-lexical env)
           (push name current-lexical)))
        (parser:builder-below-clause
         (walk-node (parser:builder-below-clause-expr clause)
                    current-lexical env skip-match-constructors-p)
         (let* ((binder (parser:builder-below-clause-binder clause))
                (name (parser:node-variable-name binder)))
           (check-binding name (source:location binder) current-lexical env)
           (push name current-lexical)))
        (parser:builder-when-clause
         (walk-node (parser:builder-when-clause-expr clause)
                    current-lexical env skip-match-constructors-p))))))

(defun find-global-shadowing (node env &key (skip-match-constructors-p (typep node 'parser:program)))
  "Signal `coalton:shadowing-warning' for lexical bindings in pre-renaming
parser NODE that shadow global bindings in ENV.

When SKIP-MATCH-CONSTRUCTORS-P is true (the default for `parser:program'),
non-alias constructor pattern variables inside `match' branches are skipped
because pattern analysis already reports them as `Pattern warning'."
  (declare (type tc:environment env)
           (type boolean skip-match-constructors-p))
  (walk-node node nil env skip-match-constructors-p)
  (values))

(defgeneric walk-node (node lexical-env env skip-match-constructors-p)
  (:documentation "Traverse pre-renaming parser AST NODE under LEXICAL-ENV,
signaling `coalton:shadowing-warning' for lexical bindings that shadow
global bindings in ENV.")
  (:method ((node null) lexical-env env skip-match-constructors-p)
    (declare (ignore lexical-env env skip-match-constructors-p))
    nil)

  (:method ((nodes list) lexical-env env skip-match-constructors-p)
    (dolist (node nodes)
      (walk-node node lexical-env env skip-match-constructors-p)))

  (:method ((node parser:program) lexical-env env skip-match-constructors-p)
    (walk-node (parser:program-defines node) lexical-env env skip-match-constructors-p)
    (walk-node (parser:program-instances node) lexical-env env skip-match-constructors-p))

  (:method ((node parser:toplevel-define) lexical-env env skip-match-constructors-p)
    (let* ((param-lexical
             (check-pattern-bindings (parser:toplevel-define-params node) lexical-env env))
           (body-lexical
             (check-keyword-params (parser:toplevel-define-keyword-params node)
                                   param-lexical
                                   env
                                   skip-match-constructors-p)))
      (walk-node (parser:toplevel-define-body node)
                 body-lexical
                 env
                 skip-match-constructors-p)))

  (:method ((node parser:toplevel-define-instance) lexical-env env skip-match-constructors-p)
    (unless (parser:toplevel-define-instance-compiler-generated node)
      (walk-node (parser:toplevel-define-instance-methods node)
                 lexical-env
                 env
                 skip-match-constructors-p)))

  (:method ((node parser:instance-method-definition) lexical-env env skip-match-constructors-p)
    (let* ((param-lexical
             (check-pattern-bindings (parser:instance-method-definition-params node)
                                     lexical-env
                                     env))
           (body-lexical
             (check-keyword-params (parser:instance-method-definition-keyword-params node)
                                   param-lexical
                                   env
                                   skip-match-constructors-p)))
      (walk-node (parser:instance-method-definition-body node)
                 body-lexical
                 env
                 skip-match-constructors-p)))

  (:method ((node parser:node-abstraction) lexical-env env skip-match-constructors-p)
    (let* ((param-lexical
             (check-pattern-bindings (parser:node-abstraction-params node) lexical-env env))
           (body-lexical
             (check-keyword-params (parser:node-abstraction-keyword-params node)
                                   param-lexical
                                   env
                                   skip-match-constructors-p)))
      (walk-node (parser:node-abstraction-body node)
                 body-lexical
                 env
                 skip-match-constructors-p)))

  (:method ((node parser:node-body) lexical-env env skip-match-constructors-p)
    (let ((current-lexical lexical-env))
      (dolist (elem (parser:node-body-nodes node))
        (typecase elem
          (parser:node-bind
           (walk-node (parser:node-bind-expr elem)
                      current-lexical env skip-match-constructors-p)
           (setf current-lexical
                 (check-pattern-bindings (parser:node-bind-pattern elem)
                                         current-lexical
                                         env)))
          (parser:node-values-bind
           (walk-node (parser:node-values-bind-expr elem)
                      current-lexical env skip-match-constructors-p)
           (setf current-lexical
                 (check-pattern-bindings (parser:node-values-bind-patterns elem)
                                         current-lexical
                                         env)))
          (t
           (walk-node elem current-lexical env skip-match-constructors-p))))
      (walk-node (parser:node-body-last-node node)
                 current-lexical
                 env
                 skip-match-constructors-p)))

  (:method ((node parser:node-do) lexical-env env skip-match-constructors-p)
    (let ((current-lexical lexical-env))
      (dolist (elem (parser:node-do-nodes node))
        (typecase elem
          (parser:node-do-bind
           (walk-node (parser:node-do-bind-expr elem)
                      current-lexical env skip-match-constructors-p)
           (setf current-lexical
                 (check-pattern-bindings (parser:node-do-bind-pattern elem)
                                         current-lexical
                                         env)))
          (parser:node-bind
           (walk-node (parser:node-bind-expr elem)
                      current-lexical env skip-match-constructors-p)
           (setf current-lexical
                 (check-pattern-bindings (parser:node-bind-pattern elem)
                                         current-lexical
                                         env)))
          (parser:node-values-bind
           (walk-node (parser:node-values-bind-expr elem)
                      current-lexical env skip-match-constructors-p)
           (setf current-lexical
                 (check-pattern-bindings (parser:node-values-bind-patterns elem)
                                         current-lexical
                                         env)))
          (t
           (walk-node elem current-lexical env skip-match-constructors-p))))
      (walk-node (parser:node-do-last-node node)
                 current-lexical
                 env
                 skip-match-constructors-p)))

  (:method ((node parser:node-let) lexical-env env skip-match-constructors-p)
    (cond
      ((parser:node-let-sequential-p node)
       (let ((current-lexical lexical-env))
         (dolist (binding (parser:node-let-bindings node))
           (walk-node (parser:node-let-binding-value binding)
                      current-lexical env skip-match-constructors-p)
           (let* ((name-node (parser:node-let-binding-name binding))
                  (name (parser:node-variable-name name-node)))
             (check-binding name (source:location name-node) current-lexical env)
             (push name current-lexical)))
         (walk-node (parser:node-let-body node)
                    current-lexical
                    env
                    skip-match-constructors-p)))
      (t
       (let ((body-lexical lexical-env))
         (dolist (binding (parser:node-let-bindings node))
           (let* ((name-node (parser:node-let-binding-name binding))
                  (name (parser:node-variable-name name-node)))
             (check-binding name (source:location name-node) lexical-env env)
             (push name body-lexical)))
         (dolist (binding (parser:node-let-bindings node))
           (walk-node (parser:node-let-binding-value binding)
                      body-lexical env skip-match-constructors-p))
         (walk-node (parser:node-let-body node)
                    body-lexical
                    env
                    skip-match-constructors-p)))))

  (:method ((node parser:node-rec) lexical-env env skip-match-constructors-p)
    (let* ((rec-name-node (parser:node-rec-name node))
           (rec-name (parser:node-variable-name rec-name-node)))
      (check-binding rec-name (source:location rec-name-node) lexical-env env)
      (let* ((body-lexical
               (check-pattern-bindings (parser:node-rec-params node)
                                       (cons rec-name lexical-env)
                                       env))
             (outer-lexical
               (append (mapcar (lambda (binding)
                                 (parser:node-variable-name
                                  (parser:node-let-binding-name binding)))
                               (parser:node-rec-bindings node))
                       lexical-env)))
        (dolist (binding (parser:node-rec-bindings node))
          (walk-node (parser:node-let-binding-value binding)
                     outer-lexical env skip-match-constructors-p))
        (walk-node (parser:node-rec-body node)
                   body-lexical
                   env
                   skip-match-constructors-p))))

  (:method ((node parser:node-for) lexical-env env skip-match-constructors-p)
    (cond
      ((parser:node-for-sequential-p node)
       (let ((current-lexical lexical-env))
         (dolist (binding (parser:node-for-bindings node))
           (walk-node (parser:node-for-binding-init binding)
                      current-lexical env skip-match-constructors-p)
           (let* ((name-node (parser:node-for-binding-name binding))
                  (name (parser:node-variable-name name-node)))
             (check-binding name (source:location name-node) current-lexical env)
             (push name current-lexical)))
         (dolist (binding (parser:node-for-bindings node))
           (walk-node (parser:node-for-binding-step binding)
                      current-lexical env skip-match-constructors-p))
         (walk-node (parser:node-for-returns node)
                    current-lexical env skip-match-constructors-p)
         (walk-node (parser:node-for-termination-expr node)
                    current-lexical env skip-match-constructors-p)
         (walk-node (parser:node-for-body node)
                    current-lexical env skip-match-constructors-p)))
      (t
       (let ((loop-lexical lexical-env))
         (dolist (binding (parser:node-for-bindings node))
           (let* ((name-node (parser:node-for-binding-name binding))
                  (name (parser:node-variable-name name-node)))
             (check-binding name (source:location name-node) lexical-env env)
             (push name loop-lexical)))
         (dolist (binding (parser:node-for-bindings node))
           (walk-node (parser:node-for-binding-init binding)
                      loop-lexical env skip-match-constructors-p)
           (walk-node (parser:node-for-binding-step binding)
                      loop-lexical env skip-match-constructors-p))
         (walk-node (parser:node-for-returns node)
                    loop-lexical env skip-match-constructors-p)
         (walk-node (parser:node-for-termination-expr node)
                    loop-lexical env skip-match-constructors-p)
         (walk-node (parser:node-for-body node)
                    loop-lexical env skip-match-constructors-p)))))

  (:method ((node parser:node-dynamic-let) lexical-env env skip-match-constructors-p)
    (dolist (binding (parser:node-dynamic-let-bindings node))
      (walk-node (parser:node-dynamic-binding-value binding)
                 lexical-env env skip-match-constructors-p))
    (walk-node (parser:node-dynamic-let-subexpr node)
               lexical-env env skip-match-constructors-p))

  (:method ((node parser:node-match) lexical-env env skip-match-constructors-p)
    (walk-node (parser:node-match-expr node) lexical-env env skip-match-constructors-p)
    (dolist (branch (parser:node-match-branches node))
      (let ((branch-lexical
              (check-pattern-bindings (parser:node-match-branch-pattern branch)
                                      lexical-env
                                      env
                                      :skip-match-constructors-p skip-match-constructors-p)))
        (walk-node (parser:node-match-branch-body branch)
                   branch-lexical env skip-match-constructors-p))))

  (:method ((node parser:node-catch) lexical-env env skip-match-constructors-p)
    (walk-node (parser:node-catch-expr node) lexical-env env skip-match-constructors-p)
    (dolist (branch (parser:node-catch-branches node))
      (let ((branch-lexical
              (check-pattern-bindings (parser:node-catch-branch-pattern branch)
                                      lexical-env
                                      env)))
        (walk-node (parser:node-catch-branch-body branch)
                   branch-lexical env skip-match-constructors-p))))

  (:method ((node parser:node-resumable) lexical-env env skip-match-constructors-p)
    (walk-node (parser:node-resumable-expr node) lexical-env env skip-match-constructors-p)
    (dolist (branch (parser:node-resumable-branches node))
      (let ((branch-lexical
              (check-pattern-bindings (parser:node-resumable-branch-pattern branch)
                                      lexical-env
                                      env)))
        (walk-node (parser:node-resumable-branch-body branch)
                   branch-lexical env skip-match-constructors-p))))

  (:method ((node parser:node-collection-comprehension) lexical-env env skip-match-constructors-p)
    (let ((final-lexical
            (walk-builder-clauses (parser:node-collection-comprehension-clauses node)
                                  lexical-env
                                  env
                                  skip-match-constructors-p)))
      (walk-node (parser:node-collection-comprehension-head node)
                 final-lexical env skip-match-constructors-p)))

  (:method ((node parser:node-association-comprehension) lexical-env env skip-match-constructors-p)
    (let ((final-lexical
            (walk-builder-clauses (parser:node-association-comprehension-clauses node)
                                  lexical-env
                                  env
                                  skip-match-constructors-p)))
      (walk-node (parser:node-association-comprehension-key node)
                 final-lexical env skip-match-constructors-p)
      (walk-node (parser:node-association-comprehension-value node)
                 final-lexical env skip-match-constructors-p)))

  (:method ((node parser:node-collection-builder) lexical-env env skip-match-constructors-p)
    (walk-node (parser:node-collection-builder-elements node)
               lexical-env env skip-match-constructors-p))

  (:method ((node parser:node-association-builder) lexical-env env skip-match-constructors-p)
    (dolist (entry (parser:node-association-builder-entries node))
      (walk-node (parser:association-entry-key entry)
                 lexical-env env skip-match-constructors-p)
      (walk-node (parser:association-entry-value entry)
                 lexical-env env skip-match-constructors-p)))

  (:method ((node parser:node-progn) lexical-env env skip-match-constructors-p)
    (walk-node (parser:node-progn-body node) lexical-env env skip-match-constructors-p))

  (:method ((node parser:node-type-of) lexical-env env skip-match-constructors-p)
    (walk-node (parser:node-type-of-expr node) lexical-env env skip-match-constructors-p))

  (:method ((node parser:node-unsafe) lexical-env env skip-match-constructors-p)
    (walk-node (parser:node-unsafe-body node) lexical-env env skip-match-constructors-p))

  (:method ((node parser:node-protect) lexical-env env skip-match-constructors-p)
    (walk-node (parser:node-protect-expr node) lexical-env env skip-match-constructors-p)
    (walk-node (parser:node-protect-cleanup node) lexical-env env skip-match-constructors-p))

  (:method ((node parser:node-the) lexical-env env skip-match-constructors-p)
    (walk-node (parser:node-the-expr node) lexical-env env skip-match-constructors-p))

  (:method ((node parser:node-block) lexical-env env skip-match-constructors-p)
    (walk-node (parser:node-block-body node) lexical-env env skip-match-constructors-p))

  (:method ((node parser:node-return) lexical-env env skip-match-constructors-p)
    (walk-node (parser:node-return-expr node) lexical-env env skip-match-constructors-p))

  (:method ((node parser:node-return-from) lexical-env env skip-match-constructors-p)
    (walk-node (parser:node-return-from-expr node) lexical-env env skip-match-constructors-p))

  (:method ((node parser:node-values) lexical-env env skip-match-constructors-p)
    (walk-node (parser:node-values-nodes node) lexical-env env skip-match-constructors-p))

  (:method ((node parser:node-throw) lexical-env env skip-match-constructors-p)
    (walk-node (parser:node-throw-expr node) lexical-env env skip-match-constructors-p))

  (:method ((node parser:node-resume-to) lexical-env env skip-match-constructors-p)
    (walk-node (parser:node-resume-to-expr node) lexical-env env skip-match-constructors-p))

  (:method ((node parser:node-application) lexical-env env skip-match-constructors-p)
    (walk-node (parser:node-application-rator node) lexical-env env skip-match-constructors-p)
    (walk-node (parser:node-application-rands node) lexical-env env skip-match-constructors-p)
    (dolist (arg (parser:node-application-keyword-rands node))
      (walk-node (parser:node-application-keyword-arg-value arg)
                 lexical-env env skip-match-constructors-p)))

  (:method ((node parser:node-or) lexical-env env skip-match-constructors-p)
    (walk-node (parser:node-or-nodes node) lexical-env env skip-match-constructors-p))

  (:method ((node parser:node-and) lexical-env env skip-match-constructors-p)
    (walk-node (parser:node-and-nodes node) lexical-env env skip-match-constructors-p))

  (:method ((node parser:node-if) lexical-env env skip-match-constructors-p)
    (walk-node (parser:node-if-expr node) lexical-env env skip-match-constructors-p)
    (walk-node (parser:node-if-then node) lexical-env env skip-match-constructors-p)
    (walk-node (parser:node-if-else node) lexical-env env skip-match-constructors-p))

  (:method ((node parser:node-when) lexical-env env skip-match-constructors-p)
    (walk-node (parser:node-when-expr node) lexical-env env skip-match-constructors-p)
    (walk-node (parser:node-when-body node) lexical-env env skip-match-constructors-p))

  (:method ((node parser:node-unless) lexical-env env skip-match-constructors-p)
    (walk-node (parser:node-unless-expr node) lexical-env env skip-match-constructors-p)
    (walk-node (parser:node-unless-body node) lexical-env env skip-match-constructors-p))

  (:method ((node parser:node-cond) lexical-env env skip-match-constructors-p)
    (dolist (clause (parser:node-cond-clauses node))
      (walk-node (parser:node-cond-clause-expr clause)
                 lexical-env env skip-match-constructors-p)
      (walk-node (parser:node-cond-clause-body clause)
                 lexical-env env skip-match-constructors-p)))

  (:method ((node parser:node-variable) lexical-env env skip-match-constructors-p)
    (declare (ignore lexical-env env skip-match-constructors-p))
    nil)

  (:method ((node parser:node-accessor) lexical-env env skip-match-constructors-p)
    (declare (ignore lexical-env env skip-match-constructors-p))
    nil)

  (:method ((node parser:node-literal) lexical-env env skip-match-constructors-p)
    (declare (ignore lexical-env env skip-match-constructors-p))
    nil)

  (:method ((node parser:node-integer-literal) lexical-env env skip-match-constructors-p)
    (declare (ignore lexical-env env skip-match-constructors-p))
    nil)

  (:method ((node parser:node-lisp) lexical-env env skip-match-constructors-p)
    (declare (ignore lexical-env env skip-match-constructors-p))
    nil)

  (:method ((node parser:node-break) lexical-env env skip-match-constructors-p)
    (declare (ignore lexical-env env skip-match-constructors-p))
    nil)

  (:method ((node parser:node-continue) lexical-env env skip-match-constructors-p)
    (declare (ignore lexical-env env skip-match-constructors-p))
    nil))
