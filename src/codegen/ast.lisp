(defpackage #:coalton-impl/codegen/ast
  (:use
   #:cl
   #:coalton-impl/codegen/pattern)
  (:local-nicknames
   (#:util #:coalton-impl/util)
   (#:algo #:coalton-impl/algorithm)
   (#:parser #:coalton-impl/parser)
   (#:tc #:coalton-impl/typechecker))
  (:export
   #:node                               ; STRUCT
   #:node-type                          ; READER
   #:copy-node                          ; FUNCTION
   #:node-list                          ; TYPE
   #:binding-list                       ; TYPE
   #:node-literal                       ; STRUCT
   #:make-node-literal                  ; CONSTRUCTOR
   #:node-literal-p                     ; FUNCTION
   #:node-literal-value                 ; READER
   #:node-variable                      ; STRUCT
   #:node-variable-value                ; READER
   #:node-local-variable                ; STRUCT
   #:make-node-local-variable           ; CONSTRUCTOR
   #:node-local-variable-p              ; FUNCTION
   #:node-global-variable               ; STRUCT
   #:make-node-global-variable          ; CONSTRUCTOR
   #:node-global-variable-p             ; FUNCTION
   #:node-dynamic-variable              ; STRUCT
   #:make-node-dynamic-variable         ; CONSTRUCTOR
   #:node-dynamic-variable-p            ; FUNCTION
   #:node-application                   ; STRUCT
   #:make-node-application              ; CONSTRUCTOR
   #:node-application-p                 ; FUNCTION
   #:node-application-properties        ; READER
   #:node-application-rator             ; READER
   #:node-application-rands             ; READER
   #:node-application-keyword-rands     ; READER
   #:node-application-keyword-arg       ; STRUCT
   #:make-node-application-keyword-arg  ; CONSTRUCTOR
   #:node-application-keyword-arg-keyword ; READER
   #:node-application-keyword-arg-value ; READER
   #:node-application-keyword-arg-supplied-p ; READER
   #:keyword-arg-list                   ; TYPE
   #:node-direct-application            ; STRUCT
   #:make-node-direct-application       ; CONSTRUCTOR
   #:node-direct-application-properties ; READER
   #:node-direct-application-rator-type ; READER
   #:node-direct-application-rator      ; READER
   #:node-direct-application-rands      ; READER
   #:node-direct-application-keyword-rands ; READER
   #:node-direct-application-p          ; FUNCTION
   #:node-abstraction                   ; STRUCT
   #:make-node-abstraction              ; CONSTRUCTOR
   #:node-abstraction-vars              ; READER
   #:node-abstraction-keyword-params    ; READER
   #:node-abstraction-subexpr           ; READER
   #:node-abstraction-p                 ; FUNCTION
   #:keyword-param                      ; STRUCT
   #:make-keyword-param                 ; CONSTRUCTOR
   #:keyword-param-keyword              ; READER
   #:keyword-param-var                  ; READER
   #:keyword-param-name                 ; READER
   #:keyword-param-supplied-p-var       ; READER
   #:keyword-param-list                 ; TYPE
   #:node-let                           ; STRUCT
   #:make-node-let                      ; CONSTRUCTOR
   #:node-let-p                         ; FUNCTION
   #:node-let-bindings                  ; READER
   #:node-let-subexpr                   ; READER
   #:node-dynamic-binding               ; STRUCT
   #:make-node-dynamic-binding          ; CONSTRUCTOR
   #:node-dynamic-binding-name          ; READER
   #:node-dynamic-binding-value         ; READER
   #:node-dynamic-binding-list          ; TYPE
   #:node-dynamic-let                   ; STRUCT
   #:make-node-dynamic-let              ; CONSTRUCTOR
   #:node-dynamic-let-p                 ; FUNCTION
   #:node-dynamic-let-bindings          ; READER
   #:node-dynamic-let-subexpr           ; READER
   #:node-lisp                          ; STRUCT
   #:make-node-lisp                     ; CONSTRUCTOR
   #:node-lisp-options                  ; READER
   #:node-lisp-p                        ; FUNCTION
   #:node-lisp-vars                     ; READER
   #:node-lisp-form                     ; READER
   #:node-locally                       ; STRUCT
   #:make-node-locally                  ; CONSTRUCTOR
   #:node-locally-p                     ; FUNCTION
   #:node-locally-noinline-functions    ; READER
   #:node-locally-type-check            ; READER
   #:node-locally-subexpr               ; READER
   #:match-branch                       ; STRUCT
   #:make-match-branch                  ; CONSTRUCTOR
   #:rebuild-match-branch               ; FUNCTION
   #:match-branch-pattern               ; READER
   #:match-branch-body                  ; READER
   #:match-branch-index-equalities      ; READER
   #:branch-list                        ; TYPE
   #:node-match                         ; STRUCT
   #:make-node-match                    ; CONSTRUCTOR
   #:node-match-expr                    ; READER
   #:node-match-branches                ; READER
   #:catch-branch                       ; STRUCT
   #:make-catch-branch                  ; CONSTRUCTOR
   #:catch-branch-exception-type        ; READER
   #:catch-branch-pattern               ; READER
   #:catch-branch-body                  ; READER
   #:catch-branch-list                  ; TYPE
   #:node-protect                       ; STRUCT
   #:make-node-protect                  ; CONSTRUCTOR
   #:node-protect-expr                  ; READER
   #:node-protect-cleanup               ; READER
   #:node-catch                         ; STRUCT
   #:make-node-catch                    ; CONSTRUCTOR
   #:node-catch-in-place-p              ; READER
   #:node-catch-expr                    ; READER
   #:node-catch-branches                ; READER
   #:resumable-branch                   ; STRUCT
   #:make-resumable-branch              ; CONSTRUCTOR
   #:resumable-branch-pattern           ; READER
   #:resumable-branch-body              ; READER
   #:resumable-branch-list              ; TYPE
   #:node-resumable                     ; STRUCT
   #:make-node-resumable                ; CONSTRUCTOR
   #:node-resumable-expr                ; READER
   #:node-resumable-branches            ; READER
   #:node-for-binding                  ; STRUCT
   #:make-node-for-binding             ; CONSTRUCTOR
   #:node-for-binding-name             ; READER
   #:node-for-binding-type             ; READER
   #:node-for-binding-init             ; READER
   #:node-for-binding-step             ; READER
   #:node-for-binding-list             ; TYPE
   #:node-for                          ; STRUCT
   #:make-node-for                     ; CONSTRUCTOR
   #:node-for-bindings                 ; READER
   #:node-for-sequential-p             ; READER
   #:node-for-returns                  ; READER
   #:node-for-termination-kind         ; READER
   #:node-for-termination-expr         ; READER
   #:node-for-body                     ; READER
   #:node-for-label                    ; READER
   #:node-break                         ; STRUCT
   #:make-node-break                    ; CONSTRUCTOR
   #:node-break-label                   ; READER
   #:node-continue                      ; STRUCT
   #:make-node-continue                 ; CONSTRUCTOR
   #:node-continue-label                ; READER
   #:node-seq                           ; STRUCT
   #:make-node-seq                      ; CONSTRUCTOR
   #:node-seq-nodes                     ; READER
   #:node-return-from                   ; STRUCT
   #:make-node-return-from              ; CONSTRUCTOR
   #:node-return-from-name              ; READER
   #:node-return-from-expr              ; READER
   #:node-throw                         ; STRUCT
   #:make-node-throw                    ; CONSTRUCTOR
   #:node-throw-expr                    ; READER
   #:node-resume-to                     ; STRUCT
   #:make-node-resume-to                ; CONSTRUCTOR
   #:node-resume-to-expr                ; READER
   #:node-block                         ; STRUCT
   #:make-node-block                    ; CONSTRUCTOR
   #:node-block-name                    ; READER
   #:node-block-body                    ; READER
   #:node-field                         ; STRUCT
   #:make-node-field                    ; CONSTRUCTOR
   #:node-field-name                    ; READER
   #:node-field-dict                    ; READER
   #:node-field-p                       ; FUNCTION
   #:node-dynamic-extent                ; STRUCT
   #:make-node-dynamic-extent           ; CONSTRUCTOR
   #:node-dynamic-extent-name           ; READER
   #:node-dynamic-extent-node           ; READER
   #:node-dynamic-extent-body           ; READER
   #:node-bind                          ; STRUCT
   #:make-node-bind                     ; CONSTRUCTOR
   #:node-bind-p                        ; FUNCTION
   #:node-bind-name                     ; READER
   #:node-bind-expr                     ; READER
   #:node-bind-body                     ; READER
   #:node-setq                          ; STRUCT
   #:make-node-setq                     ; CONSTRUCTOR
   #:node-setq-p                        ; FUNCTION
   #:node-setq-name                     ; READER
   #:node-setq-expr                     ; READER
   #:node-values                        ; STRUCT
   #:make-node-values                   ; CONSTRUCTOR
   #:zero-values-node                   ; FUNCTION
   #:node-values-p                      ; FUNCTION
   #:node-values-nodes                  ; READER
   #:node-values-bind                   ; STRUCT
   #:make-node-values-bind              ; CONSTRUCTOR
   #:node-values-bind-p                 ; FUNCTION
   #:node-values-bind-vars              ; READER
   #:node-values-bind-expr              ; READER
   #:node-values-bind-body              ; READER
   #:node-variables                     ; FUNCTION
   #:node-binding-sccs                  ; FUNCTION
   #:node-free-p                        ; FUNCTION
   #:node-application-symbol-rator      ; FUNCTION
   #:node-rands                         ; FUNCTION
   #:node-keyword-rands                 ; FUNCTION
   #:keyword-invocation-p               ; FUNCTION
   #:node-rator-name                    ; FUNCTION
   #:node-rator-type                    ; FUNCTION
   #:node-properties                    ; FUNCTION
   ))

;;;;
;;;; Codegen AST - Typed Expression Nodes  
;;;;
;;;; This module defines the Abstract Syntax Tree structures used during code
;;;; generation, after type checking. These nodes include complete type information
;;;; and are optimized for translation to Common Lisp code.
;;;;
;;;; This is the SECOND of two AST systems in the Coalton compiler:
;;;; 1. Parser AST (parser/expression.lisp): Untyped nodes from parsing
;;;; 2. Codegen AST (this module): Typed nodes for code generation
;;;;

(in-package #:coalton-impl/codegen/ast)

;;;
;;; Compiler Backend IR
;;;


(defstruct (node (:conc-name %node-)
                 (:constructor nil)
                 (:copier %copy-node))
  ;; The `type` slot can be accessed by the exported function
  ;; `node-type`.
  (type (util:required 'type) :type tc:ty))

(defun copy-node (node &optional (new-type nil supplied-p))
  "Make a copy of `node`, optionally with a `new-type`."
  (declare (type node node)
           (type (or null tc:ty) new-type)
           (values node &optional))
  (let ((result (%copy-node node)))
    (when supplied-p
      (setf (%node-type result) new-type))
    result))

(defun node-type (node)
  "Get the stored type of `node`."
  (declare (type node node)
           (values tc:ty &optional))
  (%node-type node))

(defmethod make-load-form ((self node) &optional env)
  (make-load-form-saving-slots self :environment env))

(util:define-list-type node-list node-p)

(defun binding-list-p (x)
  (and (alexandria:proper-list-p x)
       (every (lambda (b) (typep b '(cons parser:identifier node))) x)))

(deftype binding-list ()
  '(satisfies binding-list-p))

(defun lisp-coalton-var-alist-p (x)
  (and (alexandria:proper-list-p x)
       (every (lambda (b) (typep b '(cons symbol parser:identifier))) x)))

(deftype lisp-coalton-var-alist ()
  "An association list of cons cells pairing lisp symbols (`symbol`) with
coalton symbols (`parser:identifier`)"
  '(satisfies lisp-coalton-var-alist-p))

(defstruct (node-literal (:include node))
  "Literal values like 1 or \"hello\""
  (value (util:required 'value) :type util:literal-value :read-only t))

(defstruct (node-variable
            (:include node)
            (:constructor nil)
            (:predicate nil))
  "Shared representation for variable references."
  (value (util:required 'value) :type parser:identifier :read-only t))

(defstruct (node-local-variable (:include node-variable))
  "A reference to a local lexically scoped variable.")

(defstruct (node-global-variable (:include node-variable))
  "A reference to a statically known global variable.")

(defstruct (node-dynamic-variable (:include node-variable))
  "A runtime read of a dynamically scoped variable.")

(defstruct keyword-param
  "A keyword parameter in a compiled lambda list."
  ;; The default-resolved binding in the body. Forwarding lambdas have none.
  (name           nil                             :type (or null parser:identifier) :read-only t)
  (keyword        (util:required 'keyword)        :type keyword           :read-only t)
  (var            (util:required 'var)            :type parser:identifier :read-only t)
  (supplied-p-var (util:required 'supplied-p-var) :type parser:identifier :read-only t))

(defmethod make-load-form ((self keyword-param) &optional env)
  (make-load-form-saving-slots self :environment env))

(util:define-list-type keyword-param-list keyword-param-p)

(defstruct node-application-keyword-arg
  "A keyword argument in a compiled call."
  (keyword    (util:required 'keyword)    :type keyword            :read-only t)
  (value      (util:required 'value)      :type node               :read-only t)
  (supplied-p nil                         :type (or null node)     :read-only t))

(defmethod make-load-form ((self node-application-keyword-arg) &optional env)
  (make-load-form-saving-slots self :environment env))

(util:define-list-type keyword-arg-list node-application-keyword-arg-p)

(defstruct (node-application (:include node))
  "Function application (f x). PROPERTIES is an optimizer plist, or NIL for an
unmarked call. NODE-DIRECT-APPLICATION uses the same keys:

  :INLINE T          Request inlining at this call site.
  :NOINLINE T        Prevent Coalton from inlining this call.
  :INLINE-DEFAULT T  Mark a keyword default helper call for bounded inlining:
                     the simplified body must be small and free of Coalton calls.
  :KEYWORD-WORKER TOKEN
                     Mark the call a keyword wrapper makes to its worker or
                     forwarded callee. TOKEN is the symbol naming the first
                     keyword parameter's supplied-p variable, not the callee.
                     Rename it together with that lexical binding."
  (properties (util:required 'properties) :type list      :read-only t)
  (rator      (util:required 'rator)      :type node      :read-only t)
  (rands      (util:required 'rands)      :type node-list :read-only t)
  (keyword-rands nil                      :type keyword-arg-list :read-only t))

(defstruct (node-direct-application (:include node))
  "Fully saturated function application of a known function"
  ;; Preserve the optimizer plist documented on NODE-APPLICATION.
  (properties (util:required 'properties) :type list              :read-only t)
  (rator-type (util:required 'rator-type) :type tc:ty             :read-only t)
  (rator      (util:required 'rator)      :type parser:identifier :read-only t)
  (rands      (util:required 'rands)      :type node-list         :read-only t)
  (keyword-rands nil                      :type keyword-arg-list  :read-only t))

(defstruct (node-abstraction (:include node))
  "Lambda literals (fn (x) x)"
  (vars           (util:required 'vars) :type parser:identifier-list :read-only t)
  (keyword-params nil                    :type keyword-param-list    :read-only t)
  (subexpr        (util:required 'subexpr) :type node               :read-only t))

(defstruct (node-let (:include node))
  "Introduction of local mutually-recursive bindings (let ((x 2)) (+ x x))"
  (bindings (util:required 'bindings) :type binding-list :read-only t)
  (subexpr  (util:required 'subexpr)  :type node         :read-only t))

(defstruct node-dynamic-binding
  "A special-variable binding used by dynamic-bind."
  (name  (util:required 'name)  :type parser:identifier :read-only t)
  (value (util:required 'value) :type node              :read-only t))

(defmethod make-load-form ((self node-dynamic-binding) &optional env)
  (make-load-form-saving-slots self :environment env))

(util:define-list-type node-dynamic-binding-list node-dynamic-binding-p)

(defstruct (node-dynamic-let (:include node))
  "A dynamic scope wrapper implemented with Common Lisp special bindings."
  (bindings (util:required 'bindings) :type node-dynamic-binding-list :read-only t)
  (subexpr  (util:required 'subexpr)  :type node                      :read-only t))

(defstruct (node-lisp (:include node))
  "An embedded lisp form"
  (options nil                   :type list                   :read-only t)
  (vars    (util:required 'vars) :type lisp-coalton-var-alist :read-only t)
  (form    (util:required 'form) :type t                      :read-only t))

(defstruct (node-locally (:include node))
  "Node for the optimizer to use, similar to `cl:locally'."
  (noinline-functions (util:required 'noinline-functions) :type parser:identifier-list :read-only t)
  (type-check nil :type (or null (integer 0 3)) :read-only t)
  (subexpr            (util:required 'subexpr)            :type node                   :read-only t))

(defstruct match-branch
  "A branch of a match expression"
  (pattern (util:required 'pattern) :type pattern :read-only t)
  ;; Adjacent pairs of types equated by the original indexed constructor.
  ;; Scalar replacement retains these when replacing that constructor's test
  ;; with a physical tag test. They are not additional runtime tests.
  (index-equalities nil :type tc:ty-list :read-only t)
  (body    (util:required 'body)    :type node    :read-only t))

(defun rebuild-match-branch (branch &key (pattern (match-branch-pattern branch))
                                         (body (match-branch-body branch)))
  "Copy BRANCH with a replacement pattern or body, retaining its index equalities."
  (make-match-branch :pattern pattern :body body :index-equalities (match-branch-index-equalities branch)))

(defmethod make-load-form ((self match-branch) &optional env)
  (make-load-form-saving-slots self :environment env))

(util:define-list-type branch-list match-branch-p)

(defstruct (node-match (:include node))
  "A pattern matching construct. Uses MATCH-BRANCH to represent branches"
  (expr     (util:required 'expr)     :type node        :read-only t)
  (branches (util:required 'branches) :type branch-list :read-only t))

(defstruct catch-branch
  "A branch of a catch expression."
  ;; EXCEPTION-TYPE is the type caught by a `((the T pat) ...)` branch, or
  ;; NIL when the branch's pattern determines what it catches.
  (exception-type (util:required 'exception-type) :type (or null tc:ty) :read-only t)
  (pattern        (util:required 'pattern)        :type pattern         :read-only t)
  (body           (util:required 'body)           :type node            :read-only t))

(defmethod make-load-form ((self catch-branch) &optional env)
  (make-load-form-saving-slots self :environment env))

(util:define-list-type catch-branch-list catch-branch-p)

(defstruct (node-protect (:include node))
  "Evaluate EXPR, and then CLEANUP however control leaves EXPR."
  (expr    (util:required 'expr)    :type node :read-only t)
  (cleanup (util:required 'cleanup) :type node :read-only t))

(defstruct (node-catch (:include node))
  "An exception-catching construct. Uses CATCH-BRANCH to represent branches.

IN-PLACE-P is true for `handle`, whose branches run where the exception was
thrown, before unwinding. Branches of `catch` run after unwinding."
  (in-place-p (util:required 'in-place-p) :type boolean           :read-only t)
  (expr       (util:required 'expr)       :type node              :read-only t)
  (branches   (util:required 'branches)   :type catch-branch-list :read-only t))

(defstruct resumable-branch
  "A branch of a resumable expression."
  (pattern (util:required 'pattern) :type pattern :read-only t)
  (body    (util:required 'body)    :type node    :read-only t))

(defmethod make-load-form ((self resumable-branch) &optional env)
  (make-load-form-saving-slots self :environment env))

(util:define-list-type resumable-branch-list resumable-branch-p)

(defstruct (node-resumable (:include node))
  "A construct for continuing from a non-stack-unwinding transfer of control. 
   Uses RESUMABLE-BRANCH to represent branches"
  (expr     (util:required 'expr)     :type node                  :read-only t)
  (branches (util:required 'branches) :type resumable-branch-list :read-only t))


(defstruct node-for-binding
  "A single `for` variable with an initializer and optional step expression."
  (name (util:required 'name) :type parser:identifier :read-only t)
  (type (util:required 'type) :type tc:ty             :read-only t)
  (init (util:required 'init) :type node              :read-only t)
  (step nil                   :type (or null node)    :read-only t))

(defmethod make-load-form ((self node-for-binding) &optional env)
  (make-load-form-saving-slots self :environment env))

(util:define-list-type node-for-binding-list node-for-binding-p)

(defstruct (node-for (:include node))
  "A labelled imperative `for` with explicit bindings and step expressions."
  (label            (util:required 'label)            :type keyword                         :read-only t)
  (bindings         (util:required 'bindings)         :type node-for-binding-list          :read-only t)
  (sequential-p     nil                               :type boolean                         :read-only t)
  (returns          nil                               :type (or null node)                  :read-only t)
  (termination-kind nil                               :type (member nil :while :until :repeat) :read-only t)
  (termination-expr nil                               :type (or null node)                  :read-only t)
  (body             (util:required 'body)             :type node                            :read-only t))

(defstruct (node-break (:include node))
  "A break statement used to exit a `for`."
  (label (util:required 'label) :type keyword :read-only t))

(defstruct (node-continue (:include node))
  "A continue statement used to skip to the next iteration of a `for`."
  (label (util:required 'label) :type keyword :read-only t))

(defstruct (node-seq (:include node))
  "A series of statements to be executed sequentially"
  (nodes (util:required 'nodes) :type node-list :read-only t))

(defstruct (node-return-from (:include node))
  "A return statement, used for explicit returns in functions"
  (name (util:required 'name) :type symbol :read-only t)
  (expr (util:required 'expr) :type node   :read-only t))

(defstruct (node-throw (:include node))
  "A node that throws an exception, its argument."
  (expr (util:required 'expr) :type node :read-only t))

(defstruct (node-resume-to (:include node))
  "A node that invokes a resumption, if any exists."
  (expr (util:required 'expr) :type node :read-only t))

(defstruct (node-block (:include node))
  "A return target, used for explicit returns in functions"
  (name (util:required 'node) :type symbol :read-only t)
  (body (util:required 'body) :type node   :read-only t))

(defstruct (node-field (:include node))
  "Accessing a superclass on a typeclass dictionary"
  (name (util:required 'name) :type parser:identifier :read-only t)
  (dict (util:required 'dict) :type node              :read-only t))

(defstruct (node-dynamic-extent (:include node))
  "A single stack allocated binding"
  (name (util:required 'name) :type parser:identifier :read-only t)
  (node (util:required 'node) :type node              :read-only t)
  (body (util:required 'body) :type node              :read-only t))

(defstruct (node-bind (:include node))
  "A single non-recursive binding"
  (name (util:required 'name) :type parser:identifier :read-only t)
  (expr (util:required 'expr) :type node              :read-only t)
  (body (util:required 'body) :type node              :read-only t))

(defstruct (node-setq (:include node))
  "Assignment to a mutable local lexical variable"
  (name (util:required 'name) :type parser:identifier :read-only t)
  (expr (util:required 'expr) :type node              :read-only t))

(defstruct (node-values (:include node))
  "Produce multiple values."
  (nodes (util:required 'nodes) :type node-list :read-only t))

(defstruct (node-values-bind (:include node))
  "Bind multiple values and evaluate body."
  (vars (util:required 'vars) :type parser:identifier-list :read-only t)
  (expr (util:required 'expr) :type node                   :read-only t)
  (body (util:required 'body) :type node                   :read-only t))

;;;
;;; Functions
;;;

(defun zero-values-node ()
  (make-node-values :type (tc:output-types-result-type nil) :nodes nil))

(defun node-binding-sccs (bindings &optional env)
  "Returns a list of SCCs ordered from least to most depended on.
When ENV is supplied, references to worker entrypoint symbols are attributed
to their owning binding in BINDINGS."
  (declare (type binding-list bindings)
           (type (or null tc:environment) env))

  (let ((owner-table (make-hash-table :test #'eq)))
    (loop :for (name . _) :in bindings
          :do (setf (gethash name owner-table) name)
              (when env
                (let ((entry (tc:lookup-function env name :no-error t)))
                  (when entry
                    (dolist (spec (tc:function-env-entry-entrypoints entry))
                      (setf (gethash (tc:entrypoint-spec-symbol spec) owner-table)
                            name))))))
    (algo:tarjan-scc
     (loop :for (name . node) :in bindings
           :collect (cons name
                          (let ((deps nil))
                            (dolist (var (node-variables node))
                              (alexandria:when-let ((owner (gethash var owner-table)))
                                (pushnew owner deps :test #'eq)))
                            (when env
                              (let ((entry (tc:lookup-function env name :no-error t)))
                                (when entry
                                  (dolist (spec (tc:function-env-entry-entrypoints entry))
                                    (let ((worker-node (tc:lookup-code env
                                                                       (tc:entrypoint-spec-symbol spec)
                                                                       :no-error t)))
                                      (when worker-node
                                        (dolist (var (node-variables worker-node))
                                          (alexandria:when-let ((owner (gethash var owner-table)))
                                            (pushnew owner deps :test #'eq)))))))))
                            deps))))))

(defun node-rands (node)
  (declare (type (or node-application node-direct-application))
           (values node-list &optional))

  (etypecase node
    (node-direct-application
     (node-direct-application-rands node))

    (node-application
     (node-application-rands node))))

(defun node-keyword-rands (node)
  (declare (type (or node-application node-direct-application) node)
           (values keyword-arg-list &optional))
  (etypecase node
    (node-application (node-application-keyword-rands node))
    (node-direct-application (node-direct-application-keyword-rands node))))

(defun keyword-invocation-p (node)
  "Distinguish a saturated keyword call (including one with every key omitted)
from binding dictionaries to produce a keyword-bearing function value."
  (let ((type (node-rator-type node))
        (n (length (node-rands node))))
    (and (typep type 'tc:function-ty)
         (tc:function-ty-keyword-input-types type)
         (= n (tc:function-input-arity type))
         (or (node-keyword-rands node)
             (not (tc:function-type-p (node-type node)))
             (not (tc:ty= (node-type node) (tc:function-remove-arguments type n)))))))

(defun node-rator-name (node)
  "Return the stable local or global callee name when it is known."
  (declare (type (or node-application node-direct-application))
           (values (or null parser:identifier) &optional))

  (etypecase node
    (node-direct-application
     (node-direct-application-rator node))

    (node-application
     (typecase (node-application-rator node)
       ((or node-local-variable node-global-variable)
        (node-variable-value (node-application-rator node)))
       (t
        nil)))))

(defun node-rator-type (node)
  (declare (type (or node-application node-direct-application))
           (values tc:ty &optional))

  (etypecase node
    (node-direct-application
     (node-direct-application-rator-type node))

    (node-application
     (node-type (node-application-rator node)))))

(defun node-properties (node)
  "Return the optimizer plist of NODE. See NODE-APPLICATION for its keys and values."
  (declare (type (or node-application node-direct-application))
           (values list &optional))

  (etypecase node
    (node-direct-application
     (node-direct-application-properties node))

    (node-application
     (node-application-properties node))))
