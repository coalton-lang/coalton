;;;
;;;; Type inference for toplevel definitions and expressions. The
;;;; implementation is based on the paper "Typing Haskell in Haskell"
;;;; by Jones.
;;;;
;;;; This implementation makes use of two insights. The first is that
;;;; by renaming all local bindings the names of variables will never
;;;; conflict, so bindings can be stored in a hash table and variable
;;;; shadowing can be ignored entirely. The second is that the "base
;;;; environment" that stores type types of bindings from previous
;;;; compiler invocations will never contain any free variables. This
;;;; allows skipping searching the base environment for type variables
;;;; and applying substitutions to it.
;;;;

(defpackage #:coalton-impl/typechecker/define
  (:use
   #:cl
   #:coalton-impl/typechecker/base
   #:coalton-impl/typechecker/parse-type
   #:coalton-impl/typechecker/pattern
   #:coalton-impl/typechecker/expression
   #:coalton-impl/typechecker/traverse
   #:coalton-impl/typechecker/toplevel
   #:coalton-impl/typechecker/accessor
   #:coalton-impl/typechecker/tc-env)
  (:local-nicknames
   (#:source #:coalton-impl/source)
   (#:util #:coalton-impl/util)
   (#:algo #:coalton-impl/algorithm)
   (#:parser #:coalton-impl/parser)
   (#:source #:coalton-impl/source)
   (#:tc #:coalton-impl/typechecker/stage-1)
   (#:type-string #:coalton-impl/typechecker/type-string)
   (#:types #:coalton-impl/typechecker/types)
   (#:redef #:coalton-impl/redef-detection)
   (#:settings #:coalton-impl/settings))
  (:export
   #:infer-expression-type              ; FUNCTION
   #:infer-expl-binging-type            ; FUNCTION
   #:check-bindings-for-invalid-recursion ; FUNCTION
   #:attach-explicit-binding-type       ; FUNCTION
   #:with-fundep-errors                 ; MACRO
   ))

(in-package #:coalton-impl/typechecker/define)

(defstruct (return-block-info
            (:constructor make-return-block-info (&key type first-return)))
  (type (util:required 'type) :type tc:ty              :read-only t)
  (first-return nil            :type (or null cons)    :read-only nil))

(defparameter *return-blocks* nil)
(defvar *gadt-return-targets* nil
  "Enclosing blocks whose return types must be checked under the current pattern evidence.")
(defvar *enclosing-predicates* nil
  "Dictionaries supplied by enclosing declarations, in the current branch's types.")
(defstruct branch-result-choice
  (type (util:required 'type) :type tc:ty :read-only t)
  (candidates (util:required 'candidates) :type tc:ty-list :read-only t)
  (node (util:required 'node) :type node :read-only t))

(defstruct branch-result-scope
  (choices nil :type list))

(defstruct branch-predicate-obligation
  (predicate (util:required 'predicate) :type tc:ty-predicate :read-only t)
  (givens (util:required 'givens) :type tc:ty-predicate-list :read-only t)
  (evidence (util:required 'evidence) :type tc:substitution-list :read-only t)
  (hidden nil :type tc:tyvar-list :read-only t))

(defstruct branch-predicate-scope
  (givens nil :type tc:ty-predicate-list :read-only t)
  (variables nil :type tc:tyvar-list :read-only t)
  (obligations nil :type list)
  (refinements nil :type list))

(defvar *branch-predicate-scopes* nil
  "Result-dependent dictionary checks owned by enclosing explicit bindings.")

(defvar *retain-unproved-branch-result-predicates* t
  "Allow result-only retention when the result belongs to an explicit callable.")

(defvar *enclosing-pattern-existentials* nil
  "Existential scopes that retained result obligations must not escape.")

(defvar *enclosing-constructor-predicates* nil
  "True when an enclosing pattern branch introduced constructor-local predicates.")

(defvar *existential-origins* nil
  "Maps existential skolem tyvar-id to (CONSTRUCTOR-NAME . PATTERN-LOCATION).")

(defvar *branch-result-scope* nil
  "Collects constraints on ambiguous result components until their use sites are known.")
(defvar *enclosing-index-evidence* nil
  "Enclosing index equalities available when a nested match returns a value.")
(defvar *return-result-contexts* nil
  "Synthesized return results paired with checking contexts, not solver equations.")

(declaim (type (or null hash-table) *pre-inferred-builder-items*))
(defvar *pre-inferred-builder-items* nil
  "Maps builder element nodes to their already inferred (TYPE PREDS ACCESSORS NODE).")

(declaim (type (or null parser:node) *direct-values-node*))
(defparameter *direct-values-node* nil)

(declaim (type (or null tc:ty-list) *direct-values-output-types*))
(defparameter *direct-values-output-types* nil)

(declaim (type (or null tc:environment) *type-string-environment*))
(defparameter *type-string-environment* nil)

(defun %type-string-environment (env)
  (typecase env
    (null
     nil)
    (tc-env
     (tc-env-env env))
    (t
     env)))

(defun parse-the-type-annotation (annotation env)
  (declare (type parser:qualified-ty annotation)
           (type tc-env env)
           (values tc:qualified-ty tc:tyvar-list boolean &optional))
  (multiple-value-bind (qual-ty explicit-tvars explicit-p)
      (parse-qualified-type-info annotation (tc-env-parser-env env))
    (when (and (tc:qualified-ty-predicates qual-ty)
               (not explicit-p))
      (tc-error "Invalid type annotation"
                (tc-note annotation
                         "`the` annotations cannot include predicate contexts without an explicit `forall`")))
    (values qual-ty explicit-tvars explicit-p)))

(defmacro with-type-string-environment ((env) &body body)
  `(let ((*type-string-environment*
           (or *type-string-environment*
               (%type-string-environment ,env)))
         (*existential-origins*
           (or *existential-origins*
               (make-hash-table :test #'eql))))
     ,@body))

(defun type-object-string (object &optional env)
  (let ((settings:*coalton-print-unicode* nil))
    (type-string:type-to-string object
                                (or (%type-string-environment env)
                                    *type-string-environment*))))

(defun return-block-info (name)
  (declare (type symbol name)
           (values return-block-info &optional))
  (or (cdr (assoc name *return-blocks* :test #'eq))
      (util:coalton-bug "Unknown return target ~S during type inference" name)))

(defun error-ambiguous-pred (pred)
  (declare (type tc:ty-predicate pred))

  (unless (tc:type-variables pred)
    (return-from error-ambiguous-pred (error-unknown-pred pred)))

  (unless (source:location pred)
    (util:coalton-bug "Predicate ~S does not have source information" pred))

  (tc-error "Ambiguous predicate"
            (tc-note pred "Ambiguous predicate ~A"
                     (type-object-string pred))))

(defun error-unknown-pred (pred)
  (declare (type tc:ty-predicate pred))

  (unless (source:location pred)
    (util:coalton-bug "Predicate ~S does not have source information" pred))

  (tc-error "Unknown instance"
            (tc-note pred "Unknown instance ~A"
                     (type-object-string pred))))

(defun error-fundep-nontermination (condition location env)
  "Report CONDITION at its first predicate with source information, or at LOCATION."
  (declare (type tc:fundep-nontermination condition)
           (type source:location location))
  (let* ((preds (tc:fundep-nontermination-preds condition))
         (located-pred (find-if #'source:location preds)))
    (tc-error "Functional dependency improvement does not terminate"
              (tc-location (if located-pred
                               (source:location located-pred)
                               location)
                           "improving ~{~A~^, ~} with functional dependencies does not reach a fixed point"
                           (mapcar (lambda (pred)
                                     (type-object-string pred env))
                                   preds)))))

(defun error-context-fundep-conflict (condition location env)
  "Report CONDITION at one of its predicates with source information, or at LOCATION."
  (declare (type tc:context-fundep-conflict condition)
           (type source:location location))
  (let* ((first-pred (tc:context-fundep-conflict-first-pred condition))
         (second-pred (tc:context-fundep-conflict-second-pred condition))
         (located-pred (find-if #'source:location (list second-pred first-pred))))
    (with-shared-type-names ()
      (tc-error "Context conflicts with functional dependencies"
                (tc-location (if located-pred
                                 (source:location located-pred)
                                 location)
                             "the predicates ~A and ~A conflict with functional dependencies"
                             (type-object-string first-pred env)
                             (type-object-string second-pred env))))))

(defmacro with-fundep-errors ((location env) &body body)
  "Report errors from solving functional dependencies in BODY as type errors
at LOCATION, unless the predicates involved have their own locations."
  (let ((condition (gensym "CONDITION")))
    `(handler-case (progn ,@body)
       (tc:fundep-nontermination (,condition)
         (error-fundep-nontermination ,condition ,location ,env))
       (tc:context-fundep-conflict (,condition)
         (error-context-fundep-conflict ,condition ,location ,env)))))

(defun standard-expression-type-mismatch-error (node subs expected-type ty)
  "Utility for signalling a type-mismatch error in INFER-EXPRESSION-TYPE"
  (with-shared-type-names ()
    (tc-error "Type mismatch"
              (tc-note node "Expected type '~A' but got '~A'"
                       (type-object-string (tc:apply-substitution subs expected-type))
                       (type-object-string (tc:apply-substitution subs ty))))))

(defun required-builder-symbol (package-name symbol-name)
  (or (first (util:find-symbol? symbol-name package-name))
      (util:coalton-bug "Unable to find builder helper symbol ~A::~A"
                        package-name
                        symbol-name)))

(defun make-parser-variable-node (name location)
  (parser:make-node-variable
   :name name
   :location location))

(defun make-parser-integer-literal-node (value location)
  (parser:make-node-integer-literal
   :value value
   :location location))

(defun make-parser-pattern-var (name location)
  (parser:make-pattern-var
   :name name
   :orig-name name
   :location location))

(defun make-parser-body (last-node)
  (parser:make-node-body
   :nodes nil
   :last-node last-node))

(defun make-parser-zero-values-node (location)
  (parser:make-node-values
   :nodes nil
   :location location))

(defun make-parser-application (rator rands location &optional (keyword-rands nil))
  (parser:make-node-application
   :rator rator
   :rands rands
   :keyword-rands keyword-rands
   :location location))

(defun builder-call-node (package-name symbol-name args location)
  "Build a parser application node that calls PACKAGE-NAME::SYMBOL-NAME with ARGS."
  (make-parser-application
   (make-parser-variable-node (required-builder-symbol package-name symbol-name) location)
   args
   location))

(defun make-builder-size-node (size location)
  (declare (type alexandria:non-negative-fixnum size))
  (make-parser-integer-literal-node size location))

(defun make-builder-size-hint-node (size location)
  (declare (type (or null alexandria:non-negative-fixnum) size))
  (if size
      (builder-call-node "COALTON/CLASSES" "SOME"
                         (list (make-builder-size-node size location))
                         location)
      (make-parser-variable-node (required-builder-symbol "COALTON/CLASSES" "NONE")
                                 location)))

(defun make-builder-proxy-node (location)
  (make-parser-variable-node (required-builder-symbol "COALTON/TYPES" "PROXY")
                             location))

(defun with-builder-proxy-node (location body)
  (declare (type source:location location)
           (type function body)
           (values parser:node &optional))
  (let* ((proxy-name (gensym "BUILDER-PROXY-"))
         (proxy-node (make-parser-variable-node proxy-name location))
         (fn-node (parser:make-node-abstraction
                   :params (list (make-parser-pattern-var proxy-name location))
                   :keyword-params nil
                   :body (make-parser-body (funcall body proxy-node))
                   :location location)))
    (make-parser-application fn-node
                             (list (make-builder-proxy-node location))
                             location)))

(defun leading-builder-for-clause (clauses)
  (declare (type list clauses)
           (values (or null parser:builder-for-clause) &optional))
  (let ((clause (first clauses)))
    (and clause
         (typep clause 'parser:builder-for-clause)
         clause)))

(defun with-leading-builder-size-hint (clauses location body)
  (declare (type list clauses)
           (type source:location location)
           (type function body)
           (values parser:node &optional))
  (let ((leading-for (leading-builder-for-clause clauses)))
    (if (null leading-for)
        (funcall body (make-builder-size-hint-node nil location) nil)
        (let* ((clause-location (source:location leading-for))
               (source-name (gensym "BUILDER-SOURCE-"))
               (source-node (make-parser-variable-node source-name clause-location))
               (iter-node (builder-call-node "COALTON/ITERATOR" "INTO-ITER"
                                             (list source-node)
                                             clause-location))
               (size-hint-node (builder-call-node "COALTON/ITERATOR" "SIZE-HINT"
                                                  (list iter-node)
                                                  clause-location)))
          (parser:make-node-let
           :bindings (list
                      (parser:make-node-let-binding
                       :name source-node
                       :value (parser:builder-for-clause-expr leading-for)
                       :location clause-location))
           :declares nil
           :body (make-parser-body
                  (funcall body
                           size-hint-node
                           (list (cons leading-for source-node))))
           :location clause-location)))))

(defun desugar-builder-clauses-to-parser-node (clauses state base-form
                                               &optional replacements)
  (if (endp clauses)
      (funcall base-form state)
      (let ((clause (first clauses)))
        (typecase clause
          (parser:builder-with-clause
            (parser:make-node-let
             :bindings (list
                        (parser:make-node-let-binding
                         :name (parser:builder-with-clause-binder clause)
                         :value (parser:builder-with-clause-expr clause)
                         :location (source:location clause)))
             :declares nil
             :body (make-parser-body
                    (desugar-builder-clauses-to-parser-node
                     (rest clauses)
                     state
                     base-form
                     replacements))
             :location (source:location clause)))
          (parser:builder-when-clause
            (parser:make-node-if
             :expr (parser:builder-when-clause-expr clause)
             :then (desugar-builder-clauses-to-parser-node
                    (rest clauses)
                    state
                    base-form
                    replacements)
             :else state
             :location (source:location clause)))
          (parser:builder-for-clause
            (let* ((clause-location (source:location clause))
                   (for-expr (or (cdr (assoc clause replacements :test #'eq))
                                 (parser:builder-for-clause-expr clause)))
                   (state-name (gensym "COLL-STATE-"))
                   (state-node (make-parser-variable-node state-name clause-location))
                   (body-node (desugar-builder-clauses-to-parser-node
                               (rest clauses)
                               state-node
                               base-form
                               replacements))
                   (fn-node (parser:make-node-abstraction
                             :params (list (make-parser-pattern-var state-name clause-location)
                                           (make-parser-pattern-var
                                            (parser:node-variable-name (parser:builder-for-clause-binder clause))
                                            (source:location (parser:builder-for-clause-binder clause))))
                             :keyword-params nil
                             :body (make-parser-body body-node)
                             :location clause-location)))
              (builder-call-node "COALTON/ITERATOR" "FOLD!"
                                 (list fn-node
                                       state
                                       (builder-call-node "COALTON/ITERATOR" "INTO-ITER"
                                                          (list for-expr)
                                                          clause-location))
                                 clause-location)))
          (parser:builder-below-clause
            (let* ((clause-location (source:location clause))
                   (initial-state-name (gensym "COLL-INITIAL-STATE-"))
                   (initial-state-node (make-parser-variable-node initial-state-name clause-location))
                   (state-name (gensym "COLL-STATE-"))
                   (state-node (make-parser-variable-node state-name clause-location))
                   (limit-name (gensym "COLL-LIMIT-"))
                   (limit-node (make-parser-variable-node limit-name clause-location))
                   (index-name (parser:node-variable-name (parser:builder-below-clause-binder clause)))
                   (index-location (source:location (parser:builder-below-clause-binder clause)))
                   (index-node (make-parser-variable-node index-name index-location)))
              (make-parser-application
               (parser:make-node-abstraction
                :params (list (make-parser-pattern-var initial-state-name clause-location))
                :keyword-params nil
                :body (make-parser-body
                       (parser:make-node-for
                        :label :builder-below
                        :bindings
                        (list
                         (parser:make-node-for-binding
                          :name state-node
                          :init initial-state-node
                          :step (desugar-builder-clauses-to-parser-node
                                 (rest clauses)
                                 state-node
                                 base-form
                                 replacements)
                          :location clause-location)
                         (parser:make-node-for-binding
                          :name index-node
                          :init (make-parser-integer-literal-node 0 index-location)
                          :step (builder-call-node "COALTON/MATH/ARITH" "1+"
                                                   (list index-node)
                                                   index-location)
                          :location index-location)
                         (parser:make-node-for-binding
                          :name limit-node
                          :init (parser:builder-below-clause-expr clause)
                          :location clause-location))
                        :declares nil
                        :returns state-node
                        :termination-kind :while
                        :termination-expr (builder-call-node "COALTON/CLASSES" "<"
                                                             (list index-node limit-node)
                                                             clause-location)
                        :body (make-parser-body
                               (make-parser-zero-values-node clause-location))
                        :location clause-location))
                :location clause-location)
               (list state)
               clause-location)))
          (t
            (util:coalton-bug "Unexpected builder clause ~S" clause))))))

(defun desugar-parser-builder-node (node)
  (typecase node
    (parser:node-collection-builder
      (let* ((elements (parser:node-collection-builder-elements node))
             (location (source:location node)))
        (with-builder-proxy-node
            location
          (lambda (proxy-node)
            (let* ((size (make-builder-size-node (length elements) location))
                   (builder-state
                     (loop :with state := (builder-call-node "COALTON/CLASSES"
                                                            "BEGIN-COLLECTION-BUILDER"
                                                            (list proxy-node size)
                                                            location)
                           :for element :in elements
                           :for index :from 0
                           :do (setf state
                                     (builder-call-node
                                      "COALTON/CLASSES"
                                      "ADJOIN-TO-COLLECTION-BUILDER"
                                      (list proxy-node
                                            state
                                            (make-builder-size-node index (source:location element))
                                            element)
                                      (source:location element)))
                           :finally (return state))))
              (builder-call-node "COALTON/CLASSES" "FINALIZE-COLLECTION-BUILDER"
                                 (list proxy-node builder-state)
                                 location))))))
    (parser:node-association-builder
      (let* ((entries (parser:node-association-builder-entries node))
             (location (source:location node)))
        (with-builder-proxy-node
            location
          (lambda (proxy-node)
            (let* ((size (make-builder-size-node (length entries) location))
                   (builder-state
                     (loop :with state := (builder-call-node "COALTON/CLASSES"
                                                            "BEGIN-ASSOCIATION-BUILDER"
                                                            (list proxy-node size)
                                                            location)
                           :for entry :in entries
                           :for index :from 0
                           :do (setf state
                                     (builder-call-node
                                      "COALTON/CLASSES"
                                      "ADJOIN-TO-ASSOCIATION-BUILDER"
                                      (list proxy-node
                                            state
                                            (make-builder-size-node index (source:location entry))
                                            (parser:association-entry-key entry)
                                            (parser:association-entry-value entry))
                                      (source:location entry)))
                           :finally (return state))))
              (builder-call-node "COALTON/CLASSES" "FINALIZE-ASSOCIATION-BUILDER"
                                 (list proxy-node builder-state)
                                 location))))))
    (parser:node-collection-comprehension
      (let ((location (source:location node))
            (clauses (parser:node-collection-comprehension-clauses node))
            (head (parser:node-collection-comprehension-head node)))
        (with-leading-builder-size-hint
         clauses
         location
          (lambda (size-hint replacements)
            (let ((head-location (source:location head)))
              (with-builder-proxy-node
                  location
                (lambda (proxy-node)
                  (builder-call-node "COALTON/CLASSES" "FINALIZE-COLLECTION-COMPREHENSION"
                                     (list
                                      proxy-node
                                      (desugar-builder-clauses-to-parser-node
                                       clauses
                                       (builder-call-node "COALTON/CLASSES"
                                                          "BEGIN-COLLECTION-COMPREHENSION"
                                                          (list proxy-node size-hint)
                                                          location)
                                       (lambda (state)
                                         (builder-call-node
                                          "COALTON/CLASSES"
                                          "ADJOIN-TO-COLLECTION-COMPREHENSION"
                                          (list proxy-node state head)
                                          head-location))
                                       replacements))
                                     location))))))))
    (parser:node-association-comprehension
      (let ((location (source:location node))
            (clauses (parser:node-association-comprehension-clauses node)))
        (with-leading-builder-size-hint
         clauses
         location
          (lambda (size-hint replacements)
            (with-builder-proxy-node
                location
              (lambda (proxy-node)
                (builder-call-node "COALTON/CLASSES" "FINALIZE-ASSOCIATION-COMPREHENSION"
                                   (list
                                    proxy-node
                                    (desugar-builder-clauses-to-parser-node
                                     clauses
                                     (builder-call-node "COALTON/CLASSES"
                                                        "BEGIN-ASSOCIATION-COMPREHENSION"
                                                        (list proxy-node size-hint)
                                                        location)
                                     (lambda (state)
                                       (builder-call-node
                                        "COALTON/CLASSES"
                                        "ADJOIN-TO-ASSOCIATION-COMPREHENSION"
                                        (list proxy-node
                                              state
                                              (parser:node-association-comprehension-key node)
                                              (parser:node-association-comprehension-value node))
                                        location))
                                     replacements))
                                   location)))))))
    (t
      (util:coalton-bug "Cannot desugar non-builder node ~S" node))))

(defun homogeneous-builder-item-error (kind expected-type actual-type current-node first-node)
  (with-shared-type-names ()
   (tc-error (ecase kind
              (:collection "Collection element type mismatch")
              (:association-key "Association key type mismatch")
              (:association-value "Association value type mismatch"))
            (tc-note current-node
                     (ecase kind
                       (:collection
                        "collection elements must all have the same type; expected '~A' but got '~A'")
                       (:association-key
                        "association keys must all have the same type; expected '~A' but got '~A'")
                       (:association-value
                        "association values must all have the same type; expected '~A' but got '~A'"))
                     (type-object-string expected-type)
                     (type-object-string actual-type))
            (tc-secondary-note first-node
                               (ecase kind
                                 (:collection "earlier element here")
                                 (:association-key "earlier key here")
                                 (:association-value "earlier value here"))))))

(defun check-homogeneous-builder-items (kind items subs env)
  (declare (type list items)
           (type tc:substitution-list subs)
           (type tc-env env)
           (values tc:substitution-list &optional))
  (let ((shared-ty (tc:make-variable))
        (first-node nil))
    (dolist (item items subs)
      (multiple-value-bind (item-ty preds accessors typed-item subs_)
          (infer-expression-type item (tc:make-variable) subs env)
        (setf subs subs_)
        ;; The desugared builder contains ITEM itself; reuse this inference
        ;; there instead of checking ITEM (and its binders) a second time.
        (when *pre-inferred-builder-items*
          (setf (gethash item *pre-inferred-builder-items*)
                (list item-ty preds accessors typed-item)))
        (handler-case
            (setf subs (tc:unify subs shared-ty item-ty))
          (tc:coalton-internal-type-error ()
            (homogeneous-builder-item-error kind
                                            (tc:apply-substitution subs shared-ty)
                                            (tc:apply-substitution subs item-ty)
                                            item
                                            first-node)))
        (unless first-node
          (setf first-node item))))))

(defun monadic-type-parts (ty)
  "Split monadic type TY, written (:m :a), into :m and :a.

Substitution turns ((Arrow :r) :a) into the function type (:r -> :a), so
unary function types are split into (Arrow :r) and :a."
  (declare (type tc:ty ty)
           (values tc:ty tc:ty &optional))
  (if (and (typep ty 'tc:function-ty)
           (tc:function-ty-positional-input-types ty))
      (values (tc:make-tapp :from tc:*arrow-type* :to (tc:function-type-from ty))
              (tc:function-type-to ty))
      (values (tc:tapp-from ty) (tc:tapp-to ty))))

(defun values-result-type (component-types)
  (declare (type tc:ty-list component-types)
           (values tc:ty &optional))
  (tc:output-types-result-type component-types))

(defun zero-result-type ()
  (declare (values tc:ty &optional))
  (tc:output-types-result-type nil))

(defun zero-result-type-p (type)
  (declare (type tc:ty type)
           (values boolean &optional))
  (and (typep type 'tc:result-ty)
       (null (tc:result-ty-output-types type))))

(defun direct-call-output-context (node expected-type)
  (declare (type parser:node node)
           (type tc:ty expected-type)
           (values boolean (or null tc:ty-list) &optional))
  (cond
    ((eq node *direct-values-node*)
     (values t *direct-values-output-types*))
    (t
     ;; Preserve the surrounding expression's full output context when
     ;; resolving an unknown callee type.  This allows local recursive
     ;; functions and other tyvar-valued operators to retain Void and
     ;; multi-value returns instead of collapsing back to an ordinary
     ;; single-value placeholder.
     (values t (tc:multiple-value-output-types expected-type)))))

(defun function-keyword-entry (type keyword)
  (declare (type tc:function-ty type)
           (type keyword keyword)
           (values (or null tc:keyword-ty-entry) &optional))
  (find keyword
        (tc:function-ty-keyword-input-types type)
        :key #'tc:keyword-ty-entry-keyword
        :test #'eq))

(defun keyword-entry-sort-key (entry)
  (declare (type tc:keyword-ty-entry entry)
           (values string &optional))
  (symbol-name (tc:keyword-ty-entry-keyword entry)))

(defun normalize-keyword-entries (entries)
  (declare (type list entries)
           (values tc:keyword-ty-entry-list &optional))
  (sort (copy-list entries)
        #'string<
        :key #'keyword-entry-sort-key))

(defun rebuild-function-type (template positional-input-types keyword-input-types keyword-open-p output-types)
  (declare (type tc:function-ty template)
           (type tc:ty-list positional-input-types)
           (type list keyword-input-types)
           (type boolean keyword-open-p)
           (type (or null tc:ty-list) output-types)
           (values tc:function-ty &optional))
  (tc:make-function-ty
   :alias (tc:ty-alias template)
   :positional-input-types positional-input-types
   :keyword-input-types (normalize-keyword-entries keyword-input-types)
   :keyword-open-p keyword-open-p
   :origin (and keyword-open-p (tc:function-ty-origin template))
   :output-types output-types))

(defun extend-function-type-keywords (type new-entries)
  (declare (type tc:function-ty type)
           (type list new-entries)
           (values tc:function-ty &optional))
  (let ((entries (copy-list (tc:function-ty-keyword-input-types type))))
    (dolist (entry new-entries)
      (unless (function-keyword-entry type (tc:keyword-ty-entry-keyword entry))
        (push entry entries)))
    (tc:make-function-ty
     :alias (tc:ty-alias type)
     :positional-input-types (tc:function-ty-positional-input-types type)
     :keyword-input-types (normalize-keyword-entries entries)
     :keyword-open-p (tc:function-ty-keyword-open-p type)
     :origin (when (tc:function-ty-keyword-open-p type)
               (tc:make-variable))
     :output-types (tc:function-ty-output-types type))))

(defun project-function-type-keywords (type keyword-entries keyword-open-p)
  (declare (type tc:function-ty type)
           (type list keyword-entries)
           (type boolean keyword-open-p)
           (values tc:function-ty &optional))
  (rebuild-function-type type
                         (tc:function-ty-positional-input-types type)
                         keyword-entries
                         keyword-open-p
                         (tc:function-ty-output-types type)))

(defun maybe-update-local-function-type (env node type)
  "Refine a locally-bound function's type when keyword extension discovers new
keywords at a call site.  Only updates schemes that still contain free type
variables (i.e., unresolved placeholders from let-bound lambdas).  Monomorphic
schemes and already-quantified schemes are left alone -- their types are fully
determined and must not be widened."
  (declare (type tc-env env)
           (type parser:node node)
           (type tc:function-ty type)
           (values null))
  (when (typep node 'parser:node-variable)
    (let* ((name (parser:node-variable-name node))
           (scheme (gethash name (tc-env-ty-table env))))
      (when (and scheme
                 (tc:type-variables scheme))
        (tc-env-replace-type env name (tc:to-scheme type)))))
  nil)

(defun extend-function-type-in-substitutions (subs old-type new-type)
  "Bind OLD-TYPE's open-function origin to NEW-TYPE in SUBS.

Extending a keyword-open function type with newly discovered keywords produces
a new type with a fresh origin. Binding OLD-TYPE's origin variable to NEW-TYPE
causes APPLY-SUBSTITUTION to upgrade every occurrence of OLD-TYPE."
  (declare (type tc:substitution-list subs)
           (type tc:function-ty old-type new-type)
           (values tc:substitution-list &optional))
  (let ((old-origin (tc:function-ty-origin old-type)))
    (if (and old-origin
             (not (and (tc:function-ty-origin new-type)
                       (tc:ty= old-origin (tc:function-ty-origin new-type)))))
        (tc:compose-substitution-lists
         (list (tc:make-substitution :from old-origin :to new-type))
         subs)
        subs)))

(defun body-return-block-node (body)
  "Return BODY's outer return block when BODY is exactly a single block wrapper.

BODY may be either a parser NODE-BODY or a typed NODE-BODY."
  (declare (type (or parser:node-body node-body) body)
           (values (or null parser:node-block node-block) &optional))
  (etypecase body
    (parser:node-body
     (and (null (parser:node-body-nodes body))
          (typep (parser:node-body-last-node body) 'parser:node-block)
          (parser:node-body-last-node body)))
    (node-body
     (and (null (node-body-nodes body))
          (typep (node-body-last-node body) 'node-block)
          (node-body-last-node body)))))

(defun merge-keyword-prefix-nodes-into-body (prefix-nodes body)
  (declare (type list prefix-nodes)
           (type node-body body)
           (values node-body &optional))
  (if (null prefix-nodes)
      body
      (let ((outer-block (body-return-block-node body)))
        (if outer-block
            (let ((inner-body (node-block-body outer-block)))
              (make-node-body
               :nodes nil
               :last-node
               (make-node-block
                :type (node-type outer-block)
                :location (source:location outer-block)
                :name (node-block-name outer-block)
                :body (make-node-body
                       :nodes (append prefix-nodes (node-body-nodes inner-body))
                       :last-node (node-body-last-node inner-body)))))
            (make-node-body
             :nodes (append prefix-nodes (node-body-nodes body))
             :last-node (node-body-last-node body))))))

(defun infer-keyword-params (keyword-params expected-keyword-table subs env)
  "Infer types for keyword parameters and their defaults.

Each keyword's default is checked before the binder is added to the local
environment, ensuring sequential visibility (later defaults can reference
earlier keywords, but not themselves).

The returned predicate list has fresh cons cells and may be destructively combined."
  (declare (type parser:keyword-param-list keyword-params)
           (type hash-table expected-keyword-table)
           (type tc:substitution-list subs)
           (type tc-env env)
           (values list tc:keyword-ty-entry-list list
                   tc:ty-predicate-list accessor-list
                   tc:substitution-list &optional))
  (let ((typed-keyword-params nil)
        (keyword-entry-types nil)
        (keyword-prefix-nodes nil)
        (reversed-preds nil)
        (accessors nil))
    (dolist (param keyword-params)
      (let* ((binder (parser:keyword-param-binder param))
             (binder-name (parser:node-variable-name binder))
             (key (parser:keyword-src-name (parser:keyword-param-keyword param)))
             (expected-entry (gethash key expected-keyword-table))
             (visible-ty (or (and expected-entry
                                  (tc:keyword-ty-entry-type expected-entry))
                             (tc:make-variable)))
             (present-name (gensym "KW-PRESENT-"))
             (value-name (gensym "KW-VALUE-"))
             (location (source:location param)))
        (multiple-value-bind (default-ty preds_ accessors_ default-node subs_)
            (infer-expression-type (parser:keyword-param-default param)
                                   visible-ty
                                   subs
                                   env)
          (declare (ignore default-ty))
          (setf subs subs_)
          (setf visible-ty (tc:apply-substitution subs visible-ty))
          ;; Add the keyword binder to the local environment only after
          ;; its default has been checked, so later defaults can see it.
          (tc-env-add-variable env binder-name)
          (tc-env-replace-type env binder-name (tc:to-scheme visible-ty))
          (push (make-keyword-param
                 :name binder-name
                 :keyword key
                 :value-var value-name
                 :supplied-p-var present-name)
                typed-keyword-params)
          (push (tc:make-keyword-ty-entry
                 :keyword key
                 :type visible-ty)
                keyword-entry-types)
          (push (make-node-bind
                 :pattern (typed-pattern-var binder-name visible-ty (source:location binder))
                 :expr (make-node-if
                        :type (tc:qualify nil visible-ty)
                        :location location
                        :expr (typed-node-variable present-name tc:*boolean-type* location)
                        :then (typed-node-variable value-name visible-ty location)
                        :else default-node)
                 :location location)
                keyword-prefix-nodes)
          ;; Child predicate lists may also be stored on typed nodes.
          (setf reversed-preds (revappend preds_ reversed-preds))
          (setf accessors (append accessors accessors_)))))
    (values typed-keyword-params keyword-entry-types keyword-prefix-nodes
            (nreverse reversed-preds) accessors subs)))

(defun resolve-tyvar-application-type (fun-ty node expected-type subs
                                       positional-rands keyword-rands)
  "When a function application's operator is a type variable, construct a fresh
function type matching the call site shape and unify it with the operator."
  (declare (type tc:tyvar fun-ty)
           (type parser:node node)
           (type tc:ty expected-type)
           (type tc:substitution-list subs)
           (type list positional-rands keyword-rands)
           (values tc:function-ty tc:substitution-list &optional))
  (multiple-value-bind (has-output-context-p output-types)
      (direct-call-output-context node (tc:apply-substitution subs expected-type))
    (declare (ignore has-output-context-p))
    (let* ((new-froms (loop :repeat (length positional-rands)
                            :collect (tc:make-variable)))
           (new-keywords (loop :for arg :in keyword-rands
                               :collect (tc:make-keyword-ty-entry
                                         :keyword (parser:keyword-src-name
                                                   (parser:node-application-keyword-arg-keyword arg))
                                         :type (tc:make-variable))))
           ;; keyword-open-p is an inference artifact, not a definition
           ;; property: it marks call sites where the callee may accept
           ;; additional keywords discovered later during unification.
           ;; Calls that mention no keywords stay closed so that
           ;; function-value coercion can accept callee values carrying
           ;; additional optional keywords without requiring exact match.
           (keyword-open-p (consp keyword-rands))
           (new-ty (tc:make-function-ty
                    :positional-input-types new-froms
                    :keyword-input-types (normalize-keyword-entries new-keywords)
                    :keyword-open-p keyword-open-p
                    :origin (when keyword-open-p (tc:make-variable))
                    :output-types output-types)))
      (setf subs (tc:unify subs fun-ty new-ty))
      (values (tc:apply-substitution subs new-ty) subs))))

(defun coerce-function-value-type (actual-type expected-type subs)
  "Coerce a function value's type to match an expected function type.

A function value can be viewed through any interface that uses a subset of its
optional keywords.  For example, a function of type (A &key (:x B) (:y C) -> D)
is usable where (A &key (:x B) -> D) is expected -- the :y keyword is simply
hidden from the caller's view.

For each keyword the expected-type mentions:
  - If actual-type already has it, include it in the visible interface.
  - If actual-type is keyword-open, extend it with a fresh type variable.
  - Otherwise, signal a unification error.

Both types are then PROJECTED to only the shared keyword interface (with
keyword-open-p=nil) before unification.  The projections are closed views,
not the original types.

Returns four values:
  1. Updated substitution list
  2. The visible expected-type (projected to shared keywords, closed)
  3. The effective actual-type (full type, possibly extended with new keywords)
  4. Boolean: whether a runtime wrapper is needed (currently always nil)"
  (declare (type tc:function-ty actual-type expected-type)
           (type tc:substitution-list subs)
           (values tc:substitution-list tc:function-ty tc:function-ty boolean &optional))
  (let ((effective-type actual-type)
        (actual-visible-entries nil)
        (expected-visible-entries nil))
    (dolist (expected-entry (tc:function-ty-keyword-input-types expected-type))
      (let ((actual-entry (function-keyword-entry effective-type
                                                 (tc:keyword-ty-entry-keyword expected-entry))))
        (cond
          (actual-entry
           (push (tc:make-keyword-ty-entry
                  :keyword (tc:keyword-ty-entry-keyword actual-entry)
                  :type (tc:keyword-ty-entry-type actual-entry))
                 actual-visible-entries)
           (push expected-entry expected-visible-entries))
          ((tc:function-ty-keyword-open-p effective-type)
           (setf effective-type
                 (extend-function-type-keywords effective-type (list expected-entry)))
           (push expected-entry actual-visible-entries)
           (push expected-entry expected-visible-entries))
          (t
           (error 'tc:unification-error :type1 actual-type :type2 expected-type)))))
    (let* ((visible-actual-type
             (project-function-type-keywords effective-type
                                             (nreverse actual-visible-entries)
                                             nil))
           (visible-expected-type
             (project-function-type-keywords expected-type
                                             (nreverse expected-visible-entries)
                                             nil))
           (subs (tc:unify subs visible-expected-type visible-actual-type)))
      (values subs
              (the tc:function-ty (tc:apply-substitution subs visible-expected-type))
              (the tc:function-ty (tc:apply-substitution subs effective-type))
              nil))))

(defun typed-node-variable (name type location)
  (declare (type symbol name)
           (type tc:ty type)
           (type source:location location)
           (values node-variable &optional))
  (make-node-variable
   :type (tc:qualify nil type)
   :location location
   :name name))

(defun typed-pattern-var (name type location)
  (declare (type symbol name)
           (type tc:ty type)
           (type source:location location)
           (values pattern-var &optional))
  (make-pattern-var
   :type (tc:qualify nil type)
   :location location
   :name name
   :orig-name name))

(defun ensure-no-duplicate-function-parameters (patterns keyword-params)
  (declare (type parser:pattern-list patterns)
           (type parser:keyword-param-list keyword-params))
  (let ((seen (make-hash-table :test #'eq)))
    (dolist (pat (parser:pattern-variables patterns))
      (let ((name (parser:pattern-var-name pat)))
        (when (gethash name seen)
          (tc-error "Duplicate parameters name"
                    (tc-note (gethash name seen) "first parameter here")
                    (tc-note pat "second parameter here")))
        (setf (gethash name seen) pat)))
    (dolist (param keyword-params)
      (let* ((binder (parser:keyword-param-binder param))
             (name (parser:node-variable-name binder)))
        (when (gethash name seen)
          (tc-error "Duplicate parameters name"
                    (tc-note (gethash name seen) "first parameter here")
                    (tc-note binder "second parameter here")))
        (setf (gethash name seen) binder)))))

(defun exported-symbol-p (symbol)
  (declare (type symbol symbol)
           (values boolean &optional))
  (let ((package (symbol-package symbol)))
    (and package
         (eq (nth-value 1 (find-symbol (symbol-name symbol) package))
             ':external))))

(defun check-exported-defines-have-declares (defines dec-table)
  (declare (type toplevel-define-list defines)
           (type hash-table dec-table))
  (loop :for define :in defines
        :for name-node := (toplevel-define-name define)
        :for name := (node-variable-name name-node)
        :when (and (exported-symbol-p name)
                   (not (gethash name dec-table)))
          :do (let ((note
                      (tc-note name-node
                               "exported definition ~S has no corresponding declare; this will become an error in a future Coalton release"
                               name)))
                (if settings:*coalton-deprecation-warnings-as-errors*
                    (tc-error "Exported definition without declaration" note)
                    (source:deprecation-warn "Exported definition without declaration" note)))))

(defun inferred-node-output-types (type node)
  (declare (type tc:ty type)
           (type t node)
           (values (or null tc:ty-list) &optional))
  (let ((output-arity (node-output-arity node)))
    (cond
      ((zerop output-arity)
       nil)
      ((typep type 'tc:result-ty)
       (copy-list (tc:result-ty-output-types type)))
      (t
       (list type)))))

;;;
;;; Entrypoint
;;;

(defun toplevel-define (defines declares env)
  "Entrypoint for typechecking a group of parsed defines and declares."
  (declare (type parser:toplevel-define-list defines)
           (type parser:toplevel-declare-list declares)
           (type tc:environment env)
           (values toplevel-define-list tc:environment))

  ;; Ensure that all defines are in the current package
  (check-package defines
                 (alexandria:compose #'parser:node-variable-name
                                     #'parser:toplevel-define-name)
                 (alexandria:compose #'source:location
                                     #'parser:toplevel-define-name))

  ;; Ensure that there are no duplicate definitions
  (check-duplicates
   defines
   (alexandria:compose #'parser:node-variable-name #'parser:toplevel-define-name)
   (lambda (first second)
     (tc-error "Duplicate definition"
               (tc-note (parser:toplevel-define-name first)
                        "first definition here")
               (tc-note (parser:toplevel-define-name second)
                        "second definition here"))))

  ;; Ensure that there are no duplicate declarations
  (check-duplicates
   declares
   (alexandria:compose #'parser:identifier-src-name #'parser:toplevel-declare-name)
   (lambda (first second)
     (tc-error "Duplicate declaration"
               (tc-note (parser:toplevel-declare-name first)
                        "first declaration here")
               (tc-note (parser:toplevel-declare-name second)
                        "second declaration here"))))

  ;; Ensure that each declaration has an associated definition
  (loop :with def-table
          := (loop :with table := (make-hash-table :test #'eq)

                   :for def :in defines
                   :for name := (parser:node-variable-name
                                 (parser:toplevel-define-name def))

                   :do (setf (gethash name table) def)

                   :finally (return table))

        :for declare :in declares
        :for name := (parser:identifier-src-name (parser:toplevel-declare-name declare))

        :unless (gethash name def-table)
          :do (tc-error "Orphan declaration"
                        (tc-note (parser:toplevel-declare-name declare)
                                 "declaration does not have an associated definition")))

  (let ((dec-table (make-hash-table :test #'eq))

        (tc-env (make-tc-env :env env)))

    (loop :for declare :in declares
          :for name := (parser:identifier-src-name (parser:toplevel-declare-name declare))
          :for ty := (parser:toplevel-declare-type declare)
          :do (setf (gethash name dec-table) ty))

    ;; Infer binding types, returning the typed nodes.
    (multiple-value-bind (preds accessors binding-nodes subs)
        (infer-bindings-type defines dec-table nil tc-env)
      (assert (null preds))
      (assert (null accessors))

      (check-exported-defines-have-declares binding-nodes dec-table)

      ;; Check types and update environment
      (when (catch 'redef:abort-redef
              (handler-bind
                  ((redef:incompatible-redefinition
                     (lambda (c)
                       (declare (ignore c))
                       (when settings:*auto-continue-redefinition*
                         (let ((restart (find-restart 'redef:continue-anyway)))
                           (when restart
                             (invoke-restart restart)))))))
                (loop :for define :in defines
                      :for name := (parser:node-variable-name (parser:binding-name define))
                      :for scheme := (tc:remove-source-info (gethash name (tc-env-ty-table tc-env)))

                      :when (tc:type-variables scheme)
                        :do (util:coalton-bug "Scheme ~S should not have any free type variables." scheme)

                      ;; Check for incompatible redefinition before updating environment
                      :do (let ((old-type (tc:lookup-value-type env name :no-error t)))
                            (when old-type
                              (unless (redef:types-compatible-p old-type scheme)
                                (let ((affected (redef:find-affected-functions name)))
                                  (when affected
                                    (redef:raise-redefinition-error
                                     :function-name name
                                     :old-type old-type
                                     :new-type scheme
                                     :affected-functions affected
                                     :environment env))))))

                          (setf env (tc:set-value-type env name scheme))

                          (setf env (tc:set-name env name (tc:make-name-entry
                                                           :name name
                                                           :type :value
                                                           :docstring (source:docstring define)
                                                           :location (source:location define))))

                      :if (parser:toplevel-define-orig-params define)
                        :do (setf env (tc:set-function-source-parameter-names
                                       env
                                       name
                                       (parser:toplevel-define-orig-params define)))
                      :else
                        :if (tc:lookup-function-source-parameter-names env name)
                          :do (setf env (tc:unset-function-source-parameter-names env name))))
              nil)
        (return-from toplevel-define (values nil env)))

      (let ((binding-function-table
              (loop :with table := (make-hash-table :test #'eq)
                    :for binding :in binding-nodes
                    :for name := (node-variable-name (toplevel-define-name binding))
                    :do (setf (gethash name table) (typed-binding-function-p binding))
                    :finally (return table))))
        (check-bindings-for-invalid-recursion
         defines
         (tc-env-env tc-env)
         :binding-function-p
         (lambda (binding)
           (gethash (parser:node-variable-name (parser:binding-name binding))
                    binding-function-table))))

      ;; Record dependencies
      (loop :for define :in defines
            :for name := (parser:node-variable-name (parser:binding-name define))
            :do (redef:record-dependencies name define env :renamed t))

      (values
       (tc:apply-substitution subs binding-nodes)
       env))))

;;;
;;; Expression Type Inference
;;;

(defun exception-type-p (inferred-ty env)
  (alexandria:when-let* ((ty-name (if (types:tycon-p inferred-ty)
                                      (types:tycon-name inferred-ty)
                                      nil))
                         (entry   (tc:lookup-type (tc-env-env env) ty-name)))
    (tc:type-entry-exception-p entry)))

(defun resumption-type-p (inferred-ty env)
  (alexandria:when-let* ((ty-name (if (types:tycon-p inferred-ty)
                                      (types:tycon-name inferred-ty)
                                      nil))
                         (entry   (tc:lookup-type (tc-env-env env) ty-name)))
    (tc:type-entry-resumption-p entry)))

(defun lisp-error-type (env)
  "Return the standard library's `LispError` type, or NIL if it is not yet defined."
  (declare (type tc-env env)
           (values (or null tc:ty) &optional))
  (alexandria:when-let* ((name (lisp-error-type-name))
                         (entry (tc:lookup-type (tc-env-env env) name :no-error t)))
    (tc:type-entry-type entry)))

(defun parse-catch-exception-type (type name env)
  "Parse TYPE, the type in a `((the TYPE pat) ...)` branch of a `catch` or
`handle` expression, and ensure that it denotes an exception type. NAME is
the operator of the expression, used in error messages."
  (declare (type parser:ty type)
           (type string name)
           (type tc-env env)
           (values tc:ty &optional))
  ;; Exception types have no parameters, and a handler cannot test type
  ;; arguments at runtime, so the caught type must be fully known.
  (when (parser:collect-type-variables type)
    (tc-error (format nil "Invalid ~A type" name)
              (tc-note type "the caught type cannot contain type variables")))
  (let ((ty (parse-type type (tc-env-parser-env env))))
    (unless (exception-type-p ty env)
      (tc-error (format nil "Invalid ~A type" name)
                (tc-note type "type '~A' is not an exception type"
                         (type-object-string ty env))))
    ty))

(defun node-output-arity (node)
  (declare (type t node)
           (values fixnum &optional))
  (typecase node
    (node-body
      (node-output-arity (node-body-last-node node)))
    (node
      (tc:multiple-value-output-arity
       (tc:qualified-ty-type (node-type node))))
    (t
      1)))

(defun reflect-expression-type-scheme (node subs env)
  (declare (type parser:node node)
           (type tc:substitution-list subs)
           (type tc-env env)
           (values tc:ty-scheme node tc:substitution-list &optional))
  ;; TYPE-OF reports internal type errors from inferring its expression as
  ;; type mismatches, so report errors from functional dependencies here.
  (with-fundep-errors ((source:location node) env)
    ;; The operand can use lexical givens, but its result and outstanding
    ;; predicates belong to the reflected scheme, not to the enclosing callable.
    (let* ((global (tc-env-env env))
           (proofs (make-branch-predicate-scope :givens *enclosing-predicates*))
           (*branch-predicate-scopes* (list proofs))
           ;; A scheme may describe an already-open skolem. Only openings
           ;; inside the operand must be discharged before capturing it.
           (*enclosing-pattern-existentials* nil)
           (*retain-unproved-branch-result-predicates* nil)
           (*branch-result-scope* (make-branch-result-scope))
           (*return-result-contexts* nil))
      (multiple-value-bind (ty preds accessors operand subs)
          (infer-expression-type node (tc:make-variable :kind tc:+kstar+ :allow-result-p t) subs env)
        (labels ((wanted (&key final)
                   (let ((ordinary (tc:apply-substitution subs preds))
                         (deferred (resolve-branch-result-predicates proofs subs global :defer-hidden (not final))))
                     ;; Keep ordinary predicates during FD improvement. Once
                     ;; types are fixed, omit those proved at the reflection site.
                     (when (and final ordinary *enclosing-predicates*)
                       (let ((givens (tc:refine-given-superclasses
                                      global (tc:apply-substitution subs *enclosing-predicates*))))
                         (setf ordinary (remove-if (lambda (p) (tc:entail global givens p)) ordinary))))
                     (if deferred (append ordinary deferred) ordinary)))
                 (solve-fields ()
                   (loop
                     (setf subs (nth-value 1 (tc:solve-fundeps global (wanted) subs)))
                     (unless accessors (return))
                     (multiple-value-bind (remaining field-subs)
                         (solve-accessors (tc:apply-substitution subs accessors) global)
                       (setf accessors remaining)
                       (unless field-subs (return))
                       (setf subs (tc:compose-substitution-lists field-subs subs))))))
          ;; A field can determine which spelling of a projected result is
          ;; needed; conversely a completed choice can expose a receiver.
          (solve-fields)
          (when (branch-result-scope-choices *branch-result-scope*)
            (setf subs (solve-branch-result-choices *branch-result-scope* subs))
            (solve-fields))
          (when accessors
            (tc:tc-error "Ambiguous accessor"
                         (source:note (first accessors) "accessor is ambiguous")))
          (let* ((residual (remove-if (lambda (p) (null (tc:solve-fundeps global (list p) subs)))
                                      (tc:reduce-context global (wanted :final t) subs)))
                 (qual-ty (tc:qualify residual (tc:apply-substitution subs ty))))
            (values (tc:remove-source-info (tc:quantify (tc:type-variables qual-ty) qual-ty))
                    (finalize-branch-result-node operand proofs subs)
                    subs)))))))

(defun rec-node-bindings-independent-p (node)
  "Return true when REC's synthetic outer init bindings do not depend on each
other, so they can be inferred monomorphically before the recursive body."
  (declare (type parser:node-rec node)
           (values boolean &optional))
  (let ((names (mapcar (alexandria:compose #'parser:node-variable-name
                                           #'parser:node-let-binding-name)
                       (parser:node-rec-bindings node))))
    (every (lambda (binding)
             (null
              (intersection
               names
               (parser:collect-referenced-variable-names binding)
               :test #'eq)))
           (parser:node-rec-bindings node))))

(defun rec-node-inner-binding (node)
  "Build the parser let-binding for REC's local recursive function."
  (declare (type parser:node-rec node)
           (values parser:node-let-binding &optional))
  (parser:make-node-let-binding
   :name (parser:node-rec-name node)
   :value (parser:make-node-abstraction
           :params (parser:node-rec-params node)
           :keyword-params nil
           :body (parser:node-rec-body node)
           :location (source:location node))
   :location (source:location node)))

(defun validate-local-bindings (bindings declares context)
  "Validate a LET, REC, or LOOP binding group and return its declaration types."
  (declare (type (or parser:node-let-binding-list parser:node-for-binding-list) bindings)
           (type parser:node-let-declare-list declares)
           (type (member :let :rec :loop) context)
           (values hash-table &optional))
  (let ((def-table (make-hash-table :test #'eq))
        (dec-table (make-hash-table :test #'eq))
        (binding-name (ecase context
                        ((:let :rec) #'parser:node-let-binding-name)
                        (:loop #'parser:node-for-binding-name))))
    (loop :for binding :in bindings
          :for binder := (funcall binding-name binding)
          :for name := (parser:node-variable-name binder)
          :for previous := (gethash name def-table)
          :do (when previous
                (cond
                  ((eq context :let)
                   ;; LET historically reports whole bindings in source order.
                   (let ((first previous)
                         (second binding))
                     (unless (source:location< (source:location first)
                                               (source:location second))
                       (psetf first second second first))
                     (tc-error "Duplicate definition in let"
                               (tc-note first "first definition here")
                               (tc-note second "second definition here"))))
                  (t
                   (tc-error (format nil "Duplicate binding in ~(~A~)" context)
                             (tc-note binder "second definition here")
                             (tc-note (funcall binding-name previous)
                                      "first definition here")))))
              (setf (gethash name def-table) binding))

    (loop :for declare :in declares
          :for name := (parser:node-variable-name (parser:node-let-declare-name declare))
          :if (gethash name dec-table)
            :do (tc-error (format nil "Duplicate declaration in ~(~A~)" context)
                          (tc-note (parser:node-let-declare-name declare)
                                   "second declaration here")
                          (tc-note (parser:node-let-declare-name
                                    (gethash name dec-table))
                                   "first declaration here"))
          :else
            :do (setf (gethash name dec-table) declare))

    (loop :for declare :in declares
          :for name := (parser:node-variable-name (parser:node-let-declare-name declare))
          :unless (gethash name def-table)
            :do (tc-error (format nil "Orphan declare in ~(~A~)" context)
                          (tc-note (parser:node-let-declare-name declare)
                                   (if (eq context :loop)
                                       "declaration does not have an associated loop binding"
                                       "declaration does not have an associated definition")))
          :do (setf (gethash name dec-table) (parser:node-let-declare-type declare)))
    dec-table))

(defun rec-node-tail-violation (node)
  "Return the first non-tail use of REC's recursive operator, or NIL."
  (declare (type parser:node-rec node)
           (values (or null parser:node) &optional))
  (let ((rec-name (parser:node-variable-name (parser:node-rec-name node))))
    (labels
        ((check-keyword-param (param)
           (declare (type parser:keyword-param param)
                    (values (or null parser:node) &optional))
           (check-node (parser:keyword-param-default param) nil))

         (check-body-element (elem tailp)
           (declare (type parser:node-body-element elem)
                    (type boolean tailp)
                    (values (or null parser:node) &optional))
           (typecase elem
             (parser:node-bind
              (check-node (parser:node-bind-expr elem) nil))
             (parser:node-values-bind
              (check-node (parser:node-values-bind-expr elem) nil))
             (parser:node
              (check-node elem tailp))))

         (check-body (body tailp)
           (declare (type parser:node-body body)
                    (type boolean tailp)
                    (values (or null parser:node) &optional))
           (or (loop :for elem :in (parser:node-body-nodes body)
                     :for bad := (check-body-element elem nil)
                     :when bad :return bad)
               (check-node (parser:node-body-last-node body) tailp)))

         (check-association-entry (entry)
           (declare (type parser:association-entry entry)
                    (values (or null parser:node) &optional))
           (or (check-node (parser:association-entry-key entry) nil)
               (check-node (parser:association-entry-value entry) nil)))

         (check-builder-clause (clause)
           (declare (type parser:builder-clause clause)
                    (values (or null parser:node) &optional))
           (etypecase clause
             (parser:builder-with-clause
              (check-node (parser:builder-with-clause-expr clause) nil))
             (parser:builder-for-clause
              (check-node (parser:builder-for-clause-expr clause) nil))
             (parser:builder-below-clause
              (check-node (parser:builder-below-clause-expr clause) nil))
             (parser:builder-when-clause
              (check-node (parser:builder-when-clause-expr clause) nil))))

         (check-variable-ref (var)
           (declare (type parser:node-variable var)
                    (values (or null parser:node-variable) &optional))
           (and (eq rec-name (parser:node-variable-name var))
                var))

         (check-node (node tailp)
           (declare (type parser:node node)
                    (type boolean tailp)
                    (values (or null parser:node) &optional))
           (typecase node
             ((or parser:node-accessor
                  parser:node-literal
                  parser:node-integer-literal
                  parser:node-break
                  parser:node-continue)
              nil)

             (parser:node-variable
              (check-variable-ref node))

             (parser:node-type-of
              (check-node (parser:node-type-of-expr node) nil))

             (parser:node-abstraction
              (or (loop :for param :in (parser:node-abstraction-keyword-params node)
                        :for bad := (check-keyword-param param)
                        :when bad :return bad)
                  (check-body (parser:node-abstraction-body node) nil)))

             (parser:node-let
              (or (loop :for binding :in (parser:node-let-bindings node)
                        :for bad := (check-node (parser:node-let-binding-value binding) nil)
                        :when bad :return bad)
                  (check-body (parser:node-let-body node) tailp)))

             (parser:node-rec
              (or (loop :for binding :in (parser:node-rec-bindings node)
                        :for bad := (check-node (parser:node-let-binding-value binding) nil)
                        :when bad :return bad)
                  (loop :for arg :in (parser:node-rec-call-args node)
                        :for bad := (check-variable-ref arg)
                        :when bad :return bad)
                  (check-body (parser:node-rec-body node) nil)))

             (parser:node-dynamic-let
              (or (loop :for binding :in (parser:node-dynamic-let-bindings node)
                        :for bad := (check-node (parser:node-dynamic-binding-value binding) nil)
                        :when bad :return bad)
                  (check-node (parser:node-dynamic-let-subexpr node) tailp)))

             (parser:node-lisp
              (loop :for var :in (parser:node-lisp-vars node)
                    :for bad := (check-variable-ref var)
                    :when bad :return bad))

             (parser:node-match
              (or (check-node (parser:node-match-expr node) nil)
                  (loop :for branch :in (parser:node-match-branches node)
                        :for bad := (check-body (parser:node-match-branch-body branch) tailp)
                        :when bad :return bad)))

             (parser:node-catch
              ;; The guarded expression runs inside the handlers, and the
              ;; branches of `handle` run before unwinding, so neither is a
              ;; tail position. `catch` branches run after unwinding.
              (or (check-node (parser:node-catch-expr node) nil)
                  (loop :for branch :in (parser:node-catch-branches node)
                        :for bad := (check-body (parser:node-catch-branch-body branch)
                                                (and tailp (not (parser:node-catch-in-place-p node))))
                        :when bad :return bad)))

             (parser:node-resumable
              (or (check-node (parser:node-resumable-expr node) nil)
                  (loop :for branch :in (parser:node-resumable-branches node)
                        :for bad := (check-body (parser:node-resumable-branch-body branch) tailp)
                        :when bad :return bad)))

             (parser:node-progn
              (check-body (parser:node-progn-body node) tailp))

             (parser:node-unsafe
              (check-body (parser:node-unsafe-body node) tailp))

             ;; Both run inside the UNWIND-PROTECT.
             (parser:node-protect
              (or (check-node (parser:node-protect-expr node) nil)
                  (check-body (parser:node-protect-cleanup node) nil)))

             (parser:node-the
              (check-node (parser:node-the-expr node) tailp))

             (parser:node-collection-builder
              (loop :for elem :in (parser:node-collection-builder-elements node)
                    :for bad := (check-node elem nil)
                    :when bad :return bad))

             (parser:node-association-builder
              (loop :for entry :in (parser:node-association-builder-entries node)
                    :for bad := (check-association-entry entry)
                    :when bad :return bad))

             (parser:node-collection-comprehension
              (or (check-node (parser:node-collection-comprehension-head node) nil)
                  (loop :for clause :in (parser:node-collection-comprehension-clauses node)
                        :for bad := (check-builder-clause clause)
                        :when bad :return bad)))

             (parser:node-association-comprehension
              (or (check-node (parser:node-association-comprehension-key node) nil)
                  (check-node (parser:node-association-comprehension-value node) nil)
                  (loop :for clause :in (parser:node-association-comprehension-clauses node)
                        :for bad := (check-builder-clause clause)
                        :when bad :return bad)))

             (parser:node-block
              (check-body (parser:node-block-body node) tailp))

             (parser:node-return
              (and (parser:node-return-expr node)
                   (check-node (parser:node-return-expr node) nil)))

             (parser:node-return-from
              (check-node (parser:node-return-from-expr node) nil))

             (parser:node-values
              (loop :for subnode :in (parser:node-values-nodes node)
                    :for bad := (check-node subnode nil)
                    :when bad :return bad))

             (parser:node-throw
              (and (parser:node-throw-expr node)
                   (check-node (parser:node-throw-expr node) nil)))

             (parser:node-resume-to
              (and (parser:node-resume-to-expr node)
                   (check-node (parser:node-resume-to-expr node) nil)))

             (parser:node-application
              (let ((rator (parser:node-application-rator node)))
                (if (and tailp
                         (typep rator 'parser:node-variable)
                         (eq rec-name (parser:node-variable-name rator)))
                    (or (loop :for rand :in (parser:node-application-rands node)
                              :for bad := (check-node rand nil)
                              :when bad :return bad)
                        (loop :for arg :in (parser:node-application-keyword-rands node)
                              :for bad := (check-node (parser:node-application-keyword-arg-value arg) nil)
                              :when bad :return bad))
                    (or (check-node rator nil)
                        (loop :for rand :in (parser:node-application-rands node)
                              :for bad := (check-node rand nil)
                              :when bad :return bad)
                        (loop :for arg :in (parser:node-application-keyword-rands node)
                              :for bad := (check-node (parser:node-application-keyword-arg-value arg) nil)
                              :when bad :return bad)))))

             (parser:node-or
              (loop :for rest :on (parser:node-or-nodes node)
                    :for subnode := (car rest)
                    :for bad := (check-node subnode (and tailp (null (cdr rest))))
                    :when bad :return bad))

             (parser:node-and
              (loop :for rest :on (parser:node-and-nodes node)
                    :for subnode := (car rest)
                    :for bad := (check-node subnode (and tailp (null (cdr rest))))
                    :when bad :return bad))

             (parser:node-if
              (or (check-node (parser:node-if-expr node) nil)
                  (check-node (parser:node-if-then node) tailp)
                  (check-node (parser:node-if-else node) tailp)))

             (parser:node-when
              (or (check-node (parser:node-when-expr node) nil)
                  (check-body (parser:node-when-body node) tailp)))

             (parser:node-unless
              (or (check-node (parser:node-unless-expr node) nil)
                  (check-body (parser:node-unless-body node) tailp)))

             (parser:node-cond
              (loop :for clause :in (parser:node-cond-clauses node)
                    :for bad := (or (check-node (parser:node-cond-clause-expr clause) nil)
                                     (check-body (parser:node-cond-clause-body clause) tailp))
                    :when bad :return bad))

             (parser:node-for
              (or (loop :for binding :in (parser:node-for-bindings node)
                        :for bad := (or (check-node (parser:node-for-binding-init binding) nil)
                                        (and (parser:node-for-binding-step binding)
                                             (check-node (parser:node-for-binding-step binding) nil)))
                        :when bad :return bad)
                  (and (parser:node-for-returns node)
                       (check-node (parser:node-for-returns node) nil))
                  (and (parser:node-for-termination-expr node)
                       (check-node (parser:node-for-termination-expr node) nil))
                  (check-body (parser:node-for-body node) nil)))

             (parser:node-do-bind
              (check-node (parser:node-do-bind-expr node) nil))

             (parser:node-do
              (or (loop :for elem :in (parser:node-do-nodes node)
                        :for bad := (etypecase elem
                                      (parser:node
                                       (check-node elem nil))
                                      (parser:node-bind
                                       (check-node (parser:node-bind-expr elem) nil))
                                      (parser:node-values-bind
                                       (check-node (parser:node-values-bind-expr elem) nil))
                                      (parser:node-do-bind
                                       (check-node (parser:node-do-bind-expr elem) nil)))
                        :when bad :return bad)
                  (check-node (parser:node-do-last-node node) tailp))))))

      (check-body (parser:node-rec-body node) t))))

(defun rec-node-display-name (node)
  "Return REC's source-visible operator name for diagnostics."
  (declare (type parser:node-rec node)
           (values t &optional))
  (let* ((name-node (parser:node-rec-name node))
         (location (source:location name-node))
         (source (source:location-source location)))
    (or (source:extract-source-text source (source:location-span location))
        (parser:node-variable-name name-node))))

(defun check-rec-node-tail-calls (node)
  "Signal an error if REC's recursive operator is used outside a direct tail call."
  (declare (type parser:node-rec node)
           (values null))
  (let* ((rec-name (rec-node-display-name node))
         (bad-node (rec-node-tail-violation node)))
    (when bad-node
      (tc-error "Invalid rec"
                (tc-note bad-node
                         "this use of recursive operator ~A is not a direct tail call"
                         rec-name)
                (tc-secondary-note (parser:node-rec-name node)
                                   "`rec` binds ~A here"
                                   rec-name)
                (source:help (source:location bad-node)
                             #'identity
                             "Use `let` + `fn` instead if you need non-tail recursion or want to pass the recursive function around."))))
  nil)

(defun infer-rec-init-binding-type (binding declared-type subs env)
  "Infer one REC init binding, preserving init-binding declarations."
  (declare (type parser:node-let-binding binding)
           (type (or null parser:qualified-ty) declared-type)
           (type tc:substitution-list subs)
           (type tc-env env)
           (values tc:ty-predicate-list node-let-binding tc:qualified-ty tc:ty-scheme tc:substitution-list))
  (if declared-type
      (let ((declared-scheme (parse-ty-scheme declared-type (tc-env-parser-env env))))
        (multiple-value-bind (binding-preds typed-binding subs_)
            (infer-expl-binding-type binding
                                     declared-scheme
                                     (source:location (parser:node-let-binding-name binding))
                                     subs
                                     env)
          (setf binding-preds (tc:apply-substitution subs_ binding-preds))
          (setf typed-binding (tc:apply-substitution subs_ typed-binding))
          (let ((binding-qual-ty (node-type (node-let-binding-name typed-binding))))
            (values binding-preds
                    typed-binding
                    binding-qual-ty
                    (tc:apply-substitution subs_ declared-scheme)
                    subs_))))

      (multiple-value-bind (binding-preds binding-accessors typed-binding subs_)
          (infer-binding-type binding (tc:make-variable) subs env)
        (setf subs subs_)
        (setf binding-preds (tc:apply-substitution subs binding-preds))
        (setf subs (nth-value 1 (tc:solve-fundeps (tc-env-env env) binding-preds subs)))
        (setf binding-accessors (tc:apply-substitution subs binding-accessors))

        (multiple-value-bind (binding-accessors subs__)
            (solve-accessors binding-accessors (tc-env-env env))
          (setf subs (tc:compose-substitution-lists subs__ subs))

          (when binding-accessors
            (tc-error "Ambiguous accessor"
                      (tc-note (first binding-accessors)
                               "accessor is ambiguous")))

          (setf binding-preds (tc:apply-substitution subs binding-preds))
          (setf typed-binding (tc:apply-substitution subs typed-binding))
          (let* ((binding-name (node-let-binding-name typed-binding))
                 (binding-type (tc:qualified-ty-type (node-type binding-name)))
                 (binding-qual-ty (tc:qualify binding-preds binding-type)))
            (values binding-preds
                    typed-binding
                    binding-qual-ty
                    (tc:to-scheme binding-qual-ty)
                    subs))))))

(defun lower-rec-node-to-let (node)
  "Lower REC to the parser nested-let form used before the refactor."
  (declare (type parser:node-rec node)
           (values parser:node-let &optional))
  (let* ((location (source:location node))
         (inner-binding (rec-node-inner-binding node)))
    (parser:make-node-let
     :bindings (parser:node-rec-bindings node)
     :declares (parser:node-rec-declares node)
     :body (make-parser-body
            (parser:make-node-let
             :bindings (list inner-binding)
             :declares nil
             :body (make-parser-body
                    (parser:make-node-application
                     :rator (parser:node-rec-name node)
                     :rands (parser:node-rec-call-args node)
                     :location location))
             :location location))
     :location location)))

(defun infer-rec-node-type (node expected-type subs env)
  "Infer the type of a parser REC node.

Simple REC forms are handled directly so init binding types can seed the
recursive parameter types before local accessor solving. More complex forms are
lowered back to the ordinary nested-let representation and inferred there."
  (declare (type parser:node-rec node)
           (type tc:ty expected-type)
           (type tc:substitution-list subs)
           (type tc-env env)
           (values tc:ty tc:ty-predicate-list accessor-list node-let tc:substitution-list))

  (when (not (rec-node-bindings-independent-p node))
    (return-from infer-rec-node-type
      (infer-expression-type (lower-rec-node-to-let node)
                             expected-type
                             subs
                             env)))

  (check-duplicates
   (mapcan #'parser:pattern-variables (parser:node-rec-params node))
   #'parser:pattern-var-name
   (lambda (first second)
     (tc-error "Duplicate definition in rec"
               (tc-note first "first definition here")
               (tc-note second "second definition here"))))

  (check-rec-node-tail-calls node)

  (let ((reversed-preds nil)
        (accessors nil)
        (init-binding-info nil)
        (call-env env)
        (declare-table (validate-local-bindings (parser:node-rec-bindings node)
                                               (parser:node-rec-declares node)
                                               :rec)))
    ;; `rec` init bindings are only used to seed the immediate recursive call,
    ;; so keep them monomorphic here instead of routing through ordinary `let`
    ;; generalization/defaulting.
    (dolist (binding (parser:node-rec-bindings node))
      (let ((declared-type
              (gethash (parser:node-variable-name (parser:node-let-binding-name binding))
                       declare-table)))
        (multiple-value-bind (binding-preds typed-binding binding-qual-ty binding-scheme subs_)
            (infer-rec-init-binding-type binding declared-type subs env)
          (setf subs subs_)
          (setf call-env
                (tc-env-shadow-definition call-env
                                          (node-variable-name (node-let-binding-name typed-binding))
                                          binding-scheme))
          (setf reversed-preds (revappend binding-preds reversed-preds))
          (push (cons typed-binding binding-qual-ty) init-binding-info))))

    (setf init-binding-info (nreverse init-binding-info))
    (tc:apply-substitution subs call-env)

    (let* ((arg-info
             (loop :for arg :in (parser:node-rec-call-args node)
                   :collect
                     (multiple-value-bind (arg-ty arg-preds)
                         (tc-env-lookup-value call-env arg)
                       (setf reversed-preds (revappend arg-preds reversed-preds))
                       (list arg arg-ty arg-preds))))
           (param-types
             (loop :for (_arg arg-ty _preds) :in arg-info
                   :collect (tc:apply-substitution subs arg-ty)))
           ;; Keep the loop parameters monomorphic, but let a match in the
           ;; body refine the caller's expected result.
           (result-type (tc:apply-substitution subs expected-type))
           (rec-function-type
             (tc:make-function-type* param-types result-type))
           (rec-name
             (parser:node-variable-name (parser:node-rec-name node)))
           (inner-binding
             (rec-node-inner-binding node))
           (binding-env
             (tc-env-shadow-definition call-env rec-name (tc:to-scheme rec-function-type))))

      (multiple-value-bind (binding-preds binding-accessors typed-binding subs)
          (infer-binding-type inner-binding rec-function-type subs binding-env)

        (tc:apply-substitution subs binding-env)

        ;; The init bindings above determine the recursive parameter types, but
        ;; class fundeps may still need to fire before accessors are concrete.
        (setf binding-preds (tc:apply-substitution subs binding-preds))
        (setf subs (nth-value 1 (tc:solve-fundeps (tc-env-env env) binding-preds subs)))
        (setf binding-accessors (tc:apply-substitution subs binding-accessors))

        (multiple-value-bind (binding-accessors subs_)
            (solve-accessors binding-accessors (tc-env-env env))
          (setf subs (tc:compose-substitution-lists subs_ subs))

          (when binding-accessors
            (tc-error "Ambiguous accessor"
                      (tc-note (first binding-accessors)
                               "accessor is ambiguous")))

          (setf binding-preds (tc:apply-substitution subs binding-preds))
          (setf subs (nth-value 1 (tc:solve-fundeps (tc-env-env env) binding-preds subs)))
          (tc:apply-substitution subs call-env)

          (setf binding-preds (tc:apply-substitution subs binding-preds))

          (let* ((ty
                   (tc:apply-substitution subs result-type))
                 (rec-qual-ty
                   (tc:qualify binding-preds
                               (tc:apply-substitution subs rec-function-type)))
                 (rewrite-table
                   (let ((table (make-hash-table :test #'eq)))
                     (setf (gethash rec-name table) rec-qual-ty)
                     table))
                 (typed-inner-binding
                   (rewrite-recursive-calls
                    (attach-explicit-binding-type
                     (tc:apply-substitution subs typed-binding)
                     rec-qual-ty)
                    rewrite-table))
                 (typed-rator
                   (make-node-variable
                    :type rec-qual-ty
                    :location (source:location (parser:node-rec-name node))
                    :name rec-name))
                 (typed-rands
                   (loop :for (arg arg-ty arg-preds) :in arg-info
                         :collect
                           (make-node-variable
                            :type (tc:qualify (tc:apply-substitution subs arg-preds)
                                              (tc:apply-substitution subs arg-ty))
                            :location (source:location arg)
                            :name (parser:node-variable-name arg))))
                 (typed-application
                   (make-node-application
                    :type (tc:qualify nil ty)
                    :location (source:location node)
                    :rator typed-rator
                    :rands typed-rands
                    :keyword-rands nil))
                 (typed-inner-let
                   (make-node-let
                    :type (tc:qualify nil ty)
                    :location (source:location node)
                    :bindings (list typed-inner-binding)
                    :body (make-node-body
                           :nodes nil
                           :last-node typed-application)))
                 (typed-init-bindings
                   (loop :for (binding . qual-ty) :in init-binding-info
                         :collect
                           (attach-explicit-binding-type
                            (tc:apply-substitution subs binding)
                            (tc:apply-substitution subs qual-ty)))))
            (values
             ty
             (nconc (tc:apply-substitution subs (nreverse reversed-preds)) binding-preds)
             accessors
             (make-node-let
              :type (tc:qualify nil ty)
              :location (source:location node)
              :bindings typed-init-bindings
              :body (make-node-body
                     :nodes nil
                     :last-node typed-inner-let))
             subs)))))))

(defun wrap-expression-with-given-predicates (typed-node given-preds body-ty location)
  "Attach GIVEN-PREDS to TYPED-NODE so codegen binds the corresponding dictionary
parameters using the standard uncurried calling convention."
  (declare (type node typed-node)
           (type tc:ty-predicate-list given-preds)
           (type tc:ty body-ty)
           (type source:location location)
           (values node &optional))
  (cond
    ((null given-preds)
     typed-node)
    ((and (typep typed-node 'node-abstraction)
          (null (tc:qualified-ty-predicates (node-type typed-node))))
     (make-node-abstraction
      :type (tc:qualify given-preds (tc:qualified-ty-type (node-type typed-node)))
      :location (source:location typed-node)
      :params (node-abstraction-params typed-node)
      :keyword-params (node-abstraction-keyword-params typed-node)
      :body (node-abstraction-body typed-node)))
    ((and (tc:function-type-p body-ty)
          (null (tc:function-type-arguments body-ty))
          (or (not (typep body-ty 'tc:function-ty))
              (null (tc:function-ty-keyword-input-types body-ty))))
     (make-node-abstraction
      :type (tc:qualify given-preds body-ty)
      :location location
      :params nil
      :keyword-params nil
      :body (make-node-body
             :nodes nil
             :last-node (make-node-application
                         :type (tc:qualify nil (tc:function-return-type body-ty))
                         :location location
                         :rator typed-node
                         :rands nil
                         :keyword-rands nil))))
    (t
     (make-node-abstraction
      :type (tc:qualify given-preds body-ty)
      :location location
      :params nil
      :keyword-params nil
      :body (make-node-body
             :nodes nil
             :last-node typed-node)))))

(defun wrap-expression-with-instantiated-predicates (typed-node raw-forall-ty inst-ty inst-preds location)
  "Bind TYPED-NODE to a local temporary when instantiating a FORALL-TY expression
produces runtime dictionary applications."
  (declare (type node typed-node)
           (type tc:ty raw-forall-ty inst-ty)
           (type tc:ty-predicate-list inst-preds)
           (type source:location location)
           (values node &optional))
  (if (null inst-preds)
      typed-node
      (let ((tmp-name (gensym "POLY-INST-")))
        (make-node-progn
         :type (tc:qualify nil inst-ty)
         :location location
         :body (make-node-body
                :nodes (list (make-node-bind
                              :pattern (make-pattern-var
                                        :name tmp-name
                                        :orig-name tmp-name
                                        :type (tc:qualify nil raw-forall-ty)
                                        :location location)
                              :expr typed-node
                              :location location))
                :last-node (make-node-variable
                            :name tmp-name
                            :type (tc:qualify inst-preds inst-ty)
                            :location location))))))

(defun check-forall-expression-type (node expected-forall-ty subs env)
  "Check NODE against a universally quantified type EXPECTED-FORALL-TY via skolemization."
  (declare (type parser:node node)
           (type tc:forall-ty expected-forall-ty)
           (type tc:substitution-list subs)
           (type tc-env env)
           (values tc:ty tc:ty-predicate-list accessor-list node tc:substitution-list &optional))
  (let ((watermark tc::*next-variable-id*)
        (outer-bound-vars (tc-env-bound-variables env)))
    (multiple-value-bind (skolem-qual-ty skolems)
        (tc:instantiate-forall-ty expected-forall-ty :rigid-p t)
      (let* ((skolem-body-ty (tc:qualified-ty-type skolem-qual-ty))
             (given-preds (tc:instantiate-context-superclasses
                           (tc-env-env env) (tc:qualified-ty-predicates skolem-qual-ty)))
             (*branch-predicate-scopes*
               (cons (make-branch-predicate-scope :givens (append given-preds *enclosing-predicates*)
                                                 :variables (tc:type-variables skolem-body-ty))
                     *branch-predicate-scopes*))
             (outer-retention-p *retain-unproved-branch-result-predicates*)
             (*retain-unproved-branch-result-predicates* t)
             (forwarded-obligations nil)
             (body-env (tc-env-extend-type-variable-scope env skolems)))
        (multiple-value-bind (inferred-ty wanted-preds accessors typed-node subs)
            (let ((*enclosing-predicates* (append given-preds *enclosing-predicates*))
                  (*branch-result-scope* nil))
              (infer-expression-type node skolem-body-ty subs body-env))
          (declare (ignore inferred-ty))
          (multiple-value-bind (unresolved obligations)
              (resolve-branch-result-predicates
               (first *branch-predicate-scopes*) subs (tc-env-env env))
            (loop :for pred :in unresolved
                  :for obligation :in obligations
                  :do (cond
                        ((and outer-retention-p (rest *branch-predicate-scopes*)
                              (not (intersection
                                    skolems
                                    (tc:type-variables
                                     (list pred
                                           (tc:apply-substitution
                                            subs (branch-predicate-obligation-predicate obligation))))
                                    :test #'tc:ty=)))
                         (push obligation forwarded-obligations))
                        (t (setf wanted-preds (append wanted-preds (list pred)))))))
          (tc:apply-substitution subs body-env)
          (setf given-preds (tc:apply-substitution subs given-preds))
          (setf subs (nth-value 1 (tc:solve-fundeps (tc-env-env env) given-preds subs)))
          (setf wanted-preds (tc:instantiate-context-superclasses
                              (tc-env-env env) (tc:apply-substitution subs wanted-preds)))
          (setf subs (nth-value 1 (tc:solve-fundeps (tc-env-env env) wanted-preds subs)))
          (setf accessors (tc:apply-substitution subs accessors))

          (multiple-value-bind (remaining-accessors acc-subs)
              (solve-accessors accessors (tc-env-env env))
            (setf subs (tc:compose-substitution-lists acc-subs subs))
            (setf accessors (tc:apply-substitution subs remaining-accessors))
            (let ((skolem-accessor
                    (find-if (lambda (acc)
                               (intersection (tc:type-variables (accessor-from acc))
                                             skolems
                                             :test #'tc:ty=))
                             accessors)))
              (when skolem-accessor
                (tc-error "Ambiguous accessor"
                          (tc-note skolem-accessor "accessor is ambiguous")))))

          (setf given-preds (tc:apply-substitution subs given-preds))
          (setf subs (nth-value 1 (tc:solve-fundeps (tc-env-env env) given-preds subs)))
          (setf wanted-preds (tc:apply-substitution subs wanted-preds))
          (setf subs (nth-value 1 (tc:solve-fundeps (tc-env-env env) wanted-preds subs)))

          (let* ((env-tvars (tc-env-bindings-variables env outer-bound-vars))
                 (known-variables
                   (remove-duplicates
                    (append (tc:type-variables (tc:apply-substitution subs skolem-body-ty))
                            env-tvars
                            skolems)
                    :test #'tc:ty=)))
            (loop :for i :below tc:+fundep-max-depth+
                  :for new-subs := (tc:fundep-entail (tc-env-env env)
                                                     given-preds
                                                     wanted-preds
                                                     known-variables)
                  :do (when (endp new-subs)
                        (return))
                      (setf subs (tc:compose-substitution-lists new-subs subs))
                      (setf given-preds (tc:apply-substitution new-subs given-preds))
                      (setf wanted-preds (tc:apply-substitution new-subs wanted-preds))
                      (let ((range-tvars
                              (remove-duplicates
                               (alexandria:mappend #'tc:type-variables
                                                   (mapcar #'tc:substitution-to new-subs))
                               :test #'tc:ty=)))
                        (setf known-variables
                              (remove-duplicates
                               (append (tc:type-variables
                                        (tc:apply-substitution new-subs known-variables))
                                       range-tvars)
                               :test #'tc:ty=)))
                  :finally (util:coalton-bug "Fundep chain failed to converge"))

            ;; Check that no skolem escaped into outer unification variables or environment bindings.
            (dolist (s subs)
              (when (< (tc:tyvar-id (tc:substitution-from s)) watermark)
                (let ((target (tc:apply-substitution subs (tc:substitution-to s))))
                  (when (intersection (tc:type-variables target) skolems :test #'tc:ty=)
                    (tc-error "Type variable escape"
                              (tc-note node
                                       "quantified type variable in '~A' would escape its scope"
                                       (type-object-string
                                        (tc:apply-substitution subs expected-forall-ty))))))))
            (when (intersection (tc:type-variables (tc:apply-substitution subs env-tvars))
                                skolems
                                :test #'tc:ty=)
              (tc-error "Type variable escape"
                        (tc-note node
                                 "quantified type variable in '~A' would escape its scope"
                                 (type-object-string
                                  (tc:apply-substitution subs expected-forall-ty)))))

            (setf wanted-preds
                  (remove-if (lambda (p)
                               (tc:entail (tc-env-env env) given-preds p))
                             (tc:apply-substitution subs wanted-preds)))
            (multiple-value-setq (wanted-preds subs)
              (tc:default-builder-context (tc-env-env env)
                                          (append env-tvars skolems)
                                          wanted-preds
                                          subs))
            (setf wanted-preds
                  (remove-if (lambda (p)
                               (tc:entail (tc-env-env env)
                                          (tc:apply-substitution subs given-preds)
                                          p))
                             (tc:apply-substitution subs wanted-preds)))
            (setf wanted-preds (tc:reduce-context (tc-env-env env) wanted-preds subs))

            (let ((leaked-pred
                    (find-if (lambda (p)
                               (intersection (tc:type-variables p) skolems :test #'tc:ty=))
                             wanted-preds)))
              (when leaked-pred
                (tc-error "Explicit type is missing inferred predicate"
                          (tc-note node
                                   "Declared type ~A is missing inferred predicate ~A"
                                   (type-object-string
                                    (tc:apply-substitution subs expected-forall-ty))
                                   (type-object-string leaked-pred)))))

            ;; Enforce the relaxed value restriction on unconstrained forall expressions
            ;; that are evaluated once rather than wrapped in a dictionary abstraction.
            (when (and (null given-preds)
                       skolems
                       (not (nonexpansive-expression-p node (tc-env-env env))))
              (let ((variances
                      (tc:collect-tyvar-variances
                       (tc:apply-substitution subs skolem-body-ty)
                       (tc:make-env-variance-resolver (tc-env-env env)))))
                (dolist (skolem skolems)
                  (let ((v (tc:tyvar-variance variances skolem)))
                    (unless (member v '(:covariant :absent) :test #'eq)
                      (tc-error "Declared type is too general"
                                (tc-note node
                                         "expansive expression cannot be generalized to polymorphic type '~A'"
                                         (type-object-string
                                          (tc:apply-substitution subs expected-forall-ty)))))))))

            (let* ((relax-subs
                     (loop :for skolem :in skolems
                           :collect (tc:make-substitution
                                     :from skolem
                                     :to (tc:fresh-type-renamer skolem))))
                   (final-forall-ty (tc:apply-substitution subs expected-forall-ty))
                   (final-body-ty (tc:apply-substitution
                                   relax-subs
                                   (tc:apply-substitution subs skolem-body-ty)))
                   (final-given-preds (tc:apply-substitution
                                       relax-subs
                                       (tc:apply-substitution subs given-preds)))
                   (final-node
                     (wrap-expression-with-given-predicates
                      (tc:apply-substitution
                       relax-subs
                       (finalize-branch-result-node typed-node (first *branch-predicate-scopes*) subs))
                      final-given-preds
                      final-body-ty
                      (source:location node))))
              (when forwarded-obligations
                (flet ((relax-evidence (evidence)
                         (mapcar (lambda (equation)
                                   (tc:make-substitution
                                    :from (tc:apply-substitution relax-subs (tc:substitution-from equation))
                                    :to (tc:apply-substitution relax-subs (tc:substitution-to equation))))
                                 evidence)))
                  (let ((parent (second *branch-predicate-scopes*)))
                    ;; Free result obligations can outlive this check, but its
                    ;; quantified dictionaries cannot leave their abstraction.
                    (dolist (obligation (reverse forwarded-obligations))
                      (push (make-branch-predicate-obligation
                             :predicate (branch-predicate-obligation-predicate obligation)
                             :givens (remove-if
                                      (lambda (given)
                                        (intersection skolems
                                                      (tc:type-variables (tc:apply-substitution subs given))
                                                      :test #'tc:ty=))
                                      (branch-predicate-obligation-givens obligation))
                             :evidence (relax-evidence (branch-predicate-obligation-evidence obligation))
                             :hidden (branch-predicate-obligation-hidden obligation))
                            (branch-predicate-scope-obligations parent)))
                    (dolist (refinement (reverse (branch-predicate-scope-refinements
                                                 (first *branch-predicate-scopes*))))
                      (push (cons (car refinement) (relax-evidence (cdr refinement)))
                            (branch-predicate-scope-refinements parent))))))
              (values final-forall-ty
                      wanted-preds
                      accessors
                      final-node
                      subs))))))))


(defconstant +hidden-obligation-max-depth+ 64
  "Deepest chain of instance contexts searched when proving a predicate on an
existential type. A predicate needing a deeper proof is reported as unsolved.")

(defvar *in-can-discharge-hidden-pred-p* nil
  "True while checking whether a candidate hidden-output substitution discharges a predicate.")

(defun predicate-and-evidence-variables (preds)
  (loop :for p :in preds
        :append (tc:type-variables p)
        :append (predicate-and-evidence-variables (tc:ty-predicate-superclass-evidence p))))

(defun improve-instance-context-preds (env givens ctx-preds subs &key watermark hidden)
  "Solve non-rigid variables in CTX-PREDS from global instances and GIVENS to a fixed point."
  (when (null ctx-preds)
    (return-from improve-instance-context-preds (values nil subs nil)))
  (let* ((ctx-vars (tc:type-variables (tc:apply-substitution subs ctx-preds)))
         (outer-vars
           (when watermark
             (remove-duplicates
              (append (loop :for v :in ctx-vars
                            :when (< (tc:tyvar-id v) watermark)
                              :append (tc:type-variables (tc:apply-substitution subs v)))
                      (loop :for s :in subs
                            :for from := (tc:substitution-from s)
                            :when (< (tc:tyvar-id from) watermark)
                              :append (tc:type-variables (tc:apply-substitution subs (tc:substitution-to s)))))
              :test #'tc:ty=)))
         (extended-p nil))
    (loop :for round :below tc:+fundep-max-depth+
          :for changed := nil
          :do (let* ((fd-subs (handler-case
                                  (nth-value 1 (tc:solve-fundeps env (tc:apply-substitution subs ctx-preds) nil))
                                (tc:coalton-internal-type-error () nil)))
                     (accepted
                       (remove-if-not
                        (lambda (s)
                          (let ((from (tc:substitution-from s))
                                (to (tc:substitution-to s)))
                            (and (not (tc:tyvar-rigid-p from))
                                 (not (tc:ty= from to))
                                 (member from ctx-vars :test #'tc:ty=)
                                 (or (null watermark)
                                     (and (>= (tc:tyvar-id from) watermark)
                                          (not (member from outer-vars :test #'tc:ty=)))))))
                        fd-subs)))
                (when accepted
                  (setf subs (tc:compose-substitution-lists accepted subs)
                        ctx-preds (tc:apply-substitution accepted ctx-preds)
                        changed t
                        extended-p t)))
              (dolist (allow-hidden-output-p '(nil t))
                (loop :for i :below tc:+fundep-max-depth+
                      :for new-subs := (improve-preds-from-givens
                                        env givens ctx-preds subs
                                        :watermark watermark
                                        :hidden hidden
                                        :allow-hidden-output-p allow-hidden-output-p)
                      :do (when (endp new-subs)
                            (return))
                          (setf subs (tc:compose-substitution-lists new-subs subs)
                                ctx-preds (tc:apply-substitution new-subs ctx-preds)
                                changed t
                                extended-p t)
                      :finally (util:coalton-bug "Fundep chain failed to converge")))
              (unless changed
                (return))
          :finally (util:coalton-bug "Fundep chain failed to converge"))
    (values ctx-preds subs extended-p)))

(defun can-discharge-hidden-pred-p (env givens hidden pred)
  "Return T when every hidden obligation of PRED can be discharged from GIVENS and instances."
  (let* ((*in-can-discharge-hidden-pred-p* t)
         (expanded-givens
           (labels ((expand (g)
                      (let ((class (tc:lookup-class env (tc:ty-predicate-class g))))
                        (cons g (mapcan #'expand (tc:context-superclasses class g))))))
             (mapcan #'expand givens)))
         (fixed-vars (tc:type-variables (cons pred expanded-givens)))
         (height-cache (make-hash-table :test #'eq))
         (max-given-height (loop :for p :in (cons pred expanded-givens)
                                 :maximize (tc:predicate-height p height-cache))))
    (labels ((mentions-hidden-p (p)
               (some (lambda (v) (member v hidden :test #'tc:ty=))
                     (tc:type-variables p)))
             (prove (p stack)
               (cond
                 ((not (mentions-hidden-p p)) t)
                 ((tc:super-entail env givens p) t)
                 ((or (member p stack :key #'cdr :test #'tc:type-predicate=)
                      (<= +hidden-obligation-max-depth+ (length stack)))
                  nil)
                 (t
                  (multiple-value-bind (ctx foundp inst) (tc:by-inst env p)
                    (and foundp
                         (not (tc:instance-recursion-blocked-p
                               env inst p stack fixed-vars max-given-height height-cache))
                         (multiple-value-bind (improved-ctx _ __)
                             (improve-instance-context-preds env givens ctx nil :hidden hidden)
                           (declare (ignore _ __))
                           (let ((next-stack (acons inst p stack)))
                             (every (lambda (cp) (prove cp next-stack))
                                    improved-ctx)))))))))
      (prove pred nil))))

(defun improve-preds-from-givens (env givens preds subs &key watermark hidden allow-outer-p (allow-hidden-output-p t))
  "Unify non-rigid functional-dependency outputs in PREDS and GIVENS when their determinants match."
  (when (or (null preds) (null givens))
    (return-from improve-preds-from-givens nil))
  (let* ((applied-givens (tc:refine-given-superclasses env (tc:apply-substitution subs givens)))
         (expanded-givens
           (labels ((expand (pred)
                      (let ((class (tc:lookup-class env (tc:ty-predicate-class pred))))
                        (cons pred (mapcan #'expand (tc:context-superclasses class pred))))))
             (mapcan #'expand applied-givens)))
         (fundep-givens
           (remove-if-not (lambda (g)
                            (tc:ty-class-fundeps (tc:lookup-class env (tc:ty-predicate-class g))))
                          expanded-givens)))
    (when (null fundep-givens)
      (return-from improve-preds-from-givens nil))
    (let* ((caller-vars (tc:type-variables (tc:apply-substitution subs (list givens preds))))
           (outer-vars
             (when watermark
               (remove-duplicates
                (append (loop :for v :in caller-vars
                              :when (< (tc:tyvar-id v) watermark)
                                :append (tc:type-variables (tc:apply-substitution subs v)))
                        (loop :for s :in subs
                              :for from := (tc:substitution-from s)
                              :when (< (tc:tyvar-id from) watermark)
                                :append (tc:type-variables (tc:apply-substitution subs (tc:substitution-to s)))))
                :test #'tc:ty=)))
           (equations (tc:pattern-given-equations env applied-givens))
           (applied-preds (tc:apply-substitution subs preds))
           (fixed-vars (tc:type-variables (append applied-preds expanded-givens)))
           (height-cache (make-hash-table :test #'eq))
           (max-given-height (loop :for p :in (append applied-preds expanded-givens)
                                   :maximize (tc:predicate-height p height-cache))))
      (labels ((equal-modulo-equations-p (left right)
                 (tc:ty= (tc:apply-substitution equations left)
                         (tc:apply-substitution equations right)))
               (mentions-hidden-p (obj)
                 (and hidden
                      (intersection hidden (tc:type-variables obj) :test #'tc:ty=)))
               (unify-non-rigid (acc left right allowed-vars allow-outer-for-pred-p)
                 (let ((left (tc:apply-substitution acc left))
                       (right (tc:apply-substitution acc right)))
                   (cond
                     ((equal-modulo-equations-p left right)
                      acc)
                     ((and (typep left 'tc:tapp) (typep right 'tc:tapp))
                      (unify-non-rigid (unify-non-rigid acc (tc:tapp-from left) (tc:tapp-from right)
                                                        allowed-vars allow-outer-for-pred-p)
                                       (tc:tapp-to left)
                                       (tc:tapp-to right)
                                       allowed-vars allow-outer-for-pred-p))
                     ((and (typep left 'tc:function-ty) (typep right 'tc:function-ty)
                           (= (length (tc:function-ty-positional-input-types left))
                              (length (tc:function-ty-positional-input-types right)))
                           (= (length (tc:function-ty-keyword-input-types left))
                              (length (tc:function-ty-keyword-input-types right)))
                           (eq (tc:function-ty-keyword-open-p left)
                               (tc:function-ty-keyword-open-p right))
                           (every (lambda (kl kr)
                                    (eq (tc:keyword-ty-entry-keyword kl)
                                        (tc:keyword-ty-entry-keyword kr)))
                                  (tc:function-ty-keyword-input-types left)
                                  (tc:function-ty-keyword-input-types right)))
                      (loop :for l-in :in (tc:function-ty-positional-input-types left)
                            :for r-in :in (tc:function-ty-positional-input-types right)
                            :do (setf acc (unify-non-rigid acc l-in r-in allowed-vars allow-outer-for-pred-p)))
                      (loop :for l-kw :in (tc:function-ty-keyword-input-types left)
                            :for r-kw :in (tc:function-ty-keyword-input-types right)
                            :do (setf acc (unify-non-rigid acc
                                                           (tc:keyword-ty-entry-type l-kw)
                                                           (tc:keyword-ty-entry-type r-kw)
                                                           allowed-vars allow-outer-for-pred-p)))
                      (unify-non-rigid acc
                                       (tc:function-return-type left)
                                       (tc:function-return-type right)
                                       allowed-vars allow-outer-for-pred-p))
                     ((and (typep left 'tc:result-ty) (typep right 'tc:result-ty)
                           (= (length (tc:result-ty-output-types left))
                              (length (tc:result-ty-output-types right))))
                      (loop :for l-out :in (tc:result-ty-output-types left)
                            :for r-out :in (tc:result-ty-output-types right)
                            :do (setf acc (unify-non-rigid acc l-out r-out allowed-vars allow-outer-for-pred-p)))
                      acc)
                     (t
                      (let* ((raw (tc:unify nil left right))
                             (accepted
                               (remove-if-not
                                (lambda (s)
                                  (let* ((from (tc:substitution-from s))
                                         (to (tc:substitution-to s))
                                         (from-outer-p
                                           (and watermark
                                                (or (< (tc:tyvar-id from) watermark)
                                                    (member from outer-vars :test #'tc:ty=))))
                                         (to-hidden-p (mentions-hidden-p to)))
                                    (and (not (tc:tyvar-rigid-p from))
                                         (not (equal-modulo-equations-p from to))
                                         (or allow-hidden-output-p (not to-hidden-p))
                                         (not (and from-outer-p to-hidden-p))
                                         (if allow-outer-for-pred-p
                                             (or (member from caller-vars :test #'tc:ty=)
                                                 (member from allowed-vars :test #'tc:ty=))
                                             (and (not from-outer-p)
                                                  (member from allowed-vars :test #'tc:ty=))))))
                                raw)))
                        (if accepted
                            (tc:compose-substitution-lists accepted acc)
                            acc)))))))
        (let ((new-subs nil))
          (dolist (orig-pred applied-preds new-subs)
            (let* ((current-orig (tc:apply-substitution new-subs orig-pred))
                   (orig-had-hidden-p (mentions-hidden-p current-orig))
                   (allow-outer-for-pred-p (and allow-outer-p orig-had-hidden-p))
                   (local-subs nil)
                   (visited nil)
                   (expanded nil)
                   (allowed-vars nil))
              (labels ((visit (p stack)
                         (let ((p (first (tc:instantiate-context-superclasses env (list p)))))
                           (unless (member p visited :test #'tc:type-predicate=)
                             (push p visited)
                             (setf allowed-vars
                                   (append (predicate-and-evidence-variables (list p))
                                           allowed-vars))
                             (dolist (s (tc:superclass-closure env p))
                               (push (cons s stack) expanded))
                             (unless (tc:super-entail env applied-givens p)
                               (multiple-value-bind (ctx foundp inst) (tc:by-inst env p)
                                 (when (and foundp
                                            (not (tc:instance-recursion-blocked-p
                                                  env inst p stack fixed-vars max-given-height height-cache)))
                                   (let ((next-stack (acons inst p stack)))
                                     (dolist (cp ctx)
                                       (visit cp next-stack))))))))))
                (visit current-orig nil)
                (setf expanded (nreverse expanded))
                (loop :for round :below tc:+fundep-max-depth+
                      :for changed := nil
                      :do (dolist (entry (copy-list expanded))
                            (destructuring-bind (pred . stack) entry
                              (let* ((applied-pred (tc:apply-substitution local-subs pred))
                                     (class-name (tc:ty-predicate-class applied-pred))
                                     (class (tc:lookup-class env class-name))
                                     (class-vars (tc:ty-class-class-variables class))
                                     (fundeps (tc:ty-class-fundeps class)))
                                (when (and (not (tc:type-predicate= applied-pred pred))
                                           (not (member applied-pred visited :test #'tc:type-predicate=)))
                                  (let ((before-len (length visited)))
                                    (visit applied-pred stack)
                                    (when (> (length visited) before-len)
                                      (setf expanded (nreverse (nreverse expanded))
                                            changed t))))
                                (when fundeps
                                  (let ((class-givens
                                          (remove-if-not (lambda (g)
                                                           (eq class-name (tc:ty-predicate-class g)))
                                                         fundep-givens))
                                        (entailed-checked-p nil)
                                        (entailed-p nil))
                                    (when class-givens
                                      (dolist (fundep fundeps)
                                        (let ((ordered-givens
                                                (if hidden
                                                    (flet ((output-mentions-hidden-p (g)
                                                             (mentions-hidden-p
                                                              (util:project-elements
                                                               (tc:fundep-to fundep)
                                                               class-vars
                                                               (tc:apply-substitution local-subs (tc:ty-predicate-types g))))))
                                                      (append (remove-if #'output-mentions-hidden-p class-givens)
                                                              (remove-if-not #'output-mentions-hidden-p class-givens)))
                                                    class-givens)))
                                          (dolist (given ordered-givens)
                                            (let* ((pred-tys (tc:apply-substitution local-subs (tc:ty-predicate-types applied-pred)))
                                                   (given-tys (tc:apply-substitution local-subs (tc:ty-predicate-types given)))
                                                   (pred-to (util:project-elements (tc:fundep-to fundep) class-vars pred-tys))
                                                   (given-to (util:project-elements (tc:fundep-to fundep) class-vars given-tys)))
                                              (when (and (every #'equal-modulo-equations-p
                                                                (util:project-elements (tc:fundep-from fundep) class-vars pred-tys)
                                                                (util:project-elements (tc:fundep-from fundep) class-vars given-tys))
                                                         (not (every #'equal-modulo-equations-p pred-to given-to)))
                                                (unless entailed-checked-p
                                                  (setf entailed-p (tc:entail env applied-givens applied-pred)
                                                        entailed-checked-p t))
                                                (unless entailed-p
                                                  (loop :for l :in pred-to
                                                        :for r :in given-to
                                                        :do (handler-case
                                                                (let ((next (unify-non-rigid local-subs l r
                                                                                             allowed-vars
                                                                                             allow-outer-for-pred-p)))
                                                                  (unless (eq next local-subs)
                                                                    (setf local-subs next
                                                                          changed t)))
                                                              (tc:coalton-internal-type-error ()
                                                                nil)))))))))))))))
                          (unless changed
                            (return))
                      :finally (util:coalton-bug "Fundep chain failed to converge")))
              (let ((filtered-local
                      (remove-if-not (lambda (s)
                                       (member (tc:substitution-from s) caller-vars :test #'tc:ty=))
                                     local-subs)))
                (when (and filtered-local
                           (or orig-had-hidden-p
                               *in-can-discharge-hidden-pred-p*
                               (let ((updated-orig (tc:apply-substitution filtered-local current-orig)))
                                 (or (not (mentions-hidden-p updated-orig))
                                     (can-discharge-hidden-pred-p env applied-givens hidden updated-orig)))))
                  (setf new-subs (tc:compose-substitution-lists filtered-local new-subs)))))))))))

(defun discharge-hidden-obligations (own-hidden preds accessors subs env &optional watermark)
  "Solve the obligations of a GADT branch that mention its existential types.

The pattern scope is the last place where an existential type is known, so
an obligation which mentions one is solved here or not at all. Accessors are
resolved from struct definitions, and predicates are reduced by enclosing
givens and instances. An instance context replaces the predicate it proves, so
requirements on outer types still reach the caller. Whatever remains mentions
an existential type and is rejected by CHECK-PATTERN-SCOPE.

Returns (VALUES PREDS ACCESSORS SUBS)."
  (declare (type tc:tyvar-list own-hidden)
           (type tc:ty-predicate-list preds)
           (type accessor-list accessors)
           (type tc:substitution-list subs)
           (type tc-env env))
  (let ((hidden (tc:union-tys own-hidden *enclosing-pattern-existentials*)))
    (when (null hidden)
      (return-from discharge-hidden-obligations (values preds accessors subs)))
    (let ((global (tc-env-env env)))
      (labels ((hidden-p (object)
                 (some (lambda (var) (member var hidden :test #'tc:ty=))
                       (tc:type-variables (tc:apply-substitution subs object))))
               (own-hidden-p (object)
                 (some (lambda (var) (member var own-hidden :test #'tc:ty=))
                       (tc:type-variables (tc:apply-substitution subs object))))
               (run-accessor-and-fd-loop (&optional allow-outer-p)
                 (loop :for round :below tc:+fundep-max-depth+
                       :for changed := nil
                       :do (when accessors
                             (multiple-value-bind (unsolved accessor-subs)
                                 (solve-accessors (tc:apply-substitution subs accessors) global)
                               (when accessor-subs
                                 (setf subs (tc:compose-substitution-lists accessor-subs subs)
                                       changed t))
                               (setf accessors unsolved)))
                           (dolist (allow-hidden-output-p '(nil t))
                             (loop :for i :below tc:+fundep-max-depth+
                                   :for new-subs := (improve-preds-from-givens
                                                     global *enclosing-predicates* preds subs
                                                     :watermark watermark
                                                     :hidden hidden
                                                     :allow-outer-p allow-outer-p
                                                     :allow-hidden-output-p allow-hidden-output-p)
                                   :do (when (endp new-subs)
                                         (return))
                                       (setf subs (tc:compose-substitution-lists new-subs subs)
                                             changed t)
                                   :finally (util:coalton-bug "Fundep chain failed to converge")))
                           (dolist (p (tc:apply-substitution subs preds))
                             (when (hidden-p p)
                               (let* ((p-vars (tc:type-variables (tc:ty-predicate-types p)))
                                      (fd-subs (handler-case
                                                   (nth-value 1 (tc:solve-fundeps global (list p) nil))
                                                 (tc:coalton-internal-type-error () nil)))
                                      (filtered
                                        (remove-if-not
                                         (lambda (s)
                                           (let ((from (tc:substitution-from s))
                                                 (to (tc:substitution-to s)))
                                             (and (not (tc:tyvar-rigid-p from))
                                                  (not (tc:ty= from to))
                                                  (member from p-vars :test #'tc:ty=)
                                                  (or allow-outer-p
                                                      (null watermark)
                                                      (>= (tc:tyvar-id from) watermark)))))
                                         fd-subs)))
                                 (when filtered
                                   (setf subs (tc:compose-substitution-lists filtered subs)
                                         changed t)))))
                           (unless changed
                             (return))
                       :finally (util:coalton-bug "Fundep chain failed to converge")))
               (run-discharge-pass ()
                 (let ((givens (tc:apply-substitution subs *enclosing-predicates*))
                       (subs-extended-p nil))
                   (labels ((discharge (pred path)
                              ;; Givens are matched through superclasses only, so this
                              ;; walk is the only instance descent. PATH holds the
                              ;; predicates whose instance contexts are being proved. A
                              ;; predicate that recurs, or a proof deeper than the bound,
                              ;; is not proved: it is kept and later rejected.
                              (let ((pred (tc:apply-substitution subs pred)))
                                (cond
                                  ((not (hidden-p pred))
                                   (list pred))
                                  ((tc:super-entail global givens pred)
                                   nil)
                                  ((or (member pred path :test #'tc:type-predicate=)
                                       (<= +hidden-obligation-max-depth+ (length path)))
                                   (list pred))
                                  (t
                                   (multiple-value-bind (context foundp) (tc:by-inst global pred)
                                     (if foundp
                                         (let ((ctx-preds
                                                 (loop :for p :in context
                                                       :collect (tc:make-ty-predicate
                                                                 :class (tc:ty-predicate-class p)
                                                                 :types (tc:ty-predicate-types p)
                                                                 :location (or (source:location p)
                                                                               (source:location pred))))))
                                           (when ctx-preds
                                             (multiple-value-bind (next-ctx next-subs extended-p)
                                                 (improve-instance-context-preds global *enclosing-predicates* ctx-preds subs
                                                                                 :watermark watermark
                                                                                 :hidden hidden)
                                               (when extended-p
                                                 (setf subs next-subs
                                                       givens (tc:apply-substitution subs *enclosing-predicates*)
                                                       ctx-preds next-ctx
                                                       subs-extended-p t))))
                                           (mapcan (lambda (p)
                                                     (discharge p (cons pred path)))
                                                   ctx-preds))
                                         (list pred))))))))
                     (values (mapcan (lambda (p) (discharge p nil)) (tc:apply-substitution subs preds))
                             subs-extended-p)))))
        (loop :for pass :below tc:+fundep-max-depth+
              :do (run-accessor-and-fd-loop nil)
                  (multiple-value-bind (next-preds subs-extended-p)
                      (run-discharge-pass)
                    (setf preds next-preds)
                    (unless subs-extended-p
                      (return)))
              :finally (util:coalton-bug "Fundep chain failed to converge"))
        (when (and own-hidden (some #'own-hidden-p preds))
          (let ((before-subs subs))
            (run-accessor-and-fd-loop t)
            (unless (eq subs before-subs)
              (loop :for pass :below tc:+fundep-max-depth+
                    :do (multiple-value-bind (next-preds subs-extended-p)
                            (run-discharge-pass)
                          (setf preds next-preds)
                          (unless subs-extended-p
                            (return))
                          (run-accessor-and-fd-loop nil))
                    :finally (util:coalton-bug "Fundep chain failed to converge")))))
        (values (tc:apply-substitution subs preds)
                (tc:apply-substitution subs accessors)
                subs)))))

(defun check-pattern-scope (hidden watermark result preds accessors subs location &optional inputs)
  "Skolems may occur inside the elaborated branch, not in its outward interface."
  (when hidden
    (labels ((find-hidden (ty)
               (find-if (lambda (v) (member v hidden :test #'tc:ty=))
                        (tc:type-variables ty)))
             (origin-notes (var var-str primary-loc)
               (let* ((origin (and *existential-origins*
                                   (gethash (tc:tyvar-id var) *existential-origins*)))
                      (pat-loc (cdr origin)))
                 (when (and pat-loc
                            (not (and primary-loc
                                      (eq (source:location-source primary-loc)
                                          (source:location-source pat-loc))
                                      (equalp (source:location-span primary-loc)
                                              (source:location-span pat-loc)))))
                   (list (tc-secondary-location
                          pat-loc
                          "existential type '~A' introduced by ~A here"
                          var-str
                          (car origin))))))
             (check-escape (ty &optional (via "result type") (shown ty))
               (let* ((ty (tc:apply-substitution subs ty))
                      (var (find-hidden ty)))
                 (when var
                   (with-shared-type-names ()
                     (let ((var-str (type-object-string var))
                           (shown-str (type-object-string (tc:apply-substitution subs shown))))
                       (apply #'tc-error
                              "Existential type escapes GADT pattern scope"
                              (tc-location location
                                           "Existential type '~A' escapes through ~A '~A'"
                                           var-str via shown-str)
                              (origin-notes var var-str location))))))))
      (check-escape result)
      (dolist (input inputs)
        (check-escape input "parameter type"))
      (dolist (sub subs)
        (when (< (tc:tyvar-id (tc:substitution-from sub)) watermark)
          (check-escape (tc:substitution-to sub) "an enclosing binding of type")))
      (dolist (pred preds)
        (let* ((pred (tc:apply-substitution subs pred))
               (var (find-hidden pred)))
          (when var
            (with-shared-type-names ()
              (let ((var-str (type-object-string var))
                    (pred-str (type-object-string pred))
                    (origin (and *existential-origins*
                                 (gethash (tc:tyvar-id var) *existential-origins*)))
                    (pred-loc (or (source:location pred) location)))
                (apply #'tc-error
                       "Unsatisfied constraint on existential type"
                       (if origin
                           (tc-location pred-loc
                                        "Cannot satisfy '~A'; constructor ~A does not provide it"
                                        pred-str (car origin))
                           (tc-location pred-loc
                                        "Cannot satisfy '~A' for existential type '~A'"
                                        pred-str var-str))
                       (origin-notes var var-str pred-loc)))))))
      (dolist (accessor accessors)
        (let* ((from (tc:apply-substitution subs (accessor-from accessor)))
               (to (tc:apply-substitution subs (accessor-to accessor)))
               (var (or (find-hidden from) (find-hidden to))))
          (when var
            (with-shared-type-names ()
              (let ((var-str (type-object-string var))
                    (from-str (type-object-string from))
                    (acc-loc (or (source:location accessor) location)))
                (apply #'tc-error
                       "Unresolved field accessor on existential type"
                       (if (tc:ty= from var)
                           (tc-location acc-loc
                                        "Cannot resolve field '~A' on existential type '~A'"
                                        (accessor-field accessor) var-str)
                           (tc-location acc-loc
                                        "Cannot resolve field '~A' on type '~A' containing existential type '~A'"
                                        (accessor-field accessor) from-str var-str))
                       (origin-notes var var-str acc-loc))))))))))

(defun copy-branch-env (env)
  (make-tc-env :env (tc-env-env env)
               :ty-table (alexandria:copy-hash-table (tc-env-ty-table env))
               :typevar-table (alexandria:copy-hash-table
                               (tc-env-typevar-table env))))

(defvar *refinable-pattern-skolems* nil
  "Skolems refinable by constructor result evidence in the current pattern.
:ALL is used only when the caller discharges pattern equations at scope exit.")

(defun improve-branch-wanted-predicates (preds accessors subs env &key watermark hidden)
  "Use enclosing pattern givens to determine flexible variables in PREDS."
  (when (or (null preds) (null *enclosing-predicates*))
    (return-from improve-branch-wanted-predicates (values preds accessors subs)))
  (let ((global (tc-env-env env)))
    (loop :for round :below tc:+fundep-max-depth+
          :for changed := nil
          :do (when accessors
                (multiple-value-bind (unsolved accessor-subs)
                    (solve-accessors (tc:apply-substitution subs accessors) global)
                  (when accessor-subs
                    (setf subs (tc:compose-substitution-lists accessor-subs subs)
                          changed t))
                  (setf accessors unsolved)))
              (dolist (allow-hidden-output-p '(nil t))
                (loop :for i :below tc:+fundep-max-depth+
                      :for new-subs := (improve-preds-from-givens global *enclosing-predicates* preds subs
                                                                  :watermark watermark
                                                                  :hidden hidden
                                                                  :allow-hidden-output-p allow-hidden-output-p)
                      :do (when (endp new-subs)
                            (return))
                          (setf subs (tc:compose-substitution-lists new-subs subs)
                                changed t)
                      :finally (util:coalton-bug "Fundep chain failed to converge")))
              (unless changed
                (return))
          :finally (util:coalton-bug "Fundep chain failed to converge"))
    (values (tc:apply-substitution subs preds) accessors subs)))

(defun outward-pattern-predicates (wanted given refined body-subs env)
  ;; A supplied dictionary is still the same dictionary after matching Refl.
  ;; Do not demand its branch-local spelling from the caller as a second one.
  (if (or (null refined) (eq given refined))
      wanted
      (let ((available (tc:apply-substitution body-subs refined)))
        (remove-if (lambda (pred) (tc:entail env available pred)) wanted))))

(defun defer-branch-result-predicates (result preds watermark subs evidence hidden env)
  "Retain a result-dependent proof until this explicit binding knows its result."
  (let* ((scope (first *branch-predicate-scopes*))
         (local-givens
           (remove-if (lambda (given)
                        (intersection hidden
                                      (tc:type-variables (tc:apply-substitution subs given))
                                      :test #'tc:ty=))
                      (tc:apply-substitution subs *enclosing-predicates*)))
         (givens (and scope
                      (append local-givens
                              (tc:apply-substitution subs (branch-predicate-scope-givens scope)))))
         (available (loop :for given :in givens :append (tc:superclass-closure env given)))
         (result-vars (tc:type-variables (tc:apply-substitution subs result))))
    (remove-if
     (lambda (pred)
       (let ((fresh (remove-if (lambda (var) (< (tc:tyvar-id var) watermark))
                               (tc:type-variables pred))))
         (when (and scope
                    (not (intersection hidden (tc:type-variables pred) :test #'tc:ty=))
                    (or (and *retain-unproved-branch-result-predicates* fresh
                             (every (lambda (var) (member var result-vars :test #'tc:ty=)) fresh))
                        (some (lambda (given)
                                (let ((match
                                        (handler-case
                                            (remove-if
                                             (lambda (s)
                                               (tc:ty= (tc:substitution-from s) (tc:substitution-to s)))
                                             (tc:predicate-match pred given))
                                          (tc:coalton-internal-type-error () nil))))
                                  (and match
                                       (every (lambda (s)
                                                (let ((var (tc:substitution-from s)))
                                                  (and (>= (tc:tyvar-id var) watermark)
                                                       (member var result-vars :test #'tc:ty=))))
                                              match))))
                              available)))
           ;; This is an obligation, not an equation or a selected dictionary.
           (push (make-branch-predicate-obligation :predicate pred :givens givens
                                                   :evidence evidence
                                                   :hidden (tc:union-tys hidden *enclosing-pattern-existentials*))
                 (branch-predicate-scope-obligations scope))
           t)))
     preds)))

(defun rebase-branch-result-evidence (evidence subs)
  "Transport both sides of saved local equations into the completed result's vocabulary."
  (let ((local (tc:compose-substitution-lists subs evidence)))
    (dolist (equation evidence local)
      (let ((from (tc:apply-substitution subs (tc:substitution-from equation)))
            (to (tc:apply-substitution subs (tc:substitution-to equation))))
        (unless (tc:ty= from (tc:substitution-from equation))
          (handler-case
              (setf local (tc:unify-given local from to ':all))
            (tc:coalton-internal-type-error ()
              ;; Pattern compatibility and declaration generality own
              ;; contradictory arms, including their diagnostic locations.
              (return-from rebase-branch-result-evidence
                (tc:compose-substitution-lists subs evidence)))))))))

(defun resolve-branch-result-predicates (scope subs env &key defer-hidden)
  "Return unproved predicates and their obligations. During improvement, leave
predicates mentioning a hidden type pending: they cannot drive outward inference.
The final call must discharge them from the saved evidence or report an escape."
  (loop :for obligation :in (reverse (branch-predicate-scope-obligations scope))
        :for evidence := (rebase-branch-result-evidence
                          (branch-predicate-obligation-evidence obligation) subs)
        :for pred := (tc:apply-substitution evidence
                                           (tc:apply-substitution subs (branch-predicate-obligation-predicate obligation)))
        :for givens := (tc:refine-given-superclasses
                        env (tc:apply-substitution evidence
                                                   (tc:apply-substitution subs
                                                                          (branch-predicate-obligation-givens obligation))))
        :unless (or (and defer-hidden (branch-predicate-obligation-hidden obligation)
                         (intersection (tc:type-variables pred) (branch-predicate-obligation-hidden obligation)
                                       :test #'tc:ty=))
                    (tc:entail env givens pred))
          :do (check-pattern-scope (branch-predicate-obligation-hidden obligation) nil tc:*unit-type*
                                   (list pred) nil nil (source:location pred))
          :and :collect pred :into preds
          :and :collect obligation :into obligations
        :finally (return (values preds obligations))))

(defun branch-predicate-mark ()
  (when *branch-predicate-scopes*
    (let ((scope (first *branch-predicate-scopes*)))
      (cons (branch-predicate-scope-obligations scope)
            (branch-predicate-scope-refinements scope)))))

(defun refine-branch-result-predicates (mark subs)
  ;; Preserve local equations before an enclosing pattern scope discards them.
  ;; The saved list tail excludes obligations belonging to earlier siblings.
  (loop :for tail :on (and *branch-predicate-scopes*
                          (branch-predicate-scope-obligations (first *branch-predicate-scopes*)))
        :for obligation := (car tail)
        :until (eq tail (car mark))
        :do (setf (car tail)
                  (make-branch-predicate-obligation
                   :predicate (tc:apply-substitution subs (branch-predicate-obligation-predicate obligation))
                   :givens (tc:apply-substitution subs (branch-predicate-obligation-givens obligation))
                   :evidence (tc:compose-substitution-lists subs (branch-predicate-obligation-evidence obligation))
                   :hidden (branch-predicate-obligation-hidden obligation))))
  (loop :for tail :on (and *branch-predicate-scopes*
                          (branch-predicate-scope-refinements (first *branch-predicate-scopes*)))
        :for refinement := (car tail)
        :until (eq tail (cdr mark))
        :do (setf (car tail)
                  (cons (car refinement)
                        (tc:compose-substitution-lists subs (cdr refinement))))))

(defun infer-handler-branch-body (body pat-node pat-preds expected-type hidden subs env)
  "Infer the BODY of a CATCH or RESUMABLE branch whose pattern opened the
HIDDEN local type variables, returning the values of INFER-EXPRESSION-TYPE."
  (let* ((watermark tc:*next-variable-id*)
         (predicate-mark (branch-predicate-mark))
         (pat-preds (tc:refine-given-superclasses
                     (tc-env-env env)
                     (tc:apply-substitution subs pat-preds)))
         (outer-givens *enclosing-predicates*)
         (*enclosing-predicates*
           (append pat-preds
                   (if (or hidden pat-preds)
                       (tc:refine-given-superclasses
                        (tc-env-env env)
                        (tc:apply-substitution subs outer-givens))
                       outer-givens)))
         (branch-env (if hidden
                         (tc-env-extend-type-variable-scope (copy-branch-env env) nil :hidden hidden)
                         env)))
    (multiple-value-bind (type preds accessors node subs)
        (let ((*gadt-return-targets* (if hidden *return-blocks* *gadt-return-targets*))
              (*enclosing-pattern-existentials*
                (tc:union-tys hidden *enclosing-pattern-existentials*))
              (*enclosing-constructor-predicates*
                (or (not (null pat-preds)) *enclosing-constructor-predicates*))
              (*branch-result-scope* (unless hidden *branch-result-scope*)))
          (infer-expression-type body expected-type subs branch-env))
      (setf preds (append (pattern-predicates pat-node) preds))
      (when (or pat-preds *enclosing-constructor-predicates*)
        (multiple-value-setq (preds accessors subs)
          (improve-branch-wanted-predicates
           preds accessors subs branch-env
           :watermark watermark
           :hidden (tc:union-tys hidden *enclosing-pattern-existentials*))))
      (multiple-value-setq (preds accessors subs)
        (discharge-hidden-obligations hidden preds accessors subs branch-env watermark))
      (refine-branch-result-predicates predicate-mark subs)
      (setf preds
            (outward-pattern-predicates
             (tc:apply-substitution subs preds)
             outer-givens *enclosing-predicates* subs (tc-env-env branch-env)))
      (values type preds accessors node subs))))

(defun finalize-branch-result-node (node scope subs)
  "Elaborate each branch in the same local types used to discharge its predicates."
  (let ((node (tc:apply-substitution subs node)))
    (unless (branch-predicate-scope-refinements scope)
      (return-from finalize-branch-result-node node))
    (traverse
     node
     (make-traverse-block
      :include-reflected-operands-p t
      :match-branch
      (lambda (branch)
        (let ((refinement (assoc (node-match-branch-id branch)
                                 (branch-predicate-scope-refinements scope))))
          (if refinement
              (make-node-match-branch
               :id (node-match-branch-id branch)
               :pattern (node-match-branch-pattern branch)
               :body (tc:apply-substitution
                      (rebase-branch-result-evidence (cdr refinement) subs)
                      (node-match-branch-body branch))
               :location (source:location branch))
              branch)))))))

(defun finalize-branch-result-proofs (binding original scope subs)
  (let ((binding (tc:apply-substitution subs binding)))
    (unless (branch-predicate-scope-refinements scope)
      (return-from finalize-branch-result-proofs binding))
    (flet ((rebuild (name body &optional params keyword-params)
             (build-typed-binding original name (finalize-branch-result-node body scope subs)
                                  params keyword-params)))
      (etypecase binding
        (toplevel-define
         (rebuild (toplevel-define-name binding)
                  (toplevel-define-body binding)
                  (toplevel-define-params binding)
                  (toplevel-define-keyword-params binding)))
        (node-let-binding
         (rebuild (node-let-binding-name binding)
                  (node-let-binding-value binding)))
        (instance-method-definition
         (rebuild (instance-method-definition-name binding)
                  (instance-method-definition-body binding)
                  (instance-method-definition-params binding)
                  (instance-method-definition-keyword-params binding)))))))

(defun specialize-lisp-capture (type preds watermark env)
  "Instantiate a polymorphic foreign capture without equating lexical types."
  (let ((subs nil)
        (available (loop :for pred :in *enclosing-predicates*
                         :append (tc:superclass-closure env pred))))
    (dolist (pred preds)
      (let ((matches
              (remove-duplicates
               (loop :for given :in available
                     :for match := (handler-case
                                       (remove-if (lambda (sub)
                                                    (tc:ty= (tc:substitution-from sub)
                                                            (tc:substitution-to sub)))
                                                  (tc:predicate-match pred given subs))
                                     (tc:coalton-internal-type-error () nil))
                     :when (and match
                                (every (lambda (sub)
                                         (>= (tc:tyvar-id (tc:substitution-from sub)) watermark))
                                       match))
                       :collect (cons (tc:apply-substitution match pred) match))
               :test #'tc:type-predicate= :key #'car)))
        (when (= 1 (length matches))
          (setf subs (tc:compose-substitution-lists (cdar matches) subs)))))
    (let ((preds (tc:apply-substitution subs preds)))
      (dolist (pred preds)
        (when (some (lambda (var) (>= (tc:tyvar-id var) watermark))
                    (tc:type-variables pred))
          (error-ambiguous-pred pred)))
      (values (tc:apply-substitution subs type) preds))))

(defun skolem-renamings (vars &key existential-p)
  (loop :for var :in vars
        :collect (tc:make-substitution
                  :from var
                  :to (tc:make-skolem :kind (tc:kind-of var)
                                      :source-name (tc:tyvar-source-name var)
                                      :existential-p existential-p
                                      :allow-result-p (tc:tyvar-allow-result-p var)))))

(defun freeze-pattern-indices (input-types subs)
  (tc:compose-substitution-lists
   (skolem-renamings (remove-if #'tc:tyvar-rigid-p
                                (tc:type-variables (tc:apply-substitution subs input-types))))
   subs))

(defun branch-index-renamings (input-types base-subs pattern-subs)
  "Name residual index variables in the vocabulary of the enclosing scope."
  (let ((outer (tc:type-variables (tc:apply-substitution base-subs input-types)))
        (renamings nil))
    (dolist (var outer renamings)
      (let ((rep (tc:apply-substitution pattern-subs var)))
        (when (and (tc:tyvar-p rep)
                   (not (find rep outer :test #'tc:ty=))
                   (not (find rep renamings :key #'tc:substitution-from :test #'tc:ty=)))
          (push (tc:make-substitution :from rep :to var) renamings))))))

(defun branch-body-equations (pattern-subs body-subs watermark)
  "Return the equations required by the body, not the equalities given by the pattern.
Composition also rewrites the ranges of older substitutions. Re-exporting
those older domains would turn a branch-local equality into an outer one."
  (loop :for sub :in body-subs
        :for var := (tc:substitution-from sub)
        :when (and (or (not watermark) (< (tc:tyvar-id var) watermark))
                   (not (find var pattern-subs :key #'tc:substitution-from :test #'tc:ty=)))
          :collect sub))

(defun discharge-pattern-renamings (renamings subs)
  (remove-if (lambda (sub) (tc:ty= (tc:substitution-from sub) (tc:substitution-to sub)))
             (tc:compose-substitution-lists renamings subs)))

(defun branch-input-evidence (inputs base pattern-subs)
  (loop :for var :in (tc:type-variables (tc:apply-substitution base inputs))
        :for local := (tc:apply-substitution pattern-subs var)
        :unless (tc:ty= var local)
          :collect (tc:make-substitution :from var :to local)))

(defun contextual-return-result-type (type subs)
  (dolist (context *return-result-contexts*)
    (destructuring-bind (actual expected watermark) context
      (let ((renamings (handler-case
                          (tc:match (tc:apply-substitution subs actual)
                                    (tc:apply-substitution subs expected))
                        (tc:coalton-internal-type-error () nil))))
        ;; Only fresh result components may receive a hint. Caller variables
        ;; must not be restricted to make the contextual spelling fit.
        (when (every (lambda (s) (>= (tc:tyvar-id (tc:substitution-from s)) watermark))
                     renamings)
          (let* ((type (tc:apply-substitution subs type))
                 (contextual-type (tc:apply-substitution renamings type)))
            (unless (tc:ty= type contextual-type)
              (return contextual-type))))))))

(defun project-branch-result (type evidence hidden body-subs node)
  "Express TYPE in the enclosing scope. Where a result can be spelled in
several ways, keep the choice monomorphic until its uses are known."
  (labels ((project (ty)
             (let* ((aliases (loop :for eqn :in evidence
                                   :when (tc:ty= ty (tc:apply-substitution body-subs (tc:substitution-to eqn)))
                                     :collect (tc:substitution-from eqn)))
                    (expanded
                      (typecase ty
                        (tc:tapp
                         (tc:make-tapp :from (project (tc:tapp-from ty))
                                       :to (project (tc:tapp-to ty)) :alias (tc:ty-alias ty)))
                        (tc:function-ty
                         (tc:make-function-ty
                          :alias (tc:ty-alias ty)
                          :positional-input-types (mapcar #'project (tc:function-ty-positional-input-types ty))
                          :keyword-input-types
                          (loop :for entry :in (tc:function-ty-keyword-input-types ty)
                                :collect (tc:make-keyword-ty-entry
                                          :keyword (tc:keyword-ty-entry-keyword entry)
                                          :type (project (tc:keyword-ty-entry-type entry))))
                          :keyword-open-p (tc:function-ty-keyword-open-p ty)
                          :origin (tc:function-ty-origin ty)
                          :output-types (mapcar #'project (tc:function-ty-output-types ty))))
                        (tc:result-ty
                         (tc:make-result-ty :alias (tc:ty-alias ty)
                                            :output-types (mapcar #'project (tc:result-ty-output-types ty))))
                        (t ty))))
               (unless aliases (return-from project expanded))
               ;; List h can leave the arm as a when a = List h, but h
               ;; itself must never enter the outward type.
               (let ((candidates (if (intersection hidden (tc:type-variables expanded) :test #'tc:ty=)
                                     aliases
                                     (cons expanded aliases))))
                 (cond ((null (rest candidates)) (first candidates))
                       (t
                        (let ((var (tc:make-variable :kind (tc:kind-of ty))))
                          (push (make-branch-result-choice :type var :candidates candidates :node node)
                                (branch-result-scope-choices *branch-result-scope*))
                          var)))))))
    (project type)))

(defun unify-branch-result (subs expected actual node)
  (handler-case
      (tc:unify subs expected actual)
    (tc:coalton-internal-type-error ()
      (standard-expression-type-mismatch-error node subs expected actual))))

(defun solve-branch-result-choices (scope subs)
  (labels ((result (choice)
             (tc:apply-substitution subs (branch-result-choice-type choice)))
           (candidates (choice)
             (tc:apply-substitution subs (branch-result-choice-candidates choice))))
    (loop :for (choice . later) :on (reverse (branch-result-scope-choices scope))
          :for wanted := (result choice)
          :for options := (candidates choice)
          :unless (member wanted options :test #'tc:ty=)
            :do (let* ((others (remove-if-not (lambda (other) (tc:ty= wanted (result other))) later))
                       ;; Prefer a common spelling across all branches to
                       ;; specializing an input to make the first arm fit.
                       (common (find-if (lambda (ty)
                                          (every (lambda (other) (member ty (candidates other) :test #'tc:ty=))
                                                 others))
                                        options))
                       (chosen (or (and common (nth-value 1 (tc:try-unify subs wanted common)) common)
                                   (find-if (lambda (ty) (nth-value 1 (tc:try-unify subs wanted ty))) options)
                                   (first options))))
                  (setf subs (unify-branch-result subs wanted chosen (branch-result-choice-node choice)))))
    subs))

(defun branch-result-environment-variables (env-vars subs)
  ;; A lexical let may generalize independent components (e.g. the element
  ;; of None), but not an unsolved choice or the types it depends on.
  (let ((choices (and *branch-result-scope* (branch-result-scope-choices *branch-result-scope*)))
        (fixed
          (tc:type-variables
           (tc:apply-substitution
            subs (loop :for scope :in *branch-predicate-scopes*
                       :append (loop :for obligation :in (branch-predicate-scope-obligations scope)
                                     :append (cons (branch-predicate-obligation-predicate obligation)
                                                   (branch-predicate-obligation-givens obligation))))))))
    (setf env-vars (tc:union-tys env-vars fixed))
    (if choices
        (tc:union-tys env-vars
                      (tc:type-variables
                       (tc:apply-substitution
                        subs (loop :for choice :in choices
                                   :append (cons (branch-result-choice-type choice)
                                                 (branch-result-choice-candidates choice))))))
        env-vars)))

(defun export-nested-result-choices (scope pat-subs body-subs)
  ;; Keep the use-site type established by the body without substituting away
  ;; the candidates' outer index names. Existential arms finish their nested
  ;; checks before escape checking instead of exporting them.
  (when (and scope (branch-result-scope-choices scope))
    (let ((wanted (branch-body-equations pat-subs body-subs nil)))
      (dolist (choice (reverse (branch-result-scope-choices scope)))
        (push (make-branch-result-choice :type (tc:apply-substitution body-subs (branch-result-choice-type choice))
                                         :candidates (tc:apply-substitution wanted (branch-result-choice-candidates choice))
                                         :node (branch-result-choice-node choice))
              (branch-result-scope-choices *branch-result-scope*))))))

(defun pattern-literal-type (pat)
  (etypecase (parser:pattern-literal-value pat)
    (integer (tc:make-variable))
    (ratio tc:*fraction-type*)
    (single-float tc:*single-float-type*)
    (double-float tc:*double-float-type*)
    (string tc:*string-type*)
    (character tc:*char-type*)))

(defun merge-branch-equations (subs equations node)
  (dolist (eqn equations subs)
    (setf subs (unify-branch-result subs (tc:substitution-from eqn) (tc:substitution-to eqn) node))))

(defun pattern-contains-gadt-p (pattern env &optional memo)
  "Does PATTERN contain a GADT constructor? Cache subtrees when revisiting a row."
  (declare (type parser:pattern pattern)
           (type tc-env env)
           (values boolean))
  (labels ((walk (pat)
             (if memo (alexandria:ensure-gethash pat memo (inspect-pattern pat)) (inspect-pattern pat)))
           (inspect-pattern (pat)
             (typecase pat
               (parser:pattern-constructor
                (let ((ctor (tc:lookup-constructor
                             (tc-env-env env)
                             (parser:pattern-constructor-name pat)
                             :no-error t)))
                  (or (and ctor
                           (tc:constructor-entry-gadt-p ctor))
                      (some #'walk
                            (parser:pattern-constructor-patterns pat)))))
               (parser:pattern-binding
                (walk (parser:pattern-binding-pattern pat)))
               (t
                nil))))
    (walk pattern)))

(defun visit-pattern-queue (items env current-subs visit)
  "Visit ITEMS, lists headed by a pattern and its type, in evidence order.

A constructor whose input head is already known can reveal the type of another
column, so it is visited before that column's head is demanded. Otherwise the
first GADT pattern is visited, or the first pattern if there is none.
CURRENT-SUBS returns the substitutions to read input heads under. VISIT
returns the items that take the visited item's place in the queue, keeping
source order among patterns that need no evidence."
  (let ((gadt-memo (make-hash-table :test #'eq)))
    (flet ((gadt-p (pat)
             (pattern-contains-gadt-p pat env gadt-memo)))
      (loop :while items
            :for item := (let ((subs (funcall current-subs))
                               (first-witness nil))
                           (dolist (item items (or first-witness (first items)))
                             (when (gadt-p (first item))
                               (unless first-witness (setf first-witness item))
                               (when (tc:tycon-p (first (tc:flatten-type
                                                         (tc:apply-substitution subs (second item)))))
                                 (return item)))))
            :for children := (funcall visit item)
            :do (let ((tail (member item items :test #'eq)))
                  (setf items (append (ldiff items tail) children (rest tail))))))))

(defun constrain-pattern-inputs (patterns inputs subs env)
  "Infer the common input shapes, not the result-index equations of a particular row."
  (let ((local subs)
        (global (tc-env-env env)))
    (labels ((require-shape (type input pat)
               (let ((type (tc:apply-substitution local type))
                     (input (tc:apply-substitution local input)))
                 (handler-case
                     (let ((wanted (tc:unify nil type input)))
                       (setf subs (tc:compose-substitution-lists wanted subs)
                             local (tc:compose-substitution-lists wanted local)))
                   (tc:coalton-internal-type-error ()
                     (with-shared-type-names ()
                       (tc-error "Type mismatch"
                                 (tc-note pat "Expected type '~A' but pattern has type '~A'"
                                          (type-object-string input) (type-object-string type))))))))
             (visit-pattern (pat input)
               (typecase pat
                 (parser:pattern-binding
                  (visit-pattern (parser:pattern-binding-pattern pat) input))
                 (parser:pattern-literal
                  (require-shape (pattern-literal-type pat) input pat)
                  nil)
                 (parser:pattern-constructor
                  (let* ((name (parser:pattern-constructor-name pat))
                         (ctor (tc:lookup-constructor global name :no-error t)))
                    (when ctor
                      (let* ((ty (tc:qualified-ty-type (tc:fresh-inst (tc:lookup-value-type global name))))
                             (result (tc:function-return-type ty)))
                        (cond
                          ((tc:constructor-entry-gadt-p ctor)
                           (let ((entry (tc:lookup-type global (tc:constructor-entry-constructs ctor))))
                             (require-shape (tc:apply-type-argument-list
                                             (tc:type-entry-type entry)
                                             (mapcar #'tc:fresh-type-renamer (tc:type-entry-tyvars entry)))
                                            input pat))
                           (handler-case
                               (progn
                                 (setf local (tc:unify-pattern-result local result input ':all))
                                 ;; A nested witness can identify a variable
                                 ;; from an earlier constructor with an outer
                                 ;; index. Requirements on the residual type
                                 ;; must still reach that outer index.
                                 (setf local (discharge-pattern-renamings
                                              (branch-index-renamings inputs subs local) local)))
                             (tc:coalton-internal-type-error ()
                               (with-shared-type-names ()
                                 (tc-error "Type mismatch"
                                           (tc-note pat "Expected type '~A' but pattern has type '~A'"
                                                    (type-object-string (tc:apply-substitution local input))
                                                    (type-object-string result)))))))
                          (t (require-shape result input pat)))
                        (mapcar #'list (parser:pattern-constructor-patterns pat)
                                (tc:function-type-arguments ty)))))))))
      ;; Establish witness equations before asking what its sibling fields
      ;; need, as in INFER-PATTERN-ROW.
      (visit-pattern-queue (mapcar #'list patterns inputs) env
                           (lambda () local)
                           (lambda (item) (visit-pattern (first item) (second item)))))
    subs))

(defun open-constructor-pattern (pat expected-type subs env)
  "Commit PAT's constructor head against EXPECTED-TYPE and seal its local
variables, without looking at its fields.

Returns (VALUES CTOR-TY PAT-TY CTOR-PREDS EXISTENTIALS SUBS OPENINGS).
SUBS seals the field types in CTOR-TY. OPENINGS associates this occurrence's
sealed variables with the constructor's quantified binder positions."
  (let ((ctor (tc:lookup-constructor (tc-env-env env) (parser:pattern-constructor-name pat) :no-error t)))
    (unless ctor
      (tc-error "Unknown constructor"
                (tc-note pat "constructor is not known")))
    (let ((arity (tc:constructor-entry-arity ctor))
          (num-args (length (parser:pattern-constructor-patterns pat))))
      (unless (= arity num-args)
        (tc-error "Argument mismatch"
                  (tc-note pat "Constructor ~A takes ~D arguments but is given ~D"
                           (parser:pattern-constructor-name pat)
                           arity
                           num-args))))
    (let* ((scheme (tc:lookup-value-type (tc-env-env env) (parser:pattern-constructor-name pat)))
           (ctor-binders (tc:ty-scheme-instantiation-types scheme))
           (qual-ty (tc:fresh-inst scheme ctor-binders))
           (ctor-ty (tc:qualified-ty-type qual-ty))
           (ctor-preds (tc:instantiate-context-superclasses
                        (tc-env-env env)
                        (loop :for pred :in (tc:qualified-ty-predicates qual-ty)
                              :collect (tc:make-ty-predicate
                                        :class (tc:ty-predicate-class pred)
                                        :types (tc:ty-predicate-types pred)
                                        :location (source:location pat)))))
           (pat-ty (tc:function-return-type ctor-ty))
           (gadt-p (tc:constructor-entry-gadt-p ctor))
           (outer-vars (when gadt-p (tc:type-variables (tc:apply-substitution subs expected-type)))))
      (handler-case
          (progn
            (setf subs (tc:unify-pattern-result subs pat-ty expected-type
                                                (and gadt-p *refinable-pattern-skolems*)))
            (setf ctor-ty (tc:apply-substitution subs ctor-ty))
            (setf pat-ty (tc:function-return-type ctor-ty)))
        (tc:coalton-internal-type-error ()
          (with-shared-type-names ()
            (tc-error "Type mismatch"
                      (tc-note pat "Expected type '~A' but pattern has type '~A'"
                               (type-object-string (tc:apply-substitution subs expected-type))
                               (type-object-string (tc:apply-substitution subs pat-ty)))))))
      (let* ((ctor-preds (tc:apply-substitution subs ctor-preds))
             (pred-closure (loop :for pred :in ctor-preds
                                 :append (tc:superclass-closure (tc-env-env env) pred)))
             ;; A variable not named by the incoming indices is local. This
             ;; includes a component exposed by matching an index like List :x,
             ;; as well as any hidden superclass witness of a constructor predicate.
             (seal (when gadt-p
                     (skolem-renamings
                      (set-difference
                       (remove-if #'tc:tyvar-rigid-p (tc:type-variables (list ctor-ty pred-closure)))
                       (tc:apply-substitution subs outer-vars) :test #'tc:ty=)
                      :existential-p t)))
             (existentials (mapcar #'tc:substitution-to seal))
             (subs (tc:compose-substitution-lists seal subs))
             (ctor-ty (tc:apply-substitution subs ctor-ty))
             (pat-ty (tc:function-return-type ctor-ty))
             (ctor-preds (tc:refine-given-superclasses
                          (tc-env-env env)
                          (tc:apply-substitution subs ctor-preds)))
             (openings (when existentials
                         (loop :for var :in ctor-binders :for i :from 0
                               :for opened := (tc:apply-substitution subs var)
                               :when (member opened existentials :test #'tc:ty=)
                                 :collect (cons i opened)))))
        (when *existential-origins*
          (dolist (var existentials)
            (setf (gethash (tc:tyvar-id var) *existential-origins*)
                  (cons (parser:pattern-constructor-name pat)
                        (source:location pat)))))
        (values ctor-ty pat-ty ctor-preds existentials subs openings)))))

(defun infer-pattern-row (patterns types subs env)
  "Infer PATTERNS against TYPES as one row.

Every subpattern of the row, at any depth, waits in a single queue. Opening a
constructor commits only its own head; its fields join the queue in its place.
So a field whose type is still abstract waits for a sibling witness anywhere
in the row, while ordinary rows are still visited in source pre-order. Each
field may refine only the local variables of its enclosing constructors.

Returns (VALUES TYPED-PATTERNS SUBS PREDS HIDDEN TYPES), with the typed
patterns and their types in source order."
  (let ((records (make-hash-table :test #'eq))
        (hidden nil)
        (*type-string-environment* (or *type-string-environment* (%type-string-environment env)))
        (*existential-origins* (or *existential-origins* (make-hash-table :test #'eql))))
    ;; Each item carries the local variables its pattern may refine.
    (visit-pattern-queue
     (mapcar (lambda (pat type) (list pat type *refinable-pattern-skolems*)) patterns types)
     env
     (lambda () subs)
     (lambda (item)
       (destructuring-bind (pat type *refinable-pattern-skolems*) item
         (when (and (member pat patterns :test #'eq)
                    (typep pat '(or parser:pattern-binding parser:pattern-constructor)))
           (check-duplicates (parser:pattern-variables pat)
                             #'parser:pattern-var-name
                             (lambda (first second)
                               (tc-error "Duplicate pattern variable"
                                         (tc-note first "first definition here")
                                         (tc-note second "second definition here")))))
         (typecase pat
           (parser:pattern-binding
            (list (list (parser:pattern-binding-pattern pat) type *refinable-pattern-skolems*)
                  (list (parser:pattern-binding-var pat) type *refinable-pattern-skolems*)))
           (parser:pattern-constructor
            ;; Opening a constructor is the only point at which its
            ;; head and local variables are fixed.
            (multiple-value-bind (ctor-ty pat-ty ctor-preds existentials new-subs openings)
                (open-constructor-pattern pat type subs env)
              (setf subs new-subs
                    hidden (append hidden existentials)
                    (gethash pat records) (list pat-ty ctor-preds openings))
              (let ((inner (if (eq *refinable-pattern-skolems* ':all)
                               ':all
                               (append existentials *refinable-pattern-skolems*))))
                (loop :for field :in (parser:pattern-constructor-patterns pat)
                      :for field-ty :in (tc:function-type-arguments ctor-ty)
                      :collect (list field field-ty inner)))))
           (t
            (multiple-value-bind (leaf-ty _ typed new-subs)
                (infer-pattern-type pat type subs env)
              (declare (ignore _))
              (setf subs new-subs
                    (gethash pat records) (cons leaf-ty typed))
              nil))))))
    (labels ((build (pat)
               (let ((record (gethash pat records)))
                 (etypecase pat
                   (parser:pattern-binding
                    (multiple-value-bind (bound-ty bound-preds bound) (build (parser:pattern-binding-pattern pat))
                      (declare (ignore bound-ty))
                      (multiple-value-bind (var-ty _ var) (build (parser:pattern-binding-var pat))
                        (declare (ignore _))
                        (values var-ty bound-preds
                                (make-pattern-binding :type (tc:qualify nil var-ty)
                                                      :location (source:location pat)
                                                      :var var
                                                      :pattern bound)))))
                   (parser:pattern-constructor
                    (destructuring-bind (pat-ty ctor-preds openings) record
                      (let ((nodes nil)
                            (child-preds nil))
                        (dolist (field (parser:pattern-constructor-patterns pat))
                          (multiple-value-bind (_ ps node) (build field)
                            (declare (ignore _))
                            (push node nodes)
                            (setf child-preds (append child-preds ps))))
                        (let ((type (tc:apply-substitution subs pat-ty))
                              (ctor-preds (tc:apply-substitution subs ctor-preds)))
                          (values type
                                  (append ctor-preds (tc:apply-substitution subs child-preds))
                                  (make-pattern-constructor :type (tc:qualify nil type)
                                                            :location (source:location pat)
                                                            :name (parser:pattern-constructor-name pat)
                                                            :openings openings
                                                            :predicates ctor-preds
                                                            :dictionary-names (loop :for _ :in ctor-preds
                                                                                    :collect (gensym "CTOR-DICT-"))
                                                            :patterns (nreverse nodes)))))))
                   (parser:pattern
                    (values (car record) nil (cdr record)))))))
      (let ((nodes nil)
            (types nil)
            (preds nil))
        (dolist (pat patterns)
          (multiple-value-bind (type ps node) (build pat)
            (push node nodes)
            (push type types)
            (setf preds (append preds ps))))
        (values (nreverse nodes) subs preds hidden (nreverse types))))))

(defun infer-pattern-tree (pat expected-type subs env)
  "Infer a structured pattern as a one-column row.

Returns (VALUES INFERRED-TYPE PREDS NODE SUBSTITUTIONS EXISTENTIAL-VARS)"
  (multiple-value-bind (nodes subs preds hidden types)
      (infer-pattern-row (list pat) (list expected-type) subs env)
    (values (first types) preds (first nodes) subs hidden)))

(defun scope-pattern-bindings (nodes last-node env &optional do-location)
  "Turn a GADT binder and its continuation into a single-arm match. For <-
only the monadic action stays in the prefix; the match runs in its callback."
  (loop :for tail :on nodes
        :for bind := (first tail)
        :for pat := (typecase bind
                      (parser:node-bind (parser:node-bind-pattern bind))
                      (parser:node-do-bind (parser:node-do-bind-pattern bind)))
        :when (and pat (pattern-contains-gadt-p pat env))
          :do (let* ((location (source:location bind))
                     (temp (when (typep bind 'parser:node-do-bind) (gensym "BOUND-")))
                     (value (if temp
                                (make-parser-variable-node temp location)
                                (parser:node-bind-expr bind)))
                     (body (if (and do-location (rest tail))
                               (make-parser-body (parser:make-node-do :nodes (rest tail) :last-node last-node
                                                                     :location do-location))
                               (parser:make-node-body :nodes (rest tail) :last-node last-node)))
                     (prefix (ldiff nodes tail)))
                (when temp
                  (setf prefix
                        (nconc prefix (list (parser:make-node-do-bind
                                             :pattern (make-parser-pattern-var temp location)
                                             :expr (parser:node-do-bind-expr bind)
                                             :location location)))))
                (return (values prefix
                                (parser:make-node-match
                                 :binding-p (null temp) :location location :expr value
                                 :branches (list (parser:make-node-match-branch
                                                  :pattern pat :body body :location location))))))
        :finally (return (values nodes last-node))))

(defun infer-application-rator (node expected-type subs env)
  (let ((watermark tc:*next-variable-id*))
    (multiple-value-bind (ty preds accessors typed subs)
        (infer-expression-type (parser:node-application-rator node) (tc:make-variable) subs env)
      ;; An instantiated result can determine the argument type before a
      ;; GADT match in that argument needs it. Never restrict caller variables
      ;; to obtain this hint; the ordinary result check still runs afterward.
      (let ((type (tc:apply-substitution subs ty)))
        (when (tc:function-type-p type)
          (let ((result (tc:function-return-type type)))
            (when (and (not (typep result 'tc:forall-ty))
                       (some (lambda (v) (>= (tc:tyvar-id v) watermark)) (tc:type-variables result)))
              (multiple-value-bind (hint possible-p)
                  (tc:try-unify nil result (tc:apply-substitution subs expected-type))
                (when (and possible-p
                           (every (lambda (s) (>= (tc:tyvar-id (tc:substitution-from s)) watermark)) hint))
                  (setf subs (tc:compose-substitution-lists hint subs))))))))
      (values ty preds accessors typed subs watermark))))

(defgeneric infer-expression-type (node expected-type subs env)
  (:documentation "Infer the type of NODE and then unify against EXPECTED-TYPE

Returns (VALUES INFERRED-TYPE PREDICATES NODE SUBSTITUTIONS)")
  (:method :around (node expected-type subs env)
    (with-type-string-environment (env)
      (let ((pre-inferred (and *pre-inferred-builder-items*
                               (gethash node *pre-inferred-builder-items*))))
        (if (null pre-inferred)
            (let ((effective-expected (tc:apply-substitution subs expected-type)))
              (if (and (typep effective-expected 'tc:forall-ty)
                       (not (typep node '(or parser:node-body
                                             parser:node-block
                                             parser:node-the))))
                  (check-forall-expression-type node effective-expected subs env)
                  (call-next-method)))
            (destructuring-bind (item-ty preds accessors typed-item) pre-inferred
              (remhash node *pre-inferred-builder-items*)
              (handler-case
                  (setf subs (tc:unify subs item-ty expected-type))
                (tc:coalton-internal-type-error ()
                  (standard-expression-type-mismatch-error node subs expected-type item-ty)))
              (values (tc:apply-substitution subs item-ty)
                      (tc:apply-substitution subs preds)
                      (tc:apply-substitution subs accessors)
                      (tc:apply-substitution subs typed-item)
                      subs))))))
  (:method ((node parser:node-literal) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node-literal tc:substitution-list &optional))

    (let ((ty (etypecase (parser:node-literal-value node)
                (ratio        tc:*fraction-type*)
                (single-float tc:*single-float-type*)
                (double-float tc:*double-float-type*)
                (string       tc:*string-type*)
                (character    tc:*char-type*))))

      (handler-case
          (progn
            (setf subs (tc:unify subs ty expected-type))
            (let ((type (tc:apply-substitution subs ty)))
              (values
               type
               nil
               nil
               (make-node-literal
                :type (tc:qualify nil type)
                :location (source:location node)
                :value (parser:node-literal-value node))
               subs)))

        (tc:coalton-internal-type-error ()
          (standard-expression-type-mismatch-error node subs expected-type ty)))))

  (:method ((node parser:node-accessor) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node-accessor tc:substitution-list))

    (let* ((from-ty
             (tc:make-variable))
           (to-ty
             (tc:make-variable))
           (ty
             (tc:make-function-type from-ty to-ty)))
      (handler-case
          (progn
            (setf subs (tc:unify subs ty expected-type))
            (let ((type (tc:apply-substitution subs ty)))
              (values
               type
               nil
               (list
                (make-accessor
                 :from from-ty
                 :to to-ty
                 :field (parser:node-accessor-name node)
                 :location (source:location node)))
               (make-node-accessor
                :type (tc:qualify nil type)
                :location (source:location node)
                :name (parser:node-accessor-name node))
               subs)))
        (tc:coalton-internal-type-error ()
          (standard-expression-type-mismatch-error node subs expected-type ty)))))

  (:method ((node parser:node-integer-literal) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node-integer-literal tc:substitution-list &optional))
    
    (let* ((num
             (util:find-symbol "NUM" "COALTON/CLASSES"))
           (tvar
             (tc:make-variable))
           (pred
             (tc:make-ty-predicate :class num :types (list tvar) :location (source:location node))))
      (handler-case
          (progn
            (setf subs (tc:unify subs tvar expected-type))
            (let ((type (tc:apply-substitution subs tvar)))
              (values
               type
               (list pred)
               nil
               (make-node-integer-literal
                :type (tc:qualify nil type)
                :location (source:location node)
                :value (parser:node-integer-literal-value node))
               subs)))
        (tc:coalton-internal-type-error ()
          (standard-expression-type-mismatch-error node subs expected-type tvar)))))

  (:method ((node parser:node-variable) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node tc:substitution-list &optional))

    (multiple-value-bind (ty preds)
        (tc-env-lookup-value env node)
      (let ((effective-ty (tc:apply-substitution subs ty)))
        (handler-case
            (progn
              (cond
                ((and (typep effective-ty 'tc:function-ty)
                      (typep expected-type 'tc:function-ty))
                 (multiple-value-bind (subs_ visible-type narrowed-type wrapper-needed-p)
                     (coerce-function-value-type effective-ty expected-type subs)
                   (declare (ignore wrapper-needed-p))
                   (setf subs subs_)
                   (when (and (not (tc:ty= effective-ty narrowed-type))
                              (typep narrowed-type 'tc:function-ty))
                     (setf subs (extend-function-type-in-substitutions
                                 subs
                                 (tc:apply-substitution subs effective-ty)
                                 narrowed-type))
                     (maybe-update-local-function-type env node narrowed-type))
                   (let ((preds (tc:apply-substitution subs preds)))
                     (values
                      visible-type
                      preds
                      nil
                      (make-node-variable
                       :type (tc:qualify preds visible-type)
                       :location (source:location node)
                       :name (parser:node-variable-name node))
                      subs))))
                (t
                 (setf subs (tc:unify subs effective-ty expected-type))
                 (let ((type (tc:apply-substitution subs effective-ty))
                       (preds (tc:apply-substitution subs preds)))
                   (values
                    type
                    preds
                    nil
                    (make-node-variable
                     :type (tc:qualify preds type)
                     :location (source:location node)
                     :name (parser:node-variable-name node))
                    subs)))))
          (tc:coalton-internal-type-error ()
            (standard-expression-type-mismatch-error node subs expected-type effective-ty))))))

  (:method ((node parser:node-values) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node-values tc:substitution-list &optional))

    (let ((reversed-preds nil)
          (accessors nil)
          (typed-values nil)
          (component-types nil))
      (dolist (raw-value (parser:node-values-nodes node))
        (multiple-value-bind (component-ty preds_ accessors_ typed-value subs_)
            (infer-expression-type raw-value (tc:make-variable) subs env)
          (setf subs subs_)
          (setf reversed-preds (revappend preds_ reversed-preds))
          (setf accessors (append accessors accessors_))
          (push typed-value typed-values)
          (push (tc:apply-substitution subs component-ty) component-types)))
      (setf typed-values (nreverse typed-values))
      (setf component-types (nreverse component-types))
      (let ((result-ty (values-result-type component-types)))
        (handler-case
            (progn
              (setf subs (tc:unify subs result-ty expected-type))
              (let ((type (tc:apply-substitution subs result-ty)))
                (values
                 type
                 (nreverse reversed-preds)
                 accessors
                 (make-node-values
                  :type (tc:qualify nil type)
                  :location (source:location node)
                  :nodes typed-values)
                 subs)))
          (tc:coalton-internal-type-error ()
            (standard-expression-type-mismatch-error node subs expected-type result-ty))))))

  (:method ((node parser:node-application) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node tc:substitution-list &optional))

    (multiple-value-bind (fun-ty preds accessors rator-node subs watermark)
        (infer-application-rator node expected-type subs env)

      (let* ((positional-rands (or (parser:node-application-rands node) nil))
             (keyword-rands (or (parser:node-application-keyword-rands node) nil))
             (fun-ty_ (tc:apply-substitution subs fun-ty))
             (typed-rands (make-array (length positional-rands) :initial-element nil))
             (typed-keyword-rands nil)
             (reversed-preds (reverse preds))
             (*return-result-contexts* *return-result-contexts*))

        (when (tc:tyvar-p fun-ty_)
          (multiple-value-bind (resolved-ty subs_)
              (resolve-tyvar-application-type fun-ty_ node expected-type subs
                                              positional-rands keyword-rands)
            (setf fun-ty_ resolved-ty
                  subs subs_)))

        (unless (tc:function-type-p fun-ty_)
          (tc-error "Argument error"
                    (tc-note node
                             "Unable to call value of type '~A': it is not a function"
                             (type-object-string (tc:apply-substitution subs fun-ty_)))))

        (let ((context (contextual-return-result-type expected-type subs))
              (result (tc:function-return-type fun-ty_)))
          (when (and context (not (typep result 'tc:forall-ty)))
            (push (list result context watermark) *return-result-contexts*)))

        (unless (= (length positional-rands) (tc:function-input-arity fun-ty_))
          (tc-error "Argument error"
                    (tc-note node
                             "Function call has ~D positional arguments but inferred type '~A' takes ~D"
                             (length positional-rands)
                             (type-object-string (tc:apply-substitution subs fun-ty_))
                             (tc:function-input-arity fun-ty_))))

        (let ((expected-rand-types (tc:function-type-arguments fun-ty_)))
          ;; First pass: infer non-forall positional arguments so outer type variables
          ;; are determined before checking higher-rank arguments.
          (loop :for rand :in positional-rands
                :for expected-rand-ty :in expected-rand-types
                :for idx :from 0
                :unless (typep (tc:apply-substitution subs expected-rand-ty) 'tc:forall-ty)
                  :do (multiple-value-bind (ty_ preds_ accessors_ node_ subs_)
                          (infer-expression-type rand expected-rand-ty subs env)
                        (declare (ignore ty_))
                        (setf reversed-preds (revappend preds_ reversed-preds))
                        (setf accessors (append accessors accessors_))
                        (setf subs subs_)
                        (setf (aref typed-rands idx) node_)))

          ;; Second pass: check higher-rank (FORALL-TY) positional arguments.
          (loop :for rand :in positional-rands
                :for expected-rand-ty :in expected-rand-types
                :for idx :from 0
                :when (null (aref typed-rands idx))
                  :do (multiple-value-bind (ty_ preds_ accessors_ node_ subs_)
                          (infer-expression-type rand
                                                 (tc:apply-substitution subs expected-rand-ty)
                                                 subs
                                                 env)
                        (declare (ignore ty_))
                        (setf reversed-preds (revappend preds_ reversed-preds))
                        (setf accessors (append accessors accessors_))
                        (setf subs subs_)
                        (setf (aref typed-rands idx) node_))))

        (dolist (arg keyword-rands)
          (let* ((key (parser:keyword-src-name (parser:node-application-keyword-arg-keyword arg)))
                 (entry (function-keyword-entry fun-ty_ key)))
            (when (and (null entry)
                       (tc:function-ty-keyword-open-p fun-ty_))
              (let* ((new-entry (tc:make-keyword-ty-entry
                                 :keyword key
                                 :type (tc:make-variable)))
                     (old-fun-ty (tc:apply-substitution subs fun-ty_))
                     (new-fun-ty (extend-function-type-keywords old-fun-ty (list new-entry))))
                ;; Rebind every type variable bound to the open function type
                ;; so earlier and later uses of the operator see the new keyword.
                (setf subs (extend-function-type-in-substitutions subs old-fun-ty new-fun-ty))
                (setf fun-ty_ new-fun-ty)
                (maybe-update-local-function-type env
                                                  (parser:node-application-rator node)
                                                  fun-ty_)
                (when (typep rator-node 'node-variable)
                  (setf rator-node
                        (make-node-variable
                         :type (tc:qualify (tc:qualified-ty-predicates (node-type rator-node))
                                           fun-ty_)
                         :location (source:location rator-node)
                         :name (node-variable-name rator-node))))
                (setf entry (function-keyword-entry fun-ty_ key))))
            (unless entry
              (tc-error "Unknown keyword argument"
                        (tc-note arg "unknown keyword argument ~S" key)))
            (multiple-value-bind (ty_ preds_ accessors_ node_ subs_)
                (infer-expression-type (parser:node-application-keyword-arg-value arg)
                                       (tc:keyword-ty-entry-type entry)
                                       subs
                                       env)
             (declare (ignore ty_))
              (setf reversed-preds (revappend preds_ reversed-preds))
              (setf accessors (append accessors accessors_))
              (setf subs subs_)
              (push (make-node-application-keyword-arg
                     :keyword key
                     :value node_)
                    typed-keyword-rands))))

        (setf typed-keyword-rands (nreverse typed-keyword-rands)
              fun-ty_ (tc:apply-substitution subs fun-ty_))

        (let* ((raw-result-ty (tc:apply-substitution subs (tc:function-return-type fun-ty_)))
               (effective-expected (tc:apply-substitution subs expected-type))
               (inst-preds nil)
               (result-ty raw-result-ty))
          (when (and (typep raw-result-ty 'tc:forall-ty)
                     (not (typep effective-expected 'tc:forall-ty)))
            (let ((inst-qual (tc:instantiate-forall-ty raw-result-ty :rigid-p nil)))
              (setf result-ty (tc:qualified-ty-type inst-qual)
                    inst-preds (loop :for p :in (tc:qualified-ty-predicates inst-qual)
                                     :collect (tc:make-ty-predicate
                                               :class (tc:ty-predicate-class p)
                                               :types (tc:ty-predicate-types p)
                                               :location (source:location node))))))
          (handler-case
              (progn
                (setf subs (tc:unify subs result-ty expected-type))
                (let* ((type (tc:apply-substitution subs result-ty))
                       (inst-preds (tc:apply-substitution subs inst-preds))
                       (app-node
                         (make-node-application
                          :type (tc:qualify nil (if inst-preds raw-result-ty type))
                          :location (source:location node)
                          :rator (tc:apply-substitution subs rator-node)
                          :rands (tc:apply-substitution subs (coerce typed-rands 'list))
                          :keyword-rands (tc:apply-substitution subs typed-keyword-rands))))
                  (values type
                          (nreconc reversed-preds inst-preds)
                          accessors
                          (wrap-expression-with-instantiated-predicates
                           app-node
                           raw-result-ty
                           type
                           inst-preds
                           (source:location node))
                          subs)))
            (tc:coalton-internal-type-error ()
              (standard-expression-type-mismatch-error node subs expected-type result-ty)))))))

  (:method ((node parser:node-bind) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values null tc:ty-predicate-list accessor-list node-bind tc:substitution-list))

    (multiple-value-bind (expr-ty preds accessors expr-node subs)
        (infer-expression-type (parser:node-bind-expr node)
                               (tc:make-variable :kind tc:+kstar+ :allow-result-p t)
                               subs
                               env)

      ;; A let-bound variable requires exactly one value.  Void (zero
      ;; values) and multi-value results cannot be bound to a variable
      ;; -- use `let (values ...) = ...` instead.
      ;; Wildcard patterns (`let _ = ...`) are exempt: the programmer
      ;; is explicitly discarding the result.
      (let ((resolved-ty (tc:apply-substitution subs expr-ty)))
        (when (and (typep resolved-ty 'tc:result-ty)
                   (not (typep (parser:node-bind-pattern node)
                               'parser:pattern-wildcard)))
          (tc-error "Cannot bind to variable"
                    (tc-note node
                             "expression produces ~A but a let binding requires a single value"
                             (type-object-string resolved-ty)))))

      (multiple-value-bind (pat-ty preds_ pat-node subs)
          (infer-pattern-type (parser:node-bind-pattern node)
                              expr-ty   ; unify against expr-ty
                              subs
                              env)
        (declare (ignore pat-ty preds_))

        (setf preds (append preds (pattern-predicates pat-node)))

        (values nil         ; return nil as this is always thrown away
                preds
                accessors
                (make-node-bind
                 ;; NOTE: We don't attach type here because NODE-BIND has no
                 ;; meaningful type.
                 :location (source:location node)
                 :pattern pat-node
                 :expr expr-node)
                subs))))

  (:method ((node parser:node-values-bind) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values null tc:ty-predicate-list accessor-list node-values-bind tc:substitution-list))

    (let* ((component-types (loop :for _pattern :in (parser:node-values-bind-patterns node)
                                  :collect (tc:make-variable)))
           (expected-expr-type (values-result-type component-types)))
      (multiple-value-bind (expr-ty preds accessors expr-node subs)
          (let ((*direct-values-node* (parser:node-values-bind-expr node))
                (*direct-values-output-types* component-types))
            (infer-expression-type (parser:node-values-bind-expr node)
                                   expected-expr-type
                                   subs
                                   env))
        (let ((actual-arity (tc:multiple-value-output-arity expr-ty))
              (expected-arity (length component-types)))
          (unless (= actual-arity expected-arity)
            (tc-error "Values arity mismatch"
                      (tc-note node
                               "`values` binding expects ~D value~:P, but expression has ~D"
                               expected-arity
                               actual-arity)))
          (check-duplicates (parser:pattern-variables (parser:node-values-bind-patterns node))
                            #'parser:pattern-var-name
                            (lambda (first second)
                              (tc-error "Duplicate pattern variable"
                                        (tc-note first "first definition here")
                                        (tc-note second "second definition here"))))
          (let ((pattern-nodes nil))
            (loop :for subpattern :in (parser:node-values-bind-patterns node)
                  :for component-type :in (mapcar (lambda (type)
                                                    (tc:apply-substitution subs type))
                                                  component-types)
                  :do
                     (unless (typep subpattern '(or parser:pattern-var parser:pattern-wildcard))
                       (tc-error "Invalid values binding pattern"
                                 (tc-note subpattern
                                          "`values` bindings only support variables and `_`")))
                     (multiple-value-bind (_sub-ty preds_ sub-node subs_)
                         (infer-pattern-type subpattern component-type subs env)
                       (declare (ignore _sub-ty preds_))
                       (setf subs subs_)
                       (push sub-node pattern-nodes)))
            (setf pattern-nodes (nreverse pattern-nodes))
            (values nil
                    preds
                    accessors
                    (make-node-values-bind
                     :location (source:location node)
                     :patterns pattern-nodes
                     :expr expr-node)
                    subs))))))

  (:method ((node parser:node-body) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node-body tc:substitution-list))

    (multiple-value-bind (elements tail)
        (scope-pattern-bindings (parser:node-body-nodes node) (parser:node-body-last-node node) env)
      (let ((reversed-preds nil)
            (accessors nil)
            (own-scope-p (null *branch-result-scope*))
            (*branch-result-scope* (or *branch-result-scope* (make-branch-result-scope)))
            (nodes nil))
        (dolist (elem elements)
          (multiple-value-bind (_ ps as typed new-subs)
              (infer-expression-type elem (tc:make-variable :kind tc:+kstar+ :allow-result-p t) subs env)
            (declare (ignore _))
            (push typed nodes)
            (setf reversed-preds (revappend ps reversed-preds)
                  accessors (append accessors as)
                  subs new-subs)))
        (multiple-value-bind (ty ps as typed subs)
            (infer-expression-type tail expected-type subs env)
          (when own-scope-p
            (setf subs (solve-branch-result-choices *branch-result-scope* subs)))
          (values (tc:apply-substitution subs ty) (nreconc reversed-preds ps) (append accessors as)
                  (make-node-body :nodes (nreverse nodes) :last-node typed) subs)))))

  (:method ((node parser:node-abstraction) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node-abstraction tc:substitution-list &optional))

    (let* ((*branch-result-scope* nil)
           (effective-expected-type (tc:apply-substitution subs expected-type))
           (positional-params (parser:node-abstraction-params node))
           (keyword-params (parser:node-abstraction-keyword-params node)))
      (ensure-no-duplicate-function-parameters positional-params keyword-params)

      (when (and (not (tc:tyvar-p effective-expected-type))
                 (tc:function-type-p effective-expected-type)
                 (/= (length positional-params)
                     (tc:function-input-arity effective-expected-type)))
        (tc-error "Arity mismatch"
                  (tc-note node
                           "Function definition has ~D positional parameter~:P but expected type '~A' takes ~D"
                           (length positional-params)
                           (type-object-string effective-expected-type)
                           (tc:function-input-arity effective-expected-type))))

      (let* ((expected-function-type (and (tc:function-type-p effective-expected-type)
                                          effective-expected-type))
             (*retain-unproved-branch-result-predicates*
               (and *retain-unproved-branch-result-predicates* expected-function-type))
             (expected-return-type
               (and expected-function-type
                    (tc:function-return-type expected-function-type)))
             (body-return-block
               (body-return-block-node (parser:node-abstraction-body node)))
             (expected-keyword-table (make-hash-table :test #'eq))
             (expected-positional-input-types
               (and expected-function-type
                    (copy-list (tc:function-type-arguments expected-function-type))))

             (positional-arg-tys
               (loop :for pattern :in positional-params
                     :for expected-arg-ty := (pop expected-positional-input-types)
                     :for ty := (or expected-arg-ty
                                (tc:make-variable))
                     :collect ty))

             (gadt-positional-param-tys
               (remove-duplicates
                (loop :for pattern :in positional-params
                      :for ty :in positional-arg-tys
                      :when (pattern-contains-gadt-p pattern env)
                        :collect ty)
                :test #'tc:ty=))

             (abstraction-gadt-p (not (null gadt-positional-param-tys)))
             (abstraction-base-subs
               (if abstraction-gadt-p
                   (constrain-pattern-inputs positional-params positional-arg-tys subs env)
                   subs))
             (watermark tc:*next-variable-id*)
             (body-result-ty (or expected-return-type
                                 (tc:make-variable :kind tc:+kstar+ :allow-result-p t)))
             (*return-blocks*
               (if body-return-block
                   ;; Returns in keyword defaults target the body's block, so
                   ;; the body's NODE-BLOCK reuses this info.
                   (acons (parser:node-block-name body-return-block)
                          (make-return-block-info :type body-result-ty)
                          *return-blocks*)
                   *return-blocks*))
             (*gadt-return-targets* (if abstraction-gadt-p *return-blocks* *gadt-return-targets*))
             (env (if abstraction-gadt-p (copy-branch-env env) env))
             (local-subs (if abstraction-gadt-p
                             (freeze-pattern-indices gadt-positional-param-tys abstraction-base-subs)
                             abstraction-base-subs))

             (untouchable-existentials nil)
             (typed-positional-params nil)
             (pat-preds nil))

        (multiple-value-bind (params new-subs preds hidden)
            (let ((*refinable-pattern-skolems* ':all))
              (infer-pattern-row positional-params positional-arg-tys local-subs env))
          (setf local-subs new-subs
                typed-positional-params params
                pat-preds preds
                untouchable-existentials hidden))

        (let* ((*enclosing-pattern-existentials*
                 (tc:union-tys untouchable-existentials *enclosing-pattern-existentials*))
               (*enclosing-constructor-predicates*
                 (or (not (null pat-preds)) *enclosing-constructor-predicates*))
               (predicate-mark (branch-predicate-mark))
               (renamings
                 (and abstraction-gadt-p
                      (branch-index-renamings positional-arg-tys abstraction-base-subs local-subs)))

               (subs-after-positional-patterns
                 (if renamings (discharge-pattern-renamings renamings local-subs) local-subs))
               (pat-preds
                 (tc:refine-given-superclasses
                  (tc-env-env env)
                  (tc:apply-substitution subs-after-positional-patterns pat-preds)))
               (outer-givens *enclosing-predicates*)
               (*enclosing-predicates*
                 (append pat-preds
                         (if abstraction-gadt-p
                             (tc:refine-given-superclasses
                              (tc-env-env env)
                              (tc:apply-substitution subs-after-positional-patterns outer-givens))
                             outer-givens))))

          (setf local-subs subs-after-positional-patterns
                typed-positional-params (tc:apply-substitution local-subs typed-positional-params))
          (when untouchable-existentials
            (setf env (tc-env-extend-type-variable-scope env nil :hidden untouchable-existentials)))
          (when abstraction-gadt-p
            (tc:apply-substitution local-subs env))

          (when expected-function-type
            (dolist (entry (tc:function-ty-keyword-input-types expected-function-type))
              (setf (gethash (tc:keyword-ty-entry-keyword entry) expected-keyword-table) entry)))

          (multiple-value-bind (typed-keyword-params keyword-entry-types keyword-prefix-nodes
                                default-preds default-accessors local-subs)
              (infer-keyword-params keyword-params expected-keyword-table local-subs env)
            (multiple-value-bind (body-ty preds accessors body-node local-subs)
                (infer-expression-type (parser:node-abstraction-body node) body-result-ty local-subs env)
              (setf preds (nconc (pattern-predicates typed-positional-params) default-preds preds)
                    accessors (append default-accessors accessors))
              (when (or pat-preds *enclosing-constructor-predicates*)
                (multiple-value-setq (preds accessors local-subs)
                  (improve-branch-wanted-predicates
                   preds accessors local-subs env
                   :watermark watermark
                   :hidden *enclosing-pattern-existentials*)))
              (multiple-value-setq (preds accessors local-subs)
                (discharge-hidden-obligations untouchable-existentials
                                              preds
                                              accessors
                                              local-subs env watermark))
              (refine-branch-result-predicates predicate-mark local-subs)
              (flet ((in-body (object)
                       (if abstraction-gadt-p (tc:apply-substitution local-subs object) object)))
                (let* ((body-ty (tc:apply-substitution local-subs body-ty))
                       (typed-body (merge-keyword-prefix-nodes-into-body (nreverse keyword-prefix-nodes)
                                                                        body-node))
                       (preds (outward-pattern-predicates
                               (in-body preds)
                               outer-givens *enclosing-predicates* local-subs (tc-env-env env)))
                       (accessors (in-body accessors))
                       (keywords
                         (loop :for entry :in (nreverse keyword-entry-types)
                               :collect (or (and abstraction-gadt-p
                                                 (gethash (tc:keyword-ty-entry-keyword entry) expected-keyword-table))
                                            (in-body entry))))
                       (ty (tc:make-function-ty
                            :positional-input-types positional-arg-tys
                            :keyword-input-types (normalize-keyword-entries keywords)
                            :keyword-open-p nil
                            :output-types (if (and abstraction-gadt-p expected-function-type)
                                              (tc:function-ty-output-types expected-function-type)
                                              (inferred-node-output-types body-ty typed-body))))
                       (outward-subs
                         (if abstraction-gadt-p
                             (merge-branch-equations
                              abstraction-base-subs
                              (branch-body-equations subs-after-positional-patterns local-subs watermark)
                              node)
                             local-subs))
                       (expected (tc:apply-substitution outward-subs expected-type)))
                  (handler-case
                      (multiple-value-bind (subs type)
                          (if (and (typep ty 'tc:function-ty) (typep expected 'tc:function-ty))
                              (coerce-function-value-type ty expected outward-subs)
                              (let ((subs (tc:unify outward-subs ty expected)))
                                (values subs (tc:apply-substitution subs ty))))
                        (check-pattern-scope untouchable-existentials watermark (tc:function-return-type type)
                                             preds accessors subs (source:location node)
                                             (mapcar #'tc:keyword-ty-entry-type keywords))
                        (values type preds accessors
                                (make-node-abstraction :type (tc:qualify nil type)
                                                       :location (source:location node)
                                                       :params (in-body typed-positional-params)
                                                       ;; The defaults are in TYPED-BODY. These
                                                       ;; descriptors contain only binding names.
                                                       :keyword-params (nreverse typed-keyword-params)
                                                       :body (in-body typed-body))
                                subs))
                    (tc:coalton-internal-type-error ()
                      (standard-expression-type-mismatch-error node outward-subs expected ty)))))))))))

  (:method ((node parser:node-rec) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node-let tc:substitution-list))

    (infer-rec-node-type node expected-type subs env))

  (:method ((node parser:node-let) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node-let tc:substitution-list))

    (let* ((bindings (parser:node-let-bindings node))
           (declare-table (validate-local-bindings bindings (parser:node-let-declares node) :let)))
      (multiple-value-bind (preds accessors binding-nodes subs)
          (with-type-string-environment (env)
            (if (parser:node-let-sequential-p node)
                (infer-sequential-let-bindings bindings declare-table subs env)
                (infer-bindings-type bindings declare-table subs env)))

        (multiple-value-bind (ty preds_ accessors_ body-node subs)
            (infer-expression-type (parser:node-let-body node)
                                   expected-type ; pass through expected type
                                   subs
                                   env)
          (setf preds (append preds preds_))
          (setf accessors (append accessors accessors_))

          (values
           ty
           preds
           accessors
           (if (parser:node-let-sequential-p node)
               (nest-sequential-let-bindings
                binding-nodes
                body-node
                ty
                (source:location node))
               (make-node-let
                :type (tc:qualify nil ty)
                :location (source:location node)
                :bindings binding-nodes
                :body body-node))
           subs)))))

  (:method ((node parser:node-dynamic-let) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node-dynamic-let tc:substitution-list))

    (check-duplicates
     (parser:node-dynamic-let-bindings node)
     (alexandria:compose #'parser:node-variable-name #'parser:node-dynamic-binding-name)
     (lambda (first second)
       (tc-error "Duplicate binding in dynamic-bind"
                 (tc-note first "first binding here")
                 (tc-note second "second binding here"))))

    (let ((reversed-preds nil)
          (binding-nodes nil))
      (dolist (binding (parser:node-dynamic-let-bindings node))
        (multiple-value-bind (preds_ binding-node subs_)
            (infer-dynamic-binding-type binding subs env)
          (setf subs subs_)
          (setf reversed-preds (revappend preds_ reversed-preds))
          (push binding-node binding-nodes)))

      (multiple-value-bind (ty preds_ accessors body-node subs)
          (infer-expression-type (parser:node-dynamic-let-subexpr node)
                                 expected-type
                                 subs
                                 env)
        (values
         ty
         (nreconc reversed-preds preds_)
         accessors
         (make-node-dynamic-let
          :type (tc:qualify nil ty)
          :location (source:location node)
          :bindings (nreverse binding-nodes)
          :subexpr body-node)
         subs))))

  (:method ((node parser:node-lisp) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node-lisp tc:substitution-list &optional))

    (let ((declared-ty
            (tc:output-types-result-type
             (let ((output-types (parser:node-lisp-output-types node)))
               (cond
                 ((null output-types)
                  nil)
                 ((null (cdr output-types))
                  (list (parse-output-slot-type (first output-types)
                                                (tc-env-parser-env env))))
                 (t
                  (mapcar (lambda (output-type)
                            (parse-type output-type (tc-env-parser-env env)))
                          output-types)))))))

      (handler-case
          (progn
            (setf subs (tc:unify subs declared-ty expected-type))
            (let ((type (tc:apply-substitution subs declared-ty))

                  (var-nodes
                    (mapcar (lambda (var)
                              (let ((watermark tc:*next-variable-id*))
                                (multiple-value-bind (var-ty var-preds)
                                    (tc-env-lookup-value env var)
                                  (multiple-value-setq (var-ty var-preds)
                                    (specialize-lisp-capture var-ty var-preds watermark (tc-env-env env)))
                                  (make-node-variable
                                   :type (tc:qualify var-preds var-ty)
                                   :location (source:location var)
                                   :name (parser:node-variable-name var)))))
                            (parser:node-lisp-vars node))))
              (values
               type
               (loop :for var :in var-nodes :append (tc:qualified-ty-predicates (node-type var)))
               nil
               (make-node-lisp
                :options (parser:node-lisp-options node)
                :type (tc:qualify nil type)
                :location (source:location node)
                :vars var-nodes
                :var-names (parser:node-lisp-var-names node)
                :body (parser:node-lisp-body node))
               subs)))
        (tc:coalton-internal-type-error ()
          (standard-expression-type-mismatch-error node subs expected-type declared-ty)))))

  (:method ((node parser:node-match) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node-match tc:substitution-list &optional))

    ;; Infer the type of the expression being cased on
    (multiple-value-bind (expr-ty preds accessors expr-node subs)
        (infer-expression-type (parser:node-match-expr node)
                               (tc:make-variable)
                               subs
                               env)

      (let ((match-gadt-p
              (some (lambda (branch)
                      (pattern-contains-gadt-p
                       (parser:node-match-branch-pattern branch)
                       env))
                    (parser:node-match-branches node))))

        (if (not match-gadt-p)
            ;; Plain ADT or literal match
            (let* ((reversed-preds (reverse preds))
                   ;; Infer the type of each pattern, unifying against expr-ty
                   (pat-nodes
                     (loop :for branch :in (parser:node-match-branches node)
                           :for pattern := (parser:node-match-branch-pattern branch)
                           :collect (multiple-value-bind (pat-ty pat-preds pat-node subs_ untouchable-existentials)
                                        (infer-pattern-type pattern expr-ty subs env)
                                      (declare (ignore pat-ty pat-preds untouchable-existentials))
                                      (setf subs subs_)
                                      (setf reversed-preds (nreconc (pattern-predicates pat-node) reversed-preds))
                                      pat-node)))

                   ;; Check results in their context before nested patterns
                   ;; discharge their local index evidence.
                   (ret-ty expected-type)

                   ;; Infer the type of each branch, unifying against ret-ty
                   (branch-body-nodes
                     (loop :for branch :in (parser:node-match-branches node)
                           :for body := (parser:node-match-branch-body branch)
                           :collect (multiple-value-bind (body-ty preds_ accessors_ body-node subs_)
                                        (infer-expression-type body ret-ty subs env)
                                      (declare (ignore body-ty))
                                      (setf subs subs_)
                                      (setf reversed-preds (revappend preds_ reversed-preds))
                                      (setf accessors (append accessors accessors_))
                                      body-node)))

                   (branch-nodes
                     (loop :for branch in (parser:node-match-branches node)
                           :for pat-node :in pat-nodes
                           :for branch-body-node :in branch-body-nodes
                           :collect (make-node-match-branch
                                     :pattern pat-node
                                     :body branch-body-node
                                     :location (source:location branch)))))

              (handler-case
                  (progn
                    (setf subs (tc:unify subs ret-ty expected-type))
                    (let ((type (tc:apply-substitution subs ret-ty)))
                      (values
                       type
                       (nreverse reversed-preds)
                       accessors
                       (make-node-match
                        :type (tc:qualify nil type)
                        :location (source:location node)
                        :expr expr-node
                        :branches branch-nodes)
                       subs)))
                (tc:coalton-internal-type-error ()
                  (standard-expression-type-mismatch-error node subs expected-type ret-ty))))

            (let ((branches (parser:node-match-branches node))
                  (input-types (list expr-ty))
                  (own-scope-p (null *branch-result-scope*))
                  (*branch-result-scope* (or *branch-result-scope* (make-branch-result-scope)))
                  (typed-branches nil))
              ;; Branches refine the scrutinee's indices, so its type must be
              ;; known before they are typed. A field accessor in the scrutinee
              ;; would otherwise leave it as a variable unrelated to the field.
              (multiple-value-bind (unsolved accessor-subs)
                  (solve-accessors (tc:apply-substitution subs accessors) (tc-env-env env))
                (setf subs (tc:compose-substitution-lists accessor-subs subs)
                      accessors unsolved))
              (dolist (branch branches)
                (setf subs (constrain-pattern-inputs (list (parser:node-match-branch-pattern branch))
                                                     input-types subs env)))
              (let ((base-subs subs))
                (dolist (branch branches)
                  (let ((branch-env (copy-branch-env env))
                        (watermark tc:*next-variable-id*)
                        (pattern (parser:node-match-branch-pattern branch))
                        (body (parser:node-match-branch-body branch)))
                    (multiple-value-bind (_ pat-preds pat pat-subs hidden)
                        (let ((*refinable-pattern-skolems* ':all))
                          (infer-pattern-type pattern expr-ty (freeze-pattern-indices input-types base-subs)
                                              branch-env))
                      (declare (ignore _))
                      (setf pat-subs (discharge-pattern-renamings
                                      (branch-index-renamings input-types base-subs pat-subs) pat-subs)
                            pat (tc:apply-substitution pat-subs pat)
                            pat-preds (tc:refine-given-superclasses
                                       (tc-env-env env)
                                       (tc:apply-substitution pat-subs pat-preds)))
                      (when hidden
                        (setf branch-env (tc-env-extend-type-variable-scope branch-env nil :hidden hidden)))
                      (tc:apply-substitution pat-subs branch-env)
                      (let* ((outer-givens *enclosing-predicates*)
                             (*enclosing-predicates*
                               (append pat-preds
                                       (tc:refine-given-superclasses
                                        (tc-env-env env)
                                        (tc:apply-substitution pat-subs outer-givens))))
                             (result-context (contextual-return-result-type expected-type base-subs))
                             (expected (tc:apply-substitution base-subs (or result-context expected-type)))
                             (givens (append (branch-input-evidence input-types base-subs pat-subs)
                                             *enclosing-index-evidence*))
                             (evidence
                               (and (tc:tyvar-p expected)
                                    (not (member expected (tc:type-variables
                                                           (tc:apply-substitution base-subs input-types))
                                                 :test #'tc:ty=))
                                    (or givens pat-preds)))
                             (body-scope (unless hidden (make-branch-result-scope)))
                             (predicate-mark (branch-predicate-mark)))
                        (multiple-value-bind (body-ty body-preds body-accessors typed-body body-subs)
                            (let ((*gadt-return-targets* *return-blocks*)
                                  (*enclosing-index-evidence* givens)
                                  (*enclosing-pattern-existentials*
                                    (tc:union-tys hidden *enclosing-pattern-existentials*))
                                  (*enclosing-constructor-predicates*
                                    (or (not (null pat-preds)) *enclosing-constructor-predicates*))
                                  (*branch-result-scope* body-scope))
                              (infer-expression-type body (if evidence
                                                              (tc:fresh-type-renamer expected)
                                                              (tc:apply-substitution pat-subs
                                                                                     (or result-context expected-type)))
                                                     pat-subs branch-env))
                          (setf body-preds (append body-preds (pattern-predicates pat)))
                          (when (or pat-preds *enclosing-constructor-predicates*)
                            (multiple-value-setq (body-preds body-accessors body-subs)
                              (improve-branch-wanted-predicates
                               body-preds body-accessors body-subs branch-env
                               :watermark watermark
                               :hidden (tc:union-tys hidden *enclosing-pattern-existentials*))))
                          (multiple-value-setq (body-preds body-accessors body-subs)
                            (discharge-hidden-obligations hidden
                                                          body-preds
                                                          body-accessors body-subs branch-env watermark))
                          (refine-branch-result-predicates predicate-mark body-subs)
                          (when evidence
                            (setf body-preds
                                  (defer-branch-result-predicates
                                   body-ty (tc:apply-substitution body-subs body-preds) watermark
                                   body-subs givens hidden (tc-env-env env))))
                          (let ((last (node-body-last-node typed-body)))
                            (setf subs (merge-branch-equations
                                        subs (branch-body-equations pat-subs body-subs watermark) last))
                            (export-nested-result-choices body-scope pat-subs body-subs)
                            (when result-context
                              (setf subs (unify-branch-result subs expected-type result-context last)))
                            (when evidence
                              (let ((outward (project-branch-result (tc:apply-substitution body-subs body-ty)
                                                                    givens hidden body-subs last)))
                                (setf subs (unify-branch-result subs expected outward last)))))
                          ;; Reconnect the synthesized result before comparing
                          ;; dictionaries whose predicates mention that result.
                          (let ((local-subs (tc:compose-substitution-lists subs body-subs)))
                            (flet ((local-type (object) (tc:apply-substitution local-subs object)))
                              (let ((wanted (outward-pattern-predicates
                                             (local-type body-preds)
                                             outer-givens *enclosing-predicates* local-subs (tc-env-env env))))
                                (setf preds (append preds wanted)))
                              (setf accessors (append accessors (local-type body-accessors)))
                              (let ((typed-branch
                                      (make-node-match-branch :pattern (local-type pat)
                                                             :body (local-type typed-body)
                                                             :location (source:location branch))))
                                (push typed-branch typed-branches)
                                (when (and evidence *branch-predicate-scopes*)
                                  (push (cons (node-match-branch-id typed-branch) body-subs)
                                        (branch-predicate-scope-refinements
                                         (first *branch-predicate-scopes*)))))))
                          (check-pattern-scope hidden watermark expected-type preds accessors subs
                                               (source:location branch))))))))
              (when own-scope-p
                (setf subs (solve-branch-result-choices *branch-result-scope* subs)))
              (let ((type (tc:apply-substitution subs expected-type)))
                (values type preds accessors
                        (make-node-match :type (tc:qualify nil type)
                                         :location (source:location node)
                                         :binding-p (parser:node-match-binding-p node)
                                         :expr expr-node
                                         :branches (nreverse typed-branches))
                        subs)))))))

  (:method ((node parser:node-catch) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node-catch tc:substitution-list &optional))
    (let ((ret-ty expected-type)
          (watermark tc:*next-variable-id*)
          (hidden nil)
          (name (parser:node-catch-operator-name node)))
      ;; On the non-throwing path, CATCH and HANDLE return their guarded
      ;; expression directly, so the guarded expression and each branch
      ;; share the same result type.
      (multiple-value-bind (expr-ty preds accessors expr-node subs)
          (infer-expression-type (parser:node-catch-expr node)
                                 ret-ty
                                 subs
                                 env)
        (declare (ignore expr-ty))

        (let* ((reversed-preds (reverse preds))
               ;; Parse the exception type of each `(the T pat)` branch.
               (exception-types
                 (loop
                   :for branch :in (parser:node-catch-branches node)
                   :for type := (parser:node-catch-branch-exception-type branch)
                   :collect (and type (parse-catch-exception-type type name env))))
               ;; Infer type of each pattern, ensuring it is an exception type
               (branch-pat-data
                 (loop
                   :for branch :in (parser:node-catch-branches node)
                   :for exception-type :in exception-types
                   :for pattern := (parser:node-catch-branch-pattern branch)
                   :for wildcard-p := (typep (parser:unwrap-pattern-binding pattern)
                                             'parser:pattern-wildcard)
                   :for (pat-ty pat-preds pat-node subs_ skolems)
                     := (multiple-value-list
                         (infer-pattern-type pattern
                                             (or exception-type
                                                 (and wildcard-p (lisp-error-type env))
                                                 (tc:make-variable))
                                             subs
                                             env))
                   :unless (or exception-type
                               (exception-type-p pat-ty env)
                               (typep pattern 'parser:pattern-wildcard))
                     :do (tc-error
                          (format nil "Invalid ~A case" name)
                          (tc-note
                           pat-node
                           "~@(~A~) branch pattern must be an exception constructor pattern or a wildcard."
                           name))
                   :else
                     :do (setf subs subs_)
                         (setf hidden (append skolems hidden))
                     :and :collect (list pat-node pat-preds skolems)))
               (branch-pat-nodes (mapcar #'first branch-pat-data))
               ;; Infer type of each branch body, unifying against RET-TY so
               ;; catch branches can return Void or multiple values when the
               ;; surrounding context allows it.
               (branch-body-nodes
                 (loop
                   :for branch :in (parser:node-catch-branches node)
                   :for (pat-node pat-preds skolems) :in branch-pat-data
                   :for body := (parser:node-catch-branch-body branch)
                   :collect (multiple-value-bind (body-ty preds_ accessors_ body-node subs_)
                                (infer-handler-branch-body body pat-node pat-preds ret-ty skolems subs env)
                              (declare (ignore body-ty))
                              (setf subs subs_)
                              (setf reversed-preds (revappend preds_ reversed-preds))
                              (setf accessors (append accessors accessors_))
                              body-node)))

               (branch-nodes
                 (loop
                   :for branch :in (parser:node-catch-branches node)
                   :for exception-type :in exception-types
                   :for pat-node :in branch-pat-nodes
                   :for branch-body-node :in branch-body-nodes
                   :collect (make-node-catch-branch
                             :exception-type exception-type
                             :pattern pat-node
                             :body branch-body-node
                             :location (source:location branch)))))
          (setf preds (nreverse reversed-preds))
          (handler-case
              (progn
                (setf subs (tc:unify subs ret-ty expected-type))
                (multiple-value-setq (preds accessors subs)
                  (discharge-hidden-obligations hidden preds accessors subs env watermark))
                (let ((type (tc:apply-substitution subs ret-ty)))
                  (check-pattern-scope hidden watermark type preds accessors subs (source:location node))
                  (values
                   type
                   preds
                   accessors
                   (make-node-catch
                    :type (tc:qualify nil type)
                    :location (source:location node)
                    :in-place-p (parser:node-catch-in-place-p node)
                    :expr expr-node
                    :branches branch-nodes)
                   subs)))
            (tc:coalton-internal-type-error ()
              (standard-expression-type-mismatch-error node subs expected-type ret-ty)))))))

  (:method ((node parser:node-resumable) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node-resumable tc:substitution-list &optional))
    
    (multiple-value-bind (expr-ty preds accessors expr-node subs)
        (let ((single-value-type (tc:make-variable)))
          (handler-case
              (setf subs (tc:unify subs single-value-type expected-type))
            (tc:coalton-internal-type-error ()
              (standard-expression-type-mismatch-error node subs single-value-type expected-type)))
          (infer-expression-type (parser:node-resumable-expr node)
                                 expected-type
                                 subs
                                 env))

      (let* ((reversed-preds (reverse preds))
             (watermark tc:*next-variable-id*)
             (hidden nil)
             ;; Infer each pattern, ensuring it is a resumption type.
             (branch-pat-data
               (loop
                 :for branch :in (parser:node-resumable-branches node)
                 :for pattern := (parser:node-resumable-branch-pattern branch)
                 :for (pat-ty pat-preds pat-node subs_ skolems)
                   := (multiple-value-list (infer-pattern-type pattern (tc:make-variable) subs env))
                 :unless (resumption-type-p pat-ty env)
                   :do (tc-error "Invalid resumable case"
                                 (tc-note pat-node "case pattern must construct a resumption type."))
                 :else 
                   :do (setf subs subs_)
                       (setf hidden (append skolems hidden))
                   :and :collect (list pat-node pat-preds skolems)))
             (branch-pat-nodes (mapcar #'first branch-pat-data))
             ;; Infer type of each branch body, it should unify with the expr/expected type
             (branch-body-nodes
               (loop
                 :for branch :in (parser:node-resumable-branches node)
                 :for (pat-node pat-preds skolems) :in branch-pat-data
                 :for body := (parser:node-resumable-branch-body branch)
                 :collect (multiple-value-bind (body-ty preds_ accessors_ body-node subs_)
                              (infer-handler-branch-body body pat-node pat-preds expr-ty skolems subs env)
                            (declare (ignore body-ty))
                            (setf subs subs_)
                            (setf reversed-preds (revappend preds_ reversed-preds))
                            (setf accessors (append accessors accessors_))
                            body-node)))
             (branch-nodes
               (loop
                 :for branch :in (parser:node-resumable-branches node)
                 :for pat-node :in branch-pat-nodes
                 :for branch-body-node :in branch-body-nodes
                 :collect (make-node-resumable-branch
                           :pattern pat-node
                           :body branch-body-node
                           :location (source:location branch)))))
        (setf preds (nreverse reversed-preds))
        (handler-case
            (progn
              (setf subs (tc:unify subs expr-ty expected-type))
              (multiple-value-setq (preds accessors subs)
                (discharge-hidden-obligations hidden preds accessors subs env watermark))
              (let ((type (tc:apply-substitution subs expr-ty)))
                (check-pattern-scope hidden watermark type preds accessors subs (source:location node))
                (values
                 type
                 preds
                 accessors
                 (make-node-resumable
                  :type (tc:qualify nil type)
                  :location (source:location node)
                  :expr expr-node
                  :branches branch-nodes)
                 subs)))
          (tc:coalton-internal-type-error ()
            (standard-expression-type-mismatch-error node subs expected-type expr-ty))))))

  (:method ((node parser:node-progn) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node-progn tc:substitution-list))

    (multiple-value-bind (body-ty preds accessors body-node subs)
        (infer-expression-type (parser:node-progn-body node)
                               expected-type
                               subs
                               env)
      (values
       body-ty
       preds
       accessors
       (make-node-progn
        :type (tc:qualify nil body-ty)
        :location (source:location node)
        :body body-node)
       subs)))

  (:method ((node parser:node-type-of) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node-type-of tc:substitution-list &optional))

    (let* ((type-scheme-name (util:find-symbol "TYPESCHEME" "COALTON/TYPES"))
           (type-scheme-type (tc:type-entry-type (tc:lookup-type (tc-env-env env) type-scheme-name))))
      (handler-case
          (progn
            (setf subs (tc:unify subs type-scheme-type expected-type))
            (multiple-value-bind (scheme operand subs)
                (reflect-expression-type-scheme (parser:node-type-of-expr node) subs env)
              (let ((type (tc:apply-substitution subs type-scheme-type)))
                (values
                 type
                 nil
                 nil
                 (make-node-type-of
                  :type (tc:qualify nil type)
                  :location (source:location node)
                  :expr operand
                  :scheme scheme)
                 subs))))
        (tc:coalton-internal-type-error ()
          (standard-expression-type-mismatch-error node subs expected-type type-scheme-type)))))
  (:method ((node parser:node-unsafe) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node-unsafe tc:substitution-list))

    (multiple-value-bind (body-ty preds accessors body-node subs)
        (infer-expression-type (parser:node-unsafe-body node)
                               expected-type
                               subs
                               env)
      (values
       body-ty
       preds
       accessors
       (make-node-unsafe
        :type (tc:qualify nil body-ty)
        :location (source:location node)
       :body body-node)
       subs)))

  (:method ((node parser:node-protect) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node-protect tc:substitution-list &optional))

    ;; PROTECT returns the values of its protected expression, which may be
    ;; Void or multiple values, and discards those of its cleanup forms.
    (let ((ret-ty expected-type))
      (multiple-value-bind (expr-ty preds accessors expr-node subs)
          (infer-expression-type (parser:node-protect-expr node) ret-ty subs env)
        (declare (ignore expr-ty))
        (multiple-value-bind (cleanup-ty cleanup-preds cleanup-accessors cleanup-node subs)
            (infer-expression-type (parser:node-protect-cleanup node)
                                   (tc:make-variable :kind tc:+kstar+ :allow-result-p t)
                                   subs
                                   env)
          (declare (ignore cleanup-ty))
          (handler-case
              (progn
                (setf subs (tc:unify subs ret-ty expected-type))
                (let ((type (tc:apply-substitution subs ret-ty)))
                  (values
                   type
                   (append preds cleanup-preds)
                   (append accessors cleanup-accessors)
                   (make-node-protect
                    :type (tc:qualify nil type)
                    :location (source:location node)
                    :expr expr-node
                    :cleanup cleanup-node)
                   subs)))
            (tc:coalton-internal-type-error ()
              (standard-expression-type-mismatch-error node subs expected-type ret-ty)))))))

  (:method ((node parser:node-block) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node-block tc:substitution-list))

    (let* ((existing-info (cdr (assoc (parser:node-block-name node) *return-blocks* :test #'eq)))
           (block-type (if existing-info
                           (return-block-info-type existing-info)
                           (tc:make-variable :kind tc:+kstar+ :allow-result-p t)))
           (block-info (or existing-info
                           (make-return-block-info :type block-type))))
      (handler-case
          (setf subs (tc:unify subs block-type expected-type))
        (tc:coalton-internal-type-error ()
          (standard-expression-type-mismatch-error node subs expected-type block-type)))
      (multiple-value-bind (body-ty preds accessors body-node subs)
          (let ((*return-blocks*
                  (if existing-info
                      *return-blocks*
                      (acons (parser:node-block-name node)
                             block-info
                             *return-blocks*))))
            (infer-expression-type (parser:node-block-body node)
                                   block-type
                                   subs
                                   env))
        (let ((first-return
                (return-block-info-first-return block-info)))
        (when first-return
          (handler-case
              (setf subs (tc:unify subs (cdr first-return) body-ty))
            (tc:coalton-internal-type-error ()
              (tc-error "Return type mismatch"
                        (tc-note (car first-return)
                                 "First return is of type '~A'"
                                 (type-object-string (tc:apply-substitution subs (cdr first-return))))
                        (tc-note (parser:node-body-last-node (parser:node-block-body node))
                                 "Second return is of type '~A'"
                                 (type-object-string (tc:apply-substitution subs body-ty)))))))
        (handler-case
            (progn
              (setf subs (tc:unify subs block-type expected-type))
              (let ((type (tc:apply-substitution subs block-type)))
                (values
                 type
                 preds
                 accessors
                 (make-node-block
                  :type (tc:qualify nil type)
                 :location (source:location node)
                  :name (parser:node-block-name node)
                  :body body-node)
                 subs)))
          (tc:coalton-internal-type-error ()
            (standard-expression-type-mismatch-error node subs expected-type body-ty)))))))

  (:method ((node parser:node-the) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node tc:substitution-list &optional))

    (multiple-value-bind (declared-qual-ty explicit-tvars explicit-p)
        (parse-the-type-annotation (parser:node-the-type node) env)
      (when (and explicit-p
                 (or (tc:qualified-ty-predicates declared-qual-ty)
                     (typep (tc:apply-substitution subs expected-type) 'tc:forall-ty)))
        (let* ((used-binders
                 (remove-if-not (lambda (v)
                                  (find v (tc:type-variables declared-qual-ty) :test #'tc:ty=))
                                explicit-tvars))
               (declared-forall
                 (tc:make-forall-ty
                  :explicit-p t
                  :binders used-binders
                  :type declared-qual-ty)))
          (multiple-value-bind (forall-ty preds accessors expr-node subs)
              (check-forall-expression-type (parser:node-the-expr node)
                                            declared-forall
                                            subs
                                            env)
            (let ((effective-expected (tc:apply-substitution subs expected-type)))
              (return-from infer-expression-type
                (cond
                  ((typep effective-expected 'tc:forall-ty)
                   (handler-case
                       (progn
                         (setf subs (tc:unify subs forall-ty effective-expected))
                         (values (tc:apply-substitution subs forall-ty)
                                 preds
                                 accessors
                                 expr-node
                                 subs))
                     (tc:coalton-internal-type-error ()
                       (standard-expression-type-mismatch-error node subs effective-expected forall-ty))))
                  (t
                   (let* ((inst-qual (tc:instantiate-forall-ty forall-ty :rigid-p nil))
                          (inst-ty (tc:qualified-ty-type inst-qual))
                          (inst-preds (loop :for p :in (tc:qualified-ty-predicates inst-qual)
                                            :collect (tc:make-ty-predicate
                                                      :class (tc:ty-predicate-class p)
                                                      :types (tc:ty-predicate-types p)
                                                      :location (source:location node)))))
                     (handler-case
                         (progn
                           (setf subs (tc:unify subs inst-ty expected-type))
                           (let ((type (tc:apply-substitution subs inst-ty))
                                 (inst-preds (tc:apply-substitution subs inst-preds)))
                             (values type
                                     (append preds inst-preds)
                                     accessors
                                     (wrap-expression-with-instantiated-predicates
                                      expr-node
                                      forall-ty
                                      type
                                      inst-preds
                                      (source:location node))
                                     subs)))
                       (tc:coalton-internal-type-error ()
                         (standard-expression-type-mismatch-error node subs expected-type inst-ty)))))))))))

      (let* ((declared-ty (tc:qualified-ty-type declared-qual-ty))
             (expr-env (if explicit-p
                           (tc-env-extend-type-variable-scope
                            env
                            (remove-duplicates explicit-tvars :test #'tc:ty=))
                           env)))

        (multiple-value-bind (expr-ty preds accessors expr-node subs)
            (infer-expression-type (parser:node-the-expr node)
                                   ;; Compound expressions can need this expectation
                                   ;; inside a branch. Infer leaves independently to
                                   ;; retain the annotation's mismatch diagnostic.
                                   (if (or (tc:contains-forall-ty-p declared-ty)
                                           (not (typep (parser:node-the-expr node)
                                                       '(or parser:node-variable parser:node-literal
                                                         parser:node-integer-literal parser:node-accessor
                                                         parser:node-lisp))))
                                       declared-ty
                                       (tc:make-variable :kind tc:+kstar+ :allow-result-p t))
                                   subs
                                   expr-env)

          ;; Ensure subs are applied
          (setf expr-ty (tc:apply-substitution subs expr-ty))

          ;; Check that declared-ty and expr-ty unify
          (handler-case
              (setf subs (tc:unify subs declared-ty expr-ty))
            (tc:coalton-internal-type-error ()
              (with-shared-type-names ()
                (tc-error "Type mismatch"
                          (tc-note node "Declared type '~A' does not match inferred type '~A'"
                                   (type-object-string (tc:apply-substitution subs declared-ty))
                                   (type-object-string (tc:apply-substitution subs expr-ty)))))))

          ;; Check that declared-ty is not more specific than expr-ty
          (handler-case
              (tc:match expr-ty declared-ty)
            (tc:coalton-internal-type-error ()
              ;; Report the one-way check's operands, not their unified images.
              (with-shared-type-names ()
                (tc-error "Declared type too general"
                          (tc-note node "Declared type '~A' is more general than inferred type '~A'"
                                   (type-object-string declared-ty)
                                   (type-object-string expr-ty))))))

          (handler-case
              (progn
                (setf subs (tc:unify subs expr-ty expected-type))
                (values
                 (tc:apply-substitution subs expr-ty)
                 preds
                 accessors
                 expr-node
                 subs))
            (tc:coalton-internal-type-error ()
              (standard-expression-type-mismatch-error node subs expected-type expr-ty)))))))

  (:method ((node parser:node-collection-builder) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node tc:substitution-list &optional))
    (let ((*pre-inferred-builder-items* (make-hash-table :test #'eq)))
      (setf subs (check-homogeneous-builder-items
                  :collection
                  (parser:node-collection-builder-elements node)
                  subs
                  env))
      (infer-expression-type (desugar-parser-builder-node node) expected-type subs env)))

  (:method ((node parser:node-association-builder) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node tc:substitution-list &optional))
    (let ((*pre-inferred-builder-items* (make-hash-table :test #'eq)))
      (setf subs (check-homogeneous-builder-items
                  :association-key
                  (mapcar #'parser:association-entry-key
                          (parser:node-association-builder-entries node))
                  subs
                  env))
      (setf subs (check-homogeneous-builder-items
                  :association-value
                  (mapcar #'parser:association-entry-value
                          (parser:node-association-builder-entries node))
                  subs
                  env))
      (infer-expression-type (desugar-parser-builder-node node) expected-type subs env)))

  (:method ((node parser:node-collection-comprehension) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node tc:substitution-list &optional))
    (infer-expression-type (desugar-parser-builder-node node) expected-type subs env))

  (:method ((node parser:node-association-comprehension) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node tc:substitution-list &optional))
    (infer-expression-type (desugar-parser-builder-node node) expected-type subs env))

  (:method ((node parser:node-return) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node tc:substitution-list))

    (declare (ignore expected-type subs env))
    (util:coalton-bug "Unexpected parser:node-return after control-flow resolution: ~S" node))

  (:method ((node parser:node-return-from) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node-return-from tc:substitution-list))

    (let* ((block-info (return-block-info (parser:node-return-from-name node)))
           (local-evidence-p (rassoc block-info *gadt-return-targets*))
           (target-type (tc:apply-substitution subs (return-block-info-type block-info)))
           (expr-expected
             (if (or local-evidence-p (typep target-type 'tc:forall-ty))
                 target-type
                 (tc:make-variable :kind tc:+kstar+ :allow-result-p t))))
      (multiple-value-bind (expr-ty preds accessors expr-node subs)
          (let ((*return-result-contexts*
                  (cond
                    ((and (tc:tyvar-p expr-expected)
                          (or (not (tc:tyvar-p target-type))
                              (some (lambda (scope)
                                      (member target-type
                                              (tc:type-variables
                                               (tc:apply-substitution subs
                                                                     (branch-predicate-scope-variables scope)))
                                              :test #'tc:ty=))
                                    *branch-predicate-scopes*)))
                     (cons (list expr-expected target-type (tc:tyvar-id expr-expected))
                           *return-result-contexts*))
                    (t *return-result-contexts*))))
            (infer-expression-type (parser:node-return-from-expr node)
                                   expr-expected
                                   subs
                                   env))
        (unless local-evidence-p
          (let ((first-return (return-block-info-first-return block-info)))
            (if first-return
                (handler-case
                    (setf subs (tc:unify subs expr-ty (cdr first-return)))
                  (tc:coalton-internal-type-error ()
                    (tc-error "Return type mismatch"
                              (tc-note (car first-return)
                                       "First return is of type '~A'"
                                       (type-object-string (tc:apply-substitution subs (cdr first-return))))
                              (tc-note node
                                       "Second return is of type '~A'"
                                       (type-object-string (tc:apply-substitution subs expr-ty))))))
                (setf (return-block-info-first-return block-info)
                      (cons (source:location node)
                            (tc:apply-substitution subs expr-ty))))))
        (let ((type (tc:apply-substitution subs expected-type)))
          (values
           type
           preds
           accessors
           (make-node-return-from
            :type (tc:qualify nil type)
            :location (source:location node)
            :name (parser:node-return-from-name node)
            :expr expr-node)
           subs)))))

  (:method ((node parser:node-throw) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node-throw tc:substitution-list))

    (multiple-value-bind (exception-ty preds accessors expr-node subs)
        (infer-expression-type (parser:node-throw-expr node)
                               (tc:make-variable)
                               subs
                               env)

      (let ((exception-ty (tc:apply-substitution subs exception-ty))
            (exception-class (exception-class-name)))
        (cond
          ;; A known type must be an exception type.
          ((not (tc:tyvar-p exception-ty))
           (unless (exception-type-p exception-ty env)
             (tc-error
              "Invalid throw"
              (tc-note
               expr-node
               "type '~A' is not an exception type"
               (type-object-string exception-ty env)))))

          ;; Otherwise, require an Exception instance, which makes THROW
          ;; polymorphic over exception types.
          ((and exception-class
                (tc:lookup-class (tc-env-env env) exception-class :no-error t))
           (push (tc:make-ty-predicate
                  :class exception-class
                  :types (list exception-ty)
                  :location (source:location node))
                 preds))

          (t
           (tc-error
            "Invalid throw"
            (tc-note
             expr-node
             "Argument to `throw` must be a known exception.")))))

      (values
       expected-type
       preds
       accessors
       (make-node-throw
        :type (tc:qualify nil expected-type)
        :location (source:location node)
        :expr expr-node)
       subs)))

  (:method ((node parser:node-resume-to) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node-resume-to tc:substitution-list))

    (multiple-value-bind (resumption-ty preds accessors expr-node subs)
        (infer-expression-type (parser:node-resume-to-expr node)
                               (tc:make-variable)
                               subs
                               env)

      (let ((resumption-ty (tc:apply-substitution subs resumption-ty))
            (resumption-class (resumption-class-name)))
        (cond
          ;; A known type must be a resumption type.
          ((not (tc:tyvar-p resumption-ty))
           (unless (resumption-type-p resumption-ty env)
             (tc-error "Invalid resume-to"
                       (tc-note expr-node
                                "type '~A' is not a resumption type"
                                (type-object-string resumption-ty env)))))

          ;; Otherwise, require a Resumption instance, which makes
          ;; RESUME-TO polymorphic over resumption types.
          ((and resumption-class
                (tc:lookup-class (tc-env-env env) resumption-class :no-error t))
           (push (tc:make-ty-predicate
                  :class resumption-class
                  :types (list resumption-ty)
                  :location (source:location node))
                 preds))

          (t
           (tc-error "Invalid resume-to"
                     (tc-note expr-node "Argument to `resume-to` must be a known resumption.")))))

      (values
       expected-type
       preds
       accessors
       (make-node-resume-to
        :type (tc:qualify nil expected-type)
        :location (source:location node)
        :expr expr-node)
       subs)))

  (:method ((node parser:node-or) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node-or tc:substitution-list))

    (let* ((reversed-preds nil)
           (accessors nil)

           (body-nodes
             (loop :for node_ :in (parser:node-or-nodes node)
                   :collect (multiple-value-bind (node_ty_ preds_ accessors_ node_ subs_)
                                (infer-expression-type node_
                                                       tc:*boolean-type*
                                                       subs
                                                       env)
                              (declare (ignore node_ty_))
                              (setf subs subs_)
                              (setf reversed-preds (revappend preds_ reversed-preds))
                              (setf accessors (append accessors accessors_))
                              node_))))

      (handler-case
          (progn
            (setf subs (tc:unify subs tc:*boolean-type* expected-type))
            (values
             tc:*boolean-type*
             (nreverse reversed-preds)
             accessors
             (make-node-or
              :type (tc:qualify nil tc:*boolean-type*)
              :location (source:location node)
              :nodes body-nodes)
             subs))
        (tc:coalton-internal-type-error ()
          (tc-error "Type mismatch"
                    (tc-note node "Expected type '~A' but 'or' evaluates to '~A'"
                             (type-object-string (tc:apply-substitution subs expected-type))
                             (type-object-string tc:*boolean-type*)))))))
  
  (:method ((node parser:node-and) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node-and tc:substitution-list))

    (let* ((reversed-preds nil)
           (accessors nil)

           (body-nodes
             (loop :for node_ :in (parser:node-and-nodes node)
                   :collect (multiple-value-bind (node_ty_ preds_ accessors_ node_ subs_)
                                (infer-expression-type node_
                                                       tc:*boolean-type*
                                                       subs
                                                       env)
                              (declare (ignore node_ty_))
                              (setf subs subs_)
                              (setf reversed-preds (revappend preds_ reversed-preds))
                              (setf accessors (append accessors accessors_))
                              node_))))

      (handler-case
          (progn
            (setf subs (tc:unify subs tc:*boolean-type* expected-type))
            (values
             tc:*boolean-type*
             (nreverse reversed-preds)
             accessors
             (make-node-and
              :type (tc:qualify nil tc:*boolean-type*)
              :location (source:location node)
              :nodes body-nodes)
             subs))
        (tc:coalton-internal-type-error ()
          (tc-error "Type mismatch"
                    (tc-note node "Expected type '~A' but 'and' evaluates to '~A'"
                             (type-object-string (tc:apply-substitution subs expected-type))
                             (type-object-string tc:*boolean-type*)))))))

  (:method ((node parser:node-if) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node-if tc:substitution-list &optional))

    (multiple-value-bind (expr-ty preds accessors expr-node subs)
        (infer-expression-type (parser:node-if-expr node)
                               tc:*boolean-type* ; unify predicate against boolean
                               subs
                               env)
      (declare (ignore expr-ty))

      (multiple-value-bind (then-ty preds_ accessors_ then-node subs)
          (infer-expression-type (parser:node-if-then node)
                                 expected-type
                                 subs
                                 env)
        (declare (ignore then-ty))
        (setf preds (append preds preds_))
        (setf accessors (append accessors accessors_))

        (multiple-value-bind (else-ty preds_ accessors_ else-node subs)
            (infer-expression-type (parser:node-if-else node)
                                   expected-type
                                   subs
                                   env)
          (setf preds (append preds preds_))
          (setf accessors (append accessors accessors_))

          (handler-case
              (let ((type (tc:apply-substitution subs else-ty)))
                (values
                 type
                 preds
                 accessors
                 (make-node-if
                  :type (tc:qualify nil type)
                  :location (source:location node)
                  :expr expr-node
                  :then then-node
                  :else else-node)
                 subs))
            (tc:coalton-internal-type-error ()
              (standard-expression-type-mismatch-error node subs expected-type else-ty)))))))

  (:method ((node parser:node-when) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node-when tc:substitution-list &optional))

    (multiple-value-bind (expr-ty preds accessors expr-node subs)
        (infer-expression-type (parser:node-when-expr node)
                               tc:*boolean-type*
                               subs
                               env)
      (declare (ignore expr-ty))

      (multiple-value-bind (body-ty preds_ accessors_ body-node subs)
          (infer-expression-type (parser:node-when-body node)
                                 (tc:make-variable :kind tc:+kstar+ :allow-result-p t)
                                 subs
                                 env)
        (declare (ignore body-ty))
        (setf preds (append preds preds_))
        (setf accessors (append accessors accessors_))

        (let ((result-ty (zero-result-type)))
          (handler-case
              (progn
                (setf subs (tc:unify subs result-ty expected-type))
                (values
                 result-ty
                 preds
                 accessors
                 (make-node-when
                  :type (tc:qualify nil result-ty)
                  :location (source:location node)
                  :expr expr-node
                  :body body-node)
                 subs))
            (tc:coalton-internal-type-error ()
              (standard-expression-type-mismatch-error node subs expected-type result-ty)))))))

  (:method ((node parser:node-unless) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node-unless tc:substitution-list &optional))

    (multiple-value-bind (expr-ty preds accessors expr-node subs)
        (infer-expression-type (parser:node-unless-expr node)
                               tc:*boolean-type*
                               subs
                               env)
      (declare (ignore expr-ty))

      (multiple-value-bind (body-ty preds_ accessors_ body-node subs)
          (infer-expression-type (parser:node-unless-body node)
                                 (tc:make-variable :kind tc:+kstar+ :allow-result-p t)
                                 subs
                                 env)
        (declare (ignore body-ty))
        (setf preds (append preds preds_))
        (setf accessors (append accessors accessors_))

        (let ((result-ty (zero-result-type)))
          (handler-case
              (progn
                (setf subs (tc:unify subs result-ty expected-type))
                (values
                 result-ty
                 preds
                 accessors
                 (make-node-unless
                  :type (tc:qualify nil result-ty)
                  :location (source:location node)
                  :expr expr-node
                  :body body-node)
                 subs))
            (tc:coalton-internal-type-error ()
              (standard-expression-type-mismatch-error node subs expected-type result-ty)))))))

  (:method ((node parser:node-for) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node-for tc:substitution-list &optional))

    (let ((reversed-preds nil)
          (accessors nil))
      (let* ((declare-table
               (validate-local-bindings (parser:node-for-bindings node)
                                        (parser:node-for-declares node)
                                        :loop))
             (init-bindings
               (loop :for binding :in (parser:node-for-bindings node)
                     :collect (parser:make-node-let-binding
                               :name (parser:node-for-binding-name binding)
                               :value (parser:node-for-binding-init binding)
                               :location (source:location binding))))
             (loop-env
               (make-tc-env
                :env (tc-env-env env)
                :ty-table (alexandria:copy-hash-table (tc-env-ty-table env))
                :typevar-table (alexandria:copy-hash-table (tc-env-typevar-table env))))
             (binding-init-nodes
               (cond
                 ((parser:node-for-sequential-p node)
                  (loop :for binding :in (parser:node-for-bindings node)
                        :append
                        (let* ((name (parser:node-variable-name (parser:node-for-binding-name binding)))
                               (binding-declare-table (make-hash-table :test #'eq))
                               (init-binding
                                 (parser:make-node-let-binding
                                  :name (parser:node-for-binding-name binding)
                                  :value (parser:node-for-binding-init binding)
                                  :location (source:location binding))))
                          (when (gethash name declare-table)
                            (setf (gethash name binding-declare-table)
                                  (gethash name declare-table)))
                          (multiple-value-bind (preds_ accessors_ nodes subs_)
                              (infer-bindings-type (list init-binding) binding-declare-table subs loop-env
                                                   :generalize nil)
                            (setf subs subs_)
                            (setf reversed-preds (revappend preds_ reversed-preds))
                            (setf accessors (append accessors accessors_))
                            nodes))))
                 (t
                  (multiple-value-bind (preds_ accessors_ nodes subs_)
                      (infer-bindings-type init-bindings declare-table subs loop-env :generalize nil)
                    (setf subs subs_)
                    (setf reversed-preds (revappend preds_ reversed-preds))
                    (setf accessors (append accessors accessors_))
                    nodes)))))
        (tc:apply-substitution subs loop-env)
        (let ((binding-init-table (make-hash-table :test #'eq)))
          (labels ((typed-init-binding (binding)
                     (let* ((name (parser:node-variable-name
                                   (parser:node-for-binding-name binding)))
                            (typed-binding (gethash name binding-init-table)))
                       (or typed-binding
                           (util:coalton-bug
                            "Missing typed init binding for loop variable ~S"
                            name)))))
            (loop :for binding :in binding-init-nodes
                  :for name := (node-variable-name (node-let-binding-name binding))
                  :do (setf (gethash name binding-init-table) binding))

            (multiple-value-bind (termination-ty preds_ accessors_ termination-node subs)
                (if (parser:node-for-termination-kind node)
                    (infer-expression-type
                     (parser:node-for-termination-expr node)
                     (ecase (parser:node-for-termination-kind node)
                       ((:while :until) tc:*boolean-type*)
                       (:repeat tc:*ufix-type*))
                     subs
                     loop-env)
                    (values nil nil nil nil subs))
              (declare (ignore termination-ty))
              (setf reversed-preds (revappend preds_ reversed-preds))
              (setf accessors (append accessors accessors_))

              (multiple-value-bind (result-ty preds_ accessors_ returns-node subs)
                  (if (parser:node-for-returns node)
                      (infer-expression-type (parser:node-for-returns node)
                                             (tc:make-variable :kind tc:+kstar+ :allow-result-p t)
                                             subs
                                             loop-env)
                      (values (zero-result-type) nil nil nil subs))
                (setf reversed-preds (revappend preds_ reversed-preds))
                (setf accessors (append accessors accessors_))

                (let ((binding-step-nodes
                        (loop :for binding :in (parser:node-for-bindings node)
                              :for init-binding := (typed-init-binding binding)
                              :for qual-type := (node-type (node-let-binding-name init-binding))
                              :collect (and (parser:node-for-binding-step binding)
                                            (multiple-value-bind (step-ty preds_ accessors_ step-node subs_)
                                                (infer-expression-type (parser:node-for-binding-step binding)
                                                                       (tc:qualified-ty-type qual-type)
                                                                       subs
                                                                       loop-env)
                                              (declare (ignore step-ty))
                                              (setf subs subs_)
                                              (setf reversed-preds (revappend preds_ reversed-preds))
                                              (setf accessors (append accessors accessors_))
                                              step-node)))))

                  (multiple-value-bind (body-ty preds_ accessors_ body-node subs)
                      (infer-expression-type (parser:node-for-body node)
                                             (zero-result-type)
                                             subs
                                             loop-env)
                    (declare (ignore body-ty))
                    (setf accessors (append accessors accessors_))

                    (handler-case
                        (progn
                          (setf subs (tc:unify subs result-ty expected-type))
                          (values
                           result-ty
                           (nreconc reversed-preds preds_)
                           accessors
                           (make-node-for
                            :type (tc:qualify nil result-ty)
                            :location (source:location node)
                            :label (parser:node-for-label node)
                            :bindings
                            (loop :for binding :in (parser:node-for-bindings node)
                                  :for init-binding := (typed-init-binding binding)
                                  :for qual-type := (node-type (node-let-binding-name init-binding))
                                  :for step-node :in binding-step-nodes
                                  :collect (make-node-for-binding
                                            :name (make-node-variable
                                                   :type qual-type
                                                   :location (source:location
                                                              (parser:node-for-binding-name binding))
                                                   :name (parser:node-variable-name
                                                          (parser:node-for-binding-name binding)))
                                            :init (node-let-binding-value init-binding)
                                            :step step-node
                                            :location (source:location binding)))
                            :sequential-p (parser:node-for-sequential-p node)
                            :returns returns-node
                            :termination-kind (parser:node-for-termination-kind node)
                            :termination-expr termination-node
                            :body body-node)
                           subs))
                      (tc:coalton-internal-type-error ()
                        (standard-expression-type-mismatch-error
                         node subs expected-type result-ty))))))))))))

  (:method ((node parser:node-break) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node-break tc:substitution-list &optional))
    (let ((result-ty (zero-result-type)))
      (handler-case
          (progn
            (setf subs (tc:unify subs result-ty expected-type))
            (values
             result-ty
             nil
             nil
             (make-node-break
              :type (tc:qualify nil result-ty)
              :location (source:location node)
              :label (parser:node-break-label node))
             subs))
        (tc:coalton-internal-type-error ()
          (standard-expression-type-mismatch-error node subs expected-type result-ty)))))

  (:method ((node parser:node-continue) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node-continue tc:substitution-list &optional))
    (let ((result-ty (zero-result-type)))
      (handler-case
          (progn
            (setf subs (tc:unify subs result-ty expected-type))
            (values
             result-ty
             nil
             nil
             (make-node-continue
              :type (tc:qualify nil result-ty)
              :location (source:location node)
              :label (parser:node-continue-label node))
             subs))
        (tc:coalton-internal-type-error ()
          (standard-expression-type-mismatch-error node subs expected-type result-ty)))))


  (:method ((node parser:node-cond-clause) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node-cond-clause tc:substitution-list))

    (multiple-value-bind (expr-ty preds accessors expr-node subs)
        (infer-expression-type (parser:node-cond-clause-expr node)
                               tc:*boolean-type*
                               subs
                               env)
      (declare (ignore expr-ty))

      (multiple-value-bind (body-ty preds_ accessors_ body-node subs)
          (infer-expression-type (parser:node-cond-clause-body node)
                                 expected-type ; unify against expected-type
                                 subs
                                 env)
        (setf preds (append preds preds_))
        (setf accessors (append accessors accessors_))

        (let ((type (tc:apply-substitution subs body-ty)))
          (values
           type
           preds
           accessors
           (make-node-cond-clause
            :location (source:location node)
            :expr expr-node
            :body body-node)
           subs)))))

  (:method ((node parser:node-cond) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node-cond tc:substitution-list &optional))

    (let* ((reversed-preds nil)
           (accessors nil)

           (ret-ty expected-type)

           (clause-nodes
             (loop :for clause :in (parser:node-cond-clauses node)
                   :collect (multiple-value-bind (clause-ty preds_ accessors_ clause-node subs_)
                                (infer-expression-type clause
                                                       ret-ty
                                                       subs
                                                       env)
                              (declare (ignore clause-ty))
                              (setf subs subs_)
                              (setf reversed-preds (revappend preds_ reversed-preds))
                              (setf accessors (append accessors accessors_))
                              clause-node))))

      (handler-case
          (progn
            (setf subs (tc:unify subs ret-ty expected-type))
            (let ((type (tc:apply-substitution subs ret-ty)))
              (values
               type
               (nreverse reversed-preds)
               accessors
               (make-node-cond
                :type (tc:qualify nil type)
                :location (source:location node)
                :clauses clause-nodes)
               subs)))
        (tc:coalton-internal-type-error ()
          (standard-expression-type-mismatch-error node subs expected-type ret-ty)))))

  (:method ((node parser:node-do-bind) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node-do-bind tc:substitution-list))

    (multiple-value-bind (expr-ty preds accessors expr-node subs)
        (infer-expression-type (parser:node-do-bind-expr node)
                               expected-type ; unify here so that expr-ty is in the form "m a"
                               subs
                               env)

      (multiple-value-bind (ty_ preds_ pattern subs)
          (infer-pattern-type (parser:node-do-bind-pattern node)
                              ;; this should never fail
                              (nth-value 1 (monadic-type-parts (tc:apply-substitution subs expr-ty)))
                              subs
                              env)
        (declare (ignore ty_ preds_))

        (setf preds (append preds (pattern-predicates pattern)))

        (handler-case
            (progn
              (setf subs (tc:unify subs expr-ty expected-type))
              (values
               expr-ty
               preds
               accessors
               (make-node-do-bind
                :pattern pattern
                :expr expr-node
                :location (source:location node))
               subs))
          (tc:coalton-internal-type-error ()
            (with-shared-type-names ()
              (tc-error "Type mismatch"
                        (tc-note node "Expected type '~A' but got '~A'"
                                 (type-object-string (tc:apply-substitution subs expected-type))
                                 (type-object-string (tc:apply-substitution subs expr-ty))))))))))

  (:method ((node parser:node-do) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list accessor-list node-do tc:substitution-list))

    (multiple-value-bind (elements tail)
        (scope-pattern-bindings (parser:node-do-nodes node) (parser:node-do-last-node node)
                                env (source:location node))
      (let* ((m-type (tc:make-variable :kind (tc:make-kfun :from tc:+kstar+ :to tc:+kstar+)))
             (result (tc:make-tapp :from m-type :to (tc:make-variable)))
             (reversed-preds
               (list (tc:make-ty-predicate :class (util:find-symbol "MONAD" "COALTON/CLASSES")
                                           :types (list m-type) :location (source:location node))))
             (accessors nil)
             (nodes nil))
        (handler-case (setf subs (tc:unify subs result expected-type))
          (tc:coalton-internal-type-error ()
            (standard-expression-type-mismatch-error node subs expected-type result)))
        (dolist (elem elements)
          (let ((input (etypecase elem
                         ((or parser:node-bind parser:node-values-bind) (tc:make-variable))
                         ((or parser:node parser:node-do-bind)
                          (tc:make-tapp :from m-type :to (tc:make-variable))))))
            (multiple-value-bind (_ ps as typed new-subs)
                (infer-expression-type elem input subs env)
              (declare (ignore _))
              (push typed nodes)
              (setf reversed-preds (revappend ps reversed-preds)
                    accessors (append accessors as)
                    subs new-subs))))
        (multiple-value-bind (ty ps as typed subs)
            (infer-expression-type tail (tc:apply-substitution subs result) subs env)
          (values ty (nreconc reversed-preds ps) (append accessors as)
                  (make-node-do :type (tc:qualify nil ty) :location (source:location node)
                                :nodes (nreverse nodes) :last-node typed)
                  subs))))))

;;;
;;; Pattern Type Inference
;;;

(defun pattern-predicates (pattern)
  "Collect constraints needed to convert and compare overloaded pattern literals.

The returned list has fresh cons cells and may be destructively combined."
  (typecase pattern
    (pattern-literal
     (when (integerp (pattern-literal-value pattern))
       (list (tc:make-ty-predicate
              :class (util:find-symbol "NUM" "COALTON/CLASSES")
              :types (list (tc:qualified-ty-type (pattern-type pattern)))
              :location (source:location pattern)))))
    (pattern-binding (pattern-predicates (pattern-binding-pattern pattern)))
    (pattern-constructor (pattern-predicates (pattern-constructor-patterns pattern)))
    (list (mapcan #'pattern-predicates pattern))))

(defgeneric infer-pattern-type (pat expected-typ subs env)
  (:documentation "Infer the type of pattern PAT and then unify against EXPECTED-TYPE.

Returns (VALUES INFERRED-TYPE PREDS NODE SUBSTITUTIONS EXISTENTIAL-VARS)")
  (:method :around (pat expected-type subs env)
    (declare (ignore pat expected-type subs))
    (with-type-string-environment (env)
      (call-next-method)))
  (:method ((pat parser:pattern-binding) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list pattern-binding tc:substitution-list tc:tyvar-list))
    (infer-pattern-tree pat expected-type subs env))

  (:method ((pat parser:pattern-var) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list pattern-var tc:substitution-list tc:tyvar-list))

    (let ((effective-expected (tc:apply-substitution subs expected-type)))
      (cond
        ((typep effective-expected 'tc:forall-ty)
         (tc-env-add-definition env
                                (parser:pattern-var-name pat)
                                (tc:to-scheme effective-expected))
         (values
          effective-expected
          nil
          (make-pattern-var
           :type (tc:qualify nil effective-expected)
           :location (source:location pat)
           :name (parser:pattern-var-name pat)
           :orig-name (parser:pattern-var-orig-name pat))
          subs
          nil))
        (t
         (let ((ty (tc-env-add-variable env (parser:pattern-var-name pat))))
           ;; SAFETY: unification against a variable will never fail
           (setf subs (tc:unify subs ty effective-expected))
           (let ((type (tc:apply-substitution subs ty)))
             (values
              type
              nil
              (make-pattern-var
               :type (tc:qualify nil type)
               :location (source:location pat)
               :name (parser:pattern-var-name pat)
               :orig-name (parser:pattern-var-orig-name pat))
              subs
              nil)))))))

  (:method ((pat parser:pattern-literal) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list pattern-literal tc:substitution-list tc:tyvar-list))

    (let ((ty (pattern-literal-type pat)))

      (handler-case
          (progn
            (setf subs (tc:unify subs ty expected-type))
            (let ((type (tc:apply-substitution subs ty)))
              (values
               type
               nil
               (make-pattern-literal
                :type (tc:qualify nil type)
                :location (source:location pat)
                :value (parser:pattern-literal-value pat))
               subs
               nil)))
        (tc:coalton-internal-type-error ()
          (with-shared-type-names ()
            (tc-error "Type mismatch"
                      (tc-note pat "Expected type '~A' but pattern literal has type '~A'"
                               (type-object-string (tc:apply-substitution subs expected-type))
                               (type-object-string (tc:apply-substitution subs ty)))))))))

  (:method ((pat parser:pattern-wildcard) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list pattern-wildcard tc:substitution-list tc:tyvar-list))

    (values
     expected-type
     nil
     (make-pattern-wildcard
      :type (tc:qualify nil expected-type)
      :location (source:location pat))
     subs
     nil))

  (:method ((pat parser:pattern-constructor) expected-type subs env)
    (declare (type tc:ty expected-type)
             (type tc:substitution-list subs)
             (type tc-env env)
             (values tc:ty tc:ty-predicate-list pattern-constructor tc:substitution-list tc:tyvar-list))

    (infer-pattern-tree pat expected-type subs env)))

;;;
;;; Binding Group Type Inference
;;;

;;; ---------------------------------------------------------------------------
;;; Value restriction and weak type variables
;;;
;;; Coalton follows the same safety strategy used by ML-family languages for
;;; mutable state: only non-expansive bindings are generalized.
;;;
;;; - Non-expansive expressions are "values" (variables, literals, lambdas, and
;;;   constructor applications over non-expansive arguments).
;;; - Expansive expressions are everything else: they may allocate, mutate, or
;;;   observe effects, so they introduce weak type variables.
;;;
;;; Any type variables that come from expansive bindings are treated as weak:
;;; they can be solved by unification, and are generalized only when they
;;; appear in covariant positions (relaxed value restriction).
;;;
;;; The expansive/non-expansive check here is intentionally syntactic (as in
;;; OCaml's value-restriction implementation): constructor applications over
;;; non-expansive arguments are non-expansive; ordinary function applications
;;; are treated as expansive.
;;;
;;; References:
;;;   - Andrew K. Wright, "Simple Imperative Polymorphism" (1995)
;;;   - Jacques Garrigue, "Relaxing the Value Restriction" (2004)
;;;   - OCaml manual section "Polymorphism and its limitations"
;;; ---------------------------------------------------------------------------

(defun binding-init-expression (binding)
  "Return BINDING's initializer expression used for value-restriction checks.

For normal `let` bindings this is the right-hand side expression.
For function-shorthand bindings and explicit multi-form bodies there is no
single initializer expression, and this function returns NIL."
  (declare (type (or parser:toplevel-define parser:node-let-binding parser:instance-method-definition) binding)
           (values (or null parser:node) &optional))
  (etypecase binding
    (parser:node-let-binding
      (parser:node-let-binding-value binding))
    (parser:toplevel-define
      (let ((body (parser:toplevel-define-body binding)))
        (when (null (parser:node-body-nodes body))
          (parser:node-body-last-node body))))
    (parser:instance-method-definition
      (let ((body (parser:instance-method-definition-body binding)))
        (when (null (parser:node-body-nodes body))
          (parser:node-body-last-node body))))))

(defun nonexpansive-expression-p (node env)
  "Return T when NODE is syntactically non-expansive.

In this context:
  - non-expansive means an expression that is value-like and can be
    safely generalized;
  - expansive means an expression that may allocate/effect and therefore
    should not be generalized.

Constructor applications are treated as non-expansive only when:
  - the rator resolves to a data constructor;
  - the application is not over-applied; and
  - every argument is itself non-expansive.

All other applications are considered expansive. This is conservative but
matches the value-restriction safety argument."
  (declare (type parser:node node)
           (type tc:environment env)
           (values boolean &optional))
  (typecase node
    ((or parser:node-variable
         parser:node-literal
         parser:node-integer-literal
         parser:node-abstraction
         parser:node-type-of)
     t)
    (parser:node-unsafe
      (let ((body (parser:node-unsafe-body node)))
        (and (null (parser:node-body-nodes body))
             (nonexpansive-expression-p (parser:node-body-last-node body) env))))
    (parser:node-the
      (nonexpansive-expression-p (parser:node-the-expr node) env))
    (parser:node-application
      (and (typep (parser:node-application-rator node) 'parser:node-variable)
           (let* ((name (parser:node-variable-name (parser:node-application-rator node)))
                  (ctor (tc:lookup-constructor env name :no-error t))
                  (rands (parser:node-application-rands node)))
             (and ctor
                  (= (length rands) (tc:constructor-entry-arity ctor))
                  (every (lambda (rand)
                           (nonexpansive-expression-p rand env))
                         rands)))))
    (t nil)))

(defun binding-nonexpansive-p (binding env)
  "Return T when BINDING is eligible for generalization.

Function bindings are always non-expansive because they denote lambdas.
Non-function bindings are eligible only when their initializer is
non-expansive."
  (declare (type (or parser:toplevel-define parser:node-let-binding parser:instance-method-definition) binding)
           (type tc:environment env)
           (values boolean &optional))
  (or (parser:binding-function-p binding)
      (let ((init-expr (binding-init-expression binding)))
        (and init-expr
             (nonexpansive-expression-p init-expr env)))))

(defun weak-binding-type-variables (bindings expr-tys env)
  "Collect weak-variable candidates for this binding group.

Each expansive binding contributes its inferred expression type variables.
Those variables may unify with concrete types later. Covariant occurrences may
still be generalized by the relaxed value restriction."
  (declare (type list bindings)
           (type tc:ty-list expr-tys)
           (type tc:environment env)
           (values tc:tyvar-list &optional))
  (remove-duplicates
   (loop :for binding :in bindings
         :for expr-ty :in expr-tys
         :unless (binding-nonexpansive-p binding env)
           :append (tc:type-variables expr-ty))
   :test #'tc:ty=))

(defun blocked-weak-type-variables (weak-tvars expr-tys retained-preds env)
  "Return weak variables that must remain monomorphic.

Weak variables are blocked from generalization when they are not covariant in
the inferred expression types, or when they appear in retained predicates.

Variance comes from constructor metadata in ENV. Unknown or opaque constructors
fall back to invariant, which is conservative."
  (declare (type tc:tyvar-list weak-tvars)
           (type tc:ty-list expr-tys)
           (type tc:ty-predicate-list retained-preds)
           (type tc:environment env)
           (values tc:tyvar-list &optional))
  (let* ((resolver (tc:make-env-variance-resolver env))
         (variance-table
           (tc:collect-tyvar-variances expr-tys resolver))
         (retained-tvars
           (tc:type-variables retained-preds)))
    (remove-duplicates
     (loop :for weak-var :in weak-tvars
           :for observed-variance := (tc:tyvar-variance variance-table weak-var)
           :when (or (find weak-var retained-tvars :test #'tc:ty=)
                     (not (tc:variance-covariant-p observed-variance)))
             :collect weak-var)
     :test #'tc:ty=)))

(defun generalizable-type-variables (local-tvars weak-tvars expr-tys retained-preds subs env)
  "Return local variables allowed by the relaxed value restriction after SUBS.

Weak variables with non-covariant occurrences or retained constraints must stay
monomorphic. Callers separately enforce the monomorphism restriction and decide
whether the binding permits generalization at all."
  (declare (type tc:tyvar-list local-tvars weak-tvars)
           (type tc:ty-list expr-tys)
           (type tc:ty-predicate-list retained-preds)
           (type tc:substitution-list subs)
           (type tc:environment env)
           (values tc:tyvar-list &optional))
  (set-difference
   (remove-duplicates
    (append (tc:type-variables (tc:apply-substitution subs local-tvars))
            (tc:open-function-origins (tc:apply-substitution subs local-tvars)))
    :test #'tc:ty=)
   (blocked-weak-type-variables
    ;; A weak variable may have been substituted with a composite type (e.g.
    ;; by builder defaulting); its variables remain weak.
    (tc:type-variables (tc:apply-substitution subs weak-tvars))
    (tc:apply-substitution subs expr-tys)
    (tc:apply-substitution subs retained-preds)
    env)
   :test #'tc:ty=))

(defun error-non-generalizable-binding (binding scheme)
  "Signal a user-facing error for a top-level weak (non-generalizable) type.

At top level we reject unresolved weak variables in inferred schemes instead of
printing an implicit weak variable notation."
  (declare (type (or parser:toplevel-define parser:node-let-binding) binding)
           (type tc:ty-scheme scheme))
  (tc-error "Type is not generalizable"
            (tc-note (parser:binding-name binding)
                     "Inferred type ~A cannot be generalized because this binding is expansive."
                     (type-object-string scheme))
            (tc-note (parser:binding-name binding)
                     "Hint: move this allocation into a function body (eta-expand) for fresh state per call, or add an explicit type declaration if this binding should be monomorphic.")))

(defun infer-sequential-let-bindings (bindings declare-table subs env)
  "Infer a validated sequential LET group using DECLARE-TABLE."
  (declare (type parser:node-let-binding-list bindings)
           (type hash-table declare-table)
           (type tc:substitution-list subs)
           (type tc-env env)
           (values tc:ty-predicate-list accessor-list node-let-binding-list tc:substitution-list &optional))

  (let ((reversed-preds nil)
        (accessors nil)
        (binding-nodes nil))
    (dolist (binding bindings)
      (let* ((name (parser:node-variable-name (parser:node-let-binding-name binding)))
             (binding-declare-table (make-hash-table :test #'eq)))
        (when (gethash name declare-table)
          (setf (gethash name binding-declare-table)
                (gethash name declare-table)))
        (multiple-value-bind (preds_ accessors_ nodes subs_)
            (infer-bindings-type (list binding) binding-declare-table subs env)
          (setf subs subs_)
          (setf reversed-preds (revappend preds_ reversed-preds))
          (setf accessors (append accessors accessors_))
          (setf binding-nodes (append binding-nodes nodes)))))
    (values (nreverse reversed-preds) accessors binding-nodes subs)))

(defun nest-sequential-let-bindings (bindings body ty location)
  (declare (type node-let-binding-list bindings)
           (type node-body body)
           (type tc:ty ty)
           (type source:location location)
           (values node-let &optional))
  (labels ((wrap (bindings)
             (if (endp bindings)
                 (make-node-let
                  :type (tc:qualify nil ty)
                  :location location
                  :bindings nil
                  :body body)
                 (make-node-let
                  :type (tc:qualify nil ty)
                  :location location
                  :bindings (list (first bindings))
                  :body (if (endp (rest bindings))
                            body
                            (make-node-body
                             :nodes nil
                             :last-node (wrap (rest bindings))))))))
    (wrap bindings)))


(defun binding-recursion-context (binding)
  "Return the recursion-check context for BINDING.

`:local` means BINDING is a `let` binding and recursive values may still be
accepted when they are constructor-built.
`:toplevel` means BINDING is a top-level definition.
`:instance` means BINDING is an instance method definition."
  (declare (type (or parser:toplevel-define
                     parser:node-let-binding
                     parser:instance-method-definition)
                 binding)
           (values (member :local :toplevel :instance) &optional))
  (etypecase binding
    (parser:node-let-binding ':local)
    (parser:toplevel-define ':toplevel)
    (parser:instance-method-definition ':instance)))

(defun recursive-binding-help (binding context)
  "Return a context-specific help note for an invalid recursive BINDING."
  (declare (type (or parser:toplevel-define
                     parser:node-let-binding
                     parser:instance-method-definition)
                 binding))
  (case context
    (:toplevel
     (source:help (source:location (parser:binding-name binding))
                  #'identity
                  "Top-level definitions are initialized in order. Turn one definition into a function, or build the cyclic value inside a local `let`."))
    (:instance
     (source:help (source:location (parser:binding-name binding))
                  #'identity
                  "Instance methods without parameters are values. Turn one definition into a function, or build the cyclic value inside a local `let`."))))

(defun typed-binding-function-p (binding)
  "Return true when typed BINDING should be treated as a recursive function."
  (declare (type (or toplevel-define
                     node-let-binding
                     instance-method-definition)
                 binding)
           (values boolean &optional))
  (and
   (or (typecase binding
         (node-let-binding
          (node-abstraction-p (node-let-binding-value binding)))
         (toplevel-define
          (or (toplevel-define-function-syntax-p binding)
              (and (toplevel-define-params binding) t)
              (and (null (node-body-nodes (toplevel-define-body binding)))
                   (node-abstraction-p (node-body-last-node (toplevel-define-body binding))))))
         (instance-method-definition
          (or (instance-method-definition-function-syntax-p binding)
              (and (instance-method-definition-params binding) t)
              (and (null (node-body-nodes (instance-method-definition-body binding)))
                   (node-abstraction-p
                    (node-body-last-node (instance-method-definition-body binding)))))))
       (consp (tc:qualified-ty-predicates
               (node-type
                (typecase binding
                  (node-let-binding
                   (node-let-binding-name binding))
                  (toplevel-define
                   (toplevel-define-name binding))
                  (instance-method-definition
                   (instance-method-definition-name binding)))))))
   t))

(defun sorted-bindings-by-location (bindings)
  (sort (copy-list bindings)
        #'source:location<
        :key (alexandria:compose #'source:location #'parser:binding-name)))

(defun binding-sccs (bindings)
  "Return the dependency SCCs for BINDINGS."
  (declare (type (or parser:toplevel-define-list
                     parser:node-let-binding-list
                     parser:instance-method-definition-list)
                 bindings)
           (values list &optional))
  (let* ((binding-table
           (loop :with table := (make-hash-table :test #'eq)
                 :for binding :in bindings
                 :for name := (parser:node-variable-name (parser:binding-name binding))
                 :do (setf (gethash name table) binding)
                 :finally (return table)))
         (binding-names (alexandria:hash-table-keys binding-table))
         (binding-deps
           (loop :for name :in binding-names
                 :for binding := (gethash name binding-table)
                 :for deps := (intersection (parser:collect-referenced-variable-names binding)
                                            binding-names :test #'eq)
                 :collect (cons name deps))))
    (loop :for scc :in (algo:tarjan-scc binding-deps)
          :collect (loop :for name :in scc
                         :collect (gethash name binding-table)))))

(defun check-bindings-for-invalid-recursion (bindings env &key (binding-function-p #'parser:binding-function-p))
  "Signal an error if any SCC in BINDINGS is invalidly recursive.

BINDINGS is the set of bindings whose dependency graph should be checked.
ENV is used to validate recursive constructor-built values.
BINDING-FUNCTION-P must return true when a binding in BINDINGS should be treated
as a recursive function rather than a recursive value."
  (declare (type (or parser:toplevel-define-list
                     parser:node-let-binding-list
                     parser:instance-method-definition-list)
                 bindings)
           (type tc:environment env)
           (type function binding-function-p))
  (when (endp bindings)
    (return-from check-bindings-for-invalid-recursion))
  (dolist (binding-scc (binding-sccs bindings))
    (check-for-invalid-recursive-scc binding-scc env binding-function-p)))

(defun infer-bindings-type (bindings dec-table subs env &key (generalize t))
  "Infer a binding group. Disable GENERALIZE for mutable loop storage."
  (declare (type list bindings)
           (type hash-table dec-table)
           (type tc:substitution-list subs)
           (type tc-env env)
           (values tc:ty-predicate-list accessor-list (or toplevel-define-list node-let-binding-list) tc:substitution-list))
  ;;
  ;; Binding type inference has several steps.
  ;; 1. Explicit types are parsed and added to the environment
  ;; 2. Implicit bindings are grouped by scc and then each scc is type checked
  ;; 3. Explicitly typed bindings are typechecked and compared against their declared types.
  ;;

  ;; Define explicit types to the environment
  (loop :for name :being :the :hash-keys :of dec-table
        :for unparsed-ty :being :the :hash-values :of dec-table

        :for scheme := (parse-ty-scheme unparsed-ty (tc-env-parser-env env))
        :do (tc-env-add-definition env name
                                   (if generalize scheme (tc:to-scheme (tc:fresh-inst scheme)))))

  (when (and bindings
             (eq ':local (binding-recursion-context (first bindings))))
    (check-bindings-for-invalid-recursion bindings (tc-env-env env)))

  ;; Split apart explicit and implicit bindings
  (let* ((expl-bindings (loop :for binding :in bindings
                              :for name := (parser:node-variable-name (parser:binding-name binding))

                              :when (gethash name dec-table)
                                :collect binding))

         (impl-bindings (loop :for binding :in bindings
                              :for name := (parser:node-variable-name (parser:binding-name binding))
                              :unless (gethash name dec-table)
                                :collect binding))

         (reversed-preds nil)

         (impl-binding-nodes
           ;; Infer only implicit bindings together; declared types are already in scope.
           (loop :for bindings :in (binding-sccs impl-bindings)
                 :append (multiple-value-bind (preds_ nodes subs_)
                             (with-fundep-errors
                                 ((source:location (parser:binding-name (first bindings))) env)
                               (infer-impls-binding-type bindings subs env :generalize generalize))
                           (setf subs subs_)
                           (setf reversed-preds (revappend preds_ reversed-preds))
                           nodes)))

         ;; Infer the type of each explicit bindings and check against the
         ;; declared type
         (expl-binding-nodes
           (loop :for binding :in expl-bindings

                 :for name := (parser:node-variable-name (parser:binding-name binding))
                 :for scheme := (gethash name (tc-env-ty-table env))
                 :for unparsed-ty := (gethash name dec-table)

                 :collect (multiple-value-bind (preds_ node_ subs_)
                              (with-fundep-errors
                                  ((source:location (parser:binding-name binding)) env)
                                (funcall (if generalize
                                             #'infer-expl-binding-type
                                             #'infer-monomorphic-binding-type)
                                         binding
                                         scheme
                                         (source:location
                                          (parser:binding-name binding))
                                         subs
                                         env))
                            (setf subs subs_)
                            (setf reversed-preds (revappend preds_ reversed-preds))
                            node_))))
    (values (nreverse reversed-preds)
            nil
            (append impl-binding-nodes expl-binding-nodes)
            subs)))

(defun infer-monomorphic-binding-type (binding scheme location subs env)
  "Check a storage initializer against one shared instance of its declaration."
  (let ((qual-type (tc:ty-scheme-type scheme)))
    (multiple-value-bind (preds accessors node subs)
        (infer-binding-type binding (tc:qualified-ty-type qual-type) subs env)
      (multiple-value-bind (accessors new-subs)
          (solve-accessors (tc:apply-substitution subs accessors) (tc-env-env env))
        (setf subs (tc:compose-substitution-lists new-subs subs))
        (when accessors
          (tc-error "Ambiguous accessor"
                    (tc-location location "accessor is ambiguous")))
        (let ((type (tc:apply-substitution subs (tc:qualified-ty-type qual-type))))
          (tc-env-replace-type env
                               (parser:node-variable-name (parser:binding-name binding))
                               (tc:to-scheme type))
          (values (tc:apply-substitution subs
                                         (append preds (tc:qualified-ty-predicates qual-type)))
                  (attach-explicit-binding-type (tc:apply-substitution subs node)
                                                (tc:qualify nil type))
                  subs))))))

(defun infer-expl-binding-type (binding declared-ty location subs env)
  "Infer the type of BINDING and then ensure it matches DECLARED-TY."
  (declare (type (or parser:toplevel-define parser:node-let-binding parser:instance-method-definition) binding)
           (type tc:ty-scheme declared-ty)
           (type source:location location)
           (type tc:substitution-list subs)
           (type tc-env env)
           (values tc:ty-predicate-list
                   (or toplevel-define node-let-binding instance-method-definition)
                   tc:substitution-list
                   &optional))
  
  (with-type-string-environment (env)
    ;; Top-level and instance bindings are validated with typed information so that
    ;; implicit dictionary arguments are treated as function parameters.
    (unless (parser:binding-toplevel-p binding)
      (check-for-invalid-recursive-scc (list binding) (tc-env-env env) #'parser:binding-function-p))

    (let* ((name (parser:node-variable-name (parser:binding-name binding)))

         (bound-variables (remove name (tc-env-bound-variables env) :test #'eq))

         (declared-instantiation-types (tc:ty-scheme-instantiation-types declared-ty))
         (declared-explicit-p (tc:ty-scheme-explicit-p declared-ty))
         (fresh-qual-type (tc:instantiate declared-instantiation-types
                                          (tc:ty-scheme-type declared-ty)))
         (fresh-type (tc:qualified-ty-type fresh-qual-type))
         (fresh-preds (tc:instantiate-context-superclasses
                       (tc-env-env env) (tc:qualified-ty-predicates fresh-qual-type)))
         (binding-qual-type (tc:qualify fresh-preds fresh-type))
         (*retain-unproved-branch-result-predicates* t)
         (*branch-predicate-scopes*
           (cons (make-branch-predicate-scope :givens (append fresh-preds *enclosing-predicates*)
                                             :variables (tc:type-variables fresh-type))
                 *branch-predicate-scopes*))
         ;; Scope the binders, not this instantiation of the recursive function.
         ;; A self-call checks against a fresh instance of its declared scheme.
         (body-env
           (if declared-explicit-p
               (tc-env-extend-type-variable-scope
                env
                (remove-duplicates declared-instantiation-types :test #'tc:ty=))
               env)))

    (multiple-value-bind (preds accessors binding-node subs)
        (let ((*enclosing-predicates* (append fresh-preds *enclosing-predicates*)))
          (infer-binding-type binding fresh-type subs body-env))

      (setf preds (append preds (resolve-branch-result-predicates
                                (first *branch-predicate-scopes*) subs (tc-env-env env))))
      (tc:apply-substitution subs body-env)

      (setf accessors (tc:apply-substitution subs accessors))
      ;; Accessor disambiguation needs any substitutions implied by
      ;; functional dependencies before the accessor source type is concrete.
      (setf fresh-preds (tc:apply-substitution subs fresh-preds))
      (setf subs (nth-value 1 (tc:solve-fundeps (tc-env-env env) fresh-preds subs)))
      (setf preds (tc:instantiate-context-superclasses
                   (tc-env-env env) (tc:apply-substitution subs preds)))
      (setf subs (nth-value 1 (tc:solve-fundeps (tc-env-env env) preds subs)))
      (setf accessors (tc:apply-substitution subs accessors))

      (multiple-value-bind (accessors subs_)
          (solve-accessors accessors (tc-env-env env))
        (setf subs (tc:compose-substitution-lists subs_ subs))

        (when accessors
          (tc-error "Ambiguous accessor"
                    (tc-note (first accessors)
                             "accessor is ambiguous")))

        ;; Generate additional substitutions from fundeps.
        ;; The purpose of this block is primarily to effect
        ;; the inheritance of functional dependencies.
        ;; For example, if we have
        ;;   (define-class (C :a :b (:a -> :b)))
        ;;   (define-class (C :a :b => D :a :b))
        ;; and a list of predicates ((D #T1 #T2) (C #T1 #T3)), then
        ;; the following lines will ensure that #T2 and #T3 are unified.
        (setf fresh-preds (tc:apply-substitution subs fresh-preds))
        (setf subs (nth-value 1 (tc:solve-fundeps (tc-env-env env) fresh-preds subs)))
        (setf preds (tc:apply-substitution subs preds))
        (setf subs (nth-value 1 (tc:solve-fundeps (tc-env-env env) preds subs)))
        (tc:apply-substitution subs body-env)

        (let* ((expr-type (tc:apply-substitution subs fresh-type))
               (expr-preds (tc:apply-substitution subs fresh-preds))
               (tc:*given-superclass-expansions*
                 (tc:apply-substitution subs tc:*given-superclass-expansions*))

               ;; Generalization should see outer scoped type variables, but not the
               ;; explicit binders introduced by the declaration currently being checked.
               (env-tvars (tc-env-bindings-variables env bound-variables))
               (local-tvars (set-difference (remove-duplicates
                                             (append (tc:type-variables expr-type)
                                                     (tc:type-variables expr-preds))
                                             :test #'tc:ty=)
                                            env-tvars
                                            :test #'tc:ty=))
               ;; A declaration cannot make an expansive initializer safe to
               ;; generalize. Qualified bindings receive dictionary parameters,
               ;; so their initializer is evaluated on each dictionary call.
               (generalizable-tvars
                 (if expr-preds
                     local-tvars
                     (generalizable-type-variables
                      local-tvars
                      (weak-binding-type-variables (list binding)
                                                   (list expr-type)
                                                   (tc-env-env env))
                      (list expr-type) expr-preds nil (tc-env-env env))))
               (ordered-explicit-tvars
                 (mapcar (lambda (declared-tvar)
                           (tc:apply-substitution subs declared-tvar))
                         declared-instantiation-types))

               (output-qual-type (tc:qualify expr-preds expr-type))
               (quantified-tvars (if declared-explicit-p
                                     (remove-if-not
                                      (lambda (declared-tvar)
                                        (find declared-tvar generalizable-tvars :test #'tc:ty=))
                                      ordered-explicit-tvars)
                                     generalizable-tvars))
               (outer-tvars env-tvars))

          (let* ((expr-preds (tc:apply-substitution subs expr-preds))
                 (preds (tc:apply-substitution subs preds))
                 (subs subs)

                 ;; Known tvars for fundep-entail:
                 ;; 1. Tvars that appear in the binding's type signature
                 ;; 2. Tvars that have been fixed by the surrounding environment
                 (known-variables
                   (tc:type-variables
                    (tc:apply-substitution
                     subs
                     (append
                      (remove-duplicates (tc:type-variables expr-type) :test #'tc:ty=)
                      env-tvars)))))

            ;; This loop repeats fundep-entail until no new substitutions are found
            ;; (or it hits the configured max-fundep depth). This allows the typechecker
            ;; to follow chained fundeps, where:
            ;;   (define-class (A :b :a (:b -> :a)))
            ;;   (define-class (B :c :b (:c -> :b)))
            ;;   ...
            ;; This is necessary for cases where dependent tvars only occur in the constraint:
            ;; (declare function ((B :c :b) (A :b :a) => (Void -> :c)))
            (loop :for i :below tc:+fundep-max-depth+
                  :for new-subs := (tc:fundep-entail (tc-env-env env)
                                                     expr-preds
                                                     preds
                                                     known-variables)
                  :do (when (endp new-subs)
                        (return))

                      (setf subs (tc:compose-substitution-lists new-subs subs))
                      (setf expr-preds (tc:apply-substitution new-subs expr-preds))
                      (setf preds (tc:apply-substitution new-subs preds))

                      ;; Promote newly-determined variables for downstream fundep-entail calls,
                      ;; so that tvars resulting from new substitutions become 'known' on the next pass.
                      (let ((range-tvars
                              (remove-duplicates
                               (alexandria:mappend #'tc:type-variables
                                                   (mapcar #'tc:substitution-to new-subs))
                               :test #'tc:ty=)))
                        (setf known-variables
                              (remove-duplicates
                               (append
                                (tc:type-variables
                                 (tc:apply-substitution new-subs known-variables))
                                range-tvars)
                               :test #'tc:ty=)))
                  :finally (util:coalton-bug "Fundep chain failed to converge"))

            (setf preds
                  (remove-if
                   (lambda (p) (tc:entail (tc-env-env env) expr-preds p))
                   preds))

            (multiple-value-setq (preds subs)
              (tc:default-builder-context (tc-env-env env) (append env-tvars local-tvars) preds subs))
            ;; Expanding a builder can expose its instance's element
            ;; constraints, which the declaration may already supply.
            (setf preds
                  (remove-if
                   (lambda (p) (tc:entail (tc-env-env env) (tc:apply-substitution subs expr-preds) p))
                   preds))

            (setf local-tvars
                  (expand-local-tvars env-tvars
                                      (tc:type-variables (tc:apply-substitution subs local-tvars))
                                      preds
                                      (tc-env-env env)))
            (setf env-tvars
                  (expand-local-tvars local-tvars
                                      (tc:type-variables
                                       (tc:apply-substitution subs env-tvars))
                                      preds
                                      (tc-env-env env)))

            ;; Split predicates into retained and deferred
            (multiple-value-bind (deferred-preds retained-preds)
                (tc:split-context (tc-env-env env) env-tvars preds subs)

              (let* (;; Calculate defaultable predicates
                     (defaultable-preds
                       (handler-case
                           (tc:default-preds
                            (tc-env-env env)
                            (append env-tvars local-tvars)
                            retained-preds)

                         (tc:ambiguous-constraint (e)
                           (error-ambiguous-pred (tc:ambiguous-constraint-pred e)))))

                     ;; Defaultable predicates are not retained
                     (retained-preds
                       (set-difference retained-preds defaultable-preds :test #'tc:type-predicate=)))

                ;; Apply defaulting to defaultable predicates
                (setf subs (tc:compose-substitution-lists
                            (tc:default-subs (tc-env-env env) nil defaultable-preds)
                            subs))

                ;; If the bindings is toplevel then attempt to default deferred-predicates
                (when (parser:binding-toplevel-p binding)
                  (setf subs (tc:compose-substitution-lists
                              (tc:default-subs (tc-env-env env) nil deferred-preds)
                              subs))
                  (setf deferred-preds (tc:reduce-context (tc-env-env env) deferred-preds subs)))

                ;; Toplevel bindings cannot defer predicates
                (when (and (parser:binding-toplevel-p binding) deferred-preds)
                  (error-unknown-pred (first deferred-preds)))

                ;; Check that the declared and inferred schemes match.
                ;; Defaulting can bind variables of the inferred type, so
                ;; quantify its final form. A variable bound to a type, to
                ;; another quantified variable, or to a variable of the
                ;; environment is then no longer quantified, which makes
                ;; the declaration too general.
                (let* ((declared-output-scheme (tc:apply-substitution subs declared-ty))
                       (outer-tvars (tc:type-variables (tc:apply-substitution subs outer-tvars)))
                       (quantified-tvars
                         (remove-duplicates
                          (remove-if (lambda (ty)
                                       (or (not (tc:tyvar-p ty))
                                           (find ty outer-tvars :test #'tc:ty=)))
                                     (tc:apply-substitution subs quantified-tvars))
                          :test #'tc:ty=
                          :from-end t))
                       (output-qual-type (tc:apply-substitution subs output-qual-type))
                       (output-scheme
                         (if declared-explicit-p
                             (tc:quantify-using-tvar-order quantified-tvars output-qual-type t)
                             (tc:quantify quantified-tvars output-qual-type))))
                  (unless (tc:ty-scheme= declared-output-scheme output-scheme)
                    (with-shared-type-names ()
                      (tc-error "Declared type is too general"
                                (tc-location location
                                             "Declared type ~A is more general than inferred type ~A."
                                             (type-object-string declared-output-scheme)
                                             (type-object-string output-scheme))))))

                ;; Check for undeclared predicates
                (when (not (null retained-preds))
                  (with-shared-type-names ()
                    (tc-error "Explicit type is missing inferred predicate"
                              (tc-location location
                                           "Declared type ~A is missing inferred predicate ~A"
                                           (type-object-string output-qual-type)
                                           (type-object-string (first retained-preds)))))))

                (values deferred-preds
                        (attach-explicit-binding-type
                         (finalize-branch-result-proofs binding-node binding (first *branch-predicate-scopes*) subs)
                         (tc:apply-substitution subs binding-qual-type))
                        subs)))))))))

(defun infer-dynamic-binding-type (binding subs env)
  "Infer the initializer of dynamic BINDING against the existing scheme of its dynamic variable.

Dynamic rebinding is checked in the outer environment so initializer references
see the old value rather than a recursive self-binding. The resulting scheme
must match the variable's existing scheme after applying the same relaxed
value-restriction and variance logic used for implicit bindings."
  (declare (type parser:node-dynamic-binding binding)
           (type tc:substitution-list subs)
           (type tc-env env)
           (values tc:ty-predicate-list node-dynamic-binding tc:substitution-list &optional))
  (let* ((name-node (parser:node-dynamic-binding-name binding))
         (name (parser:node-variable-name name-node))
         (declared-ty
           (or (gethash name (tc-env-ty-table env))
               (tc:lookup-value-type (tc-env-env env) name :no-error t))))
    (unless declared-ty
      ;; Reuse normal unbound-variable diagnostics.
      (tc-env-lookup-value env name-node)
      (util:coalton-bug "Expected an error for unknown dynamic variable ~S" name))

    (let* ((synthetic-binding
             (parser:make-node-let-binding
              :name name-node
              :value (parser:node-dynamic-binding-value binding)
              :location (source:location binding)))
           ;; Ignore the rebound variable itself when deciding which type
           ;; variables come from the surrounding environment.
           (bound-variables (remove name (tc-env-bound-variables env) :test #'eq))
           (expr-ty (tc:qualified-ty-type (tc:fresh-inst declared-ty))))

      (multiple-value-bind (preds accessors binding-node subs_)
          (infer-binding-type synthetic-binding expr-ty subs env)
        (setf subs subs_)
        (tc:apply-substitution subs env)

        (setf accessors (tc:apply-substitution subs accessors))
        ;; Solve functional dependencies before accessors so field lookups can
        ;; see types fixed by class fundeps.
        (setf preds (tc:apply-substitution subs preds))
        (setf subs (nth-value 1 (tc:solve-fundeps (tc-env-env env) preds subs)))
        (setf accessors (tc:apply-substitution subs accessors))

        (multiple-value-bind (accessors subs_)
            (solve-accessors accessors (tc-env-env env))
          (setf subs (tc:compose-substitution-lists subs_ subs))

          (when accessors
            (tc-error "Ambiguous accessor"
                      (tc-note (first accessors) "accessor is ambiguous")))

          (let* ((expr-ty (tc:apply-substitution subs expr-ty))
                 (env-tvars (tc-env-bindings-variables env bound-variables))
                 (expr-tvars (remove-duplicates (tc:type-variables expr-ty) :test #'tc:ty=))
                 (local-tvars (set-difference expr-tvars env-tvars :test #'tc:ty=))
                 (weak-tvars
                   (intersection
                    (weak-binding-type-variables (list synthetic-binding)
                                                 (list expr-ty)
                                                 (tc-env-env env))
                    local-tvars
                    :test #'tc:ty=)))

            (setf preds (tc:apply-substitution subs preds))

            ;; Keep dynamic rebinding aligned with ordinary implicit bindings by
            ;; reusing the same fundep, defaulting, and weak-variable handling.
            (setf subs (nth-value 1 (tc:solve-fundeps (tc-env-env env) preds subs)))
            (multiple-value-setq (preds subs)
              (tc:default-builder-context (tc-env-env env) (append env-tvars local-tvars) preds subs))
            (setf local-tvars
                  (expand-local-tvars env-tvars
                                      (tc:type-variables (tc:apply-substitution subs local-tvars))
                                      preds
                                      (tc-env-env env)))
            (setf env-tvars
                  (expand-local-tvars local-tvars
                                      (tc:type-variables
                                       (tc:apply-substitution subs env-tvars))
                                      preds
                                      (tc-env-env env)))

            (multiple-value-bind (deferred-preds retained-preds)
                (tc:split-context (tc-env-env env) env-tvars preds subs)

              (let* ((defaultable-preds
                       (handler-case
                           (tc:default-preds (tc-env-env env)
                                             (append env-tvars local-tvars)
                                             retained-preds)
                         (tc:coalton-internal-type-error (e)
                           (error-ambiguous-pred (tc:ambiguous-constraint-pred e)))))
                     (retained-preds
                       (set-difference retained-preds defaultable-preds :test #'tc:type-predicate=))
                     (restricted (not (parser:binding-function-p synthetic-binding))))

                (setf subs (tc:compose-substitution-lists
                            (tc:default-subs (tc-env-env env) nil defaultable-preds)
                            subs))

                (setf expr-ty (tc:apply-substitution subs expr-ty))

                (let* ((generalizable-tvars
                         (generalizable-type-variables
                          local-tvars weak-tvars (list expr-ty) retained-preds subs (tc-env-env env)))
                       (output-qual-type
                         (if restricted
                             (tc:apply-substitution
                              subs
                              (tc:make-qualified-ty :predicates nil :type expr-ty))
                             (tc:apply-substitution
                              subs
                              (tc:make-qualified-ty :predicates retained-preds :type expr-ty))))
                       (output-scheme
                         (if restricted
                             (tc:quantify
                              (set-difference generalizable-tvars
                                              (tc:type-variables retained-preds)
                                              :test #'tc:ty=)
                              output-qual-type)
                             (tc:quantify generalizable-tvars output-qual-type)))
                       (deferred-preds
                         (if restricted
                             (append deferred-preds retained-preds)
                             deferred-preds))
                       (declared-output-scheme
                         (tc:apply-substitution subs declared-ty)))

                  (unless (tc:ty-scheme= declared-output-scheme output-scheme)
                    (tc-error "Dynamic binding does not preserve variable type"
                              (tc-note name-node
                                       "Dynamic variable ~S has type ~S, but this binding inferred ~S."
                                       name
                                       declared-output-scheme
                                       output-scheme)))

                  (values
                   deferred-preds
                   (make-node-dynamic-binding
                    :name (make-node-variable
                           :name name
                           :type output-qual-type
                           :location (source:location name-node))
                    :value (node-let-binding-value (tc:apply-substitution subs binding-node))
                    :location (source:location binding))
                   subs))))))))))

(defun check-for-invalid-recursive-scc (bindings env binding-function-p)
  "Validate one recursive SCC of bindings.

BINDINGS must be a non-empty strongly connected component from a binding
dependency graph.
ENV is used to validate recursive constructor-built values.
BINDING-FUNCTION-P must return true when a binding in BINDINGS should be treated
as a recursive function rather than a recursive value."
  (declare (type (or parser:toplevel-define-list
                     parser:node-let-binding-list
                     parser:instance-method-definition-list)
                 bindings)
           (type tc:environment env)
           (type function binding-function-p))

  (assert bindings)

  (let ((context (binding-recursion-context (first bindings))))

    ;; If all bindings are functions then the scc is valid
    (when (every binding-function-p bindings)
      (return-from check-for-invalid-recursive-scc))

    ;; If the SCC mixes functions and values then it is invalid.
    (when (and (some binding-function-p bindings)
               (notevery binding-function-p bindings))

      (case context
        (:local
         (let ((first-fn (find-if binding-function-p bindings)))
           (apply #'tc-error
                  "Invalid recursive bindings"
                  (tc-note (parser:binding-name first-fn)
                           "function can not be defined recursively with variables")
                  (loop :for binding :in (remove first-fn bindings :test #'eq)
                        :collect (tc-secondary-note (parser:binding-name binding)
                                                    "with definition")))))
        (t
         (let* ((ordered-bindings (sorted-bindings-by-location bindings))
                (first-value (find-if-not binding-function-p ordered-bindings))
                (help (and first-value
                           (recursive-binding-help first-value context))))
           (apply #'tc-error
                  "Invalid recursive bindings"
                  (append
                   (list
                    (tc-note (parser:binding-name first-value)
                             (ecase context
                               (:toplevel
                                "top-level recursive definitions must all be functions, but ~S is a value")
                               (:instance
                                "recursive instance methods must all be functions, but ~S is a value method"))
                             (parser:node-variable-name (parser:binding-name first-value))))
                   (loop :for binding :in (remove first-value ordered-bindings :test #'eq)
                         :collect (tc-secondary-note (parser:binding-name binding)
                                                     "recursive dependency here"))
                   (if help
                       (list help)
                       nil)))))))

    ;; If there is a single non-recursive binding then it is valid
    (when (and (= 1 (length bindings))
               (not (member (parser:node-variable-name (parser:binding-name (first bindings)))
                            (parser:collect-referenced-variable-names (first bindings))
                            :test #'eq)))
      (return-from check-for-invalid-recursive-scc))

    ;; Toplevel bindings cannot be recursive values
    (when (parser:binding-toplevel-p (first bindings))
      (case context
        (:local
         (error "Unexpected local binding marked as top-level."))
        (t
         (let* ((ordered-bindings (sorted-bindings-by-location bindings))
                (first-binding (first ordered-bindings))
                (help (recursive-binding-help first-binding context)))
           (apply #'tc-error
                  "Invalid recursive bindings"
                  (append
                   (list
                    (tc-note (parser:binding-name first-binding)
                             (ecase context
                               (:toplevel "top-level values cannot be defined recursively")
                               (:instance "instance value methods cannot be defined recursively"))))
                   (loop :for binding :in (rest ordered-bindings)
                         :collect (tc-secondary-note (parser:binding-name binding)
                                                     "recursive dependency here"))
                   (if help
                       (list help)
                       nil)))))))

    (let ((binding-names (mapcar (alexandria:compose #'parser:node-variable-name
                                                     #'parser:binding-name)
                                 bindings)))

      (labels ((valid-recursive-constructor-call-p (node)
                 "Returns t if NODE is a valid constructor call in a recursive value binding group"
                 (typecase node
                   (parser:node-unsafe
                    (let ((body (parser:node-unsafe-body node)))
                      (and (null (parser:node-body-nodes body))
                           (valid-recursive-constructor-call-p
                            (parser:node-body-last-node body)))))
                   (parser:node-the
                    (valid-recursive-constructor-call-p (parser:node-the-expr node)))
                   (parser:node-application
                    (when (typep (parser:node-application-rator node) 'parser:node-variable)

                      (let* ((function-name (parser:node-variable-name (parser:node-application-rator node)))

                             (ctor (tc:lookup-constructor env function-name :no-error t)))

                        (when ctor
                          ;; The constructor must be fully applied
                          (unless (= (length (parser:node-application-rands node)) (tc:constructor-entry-arity ctor))
                            (return-from valid-recursive-constructor-call-p nil))

                          (let ((type (tc:lookup-type env (tc:constructor-entry-constructs ctor))))

                            ;; Recursive constructors are valid on types
                            ;; without reprs, types with repr lisp and
                            ;; the type "List"
                            (when (or (null (tc:type-entry-explicit-repr type))
                                      (eq :lisp (tc:type-entry-explicit-repr type))
                                      (eq 'coalton:List (tc:type-entry-name type)))
                              (return-from valid-recursive-constructor-call-p
                                (reduce
                                 (lambda (a b) (and a b))
                                 (parser:node-application-rands node)
                                 :key #'valid-recursive-value-p
                                 :initial-value t))))))))))

               (valid-recursive-value-p (node)
                 "Returns t if NODE is a valid subcomponent in a recursive value binding group"
                 ;; Variables are valid nodes
                 (when (typep node 'parser:node-variable)
                   (return-from valid-recursive-value-p t))

                 (when (valid-recursive-constructor-call-p node)
                   (return-from valid-recursive-value-p t))

                 ;; Nodes are valid if they do not reference variables in the current binding group
                 (not
                  (intersection
                   binding-names
                   (parser:collect-referenced-variable-names node)
                   :test #'eq))))

        (when (every (alexandria:compose #'valid-recursive-constructor-call-p #'parser:binding-value) bindings)
          (return-from check-for-invalid-recursive-scc))

        (apply #'tc-error "Invalid recursive bindings"
               (tc-note (parser:binding-name (first bindings))
                        "invalid recursive variable bindings")
               (loop :for binding :in (rest bindings)
                     :collect (tc-note (parser:binding-name binding) "with definition")))))))

(defun infer-impls-binding-type (bindings subs env &key (generalize t))
  "Infer the type's of BINDINGS and then qualify those types into schemes."
  (declare (type (or parser:toplevel-define-list parser:node-let-binding-list) bindings)
           (type tc:substitution-list subs)
           (type tc-env env)
           (values tc:ty-predicate-list (or toplevel-define-list node-let-binding-list) tc:substitution-list &optional))

  (with-type-string-environment (env)
    (check-for-invalid-recursive-scc bindings (tc-env-env env) #'parser:binding-function-p)

    (labels ((binding-inline-annotation-type (binding)
               (declare (type (or parser:toplevel-define parser:node-let-binding) binding)
                        (values (or null tc:ty) &optional))
               (let ((value (parser:binding-value binding)))
                 (when (typep value 'parser:node-the)
                   (tc:qualified-ty-type
                    (parse-the-type-annotation (parser:node-the-type value)
                                               env)))))
             (add-implicit-binding-type (name binding)
               (declare (type symbol name)
                        (type (or parser:toplevel-define parser:node-let-binding) binding)
                        (values tc:ty &optional))
               (let ((annotated-ty (binding-inline-annotation-type binding)))
                 (cond
                   (annotated-ty
                    ;; Recursive references must see the inline ascription, not a
                    ;; placeholder result variable.
                    (tc-env-add-definition env
                                           name
                                           (tc:make-ty-scheme
                                            :kinds nil
                                            :type (tc:qualify nil annotated-ty)))
                    annotated-ty)
                   (t
                    (tc-env-add-variable env
                                         name
                                         :allow-result-p
                                         (typep binding 'parser:toplevel-define)))))))

      (let* (;; track variables bound before typechecking
             (bound-variables (tc-env-bound-variables env))

             ;; Add all bindings to the environment
             (expr-tys
               (loop :for binding :in bindings
                     :for name := (parser:node-variable-name (parser:binding-name  binding))
                     :collect (add-implicit-binding-type name binding)))

             (reversed-preds nil)

             (accessors nil)

             ;; Derive the type of each binding
             (binding-nodes
               (loop :for binding :in bindings
                     :for ty :in expr-tys
                     :for node := (parser:binding-value binding)
                     :collect (multiple-value-bind (preds_ accessors_ node_ subs_)
                                  (let ((*retain-unproved-branch-result-predicates*
                                          (and *retain-unproved-branch-result-predicates*
                                               (not (binding-nonexpansive-p binding (tc-env-env env))))))
                                    (infer-binding-type binding ty subs env :share-result-choices
                                                        (typep binding 'parser:node-let-binding)))
                                (setf subs subs_)
                                (setf reversed-preds (revappend preds_ reversed-preds))
                                (setf accessors (append accessors accessors_))
                                node_)))

             (preds (nreverse reversed-preds)))

        (tc:apply-substitution subs env)

        (setf accessors (tc:apply-substitution subs accessors))
        ;; Solve functional dependencies before accessors so field lookups can
        ;; see types fixed by class fundeps.
        (setf preds (tc:apply-substitution subs preds))
        (setf subs (nth-value 1 (tc:solve-fundeps (tc-env-env env) preds subs)))
        (setf accessors (tc:apply-substitution subs accessors))

        (multiple-value-bind (accessors subs_)
            (solve-accessors accessors (tc-env-env env))
          (setf subs (tc:compose-substitution-lists subs_ subs))

          (when accessors
            (tc-error "Ambiguous accessor"
                      (tc-note (first accessors) "accessor is ambiguous")))

          (let* ((expr-tys
                   (tc:apply-substitution subs expr-tys))
                 (env-tvars
                   (branch-result-environment-variables (tc-env-bindings-variables env bound-variables) subs))
                 (expr-tvars
                   (remove-duplicates
                    (append (tc:type-variables expr-tys)
                            (tc:open-function-origins expr-tys))
                    :test #'tc:ty=))
                 (local-tvars
                   (set-difference expr-tvars env-tvars :test #'tc:ty=))
                 (weak-tvars
                   (intersection
                    (weak-binding-type-variables bindings expr-tys (tc-env-env env))
                    local-tvars
                    :test #'tc:ty=)))

            (setf preds (tc:apply-substitution subs preds))

        ;; Generate additional substitutions from fundeps
        ;; This effects the inheritance of functional dependencies
        ;; from superclasses and reduces generality with respect to
        ;; instances defined in the environment.
        (setf subs (nth-value 1 (tc:solve-fundeps (tc-env-env env) preds subs)))

        (multiple-value-setq (preds subs)
          (tc:default-builder-context (tc-env-env env) env-tvars preds subs))
        (setf local-tvars
              (expand-local-tvars env-tvars
                                  (remove-duplicates
                                   (append (tc:type-variables (tc:apply-substitution subs local-tvars))
                                           (tc:open-function-origins (tc:apply-substitution subs local-tvars)))
                                   :test #'tc:ty=)
                                  preds
                                  (tc-env-env env)))

        (setf env-tvars
              (expand-local-tvars local-tvars
                                  (remove-duplicates
                                   (append (tc:type-variables
                                            (tc:apply-substitution subs env-tvars))
                                           (tc:open-function-origins
                                            (tc:apply-substitution subs env-tvars)))
                                   :test #'tc:ty=)
                                  preds
                                  (tc-env-env env)))

        (multiple-value-bind (deferred-preds retained-preds)
            (tc:split-context (tc-env-env env) env-tvars preds subs)

          (let* ((defaultable-preds (handler-case
                                        (tc:default-preds (tc-env-env env) (append env-tvars local-tvars) retained-preds)
                                      (tc:coalton-internal-type-error (e)
                                        (error-ambiguous-pred (tc:ambiguous-constraint-pred e)))))

                 (retained-preds (set-difference retained-preds defaultable-preds :test #'tc:type-predicate=))

                 ;; Check if the monomorphism restriction applies
                 (restricted (or (not generalize)
                                 (some (lambda (b)
                                         (not (parser:binding-function-p b)))
                                       bindings))))


            (setf subs (tc:compose-substitution-lists
                        (tc:default-subs (tc-env-env env) nil defaultable-preds)
                        subs))

            (setf expr-tys (tc:apply-substitution subs expr-tys))

            (when (parser:binding-toplevel-p (first bindings))
              (if restricted
                  ;; Restricted bindings have all predicates defaulted
                  (setf subs (tc:compose-substitution-lists
                              (tc:default-subs (tc-env-env env) nil (append deferred-preds retained-preds))
                              subs))
                  ;; Unrestricted bindings have deferred predicates defaulted
                  (setf subs (tc:compose-substitution-lists
                              (tc:default-subs (tc-env-env env) nil deferred-preds)
                              subs)))

              (setf deferred-preds (tc:reduce-context (tc-env-env env) deferred-preds subs))
              (setf retained-preds (tc:reduce-context (tc-env-env env) retained-preds subs))
              (setf expr-tys (tc:apply-substitution subs expr-tys)))

            (let ((generalizable-tvars
                    (and generalize
                         (generalizable-type-variables
                          local-tvars weak-tvars expr-tys retained-preds subs (tc-env-env env)))))

              (if restricted
                  (let* ((allowed-tvars (set-difference generalizable-tvars
                                                        (tc:type-variables retained-preds)
                                                        :test #'tc:ty=))

                         (output-qual-tys
                           (loop :for ty :in expr-tys
                                 :collect (tc:apply-substitution subs (tc:make-qualified-ty :predicates nil :type ty))))

                         (output-schemes
                           (loop :for ty :in output-qual-tys
                                 :collect (tc:quantify allowed-tvars ty)))

                         (deferred-preds (append deferred-preds retained-preds)))

                    (when (parser:binding-toplevel-p (first bindings))
                      (loop :for scheme :in output-schemes
                            :for binding :in bindings
                            :when (tc:type-variables scheme)
                              :do (error-non-generalizable-binding binding scheme)))

                    (loop :for scheme :in output-schemes
                          :for binding :in bindings

                          :for name := (parser:node-variable-name (parser:binding-name binding))

                          :do (tc-env-replace-type env name scheme))

                    (when (and (parser:binding-toplevel-p (first bindings)) deferred-preds)
                      (error-unknown-pred (first deferred-preds)))

                    (values
                     deferred-preds
                     (loop :for binding :in binding-nodes
                           :for ty :in output-qual-tys
                           :collect (tc:apply-substitution subs (attach-explicit-binding-type binding ty)))
                     subs))

                  (let* ((output-qual-tys
                           (loop :for ty :in expr-tys
                                 :collect (tc:make-qualified-ty :predicates retained-preds :type ty)))

                         (output-schemes
                           (loop :for ty :in output-qual-tys
                                 :collect (tc:quantify generalizable-tvars ty)))

                         (rewrite-table
                           (loop :with table := (make-hash-table :test #'eq)

                                 :for ty :in output-qual-tys
                                 :for binding :in bindings

                                 :for name := (parser:node-variable-name (parser:binding-name binding))
                                 :do (setf (gethash name table) ty)

                                 :finally (return table))))

                    (when (parser:binding-toplevel-p (first bindings))
                      (loop :for scheme :in output-schemes
                            :for binding :in bindings
                            :when (tc:type-variables scheme)
                              :do (error-non-generalizable-binding binding scheme)))

                    (loop :for scheme :in output-schemes
                          :for binding :in bindings

                          :for name := (parser:node-variable-name (parser:binding-name binding))

                          :do (tc-env-replace-type env name scheme))

                    (when (and (parser:binding-toplevel-p (first bindings)) deferred-preds)
                      (error-ambiguous-pred (first deferred-preds)))

                    (values
                     deferred-preds
                     (loop :for binding :in binding-nodes
                           :for ty :in output-qual-tys
                           :collect (rewrite-recursive-calls
                                     (tc:apply-substitution subs (attach-explicit-binding-type binding ty))
                                     rewrite-table))
                     subs))))))))))))

(defun infer-binding-type (binding expected-type subs env &key share-result-choices)
  "Infer the type of BINDING then unify against EXPECTED-TYPE. Adds BINDING's parameters to the environment."
  (declare (type (or parser:toplevel-define parser:node-let-binding parser:instance-method-definition) binding)
           (type tc:ty expected-type)
           (type tc:substitution-list subs)
           (values tc:ty-predicate-list accessor-list (or toplevel-define node-let-binding instance-method-definition) tc:substitution-list))

  (let ((*branch-result-scope* (and share-result-choices *branch-result-scope*))
        (params (parser:binding-parameters binding))
        (keyword-params (parser:binding-keyword-parameters binding)))
    (ensure-no-duplicate-function-parameters params keyword-params)
    (labels ((initform-abstraction-node (node)
               (typecase node
                 (parser:node-abstraction
                  node)
                 (parser:node-unsafe
                  (let ((body (parser:node-unsafe-body node)))
                    (and (null (parser:node-body-nodes body))
                         (initform-abstraction-node
                          (parser:node-body-last-node body)))))
                 (parser:node-the
                  ;; Recognizing a lambda must not discard its type ascription.
                  (and (initform-abstraction-node (parser:node-the-expr node)) node))
                 (t
                  nil)))
             (binding-expression ()
               (etypecase binding
                 (parser:node-let-binding
                  (parser:binding-value binding))
                 ((or parser:toplevel-define parser:instance-method-definition)
                  (or (and (null params)
                           (null keyword-params)
                           (null (parser:node-body-nodes (parser:binding-value binding)))
                           (initform-abstraction-node
                            (parser:node-body-last-node (parser:binding-value binding))))
                      (parser:make-node-abstraction
                       :params params
                       :keyword-params keyword-params
                       :body (parser:binding-value binding)
                       :location (source:location binding)))))))
      (if (parser:binding-function-p binding)
          (multiple-value-bind (ty preds accessors value-node subs_)
              (infer-expression-type (binding-expression)
                                     expected-type
                                     subs
                                     env)
            (declare (ignore ty))
            (unless (or (typep value-node 'node-abstraction)
                        (and (null params)
                             (null keyword-params)))
              (util:coalton-bug "Expected abstraction node for binding ~S, got ~S"
                                binding
                                value-node))
            (let* ((type (if (typep value-node 'node-abstraction)
                             (tc:qualified-ty-type (node-type value-node))
                             (tc:apply-substitution subs_ expected-type)))
                   (name-node
                     (make-node-variable
                      :type (tc:qualify nil type)
                      :location (source:location (parser:binding-name binding))
                      :name (parser:node-variable-name (parser:binding-name binding))))
                   (body-node
                     (if (typep value-node 'node-abstraction)
                         (node-abstraction-body value-node)
                         (make-node-body
                          :nodes nil
                          :last-node value-node)))
                   (typed-params
                     (if (typep value-node 'node-abstraction)
                         (node-abstraction-params value-node)
                         nil))
                   (typed-keyword-params
                     (if (typep value-node 'node-abstraction)
                         (node-abstraction-keyword-params value-node)
                         nil))
                   (typed-binding
                     (if (typep binding 'parser:node-let-binding)
                         (build-typed-binding binding name-node value-node nil nil)
                         (build-typed-binding binding name-node body-node typed-params typed-keyword-params))))
              (values preds accessors typed-binding subs_)))

          (multiple-value-bind (value-ty preds accessors value-node subs_)
              (infer-expression-type (parser:binding-value binding)
                                     expected-type
                                     subs
                                     env)
            (let* ((type (tc:apply-substitution subs_ value-ty))
                   (name-node
                     (make-node-variable
                      :type (tc:qualify nil type)
                      :location (source:location (parser:binding-name binding))
                      :name (parser:node-variable-name (parser:binding-name binding))))
                   (typed-binding (build-typed-binding binding name-node value-node nil nil)))
              ;; A let-bound variable requires exactly one value.  Void
              ;; (zero values) and multi-value results cannot be bound
              ;; to a let variable -- use `let (values ...) = ...` instead.
              ;; Top-level defines are allowed to have Void type for
              ;; side-effect initialization.
              (when (and (typep type 'tc:result-ty)
                         (typep binding 'parser:node-let-binding))
                (tc-error "Cannot bind to variable"
                          (tc-note (parser:binding-name binding)
                                   "cannot bind ~A to a variable; use 'let (values ~A) = ...' for multiple values"
                                   (type-object-string type)
                                   (if (null (tc:result-ty-output-types type))
                                       "_"
                                       (format nil "~{~A~^ ~}"
                                               (loop :for _ :in (tc:result-ty-output-types type)
                                                     :collect "_"))))))
              (values preds accessors typed-binding subs_)))))))

;;;
;;; Helpers
;;;

(defgeneric build-typed-binding (binding name value params keyword-params)
  (:method ((binding parser:toplevel-define) name value params keyword-params)
    (declare (type node-variable name)
             (type node-body value)
             (type pattern-list params)
             (type keyword-param-list keyword-params)
             (values toplevel-define))

    (make-toplevel-define
     :name name
     :params params
     :keyword-params keyword-params
     :function-syntax-p (parser:toplevel-define-function-syntax-p binding)
     :body value
     :location (source:location binding)))

  (:method ((binding parser:node-let-binding) name value params keyword-params)
    (declare (type node-variable name)
             (type node value)
             (type pattern-list params)
             (type keyword-param-list keyword-params)
             (values node-let-binding))

    (assert (null params))
    (assert (null keyword-params))

    (make-node-let-binding
     :name name
     :value value
     :location (source:location binding)))

  (:method ((binding parser:instance-method-definition) name value params keyword-params)
    (declare (type node-variable name)
             (type node-body value)
             (type pattern-list params)
             (type keyword-param-list keyword-params)
             (values instance-method-definition))

    (make-instance-method-definition
     :name name
     :params params
     :keyword-params keyword-params
     :function-syntax-p (parser:instance-method-definition-function-syntax-p binding)
     :body value
     :location (source:location binding))))

(defgeneric attach-explicit-binding-type (binding explicit-type)
  (:method ((binding toplevel-define) explicit-type)
    (declare (type tc:qualified-ty explicit-type)
             (values toplevel-define))

   (make-toplevel-define
    :name (make-node-variable
           :name (node-variable-name (toplevel-define-name binding))
           :type explicit-type
           :location (source:location (toplevel-define-name binding)))
    :params (toplevel-define-params binding)
    :keyword-params (toplevel-define-keyword-params binding)
    :function-syntax-p (toplevel-define-function-syntax-p binding)
    :body (toplevel-define-body binding)
    :location (source:location binding)))

  (:method ((binding node-let-binding) explicit-type)
    (declare (type tc:qualified-ty explicit-type)
             (values node-let-binding))

   (make-node-let-binding
    :name (make-node-variable
           :name (node-variable-name (node-let-binding-name binding))
           :type explicit-type
           :location (source:location (node-let-binding-name binding)))
    :value (node-let-binding-value binding)
    :location (source:location binding)))

  (:method ((binding instance-method-definition) explicit-type)
    (declare (type tc:qualified-ty explicit-type)
             (values instance-method-definition))

    (make-instance-method-definition
     :name (make-node-variable
            :name (node-variable-name (instance-method-definition-name binding))
            :type explicit-type
            :location (source:location (instance-method-definition-name binding)))
     :params (instance-method-definition-params binding)
     :keyword-params (instance-method-definition-keyword-params binding)
     :function-syntax-p (instance-method-definition-function-syntax-p binding)
     :body (instance-method-definition-body binding)
     :location (source:location binding))))

;;; When inferring the types of bindings in a recursive binding group,
;;; references to those bindings will not yet have predicates. If
;;; these incorrectly typed references remain, the compiler will
;;; produce invalid code. `rewrite-recursive-calls' rewrites the type
;;; of recursive references once the predicates on each binding are
;;; known.

(defun rewrite-recursive-calls (binding table)
  (declare (type hash-table table))

  (labels ((rewrite-variable-ref (node)
             (declare (type node-variable node)
                      (values node-variable))

             (if (gethash (node-variable-name node) table)

                 (make-node-variable
                  :type (gethash (node-variable-name node) table)
                  :location (source:location node)
                  :name (node-variable-name node))

                 node)))

    (etypecase binding
      (toplevel-define
       (make-toplevel-define
        :name (toplevel-define-name binding)
        :params (toplevel-define-params binding)
        :keyword-params (toplevel-define-keyword-params binding)
        :function-syntax-p (toplevel-define-function-syntax-p binding)
        :body (traverse
               (toplevel-define-body binding)
               (make-traverse-block
                :variable #'rewrite-variable-ref))
        :location (source:location binding)))

      (node-let-binding
       (make-node-let-binding
        :name (node-let-binding-name binding)
        :value (traverse
                (node-let-binding-value binding)
                (make-traverse-block
                 :variable #'rewrite-variable-ref))
        :location (source:location binding)))

      (instance-method-definition
       (make-instance-method-definition
        :name (instance-method-definition-name binding)
        :params (instance-method-definition-params binding)
        :keyword-params (instance-method-definition-keyword-params binding)
        :function-syntax-p (instance-method-definition-function-syntax-p binding)
        :body (traverse
               (instance-method-definition-body binding)
               (make-traverse-block
                :variable #'rewrite-variable-ref))
        :location (source:location binding))))))

;;; When type checking bindings, Coalton computes the set of type
;;; variables that can be qualified over. Predicates that contain type
;;; variables not in this set are rejected as ambiguous.
;;;
;;;   An example rejected definition:
;;;   Into :a :b => :a -> Integer
;;;
;;; Without fundeps this set of type variables is simply the type
;;; variables in the inferred type, minus the type variables in the
;;; environment. With fundeps, type variables can appear in the
;;; predicates but not the type without being ambiguous.
;;;
;;;   A valid definition for "C :a :b (:a -> :b)"
;;;   C :a :b => :a -> Integer
;;;
;;; `expand-local-tvars' uses fundeps to compute an extended set of
;;; unambiguous type variables given a previous such list and the
;;; binding's predicates.

(defun expand-local-tvars (env-tvars local-tvars preds env)
  "Expand LOCAL-TVARS over the functional dependencies taken from PREDS
and return the set difference of the expansion and ENV-TVARS."
  (let* ((fundeps (tc:collect-fundep-vars env preds))
         (expansion (tc:generic-closure local-tvars fundeps :test #'tc:ty=))
         (expansion (remove-duplicates expansion :test #'tc:ty=)))
    (set-difference expansion env-tvars :test #'tc:ty=)))
