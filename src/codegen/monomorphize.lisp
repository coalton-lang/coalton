;;;; src/codegen/monomorphize.lisp
;;;;
;;;; Specialize helper calls on static dictionaries and closed callbacks.
;;;;
;;;; Starting at a marked root, rewrite calls and queue a copy of each known
;;;; callee with its static parameters removed. Repeat on the specialized
;;;; bodies. The candidate manager is shared by all roots in a translation unit.

(defpackage #:coalton-impl/codegen/monomorphize
  (:use
   #:cl
   #:coalton-impl/codegen/ast)
  (:import-from
   #:coalton-impl/codegen/transformations
   #:action
   #:prune-impossible-match-branches
   #:node-free-p
   #:non-escaping-bind-function-p
   #:non-escaping-let-function-names
   #:node-mutated-variables)
  (:import-from #:coalton-impl/codegen/constant-propagation #:closed-dictionary-node-p)
  (:import-from #:coalton-impl/codegen/inliner #:inline-code-from-application)
  (:import-from #:coalton-impl/codegen/calling-convention #:abi-layout-leaf-count-list)
  (:import-from #:coalton-impl/codegen/lawnmower #:freshen-abstraction)
  (:import-from #:coalton-impl/codegen/effects #:clonable-body-p)
  (:import-from
   #:coalton-impl/codegen/ast-substitutions
   #:make-ast-substitution
   #:apply-ast-substitution)
  (:import-from
   #:coalton-impl/codegen/typecheck-node
   #:typecheck-node)
  (:local-nicknames
   (#:tr #:coalton-impl/codegen/traverse)
   (#:util #:coalton-impl/util)
   (#:tc #:coalton-impl/typechecker))
  (:export
   #:make-candidate-manager
   #:monomorphize))

(in-package #:coalton-impl/codegen/monomorphize)

(deftype argument ()
  "An ARGUMENT is either a NODE or the marker value '@@unpropagated"
  `(or (member @@unpropagated) node))

(defun argument-p (x)
  (typep x 'argument))

(util:define-list-type argument-list argument-p)

(defstruct compile-candidate
  "A COMPILE-CANDIDATE is a compilation of a NAME and a list of
ARGUMENTS some of which are statically known."
  (name      (util:required 'name) :type symbol        :read-only t)
  (args      (util:required 'args) :type argument-list :read-only t))

(defun propagatable-p (x)
  (not (eq x '@@unpropagated)))

(defvar *callback-variant-limit* 8
  "Maximum new callback specializations per callee per compilation unit.")

(defparameter *max-clones-per-root* 128)

(defstruct candidate-manager
  "A CANDIDATE-MANAGER is used to deduplicate COMPILE-CANDIDATE
recompilation, and also maintains a stack of uncompiled candidates."
  (map   (make-hash-table :test #'equalp) :type hash-table            :read-only t)
  ;; Each work item pairs a candidate with the callees on its discovery path.
  (stack nil :type list)
  (remaining 0 :type (integer 0))
  ;; Lambda -> private lexical reference; its name -> original lambda.
  (callbacks (make-hash-table :test #'eq) :type hash-table :read-only t)
  (clonable (make-hash-table :test #'eq) :type hash-table :read-only t)
  (parameter-uses (make-hash-table :test #'equal) :type hash-table :read-only t)
  (callback-counts (make-hash-table :test #'eq) :type hash-table :read-only t))

(defun candidate-manager-get (candidate-manager candidate)
  "Returns name the given to a compile-candidate"
  (declare (type candidate-manager candidate-manager)
           (type compile-candidate candidate)
           (values symbol))
  (let ((name (gethash candidate (candidate-manager-map candidate-manager))))
    name))

(defun new-candidate-allowed-p (manager name ancestors)
  (and (plusp (candidate-manager-remaining manager))
       (not (member name ancestors :test #'eq))))

(defun candidate-manager-push (candidate-manager candidate package ancestors)
  "Reuse the exact clone, or queue a new one if the discovery path allows it."
  (declare (type candidate-manager candidate-manager)
           (type compile-candidate candidate)
           (values symbol &optional))

  (alexandria:when-let ((name (candidate-manager-get candidate-manager candidate)))
    (return-from candidate-manager-push name))
  ;; A new dictionary shape can grow on every trip around a recursive cycle.
  (unless (new-candidate-allowed-p candidate-manager (compile-candidate-name candidate) ancestors)
    (return-from candidate-manager-push nil))

  (let ((new-name
          (gentemp (concatenate 'string (symbol-name (compile-candidate-name candidate)) "#")
                   package)))

    (setf (gethash candidate (candidate-manager-map candidate-manager)) new-name)
    (decf (candidate-manager-remaining candidate-manager))
    (push (cons candidate (cons (compile-candidate-name candidate) ancestors))
          (candidate-manager-stack candidate-manager))
    new-name))

(defun dictionary-candidate (name args bound-variables env)
  "Return a dictionary specialization, or NIL if no parameter can be removed."
  (declare (type symbol name)
           (type node-list args)
           (type util:symbol-list bound-variables)
           (type tc:environment env)
           (values (or compile-candidate null) &optional))

  (let ((new-args (loop :for node :in args
                    :if (and (closed-dictionary-node-p node env) (node-free-p node bound-variables))
                      :collect node
                    :else
                      :collect '@@unpropagated)))

    ;; Candidates must have at least one propagatable argument
    (unless (some #'propagatable-p new-args)
      (return-from dictionary-candidate nil))

    ;; Fully propagating arguments could change the ordering of side effects
    ;; Exit early to avoid this
    ;;
    ;; Unless the function is known to have more arguments than are being applied
    (when (every #'propagatable-p new-args)
      (let ((function (tc:lookup-function env name :no-error t)))
        (unless function
          (return-from dictionary-candidate nil))
        (unless (> (tc:function-env-entry-arity function) (length new-args))
          (return-from dictionary-candidate nil))))

    (make-compile-candidate
     :name name
     :args new-args)))

(defun compile-candidate (candidate node manager env)
  (declare (type compile-candidate candidate)
           (type node-abstraction node)
           (type candidate-manager manager)
           (type tc:environment env))

  (let* (;; The type of node after all arguments in candidate have been processed
         (new-type (node-type node))
         ;; The type of each remaining argument
         (arg-tys nil)

         ;; Type substitutions generated by replacing parameters with constants
         (subs nil)
         ;; Value substitutions to replace parameters with constants
         (ast-subs nil)

         ;; The remaining arguments to node after constant arguments have been removed
         (new-vars (loop :for var :in (node-abstraction-vars node)
                         :for arg :in (compile-candidate-args candidate)

                         :if (eq arg '@@unpropagated)
                           :do (push (tc:function-type-from new-type) arg-tys)
                           :and :collect var
                         :else
                           :do (setf subs (tc:unify subs (tc:function-type-from new-type) (node-type arg)))
                           :and :do (push (make-ast-substitution :from var :to arg) ast-subs)

                         :do (setf new-type (tc:function-type-to new-type))))

         (subexpr (apply-ast-substitution ast-subs (node-abstraction-subexpr node)))
         (callbacks
           (loop :for arg :in (compile-candidate-args candidate)
                 :when (node-local-variable-p arg)
                   :collect (cons (node-variable-value arg)
                                  (gethash (node-variable-value arg)
                                           (candidate-manager-callbacks manager))))))

    (setf arg-tys (reverse arg-tys))
    (let ((new-node
            (cond
              ;; Candidate is fully applied
              ((= (length (compile-candidate-args candidate)) (length (node-abstraction-vars node)))
               (tc:apply-substitution
                subs
                (make-node-abstraction
                 :type (tc:prepend-function-input-types arg-tys new-type)
                 :vars new-vars
                 :subexpr subexpr)))

              ;; Overapplication
              ((> (length (compile-candidate-args candidate)) (length (node-abstraction-vars node)))

               ;; If the function is overapplied then there will be extra arguments to apply
               (let* ((remaining-args (util:drop (length (node-abstraction-vars node)) (compile-candidate-args candidate)))

                      (num-remaining (length remaining-args))

                      (remaining-names (loop :for arg :in remaining-args
                                           :collect (gentemp)))

                      (remaining-types (loop :for arg :in remaining-args
                                             :for ty :in (tc:function-type-arguments new-type)
                                             :collect ty)))

                 ;; All remaining arguments must be unpropagated
                 (unless (every (lambda (x) (eq x '@@unpropagated)) remaining-args)
                   (util:coalton-bug "something has gone terribly wrong"))

                 (tc:apply-substitution
                  subs
                  (make-node-abstraction
                   :type (tc:merge-function-input-types
                          arg-tys
                          new-type)
                   :vars (append new-vars remaining-names)
                   :subexpr (make-node-application
                             :type (tc:function-remove-arguments
                                    new-type
                                    num-remaining)
                             :properties '()
                             :rator subexpr
                             :rands (loop :for name :in remaining-names
                                          :for ty :in remaining-types
                                          :collect (make-node-local-variable
                                                    :type ty
                                                    :value name)))))))
              ;; Underapplication
              ((< (length (compile-candidate-args candidate)) (length (node-abstraction-vars node)))
               (let* ((remaining-parameters (util:drop (length (compile-candidate-args candidate)) (node-abstraction-vars node))))

                 (let ((inner-abs (make-node-abstraction
                                   :type new-type
                                   :vars remaining-parameters
                                   :subexpr subexpr)))
                   (if (null new-vars)
                       (tc:apply-substitution subs inner-abs)
                        (tc:apply-substitution
                         subs
                         (make-node-abstraction
                          :vars new-vars
                         :type (tc:prepend-function-input-types arg-tys new-type)
                          :subexpr inner-abs))))))

              (t
               (util:unreachable)))))

      (setf new-node (prune-impossible-match-branches new-node env))
      ;; Do not apply the callee's type substitutions to the caller's lambda.
      ;; Its private lexical name identifies this candidate on recursive edges.
      (when callbacks
        (let ((body (node-abstraction-subexpr new-node)))
          (loop :for (var . fn) :in (remove-duplicates callbacks :key #'car)
                :do (setf body (make-node-bind :type (node-type body) :name var
                                               :expr (freshen-abstraction fn) :body body)))
          (setf new-node (make-node-abstraction :type (node-type new-node)
                                                :vars (node-abstraction-vars new-node) :subexpr body))))
      (typecheck-node new-node env)
      new-node)))


(defun resolve-var (node resolve-table)
  "Lookup a given node in the RESOLVE-TABLE, returning it if it exists.
Otherwise returns the original node. This function is used to
propagate dictionaries that have been moved by the hoister."
  (declare (type node node)
           (type hash-table resolve-table)
           (values node))

  (unless (node-local-variable-p node)
    (return-from resolve-var node))

  (let ((resolved (gethash (node-variable-value node) resolve-table)))
    (if resolved
        resolved
        node)))

(defun recursive-slot (name callee position code entry)
  "Return the callback slot and physical arity of a self-call, if any."
  (cond ((eq name callee) (values position (length (node-abstraction-vars code))))
        (entry
         (alexandria:when-let ((spec (find name (tc:function-env-entry-entrypoints entry)
                                           :key #'tc:entrypoint-spec-symbol)))
           (let ((layouts (tc:entrypoint-spec-input-layouts spec)))
             (values (when (tc:abi-leaf-p (nth position layouts))
                       (abi-layout-leaf-count-list (subseq layouts 0 position)))
                     (tc:entrypoint-spec-arity spec)))))))

(defun callback-parameter-p (code callee position arity env)
  "The callback is called, not observed, and unchanged on *every* recursive edge."
  (declare (type node-abstraction code) (type symbol callee) (type unsigned-byte position arity)
           (type tc:environment env))
  (let ((var (nth position (node-abstraction-vars code)))
        (entry (tc:lookup-function env callee :no-error t))
        (local-functions nil)
        (called nil))
    (labels ((var-p (n) (and (node-local-variable-p n) (eq var (node-variable-value n))))
             (visit-call (call)
               (multiple-value-bind (slot nargs) (recursive-slot (node-rator-name call) callee position code entry)
                 (let ((args (node-rands call))
                       (keys (node-keyword-rands call)))
                   (when (and nargs (not (and slot (null keys) (= nargs (length args)) (var-p (nth slot args)))))
                     (return-from callback-parameter-p nil))
                   (cond ((and (node-application-p call) (var-p (node-application-rator call)))
                          (unless (and (null keys) (= arity (length args))) (return-from callback-parameter-p nil))
                          (setf called t))
                         ((node-application-p call) (funcall tr:*traverse* (node-application-rator call)))
                         ((eq var (node-rator-name call)) (return-from callback-parameter-p nil)))
                   (loop :for arg :in args :for i :from 0
                         :unless (eql i slot) :do (funcall tr:*traverse* arg))
                   (dolist (key keys)
                     (funcall tr:*traverse* (node-application-keyword-arg-value key))
                     (alexandria:when-let ((supplied (node-application-keyword-arg-supplied-p key)))
                       (funcall tr:*traverse* supplied)))))
               call))
      (tr:traverse
       (node-abstraction-subexpr code)
       (list
        (action (:traverse node-application) #'visit-call)
        (action (:traverse node-direct-application) #'visit-call)
        (action (:before node-local-variable n)
          (when (var-p n) (return-from callback-parameter-p nil))
          (values))
        (action (:before node-bind n)
          (when (and (node-abstraction-p (node-bind-expr n))
                     (not (node-free-p (node-bind-expr n) (list var)))
                     (non-escaping-bind-function-p n))
            (push (node-bind-expr n) local-functions))
          (values))
        (action (:before node-let n)
          (when (some (lambda (b) (and (node-abstraction-p (cdr b))
                                       (not (node-free-p (cdr b) (list var)))))
                      (node-let-bindings n))
            (dolist (name (non-escaping-let-function-names n))
              (push (cdr (assoc name (node-let-bindings n))) local-functions)))
          (values))
        (action (:before node-abstraction n)
          (unless (or (member n local-functions) (node-free-p n (list var)))
            (return-from callback-parameter-p nil))
          (values))
        (action (:before node-lisp n)
          (when (find var (node-lisp-vars n) :key #'cdr) (return-from callback-parameter-p nil))
          (values))
        (action (:before node-setq n)
          (when (eq var (node-setq-name n)) (return-from callback-parameter-p nil))
          (values)))))
    called))

(defun policy-free-locally-p (node)
  (and (node-locally-p node) (null (node-locally-noinline-functions node))
       (null (node-locally-type-check node))))

(defun positional-callback-type-p (type)
  (and (typep type 'tc:function-ty) (not (tc:function-ty-keyword-open-p type))
       (null (tc:function-ty-keyword-input-types type)) (not (tc:contains-forall-ty-p type))))

(defun closed-callback (node bound &key polymorphic)
  (declare (type node node) (type util:symbol-list bound) (values (or null node-abstraction) &optional))
  ;; A declaration-free LOCALLY is used to bind a lambda in value position.
  (when (policy-free-locally-p node)
    (setf node (node-locally-subexpr node)))
  (when (and (node-abstraction-p node) (null (node-abstraction-keyword-params node))
             (positional-callback-type-p (node-type node))
             (or polymorphic (not (tc:type-variables (node-type node))))
             (node-free-p node bound))
    ;; Variable capture is not the only way to refer to an enclosing scope.
    (flet ((exit-target (n parents)
             (unless (loop :for p :in (funcall parents)
                           :thereis (etypecase n
                                      (node-return-from (and (typep p 'node-block)
                                                             (eq (node-block-name p) (node-return-from-name n))))
                                      (node-break (and (typep p 'node-for) (eq (node-for-label p) (node-break-label n))))
                                      (node-continue (and (typep p 'node-for) (eq (node-for-label p) (node-continue-label n))))))
               (return-from closed-callback nil))
             (values)))
      (tr:traverse-with-path
       node (list (action (:before node-return-from) #'exit-target)
                  (action (:before node-break) #'exit-target)
                  (action (:before node-continue) #'exit-target)
                  (action (:before node-lisp n parents)
                    (declare (ignore parents))
                    (unless (getf (node-lisp-options n) ':clonable) (return-from closed-callback nil))
                    (values)))))
    node))

(defun close-dictionary-wrapper (node scope wrappers env)
  "Recognize (fn (x...) (local static-dict... x...)) for a closed local function.
Key its specialization by that binding, dictionaries and type, not the fresh x's."
  (when (policy-free-locally-p node) (setf node (node-locally-subexpr node)))
  (when (and (node-abstraction-p node) (null (node-abstraction-keyword-params node))
             (positional-callback-type-p (node-type node)) (not (tc:type-variables (node-type node))))
    (let ((call (node-abstraction-subexpr node)))
      (when (and (or (node-direct-application-p call)
                     (and (node-application-p call) (node-local-variable-p (node-application-rator call))))
                 (not (node-keyword-rands call)) (not (node-properties call)))
        (let* ((fn (cdr (assoc (node-rator-name call) scope)))
               (args (node-rands call)) (vars (node-abstraction-vars node))
               (extra (- (length args) (length vars))))
          (when (and fn (plusp extra) (= (length args) (length (node-abstraction-vars fn)))
                     (every (lambda (arg var) (and (node-local-variable-p arg)
                                                   (eq (node-variable-value arg) var)))
                            (nthcdr extra args) vars))
            (let ((dicts (subseq args 0 extra)))
              (when (every (lambda (arg) (closed-dictionary-node-p arg env)) dicts)
                (alexandria:ensure-gethash
                 (cons (node-type node) dicts)
                 (alexandria:ensure-gethash fn wrappers (make-hash-table :test #'equalp))
                 (make-node-abstraction :type (node-type node) :vars vars
                                        :subexpr (inline-code-from-application call fn env)))))))))))

(defun callback-candidate (name args manager ancestors)
  "Key on lambda identity, not EQUALP on bodies containing user literals."
  (declare (type symbol name) (type argument-list args) (type candidate-manager manager))
  (let* ((callbacks (candidate-manager-callbacks manager))
         (counts (candidate-manager-callback-counts manager))
         (new-variant-p (and (new-candidate-allowed-p manager name ancestors)
                             (< (gethash name counts 0) *callback-variant-limit*)))
         (key (loop :for arg :in args
                    :collect (cond ((not (node-abstraction-p arg)) arg)
                                   ((gethash arg callbacks))
                                   ((not new-variant-p) (return-from callback-candidate nil))
                                   (t (let ((sym (gensym "CALLBACK-")))
                                        (setf (gethash sym callbacks) arg
                                              (gethash arg callbacks)
                                              (make-node-local-variable :type (node-type arg) :value sym)))))))
         (candidate (make-compile-candidate :name name :args key)))
    (cond ((candidate-manager-get manager candidate) candidate)
          (new-variant-p
           (incf (gethash name counts 0))
           candidate))))

(defun specialized-application (call candidate name)
  (declare (type (or node-application node-direct-application) call)
           (type compile-candidate candidate) (type symbol name))
  (let ((type (node-rator-type call)) (types nil) (args nil))
    (loop :for arg :in (node-rands call) :for static :in (compile-candidate-args candidate)
          :unless (propagatable-p static)
            :do (push arg args) (push (node-type arg) types)
          :do (setf type (tc:function-type-to type)))
    (let ((rator (make-node-global-variable
                  :type (tc:prepend-function-input-types (nreverse types) type)
                  :value name)))
      (if args
          (make-node-application :type (node-type call) :properties (node-properties call)
                                 :rator rator :rands (nreverse args))
          rator))))

(defun rewrite-callsites (node candidate-manager resolve-table package env &optional ancestors)
  (declare (type node node)
           (type candidate-manager candidate-manager)
           (type hash-table resolve-table)
           (type package package)
           (type tc:environment env)
           (values node &optional))

  (let ((mutated (node-mutated-variables node))
        (wrappers (make-hash-table :test #'eq))
        (policy-depth 0))
    (labels ((extend (names scope) (nconc (mapcar #'list names) scope))
             (callback (arg scope &key polymorphic)
               (cond ((node-local-variable-p arg)
                      (let ((var (node-variable-value arg)))
                        (when (or (zerop policy-depth) (gethash var (candidate-manager-callbacks candidate-manager)))
                          (cdr (assoc var scope)))))
                     ((zerop policy-depth)
                      (or (closed-callback arg (mapcar #'car scope) :polymorphic polymorphic)
                          (close-dictionary-wrapper arg scope wrappers env)))))
             (binding-value (name rhs scope)
               (unless (member name mutated)
                 (or (gethash name (candidate-manager-callbacks candidate-manager))
                     (callback rhs scope :polymorphic t))))
             (rewrite (call scope)
               (let* ((name (node-rator-name call))
                      (code (and name (not (node-keyword-rands call))
                                 (tc:lookup-reusable-code env name :no-error t)))
                      (rands (node-rands call)))
                 (unless (and (node-abstraction-p code) (not (node-abstraction-keyword-params code)))
                   (return-from rewrite nil))
                 (let* ((dict (dictionary-candidate
                               name (mapcar (lambda (a) (resolve-var a resolve-table)) rands)
                               (mapcar #'car scope) env))
                        (candidate dict)
                        (callback-call (and (= (length rands) (length (node-abstraction-vars code)))
                                            (some (lambda (arg) (typep (node-type arg) 'tc:function-ty)) rands))))
                   (unless (and (or dict callback-call)
                                (alexandria:ensure-gethash code (candidate-manager-clonable candidate-manager)
                                                           (clonable-body-p code)))
                     (return-from rewrite nil))
                   (when callback-call
                     (let ((args (if dict (copy-list (compile-candidate-args dict))
                                     (make-list (length rands) :initial-element '@@unpropagated)))
                           (used nil))
                       (loop :for arg :in rands :for slot :on args :for i :from 0
                             :for formal :in (tc:function-type-arguments (node-type code))
                             :for fn := (and (positional-callback-type-p formal) (callback arg scope))
                             :when (and fn (not (tc:type-variables (node-type fn)))
                                        (tc:ty= (node-type arg) (node-type fn))
                                        (let ((arity (length (node-abstraction-vars fn))))
                                          (alexandria:ensure-gethash
                                           (list name i arity) (candidate-manager-parameter-uses candidate-manager)
                                           (callback-parameter-p code name i arity env))))
                               :do (setf (car slot) fn used t))
                       (when (and used (member '@@unpropagated args))
                         (setf candidate (or (callback-candidate name args candidate-manager ancestors) dict)))))
                   (when candidate
                     (alexandria:when-let ((clone (candidate-manager-push candidate-manager candidate package ancestors)))
                       (specialized-application call candidate clone)))))))
      (tr:traverse
       node
       (append
        (list
         (action (:traverse node-bind n scope)
           (let* ((var (node-bind-name n)) (rhs (funcall tr:*traverse* (node-bind-expr n) scope))
                  (fn (binding-value var rhs scope))
                  (body (funcall tr:*traverse* (node-bind-body n) (acons var fn scope))))
             (cond ((and fn (gethash fn (candidate-manager-callbacks candidate-manager))
                         (node-free-p body (list var)))
                    body)
                   (t (make-node-bind :type (node-type n) :name var :expr rhs :body body)))))
         (action (:traverse node-let n scope)
           (let* ((bindings (node-let-bindings n))
                  (masked (extend (mapcar #'car bindings) scope))
                  (known (loop :for (var . rhs) :in bindings
                               :collect (cons var (binding-value var rhs masked))))
                  (inner (append known scope))
                  (new-bindings (loop :for (var . rhs) :in bindings
                                      :collect (cons var (funcall tr:*traverse* rhs inner))))
                  (body (funcall tr:*traverse* (node-let-subexpr n) inner))
                  (keep (loop :for b :in new-bindings :for (var . fn) :in known
                              :unless (and fn (or (gethash fn wrappers)
                                                  (gethash fn (candidate-manager-callbacks candidate-manager)))
                                           (node-free-p body (list var))
                                           (every (lambda (b) (node-free-p (cdr b) (list var))) new-bindings))
                                :collect b)))
             (if keep (make-node-let :type (node-type n) :bindings keep :subexpr body) body)))
         (action (:before node-locally n scope)
           (declare (ignore scope))
           (unless (policy-free-locally-p n) (incf policy-depth))
           (values))
         (action (:after node-locally n scope)
           (declare (ignore scope))
           (unless (policy-free-locally-p n) (decf policy-depth))
           (values))
         (action (:after node-application) #'rewrite)
         (action (:after node-direct-application) #'rewrite))
        (tr:make-binding-list-actions #'extend))
       nil))))

(defun monomorphize (name manager package resolve-table inline-p-table optimize-node env &optional prepare-candidate)
  (declare (type symbol name)
           (type candidate-manager manager)
           (type package package)
           (type hash-table resolve-table)
           (type hash-table inline-p-table)
           (type function optimize-node)
           (type tc:environment env)
           (values binding-list &optional))

  (let* ((code (tc:lookup-code env name))
         (initial-code (if prepare-candidate (funcall prepare-candidate name code name) code))

         (binding-group nil))

    (setf (candidate-manager-remaining manager) *max-clones-per-root*)
    (push (cons name (rewrite-callsites initial-code manager resolve-table package env)) binding-group)

    (loop :while (candidate-manager-stack manager)
          :for (candidate . ancestors) := (pop (candidate-manager-stack manager))

          :for name := (compile-candidate-name candidate)
          :for code := (tc:lookup-reusable-code env name)
          :for function-env-entry := (tc:lookup-function env name :no-error t)
          :for inline-p := (and (node-abstraction-p code)
                                function-env-entry
                                (tc:function-env-entry-inline-p function-env-entry))
          :for candidate-name := (candidate-manager-get manager candidate)
          :for reusable := (funcall optimize-node (compile-candidate candidate code manager env) env name)
          :for new-code := (if prepare-candidate (funcall prepare-candidate candidate-name reusable name) reusable)

          :for new-code_ := (rewrite-callsites new-code manager resolve-table package env ancestors)

          :for new-code__ := (funcall optimize-node new-code_ env name)

          :do (push (cons candidate-name (rewrite-callsites new-code__ manager resolve-table package env ancestors))
                    binding-group)
          :do (when inline-p
                (setf (gethash candidate-name inline-p-table) t)))

    binding-group))
