(defpackage #:coalton-impl/typechecker/context-reduction
  (:use
   #:cl
   #:coalton-impl/typechecker/type-errors
   #:coalton-impl/typechecker/types
   #:coalton-impl/typechecker/substitutions
   #:coalton-impl/typechecker/predicate
   #:coalton-impl/typechecker/scheme
   #:coalton-impl/typechecker/unify
   #:coalton-impl/typechecker/environment)
  (:import-from
   #:coalton-impl/typechecker/base
   #:coalton-internal-type-error)
  (:import-from
   #:coalton-impl/typechecker/substitutions
   #:apply-substitution
   #:substitution-list)
  (:import-from
   #:coalton-impl/typechecker/fundeps
   #:closure
   #:generic-closure)
  (:local-nicknames
   (#:util #:coalton-impl/util))
  (:export
   #:superclass-closure                 ; FUNCTION
   #:entail                             ; FUNCTION
   #:by-inst                            ; FUNCTION
   #:by-inst-modulo-equations           ; FUNCTION
   #:super-entail                       ; FUNCTION
   #:fundep-entail                      ; FUNCTION
   #:reduce-context                     ; FUNCTION
   #:split-context                      ; FUNCTION
   #:default-preds                      ; FUNCTION
   #:builder-context-p                  ; FUNCTION
   #:field-input-closure                ; FUNCTION
   #:next-builder-default               ; FUNCTION
   #:default-builder-context            ; FUNCTION
   #:default-subs                       ; FUNCTION
   ))

(in-package #:coalton-impl/typechecker/context-reduction)

;;
;; Context reduction
;;

(defun true (x)
  (if x
      t
      nil))

(defun by-inst (env pred)
  "Select the most-specific stable instance for PRED and return its constraints

Returns (PREDS FOUNDP INSTANCE)"
  (declare (type environment env)
           (type ty-predicate pred)
           (values ty-predicate-list boolean (or null ty-class-instance symbol)))
  (let ((inst (lookup-class-instance env pred :no-error t)))
    (when inst
      (return-from by-inst
        (values (instantiate-instance-context inst pred) t inst))))
  (multiple-value-bind (preds foundp)
      (synthesized-class-instance-constraints pred)
    (when foundp
      (return-from by-inst (values preds t ':synthesized))))
  (values nil nil nil))

(defun by-inst-modulo-equations (env pred equations)
  "Like BY-INST, but when no instance matches PRED, try its distinct spelling under the
given EQUATIONS. The fourth value is the predicate that the instance was selected for."
  (multiple-value-bind (preds foundp inst) (by-inst env pred)
    (if (or foundp (null equations))
        (values preds foundp inst pred)
        (let ((rewritten (apply-substitution equations pred)))
          (if (type-predicate= pred rewritten)
              (values nil nil nil pred)
              (multiple-value-call #'values (by-inst env rewritten) rewritten))))))

(defun entail (env preds pred &key initial-stack check-superclasses-p)
  "Does PRED hold if and only if all of PREDS hold?"
  (declare (type environment env)
           (type ty-predicate-list preds)
           (type ty-predicate pred)
           (type list initial-stack)
           (type boolean check-superclasses-p)
           (values boolean))
  (let* ((preds (instantiate-context-superclasses env preds))
         (super (mapcan (lambda (p) (superclass-closure env p)) preds))
         (equations (given-evidence-equations env preds))
         (fixed-vars (type-variables (append (cons pred preds)
                                             (mapcar #'cdr initial-stack))))
         (height-cache (make-hash-table :test #'eq))
         (max-given-height (max-predicate-height (cons pred super) equations height-cache)))
    (labels ((entail-pred (pred stack)
               (or (some (lambda (given) (given-predicate= pred given equations)) super)
                   (let ((watermark *next-variable-id*))
                     (multiple-value-bind (inst-preds found inst effective-pred)
                         (by-inst-modulo-equations env pred equations)
                       (and found
                            (not (instance-recursion-blocked-p
                                  env inst effective-pred stack fixed-vars max-given-height height-cache))
                            (let* ((next-stack (acons inst effective-pred stack))
                                   (parameters
                                     (handler-case (improve-instance-parameters env inst-preds preds watermark)
                                       ;; No assignment satisfies this candidate's prerequisites.
                                       (context-fundep-conflict () (return-from entail-pred nil))))
                                   (obligations
                                     (if (and check-superclasses-p (not (symbolp inst)))
                                         (append parameters (instance-superclass-obligations env effective-pred parameters))
                                         parameters)))
                              (every (lambda (p) (entail-pred p next-stack)) obligations))))))))
      (true (entail-pred pred initial-stack)))))

(defun super-entail (env preds pred)
  "Does PRED hold if and only if all of PREDS hold, only checking superclass relations?"
  (declare (type environment env)
           (type ty-predicate-list preds)
           (type ty-predicate pred)
           (values boolean &optional))
  (let ((equations (given-evidence-equations env preds)))
    (some (lambda (given) (given-predicate= pred given equations))
          (mapcan (lambda (p) (superclass-closure env p)) preds))))

(defun simplify-context (f preds)
  "Simplify PREDS to head-normal form"
  (labels ((simp-loop (rs ps)
             (if (endp ps)
                 rs
                 (if (funcall f (append rs (rest ps)) (first ps))
                     (simp-loop rs (rest ps))
                     (simp-loop (append (list (first ps)) rs) (rest ps))))))
    (simp-loop nil preds)))

(defun reduce-context (env preds subs &key (preserve-context t))
  (when (endp preds)
    (return-from reduce-context nil))
  (let* ((preds (apply-substitution subs preds))
         (scoped (and preserve-context (some #'predicate-context preds))))
    (simplify-context
     (lambda (preds pred)
       ;; Equal heads from different arms can still carry different guards
       ;; against instance improvement. Coalesce them only in the public scheme.
       (let ((context (when scoped (predicate-context pred))))
         (super-entail env (if scoped (remove-if-not (lambda (p) (equalp context (predicate-context p))) preds) preds)
                       pred)))
     (loop :for pred :in preds
          :unless (entail env nil pred)
            :collect pred))))

(defun split-context (env environment-vars preds subs)
  "Split PREDS into retained predicates and deferred predicates

Returns (VALUES deferred-preds retained-preds defaultable-preds)"
  (declare (values ty-predicate-list ty-predicate-list))
  (let ((reduced-preds (reduce-context env preds subs)))

    (loop :for p :in reduced-preds
          :if (every (lambda (tv) (member tv environment-vars :test #'ty=))
                     (type-variables p))
            :collect p :into deferred
          :else
            :collect p :into retained
          :finally (return (values deferred retained)))))

(defstruct ambiguity
  (var   (util:required 'var)   :type tyvar             :read-only t)
  (preds (util:required 'preds) :type ty-predicate-list :read-only t))

(util:define-list-type ambiguity-list ambiguity-p)

(defun ambiguities (env tvars preds)
  (declare (type environment env)
           (type tyvar-list tvars)
           (type ty-predicate-list preds)
           (values ambiguity-list)
           (ignore env))
  (loop :for v :in (set-difference (type-variables preds) tvars :test #'ty=)
        :for preds_ := (remove-if-not
                        (lambda (pred)
                          (find v (type-variables pred) :test #'ty=))
                        preds)
        :collect (make-ambiguity :var v :preds preds_)))

(defun lookup-type-constructor (env package name)
  (let* ((symbol (first (util:find-symbol? name package)))
         (entry (and symbol
                     (lookup-type env symbol :no-error t))))
    (and entry
         (type-entry-type entry))))

;; Cached builder class symbols to avoid repeated FIND-SYMBOL? lookups.
(defvar *builder-class-cache* nil
  "Plist cache for builder class symbols, reset at the start of each defaulting pass.")

(defun cached-builder-symbol (key fallback)
  (or (getf *builder-class-cache* key)
      (let ((sym (funcall fallback)))
        (setf (getf *builder-class-cache* key) sym)
        sym)))

(defun builder-class-kind (class)
  (cond
    ((member class
             (cached-builder-symbol
              :collection-classes
              (lambda ()
                (append (util:find-symbol? "FROMITEMIZEDCOLLECTION" "COALTON/CLASSES")
                        (util:find-symbol? "FROMCOLLECTIONCOMPREHENSION" "COALTON/CLASSES")))))
     ':collection)
    ((member class
             (cached-builder-symbol
              :association-classes
              (lambda ()
                (append (util:find-symbol? "FROMITEMIZEDASSOCIATION" "COALTON/CLASSES")
                        (util:find-symbol? "FROMASSOCIATIONCOMPREHENSION" "COALTON/CLASSES")))))
     ':association)))

(defun builder-default-type (env pred)
  "Return the default collection type for a builder predicate, if available."
  (let ((kind (builder-class-kind (ty-predicate-class pred))))
    (when kind
      (let ((seq-type (cached-builder-symbol
                       :seq-type
                       (lambda () (lookup-type-constructor env "COALTON/SEQ" "SEQ"))))
            (types (ty-predicate-types pred)))
        (when seq-type
          (ecase kind
            (:collection
             (apply-type-argument seq-type (second types)))
            (:association
             (let ((tuple-type (cached-builder-symbol
                                :tuple-type
                                (lambda () (lookup-type-constructor env "COALTON/CLASSES" "TUPLE")))))
               (when tuple-type
                 (apply-type-argument
                  seq-type
                  (apply-type-argument-list tuple-type (list (second types) (third types)))))))))))))

(defun builder-context-p (preds)
  (let ((*builder-class-cache* nil))
    (some (lambda (p) (builder-class-kind (ty-predicate-class p))) preds)))

(defun candidates (env ambig)
  (declare (type environment env)
           (type ambiguity ambig))
  (let* ((var (ambiguity-var ambig))     ; v
         (preds (ambiguity-preds ambig)) ; qs

         (pred-names (mapcar #'ty-predicate-class preds)) ; is
         (pred-heads (mapcar #'ty-predicate-types preds)) ; ts
         )
    (loop :for type :in (defaults env)
          :for subs := (list (make-substitution :from var :to type))

          :when (and
                 ;; Check that for the predicates containing VAR, VAR is their only type variable
                 ;;
                 ;; NOTE: Haskell has a much stricter check here. Haskell requires that the predicate
                 ;; is in the form "Pred [var]". Coalton will default the following other predicates
                 ;;
                 ;; * multiple variable classes "Pred [var var]" and "Pred [var String]"
                 ;; * more complex types "Pred [List var]"
                 (subsetp (type-variables pred-heads) (list var) :test #'ty=)

                 ;; Check that at least one predicate is a numeric class
                 (some (lambda (name)
                         (find name (num-classes) :test #'equalp))
                       pred-names)

                 ;; NOTE: Haskell checks that all predicates are stdlib classes here

                 ;; Check that the variable would be defaulted to a valid type
                 ;; for the given predicates
                 (every (lambda (pred)
                          (entail env nil (apply-substitution subs pred)))
                        preds))

            :collect type)))

(defun defaults (env)
  (declare (type environment env)
           (ignore env)
           (values ty-list))
  (list *integer-type* *double-float-type* *single-float-type*))

(defun num-classes ()
  ;; Lookup class symbols if they exist. This allows defaulting to
  ;; work before the standard library is fully loaded
  (append (util:find-symbol? "HASADD" "COALTON/CLASSES")
          (util:find-symbol? "HASMUL" "COALTON/CLASSES")
          (util:find-symbol? "ADDITIVE" "COALTON/CLASSES")
          (util:find-symbol? "ADDITIVEGROUP" "COALTON/CLASSES")
          (util:find-symbol? "MULTIPLICATIVE" "COALTON/CLASSES")
          (util:find-symbol? "SEMIRING" "COALTON/CLASSES")
          (util:find-symbol? "RING" "COALTON/CLASSES")
          (util:find-symbol? "NUM" "COALTON/CLASSES")
          (util:find-symbol? "QUANTIZABLE" "COALTON/MATH")
          (util:find-symbol? "RECIPROCABLE" "COALTON/MATH")
          (util:find-symbol? "CONJUGATERING" "COALTON/MATH")
          (util:find-symbol? "COMPLEX" "COALTON/MATH")
          (util:find-symbol? "COMPLEXCOMPONENT" "COALTON/MATH")
          (util:find-symbol? "GCDDOMAIN" "COALTON/MATH")
          (util:find-symbol? "EUCLIDEANDOMAIN" "COALTON/MATH")
          (util:find-symbol? "REMAINDER" "COALTON/MATH")
          (util:find-symbol? "INTEGRAL" "COALTON/MATH")))

(defun default-preds (env tvars preds)
  (declare (type environment env)
           (type tyvar-list tvars)
           (type ty-predicate-list preds)
           (values ty-predicate-list &optional))
  
  (loop :for ambig :in (ambiguities env tvars preds)
        :for candidates := (candidates env ambig)

        :unless candidates
          :do (error 'ambiguous-constraint :pred (first (ambiguity-preds ambig)))
        
        :when candidates
          :append (ambiguity-preds ambig)))

(defun builder-default-choices (env fixed preds)
  "Propose one unifier for all literals sharing a representation head."
  (let ((groups nil))
    (loop :for pred :in preds
          :for default := (builder-default-type env pred)
          :for collection := (and default (first (ty-predicate-types pred)))
          :for head := (and collection (first (flatten-type collection)))
          :when (and (tyvar-p head) (not (member head fixed :test #'ty=)))
            :do (let ((group (assoc head groups :test #'ty=))
                      (equation (cons collection default)))
                  (if group (push equation (cdr group)) (push (list head equation) groups))))
    (loop :for (head . equations) :in (nreverse groups)
          :for ordered := (nreverse equations)
          :for step := (handler-case (unify-list nil (mapcar #'car ordered) (mapcar #'cdr ordered))
                         ((or unification-error infinite-type-unification-error kind-mismatch-error) () nil))
          :when step :collect (cons head step))))

(defun field-input-closure (vars deps)
  ;; A concrete FD key may improve a type, but does not make it caller-owned.
  (when vars (generic-closure vars (remove-if-not #'car deps) :test #'ty=)))

(defun builder-choice-variables (choice)
  ;; Either side of an element equation may contain the next determinant.
  (destructuring-bind (head . step) choice
    (union-tys (list head)
               (loop :for s :in step :for from := (substitution-from s)
                     :unless (ty= from head) :append (cons from (choice-equation-variables (substitution-to s)))))))

(defun field-builder-choice (ready deps fds links)
  (unless (and links (rest ready)) (return-from field-builder-choice (first ready)))
  (let* ((waiting (field-input-closure (loop :for (nil . results) :in links :append results) deps))
         (upstream (or (remove-if (lambda (c) (member (car c) waiting :test #'ty=)) ready) ready))
         (receivers (loop :for (inputs) :in links :append inputs))
         (needed (field-input-closure receivers
                   (loop :for (from . to) :in fds :append (loop :for v :in to :collect (cons (list v) from))))))
    (or (find-if (lambda (c) (intersection (builder-choice-variables c) needed :test #'ty=)) upstream)
        (first upstream))))

(defun remaining-builder-priorities (head priorities continued)
  ;; Only remember a joint choice we actually started, and only its names.
  (remove-duplicates
   (loop :for edge :in (append priorities continued) :for (need . blocked) := edge
         :when (or (member edge continued) (member head need :test #'ty=))
           :append (let ((need (remove head need :test #'ty=)) (out (remove head blocked :test #'ty=)))
                     (when (and need out) (list (cons need out)))))
   :test #'equal))

(defun next-builder-default (env fixed preds subs links parameters &optional givens pending trial-callers)
  "Return one representation unifier, the reduced context, and remaining joint
priorities. Recheck PENDING against fresh dependencies, ownership and unifiers."
  (let* ((*builder-class-cache* nil)
         (reduced (reduce-context env preds subs)))
    (unless (some (lambda (p) (builder-class-kind (ty-predicate-class p))) reduced)
      (return-from next-builder-default (values nil reduced)))
    (multiple-value-bind (fds facts)
        (collect-fundep-vars env (apply-substitution subs (append preds parameters)) (make-hash-table :test #'eq) t)
      (let* ((deps (append links fds))
             (fixed (field-input-closure (type-variables (apply-substitution subs fixed)) deps))
             (choices (builder-default-choices env fixed reduced)))
        (unless (rest choices) (return-from next-builder-default (values (cdar choices) reduced)))
        (multiple-value-bind (comparisons agreements conflicting elements priorities continued)
            (choice-comparison-dependencies env facts choices deps (apply-substitution subs givens) (apply-substitution subs pending)
                                            subs trial-callers)
          ;; If every remaining default conflicts, let the real solver report it at the source.
          (let* ((eligible (or (and conflicting (remove-if (lambda (c) (member (car c) conflicting :test #'ty=)) choices)) choices))
                 (steps (loop :for c :in eligible :collect (cons (list (car c)) (builder-choice-variables c))))
                 (heads (ready-dependency-variables (mapcar #'car eligible) (append deps elements steps)
                                                    comparisons agreements priorities (mapcar #'cadr elements)))
                 (ties (loop :for (need . blocked) :in continued :when (subsetp need heads :test #'ty=)
                             :collect (cons need (intersection blocked heads :test #'ty=))))
                 (heads (if ties (ready-dependency-variables heads ties) heads))
                 (ready (remove-if-not (lambda (c) (member (car c) heads :test #'ty=)) eligible))
                 (chosen (field-builder-choice ready deps fds links)))
            (values (cdr chosen) reduced (remaining-builder-priorities (car chosen) priorities continued))))))))

(defun expand-defaulted-builder-preds (env preds)
  (declare (type environment env)
           (type ty-predicate-list preds)
           (values ty-predicate-list &optional))
  (loop :for pred :in preds
        :if (builder-class-kind (ty-predicate-class pred))
          :append (multiple-value-bind (inst-preds foundp)
                      (by-inst env pred)
                    (if foundp
                        (loop :for p :in inst-preds :collect (inherit-predicate-context pred p))
                        (list pred)))
        :else
          :collect pred))

(defun binding-needs-parameters-p (preds subs captured outward)
  ;; A selected prerequisite can determine a private predicate variable, or
  ;; connect a variable in the binding's type to a captured input.
  (when preds
    (or (builder-context-p preds)
        (let ((fixed (type-variables (apply-substitution subs captured)))
              (visible (type-variables (apply-substitution subs outward))))
          (some (lambda (p)
                  (let ((vars (type-variables p)))
                    (and (not (subsetp vars fixed :test #'ty=))
                         (or (intersection vars fixed :test #'ty=)
                             (not (subsetp vars visible :test #'ty=))))))
                preds)))))

(defun default-builder-context (env captured preds subs &key protected outward givens improve accessor-links pending trial-callers)
  "Default builder representations before checking ambiguity or numeric defaults.

CAPTURED and PROTECTED keep collection heads belonging to the surrounding
environment or an explicit signature. Solve their functional dependencies
and expose their element constraints for the caller's generalization policy.
The third value contains the final selected inputs used to establish ownership.
IMPROVE receives the wanteds, substitution, and whether selected inputs are
needed for ownership or ambiguity in OUTWARD. ACCESSOR-LINKS supplies current
field dependencies. GIVENS are comparison targets, not additional wanteds.
TRIAL-CALLERS identifies rigid variables in hypothetical representation equations."
  (declare (type environment env)
           (type tyvar-list captured protected)
           (type ty-predicate-list preds)
           (type substitution-list subs)
           (values ty-predicate-list substitution-list ty-predicate-list &optional list))
  (flet ((improve-globally (wanted subs collect-parameters)
           (let* ((parameters nil)
                  (observe (when collect-parameters
                             (lambda (ps) (setf parameters (revappend ps parameters)))))
                  (improved (nth-value 1 (solve-fundeps env wanted subs :on-parameters observe))))
             (values wanted improved parameters))))
    (loop :with fixed := (append captured protected)
          :for required := (apply-substitution subs preds)
          :do (multiple-value-bind (wanted improved parameters)
                  (funcall (or improve #'improve-globally) required subs (binding-needs-parameters-p required subs captured outward))
                (multiple-value-bind (step residual next)
                    (next-builder-default env fixed wanted improved (when accessor-links (funcall accessor-links improved))
                                          parameters givens pending trial-callers)
                  (unless step
                    ;; Final reduction also preserves diagnostic order when no builder expands.
                    (let ((*builder-class-cache* nil))
                      (return (values (reduce-context env (expand-defaulted-builder-preds env residual) nil)
                                      improved parameters pending))))
                  (setf subs (compose-substitution-lists step improved) pending next))))))

(defun default-subs (env tvars preds)
  (declare (type environment env)
           (type tyvar-list tvars)
           (type ty-predicate-list preds)
           (values substitution-list &optional))
  (loop :for ambig :in (ambiguities env tvars preds)
        :for candidates := (candidates env ambig)
        :when candidates
          :collect (make-substitution :from (ambiguity-var ambig) :to (first candidates))))

;;;
;;; When typechecking bindings with fundeps, there can be unambiguous
;;; type variables in predicates that do not appear in the bindings
;;; body.
;;;
;;; For a class defined like C:
;;;
;;;     class C :a :b :c (:a :b -> :c)
;;;       m :: :a -> :b
;;;
;;; The following is a valid definition:
;;;
;;;     f x = m x
;;;
;;; However if f had a type declaration like:
;;;
;;;     f :: C :a :b :c => :a -> :b
;;;
;;; Then its inferred predicates would need to be checked against its
;;; declared predicates. Because the class variable :c is not used
;;; anywhere, the declaration of f's type and the invocation of "m"
;;; would chose different type variables for :c. This would then error
;;; because "C :a :b :c" does not `entail' "C :a :b :d".
;;;
;;; The function `fundep-entail' takes a list of declared predicates,
;;; a list of inferred predicates, and a list of known type variables.
;;; It then finds inferred predicates that would match declared
;;; predicates if not for differing unknown types at identical
;;; indices.
;;;
;;; The other requirement is that unknown types must be within the
;;; "transitive `closure'" of the known types.

(defun fundep-entail (env expr-preds preds known-tyvars)
  "Produce a list of type substitutions that reduce the generality of
PREDS with respect to EXPR-PREDS based on functional dependencies.

For example, consider the following,

```
(define-class (C :a :b (:a -> :b)))
(define-class (C :a :b => D :a :b)
  (m :a))

(declare f (D :a :b => (Void -> :a)))
(define (f) m)
```

For the example above, EXPR-PREDS includes only D #T1 #T2 and PREDS
includes only D #T1 #T3, and KNOWN-TYVARS includes only #T1. In the
absence of functional dependencies, the second type variable in the
predicate for class D is ambiguous, i.e., it cannot be determined.
But, functional dependencies allow us to determine that #T2 and #T3
must in fact be the same type, so FUNDEP-ENTAIL will return the
substitution #T3 +-> #T2. Note that in the absence of functional
dependencies, the class definition for D itself would not have passed
through the typechecker, because the method M does not contain all of
the type variables of the class D.
"
  (unless (and expr-preds preds) (return-from fundep-entail nil))
  (flet ((expand (context)
           (alexandria:mappend (alexandria:curry #'superclass-closure env) context)))
    (loop :with visible := (type-variables (append expr-preds preds))
          :with expr-preds := (expand expr-preds)
          :with private := (set-difference (type-variables expr-preds) visible :test #'ty=)
          :with preds      := (expand preds)
          :with subs       := nil
          :for pred :in preds
          :for applied-pred := (apply-substitution subs pred)
          :for applied-expr-preds := (apply-substitution subs expr-preds)
          :for new-subs :=
            (if (entail env applied-expr-preds applied-pred)
                '()
                ;; A hidden output can prove a use in its dictionary's scope;
                ;; it is not a public name to export from this comparison.
                (remove-if (lambda (s)
                             (and private (intersection private (type-variables (substitution-to s)) :test #'ty=)))
                           (fundep-entail% env applied-expr-preds applied-pred known-tyvars)))
          :do (setf subs (compose-substitution-lists new-subs subs))
          :finally (return subs))))

(defun fundep-entail% (env expr-preds pred known-tyvars)
  "A helper function for FUNDEP-ENTAIL to be applied iteratively, binding
PRED to each element in a list of predicates. Note that we do not
consider superclass functional dependencies here. That is because the
predicates were expanded into their superclasses prior to the
applications of this function such that any relevant superclass
functional dependencies will be considered directly when the
respective superclass predicate is passed to this function."
  (let* ((class-name (ty-predicate-class pred))
         (class (lookup-class env class-name))
         (class-vars (ty-class-class-variables class))
         (fundeps (ty-class-fundeps class))
         (pred-tys (ty-predicate-types pred)))

    ;; If there are no fundeps, then there is no entailment to be had.
    (when (endp fundeps)
      (return-from fundep-entail% nil))

    (flet ((known-indices (pred)
             ;; This function collects the type indices that are considered
             ;; "known" given KNOWN-TYVARS.
             (loop :for ty :in (ty-predicate-types pred)
                   :for tyvars := (type-variables ty)
                   :for i :from 0
                   :when (consp (intersection tyvars known-tyvars :test #'ty=))
                     :collect i)))

      (let* ((known-indices (known-indices pred))
             (known-class-vars (util:project-indices known-indices class-vars))

             ;; We expand the list of known variables by computing the
             ;; closure of the known class variables over the class's
             ;; functional dependencies. See the docstring for CLOSURE
             ;; for more details.
             (closure (closure known-class-vars fundeps))

             ;; We collect the newly-determined vars and determine
             ;; their indices.
             (determined-class-vars
               (set-difference closure known-class-vars :test #'eq))
             (determined-indices
               (mapcar
                #'(lambda (determined-class-var)
                    (position determined-class-var class-vars :test #'eq))
                determined-class-vars)))

        ;; If there are no determined vars, then there is no
        ;; entailment to be had.
        (when (endp determined-class-vars)
          (return-from fundep-entail% nil))

        (flet ((known (tys)
                 (util:project-indices known-indices tys))
               (determined (tys)
                 (util:project-indices determined-indices tys)))
          (let* ((expr-pred
                   (find-if
                    #'(lambda (expr-pred)
                        ;; We find the expression predicate that is
                        ;; associated with PRED based on KNOWN-TYVARS.
                        (and (eq class-name (ty-predicate-class expr-pred))
                             (subsetp known-indices (known-indices expr-pred))
                             (every #'ty=
                                    (known pred-tys)
                                    (known (ty-predicate-types expr-pred)))))
                    expr-preds)))
            ;; Without an associated expression predicate, there is
            ;; nothing to unify the determined types with. PRED is then
            ;; satisfied by an instance, possibly once its types are
            ;; defaulted, or reported as missing from the declaration.
            (when (null expr-pred)
              (return-from fundep-entail% nil))
            ;; One substitution must match every determined output, including
            ;; repeated variables within an output or shared between outputs.
            (handler-case (match-list (determined (ty-predicate-types expr-pred)) (determined pred-tys))
              (coalton-internal-type-error () nil))))))))
