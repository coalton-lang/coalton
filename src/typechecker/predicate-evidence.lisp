(defpackage #:coalton-impl/typechecker/predicate-evidence
  (:use #:cl)
  (:local-nicknames
   (#:tc #:coalton-impl/typechecker/stage-1)
   (#:util #:coalton-impl/util))
  (:export
   #:make-reflection-scope              ; CONSTRUCTOR
   #:reflection-outer-variables         ; FUNCTION
   #:occurrence-guard                   ; GENERIC FUNCTION
   #:+hidden-obligation-max-depth+      ; CONSTANT
   #:predicate-and-evidence-variables   ; FUNCTION
   #:inverse-renamings                  ; FUNCTION
   #:blocked-variables                  ; FUNCTION
   #:improve-instance-context-preds     ; FUNCTION
   #:can-discharge-hidden-pred-p        ; FUNCTION
   #:improve-preds-from-givens          ; FUNCTION
   ))

(in-package #:coalton-impl/typechecker/predicate-evidence)

(defstruct (reflection-scope
            (:constructor make-reflection-scope (watermark pattern-scope declared))
            (:copier nil))
  "Caller state at a TYPE-OF boundary, independent of the current improvement watermark."
  (watermark     (util:required 'watermark) :type integer       :read-only t)
  (pattern-scope nil                        :type list          :read-only t)
  (declared      nil                        :type tc:tyvar-list :read-only t))

(defun reflection-outer-variables (scope subs)
  (when scope
    (tc:enclosing-variable-representatives subs (reflection-scope-watermark scope)
                                           (reflection-scope-pattern-scope scope)
                                           (reflection-scope-declared scope))))

(defgeneric occurrence-guard (context subs &optional refinements)
  (:documentation "Return NIL or (INPUTS . SUPPLIERS) for this occurrence under SUBS followed
by REFINEMENTS. INPUTS are protected variables. SUPPLIERS are saved dictionary
heads: they can block an instance improvement, but cannot discharge a predicate.")
  (:method ((context null) subs &optional refinements)
    (declare (ignore subs refinements))
    nil))

(defconstant +hidden-obligation-max-depth+ 64
  "Deepest chain of instance contexts searched when proving a predicate on an
existential type. A predicate needing a deeper proof is reported as unsolved.")

(defvar *in-can-discharge-hidden-pred-p* nil
  "True while checking whether a candidate hidden-output substitution discharges a predicate.")

(defun predicate-and-evidence-variables (predicates &optional subs)
  "Free variables of these dictionary heads and their stored fields; do not open new witnesses."
  (let ((types nil)
        (seen (when (some #'tc:ty-predicate-superclass-evidence predicates) (make-hash-table :test #'eq))))
    (labels ((visit (p)
               (when seen
                 (when (gethash p seen) (return-from visit))
                 (setf (gethash p seen) t))
               (dolist (ty (tc:ty-predicate-types p)) (push ty types))
               (mapc #'visit (tc:ty-predicate-superclass-evidence p))))
      (mapc #'visit predicates))
    (tc:type-variables (tc:apply-substitution subs (nreverse types)))))

(defun inverse-renamings (renamings)
  "Map the variables introduced by RENAMINGS back to the ones they replace."
  (loop :for s :in renamings
        :collect (tc:make-substitution :from (tc:substitution-to s) :to (tc:substitution-from s))))

(defun blocked-variables (blocked subs)
  "BLOCKED together with the variables of their current types."
  (and blocked (tc:union-tys blocked (tc:type-variables (tc:apply-substitution subs blocked)))))

(defun older-variables (vars subs watermark)
  "Variables of the current types of those VARS, and of the domain of SUBS, created before WATERMARK."
  (when watermark
    (append (loop :for v :in vars
                  :when (< (tc:tyvar-id v) watermark)
                    :append (tc:type-variables (tc:apply-substitution subs v)))
            (loop :for s :in subs
                  :for from := (tc:substitution-from s)
                  :when (< (tc:tyvar-id from) watermark)
                    :append (tc:type-variables (tc:apply-substitution subs (tc:substitution-to s)))))))

(defun unsealed-respeller (equations unsealed visible)
  "Return a function that respells a type through the EQUATIONS for the UNSEALED
evidence variables. A component that still mentions one of them becomes the
VISIBLE variable whose local type it is, when there is one."
  (let ((unsealed-eqs
          (when (and equations unsealed)
            (remove-if-not (lambda (s) (member (tc:substitution-from s) unsealed :test #'tc:ty=))
                           equations)))
        (aliases
          (when (and equations unsealed)
            (loop :for v :in (set-difference visible unsealed :test #'tc:ty=)
                  :for local-type := (tc:apply-substitution equations v)
                  :when (intersection unsealed (tc:type-variables local-type) :test #'tc:ty=)
                    :collect (cons local-type v)))))
    (labels ((unalias (ty)
               (let ((ty (if unsealed-eqs (tc:apply-substitution unsealed-eqs ty) ty)))
                 (cond
                   ((not (and unsealed (intersection unsealed (tc:type-variables ty) :test #'tc:ty=))) ty)
                   ((cdr (assoc ty aliases :test #'tc:ty=)))
                   (t (tc:map-monotype-components #'unalias ty))))))
      #'unalias)))

(defun frozen-view (env protected wanted-vars equation-givens reflection-watermark unmatchable)
  "Freeze PROTECTED for a trial improvement. Returns the renaming, the field equations
of EQUATION-GIVENS in the frozen view, the equations for matching possible suppliers,
and the inverse renaming. A supplier may still match a frozen variable of WANTED-VARS
created inside a reflected operand since REFLECTION-WATERMARK, unless it is UNMATCHABLE."
  (let* ((freeze (tc:freeze-variables protected))
         (unfreeze (inverse-renamings freeze))
         (matchable
           (when reflection-watermark
             (loop :for s :in unfreeze
                   :for v := (tc:substitution-to s)
                   :when (and (>= (tc:tyvar-id v) reflection-watermark)
                              (member v wanted-vars :test #'tc:ty=)
                              (not (member v unmatchable :test #'tc:ty=)))
                     :collect s)))
         (frozen-eqs (when equation-givens
                       (tc:given-evidence-equations env equation-givens freeze))))
    (values freeze
            frozen-eqs
            (if matchable (tc:compose-substitution-lists matchable frozen-eqs) frozen-eqs)
            unfreeze)))

(defun frozen-fundep-improvements (env wanted available possible-fields protected
                                   equation-givens reflection-watermark unmatchable)
  "Improve WANTED from AVAILABLE and POSSIBLE-FIELDS in the FROZEN-VIEW of PROTECTED, and
return the improvements in the original variables. Conflicting predicates are improved one by one."
  (multiple-value-bind (freeze frozen-eqs supplier-eqs unfreeze)
      (frozen-view env protected (tc:type-variables wanted) equation-givens reflection-watermark unmatchable)
    (let ((frozen-wanted (tc:apply-substitution freeze wanted))
          (frozen-available (tc:apply-substitution freeze available))
          (frozen-possible (when possible-fields (tc:apply-substitution freeze possible-fields)))
          (untouchables (tc:apply-substitution freeze protected)))
      (flet ((solve (preds)
               (nth-value 1 (tc:solve-fundeps env preds nil
                                              :available frozen-available
                                              :possible-fields frozen-possible
                                              :given-equations frozen-eqs
                                              :supplier-equations supplier-eqs
                                              :untouchables untouchables))))
        (loop :for s :in (when frozen-wanted
                           (handler-case (solve frozen-wanted)
                             (tc:coalton-internal-type-error ()
                               (loop :for p :in frozen-wanted
                                     :append (handler-case (solve (list p))
                                               (tc:coalton-internal-type-error () nil))))))
              :collect (tc:make-substitution :from (tc:substitution-from s)
                                             :to (tc:apply-substitution unfreeze (tc:substitution-to s))))))))

(defun improve-instance-context-preds (env scope givens ctx-preds subs
                                       &key watermark hidden protected-result-vars forbid-result-vars-p blocked-hidden-vars)
  "Solve non-rigid variables in CTX-PREDS from global instances and GIVENS to a fixed point."
  (when (null ctx-preds)
    (return-from improve-instance-context-preds (values nil subs nil)))
  (let* ((ctx-vars (predicate-and-evidence-variables (tc:apply-substitution subs ctx-preds)))
         (given-vars (predicate-and-evidence-variables (tc:apply-substitution subs givens)))
         (guard (occurrence-guard (tc:predicate-context (first ctx-preds)) subs))
         (arm-protected (car guard))
         (arm-possible-fields (cdr guard))
         (reflection-watermark (and scope (reflection-scope-watermark scope)))
         (reflection-outer-vars (reflection-outer-variables scope subs))
         (outer-vars
           (remove-duplicates
            (append given-vars
                    arm-protected
                    reflection-outer-vars
                    (when forbid-result-vars-p
                      protected-result-vars)
                    (older-variables ctx-vars subs watermark))
            :test #'tc:ty=))
         (extended-p nil))
    (labels ((editable-var-p (v)
               (and (not (tc:tyvar-rigid-p v))
                    (member v ctx-vars :test #'tc:ty=)
                    (not (member v outer-vars :test #'tc:ty=))
                    (not (and reflection-watermark (< (tc:tyvar-id v) reflection-watermark)))
                    (or (null watermark) (>= (tc:tyvar-id v) watermark))))
             (orient-and-keep (raw unsealed-ev unalias current-blocked)
               (labels ((mentions-unsealed-p (ty)
                          (and unsealed-ev
                               (intersection unsealed-ev (tc:type-variables ty) :test #'tc:ty=)))
                        (mentions-hidden-p (ty)
                          (and hidden
                               (intersection hidden (tc:type-variables ty) :test #'tc:ty=))))
                 (loop :for s :in raw
                       :for from := (tc:substitution-from s)
                       :for to := (funcall unalias (tc:substitution-to s))
                       :when (not (tc:ty= from to))
                         :if (and (editable-var-p from)
                                  (not (mentions-unsealed-p to))
                                  (not (and current-blocked
                                            (member from current-blocked :test #'tc:ty=)
                                            (mentions-hidden-p to))))
                           :collect (tc:make-substitution :from from :to to)
                         :else :if (and (typep to 'tc:tyvar)
                                        (editable-var-p to)
                                        (let ((from-unaliased (funcall unalias from)))
                                          (and (not (mentions-unsealed-p from-unaliased))
                                               (not (and current-blocked
                                                         (member to current-blocked :test #'tc:ty=)
                                                         (mentions-hidden-p from-unaliased))))))
                           :collect (tc:make-substitution :from to :to (funcall unalias from))))))
      (loop :for round :below tc:+fundep-max-depth+
            :for changed := nil
            :for current-blocked := (blocked-variables blocked-hidden-vars subs)
            :do (dolist (allow-hidden-output-p '(nil t))
                  (loop :for i :below tc:+fundep-max-depth+
                        :for new-subs := (improve-preds-from-givens
                                          env scope givens ctx-preds subs
                                          :watermark watermark
                                          :hidden hidden
                                          :allow-hidden-output-p allow-hidden-output-p
                                          :protected-result-vars protected-result-vars
                                          :forbid-result-vars-p forbid-result-vars-p
                                          :defer-discharge-check-p t
                                          :blocked-hidden-vars current-blocked)
                        :do (when (endp new-subs)
                              (return))
                            (setf subs (tc:compose-substitution-lists new-subs subs)
                                  ctx-preds (tc:apply-substitution new-subs ctx-preds)
                                  changed t
                                  extended-p t)
                        :finally (util:coalton-bug "Fundep chain failed to converge")))
                (let* ((applied-givens (tc:instantiate-context-superclasses env (tc:apply-substitution subs givens)))
                       (expanded-givens (tc:distinct-superclass-predicates env applied-givens #'tc:context-superclasses))
                       (unsealed-ev
                         (unless *in-can-discharge-hidden-pred-p*
                           (set-difference (predicate-and-evidence-variables applied-givens)
                                           (tc:union-tys (tc:type-variables applied-givens) hidden)
                                           :test #'tc:ty=)))
                       (equations (tc:given-evidence-equations env applied-givens))
                       (active (tc:apply-substitution subs ctx-preds))
                       (unalias (unsealed-respeller equations unsealed-ev
                                                    (tc:union-tys (tc:type-variables active)
                                                                  (tc:type-variables applied-givens))))
                       (protected (remove-if #'editable-var-p
                                             (tc:type-variables (append active expanded-givens arm-possible-fields))))
                       (fd-subs
                         (frozen-fundep-improvements
                          env active expanded-givens (tc:apply-substitution subs arm-possible-fields) protected
                          (when equations applied-givens) reflection-watermark
                          (append (set-difference given-vars (tc:type-variables applied-givens) :test #'tc:ty=)
                                  (reflection-outer-variables scope subs)
                                  (when forbid-result-vars-p protected-result-vars))))
                       (accepted
                         (remove-if (lambda (s)
                                      (tc:ty= (tc:apply-substitution subs (tc:substitution-from s))
                                              (tc:apply-substitution subs (tc:substitution-to s))))
                                    (orient-and-keep fd-subs unsealed-ev unalias current-blocked))))
                  (when accepted
                    (setf subs (tc:compose-substitution-lists accepted subs)
                          ctx-preds (tc:apply-substitution accepted ctx-preds)
                          changed t
                          extended-p t)))
                (unless changed
                  (return))
            :finally (util:coalton-bug "Fundep chain failed to converge"))
      (values ctx-preds subs extended-p))))

(defun can-discharge-hidden-pred-p (env scope givens hidden pred &optional subs)
  "Return T when every hidden obligation of PRED can be discharged from GIVENS and instances."
  (let* ((*in-can-discharge-hidden-pred-p* t)
         (expanded-givens (tc:distinct-superclass-predicates env givens #'tc:context-superclasses))
         (equations (tc:given-evidence-equations env givens))
         (given-evidence-vars
           (set-difference (predicate-and-evidence-variables givens)
                           (tc:type-variables givens)
                           :test #'tc:ty=))
         (all-hidden (tc:union-tys hidden given-evidence-vars))
         (fixed-vars (tc:type-variables (cons pred expanded-givens)))
         (height-cache (make-hash-table :test #'eq))
         (max-given-height (tc:max-predicate-height (cons pred expanded-givens) equations height-cache)))
    (labels ((mentions-hidden-p (p)
               (some (lambda (v) (member v all-hidden :test #'tc:ty=))
                     (tc:type-variables p)))
             (prove (p stack cur-subs)
               (cond
                 ((not (mentions-hidden-p p)) t)
                 ((tc:super-entail env givens p) t)
                 ((or (member p stack :key #'cdr :test #'tc:type-predicate=)
                      (<= +hidden-obligation-max-depth+ (length stack)))
                  nil)
                 (t
                  (multiple-value-bind (ctx foundp inst effective-p) (tc:by-inst-modulo-equations env p equations)
                    (and foundp
                         (not (tc:instance-recursion-blocked-p
                               env inst effective-p stack fixed-vars max-given-height height-cache))
                         (multiple-value-bind (improved-ctx next-subs __)
                             (improve-instance-context-preds env scope givens ctx cur-subs :hidden all-hidden)
                           (declare (ignore __))
                           (let ((next-stack (acons inst effective-p stack)))
                             (every (lambda (cp) (prove cp next-stack next-subs))
                                    improved-ctx)))))))))
      (prove pred nil subs))))

(defun improve-preds-from-givens (env scope givens preds subs
                                  &key watermark hidden allow-outer-p (allow-hidden-output-p t)
                                       (allow-sealed-evidence-p t) protected-result-vars forbid-result-vars-p
                                       defer-discharge-check-p blocked-hidden-vars)
  "Unify non-rigid functional-dependency outputs in PREDS and GIVENS when their determinants match."
  (when (or (null preds) (null givens))
    (return-from improve-preds-from-givens nil))
  (unless (tc:context-has-fundeps-p env givens)
    (return-from improve-preds-from-givens nil))
  (let* ((applied-givens (tc:instantiate-context-superclasses env (tc:apply-substitution subs givens)))
         (expanded-givens (tc:distinct-superclass-predicates env applied-givens #'tc:context-superclasses))
         (fundep-givens
           (remove-if-not (lambda (g)
                            (tc:ty-class-fundeps (tc:lookup-class env (tc:ty-predicate-class g))))
                          expanded-givens)))
    (when (null fundep-givens)
      (return-from improve-preds-from-givens nil))
    (let* ((applied-preds (tc:apply-substitution subs preds))
           (caller-vars (tc:type-variables (append applied-givens applied-preds)))
           (given-evidence-vars
             (set-difference (predicate-and-evidence-variables applied-givens)
                             caller-vars
                             :test #'tc:ty=))
           (outer-vars
             (remove-duplicates
              (append given-evidence-vars (older-variables caller-vars subs watermark))
              :test #'tc:ty=))
           (reflection-watermark (and scope (reflection-scope-watermark scope)))
           (reflection-outer-vars (reflection-outer-variables scope subs))
           (unmatchable (append given-evidence-vars reflection-outer-vars
                                (when forbid-result-vars-p protected-result-vars)))
           (equations (tc:given-evidence-equations env applied-givens))
           (unsealed-evidence-vars
             (unless *in-can-discharge-hidden-pred-p*
               (set-difference given-evidence-vars hidden :test #'tc:ty=)))
           (unalias-unsealed (unsealed-respeller equations unsealed-evidence-vars caller-vars))
           (fixed-vars (tc:type-variables (append applied-preds expanded-givens)))
           (height-cache (make-hash-table :test #'eq))
           (max-given-height
             (tc:max-predicate-height (append applied-preds expanded-givens) equations height-cache)))
      (labels ((equal-modulo-equations-p (left right)
                 (tc:ty= (tc:apply-substitution equations left)
                         (tc:apply-substitution equations right)))
               (mentions-hidden-p (obj)
                 (and hidden
                      (intersection hidden (tc:type-variables obj) :test #'tc:ty=)))
               (mentions-unsealed-p (obj)
                 (and unsealed-evidence-vars
                      (intersection unsealed-evidence-vars (tc:type-variables obj) :test #'tc:ty=)))
               (orient-and-keep-subs (raw allowed-vars allow-outer-for-pred-p &optional extra-outer-vars)
                 (let ((known-vars (union allowed-vars fixed-vars :test #'tc:ty=)))
                   (flet ((valid-binding-p (from to)
                            (let ((from-outer-p
                                    (or (member from outer-vars :test #'tc:ty=)
                                        (member from extra-outer-vars :test #'tc:ty=)
                                        (and watermark (< (tc:tyvar-id from) watermark))))
                                  (from-reflection-outer-p
                                    (and reflection-watermark
                                         (or (< (tc:tyvar-id from) reflection-watermark)
                                             (member from reflection-outer-vars :test #'tc:ty=))))
                                  (to-hidden-p (mentions-hidden-p to)))
                              (and (not (tc:tyvar-rigid-p from))
                                   (not from-reflection-outer-p)
                                   (not (equal-modulo-equations-p from to))
                                   (not (mentions-unsealed-p to))
                                   (subsetp (tc:type-variables to) known-vars :test #'tc:ty=)
                                   (not (member from (tc:type-variables to) :test #'tc:ty=))
                                   (or allow-hidden-output-p (not to-hidden-p))
                                   (not (and from-outer-p to-hidden-p))
                                   (if allow-outer-for-pred-p
                                       (and (not (member from given-evidence-vars :test #'tc:ty=))
                                            (not (member from extra-outer-vars :test #'tc:ty=))
                                            (or (member from caller-vars :test #'tc:ty=)
                                                (member from allowed-vars :test #'tc:ty=)))
                                       (and (not from-outer-p)
                                            (member from allowed-vars :test #'tc:ty=)))))))
                     (loop :for s :in raw
                           :for from := (tc:substitution-from s)
                           :for to := (funcall unalias-unsealed (tc:substitution-to s))
                           :if (valid-binding-p from to)
                             :collect (tc:make-substitution :from from :to to)
                           :else :if (and (typep to 'tc:tyvar)
                                          (valid-binding-p to (funcall unalias-unsealed from)))
                             :collect (tc:make-substitution :from to :to (funcall unalias-unsealed from))))))
               (unify-non-rigid (acc left right allowed-vars allow-outer-for-pred-p &optional extra-outer-vars)
                 (let* ((left (tc:apply-substitution acc left))
                        (right (tc:apply-substitution acc right))
                        (eq-left (if (and equations (typep left 'tc:tyvar))
                                     (tc:apply-substitution equations left)
                                     left))
                        (eq-right (if (and equations (typep right 'tc:tyvar))
                                      (tc:apply-substitution equations right)
                                      right)))
                   (cond
                     ((equal-modulo-equations-p left right)
                      acc)
                     ((and (typep eq-left 'tc:tapp) (typep eq-right 'tc:tapp))
                      (unify-non-rigid (unify-non-rigid acc (tc:tapp-from eq-left) (tc:tapp-from eq-right)
                                                        allowed-vars allow-outer-for-pred-p extra-outer-vars)
                                       (tc:tapp-to eq-left)
                                       (tc:tapp-to eq-right)
                                       allowed-vars allow-outer-for-pred-p extra-outer-vars))
                     ((and (typep eq-left 'tc:function-ty) (typep eq-right 'tc:function-ty)
                           (= (length (tc:function-ty-positional-input-types eq-left))
                              (length (tc:function-ty-positional-input-types eq-right)))
                           (= (length (tc:function-ty-keyword-input-types eq-left))
                              (length (tc:function-ty-keyword-input-types eq-right)))
                           (eq (tc:function-ty-keyword-open-p eq-left)
                               (tc:function-ty-keyword-open-p eq-right))
                           (every (lambda (kl kr)
                                    (eq (tc:keyword-ty-entry-keyword kl)
                                        (tc:keyword-ty-entry-keyword kr)))
                                  (tc:function-ty-keyword-input-types eq-left)
                                  (tc:function-ty-keyword-input-types eq-right)))
                      (loop :for l-in :in (tc:function-ty-positional-input-types eq-left)
                            :for r-in :in (tc:function-ty-positional-input-types eq-right)
                            :do (setf acc (unify-non-rigid acc l-in r-in allowed-vars allow-outer-for-pred-p extra-outer-vars)))
                      (loop :for l-kw :in (tc:function-ty-keyword-input-types eq-left)
                            :for r-kw :in (tc:function-ty-keyword-input-types eq-right)
                            :do (setf acc (unify-non-rigid acc
                                                           (tc:keyword-ty-entry-type l-kw)
                                                           (tc:keyword-ty-entry-type r-kw)
                                                           allowed-vars allow-outer-for-pred-p extra-outer-vars)))
                      (unify-non-rigid acc
                                       (tc:function-return-type eq-left)
                                       (tc:function-return-type eq-right)
                                       allowed-vars allow-outer-for-pred-p extra-outer-vars))
                     ((and (typep eq-left 'tc:result-ty) (typep eq-right 'tc:result-ty)
                           (= (length (tc:result-ty-output-types eq-left))
                              (length (tc:result-ty-output-types eq-right))))
                      (loop :for l-out :in (tc:result-ty-output-types eq-left)
                            :for r-out :in (tc:result-ty-output-types eq-right)
                            :do (setf acc (unify-non-rigid acc l-out r-out allowed-vars allow-outer-for-pred-p extra-outer-vars)))
                      acc)
                     (t
                      (let* ((raw (tc:unify nil left right))
                             (accepted (orient-and-keep-subs raw allowed-vars allow-outer-for-pred-p extra-outer-vars)))
                        (if accepted
                            (tc:compose-substitution-lists accepted acc)
                            acc)))))))
        (let ((new-subs nil))
          (dolist (orig-pred applied-preds new-subs)
            (let* ((current-orig (tc:apply-substitution new-subs orig-pred))
                   (guard (occurrence-guard (tc:predicate-context current-orig) subs new-subs))
                   (arm-protected (car guard))
                   (arm-possible-fields (cdr guard))
                   (candidate-givens (if arm-possible-fields (append expanded-givens arm-possible-fields) expanded-givens))
                   (orig-had-hidden-p (mentions-hidden-p current-orig))
                   (allow-outer-for-pred-p (and allow-outer-p orig-had-hidden-p))
                   (local-subs nil)
                   (visited nil)
                   (expanded nil)
                   (allowed-vars nil))
              (labels ((has-possible-supplier-p (p)
                         (let* ((p-vars (tc:type-variables p))
                                (cand-vars (tc:type-variables candidate-givens))
                                (non-editable
                                  (remove-if (lambda (v)
                                               (or (tc:tyvar-rigid-p v)
                                                   (and (member v p-vars :test #'tc:ty=)
                                                        (not (member v cand-vars :test #'tc:ty=))
                                                        (not (member v outer-vars :test #'tc:ty=))
                                                        (not (member v arm-protected :test #'tc:ty=))
                                                        (or (null watermark) (>= (tc:tyvar-id v) watermark)))))
                                             (tc:union-tys p-vars cand-vars))))
                           (multiple-value-bind (freeze frozen-eqs supplier-eqs)
                               (frozen-view env non-editable p-vars (when equations applied-givens)
                                            reflection-watermark unmatchable)
                             (let ((frozen-p (tc:apply-substitution freeze p)))
                               (and (or (not (eq supplier-eqs frozen-eqs))
                                        (some (complement #'tc:tyvar-rigid-p) (tc:type-variables frozen-p)))
                                    (tc:possible-suppliers frozen-p (tc:apply-substitution freeze candidate-givens)
                                                           supplier-eqs))))))
                       (visit (p stack)
                         (let ((p (first (tc:instantiate-context-superclasses env (list p)))))
                           (unless (member p visited :test #'tc:type-predicate=)
                             (push p visited)
                             (setf allowed-vars
                                   (append (set-difference (predicate-and-evidence-variables (list p))
                                                           (tc:union-tys given-evidence-vars arm-protected)
                                                           :test #'tc:ty=)
                                           allowed-vars))
                             (dolist (s (tc:distinct-superclass-predicates env (list p) #'tc:instantiate-superclasses))
                               (push (cons s stack) expanded))
                             (unless (or (tc:super-entail env applied-givens p)
                                         (and equations
                                              (tc:super-entail env
                                                               (tc:apply-substitution equations applied-givens)
                                                               (tc:apply-substitution equations p)))
                                         (has-possible-supplier-p p))
                               (multiple-value-bind (ctx foundp inst effective-p)
                                   (tc:by-inst-modulo-equations env p equations)
                                 (when (and foundp
                                            (not (tc:instance-recursion-blocked-p
                                                  env inst effective-p stack fixed-vars max-given-height height-cache)))
                                   (let ((next-stack (acons inst effective-p stack)))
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
                                      (setf changed t))))
                                (when fundeps
                                  (let ((class-givens
                                          (remove-if-not (lambda (g)
                                                           (eq class-name (tc:ty-predicate-class g)))
                                                         fundep-givens))
                                        (entailed-checked-p nil)
                                        (entailed-p nil))
                                    (when class-givens
                                      (let ((unsealed-ev (set-difference given-evidence-vars hidden :test #'tc:ty=))
                                            (sealed-ev (intersection given-evidence-vars hidden :test #'tc:ty=)))
                                        (dolist (fundep fundeps)
                                          (let ((ordered-givens
                                                  (flet ((given-tier (g)
                                                           (let ((out-vars
                                                                   (tc:type-variables
                                                                    (util:project-elements
                                                                     (tc:fundep-to fundep)
                                                                     class-vars
                                                                     (tc:apply-substitution local-subs (tc:ty-predicate-types g))))))
                                                             (cond
                                                               ((intersection out-vars unsealed-ev :test #'tc:ty=) 3)
                                                               ((intersection out-vars sealed-ev :test #'tc:ty=) 2)
                                                               ((and hidden (intersection out-vars hidden :test #'tc:ty=)) 1)
                                                               (t 0)))))
                                                    (stable-sort (copy-list class-givens) #'< :key #'given-tier))))
                                            (dolist (given ordered-givens)
                                              (let* ((pred-tys (tc:apply-substitution local-subs (tc:ty-predicate-types applied-pred)))
                                                     (given-tys (tc:apply-substitution local-subs (tc:ty-predicate-types given)))
                                                     (pred-to (util:project-elements (tc:fundep-to fundep) class-vars pred-tys))
                                                     (given-to (util:project-elements (tc:fundep-to fundep) class-vars given-tys))
                                                     (given-allowed-vars
                                                       (if (and forbid-result-vars-p
                                                                (not (mentions-hidden-p given)))
                                                           (set-difference allowed-vars protected-result-vars :test #'tc:ty=)
                                                           allowed-vars)))
                                                (when (and (every #'equal-modulo-equations-p
                                                                  (util:project-elements (tc:fundep-from fundep) class-vars pred-tys)
                                                                  (util:project-elements (tc:fundep-from fundep) class-vars given-tys))
                                                           (not (every #'equal-modulo-equations-p pred-to given-to)))
                                                  (unless entailed-checked-p
                                                    (setf entailed-p
                                                          (or (tc:super-entail env applied-givens applied-pred)
                                                              (and equations
                                                                   (tc:super-entail env
                                                                                    (tc:apply-substitution equations applied-givens)
                                                                                    (tc:apply-substitution equations applied-pred))))
                                                          entailed-checked-p t))
                                                  (unless entailed-p
                                                    (loop :for l :in pred-to
                                                          :for r :in given-to
                                                          :do (handler-case
                                                                  (let ((next (unify-non-rigid local-subs l r
                                                                                               given-allowed-vars
                                                                                               allow-outer-for-pred-p
                                                                                               arm-protected)))
                                                                    (unless (eq next local-subs)
                                                                      (setf local-subs next
                                                                            changed t)))
                                                                (tc:coalton-internal-type-error ()
                                                                  nil))))))))))))))))
                          (when (or (rest expanded) equations (plusp round))
                            (let* ((avail-for-solve (tc:apply-substitution local-subs expanded-givens))
                                   (current-expanded (tc:apply-substitution local-subs (mapcar #'car expanded)))
                                   (protected
                                     (remove-if
                                      (lambda (v)
                                        (and (not (tc:tyvar-rigid-p v))
                                             (not (and reflection-watermark
                                                       (or (< (tc:tyvar-id v) reflection-watermark)
                                                           (member v reflection-outer-vars :test #'tc:ty=))))
                                             (not (and forbid-result-vars-p
                                                       (member v protected-result-vars :test #'tc:ty=)))
                                             (let ((v-outer-p
                                                     (or (member v outer-vars :test #'tc:ty=)
                                                         (member v arm-protected :test #'tc:ty=)
                                                         (and watermark (< (tc:tyvar-id v) watermark)))))
                                               (if allow-outer-for-pred-p
                                                   (and (not (member v given-evidence-vars :test #'tc:ty=))
                                                        (not (member v arm-protected :test #'tc:ty=))
                                                        (or (member v caller-vars :test #'tc:ty=)
                                                            (member v allowed-vars :test #'tc:ty=)))
                                                   (and (not v-outer-p)
                                                        (member v allowed-vars :test #'tc:ty=))))))
                                      (tc:type-variables (append current-expanded avail-for-solve arm-possible-fields))))
                                   (global-subs
                                     (frozen-fundep-improvements
                                      env current-expanded avail-for-solve (tc:apply-substitution local-subs arm-possible-fields)
                                      protected (when equations (tc:apply-substitution local-subs applied-givens))
                                      reflection-watermark unmatchable))
                                   (accepted-global
                                     (remove-if (lambda (s)
                                                  (equal-modulo-equations-p
                                                   (tc:apply-substitution local-subs (tc:substitution-from s))
                                                   (tc:apply-substitution local-subs (tc:substitution-to s))))
                                                (orient-and-keep-subs global-subs allowed-vars allow-outer-for-pred-p arm-protected))))
                              (when accepted-global
                                (setf local-subs (tc:compose-substitution-lists accepted-global local-subs)
                                      changed t))))
                          (unless changed
                            (return))
                      :finally (util:coalton-bug "Fundep chain failed to converge")))
              (let* ((inst-only-vars (set-difference allowed-vars caller-vars :test #'tc:ty=))
                     (sealed-evidence-vars
                       (unless *in-can-discharge-hidden-pred-p*
                         (intersection given-evidence-vars hidden :test #'tc:ty=)))
                     (direct-hidden-vars
                       (set-difference hidden sealed-evidence-vars :test #'tc:ty=))
                     (filtered-local
                       (labels ((chase (ty)
                                  (let ((next (tc:apply-substitution local-subs ty)))
                                    (if (tc:ty= next ty)
                                        ty
                                        (chase next)))))
                         (loop :for v :in caller-vars
                               :for resolved := (chase v)
                               :for rhs-vars := (tc:type-variables resolved)
                               :when (and (not (tc:ty= v resolved))
                                          (not (and reflection-watermark
                                                    (or (< (tc:tyvar-id v) reflection-watermark)
                                                        (member v reflection-outer-vars :test #'tc:ty=))))
                                          (not (member v arm-protected :test #'tc:ty=))
                                          (not (intersection rhs-vars inst-only-vars :test #'tc:ty=))
                                          (not (intersection rhs-vars unsealed-evidence-vars :test #'tc:ty=))
                                          (not (and blocked-hidden-vars
                                                    (member v blocked-hidden-vars :test #'tc:ty=)
                                                    (intersection rhs-vars hidden :test #'tc:ty=)))
                                          (or orig-had-hidden-p
                                              (intersection rhs-vars direct-hidden-vars :test #'tc:ty=)
                                              (not (and forbid-result-vars-p
                                                        (member v protected-result-vars :test #'tc:ty=))))
                                          (or orig-had-hidden-p
                                              (not (intersection rhs-vars sealed-evidence-vars :test #'tc:ty=))
                                              (and allow-sealed-evidence-p
                                                   (not (member v protected-result-vars :test #'tc:ty=)))))
                                 :collect (tc:make-substitution :from v :to resolved)))))
                (when (and filtered-local
                           (or orig-had-hidden-p
                               defer-discharge-check-p
                               *in-can-discharge-hidden-pred-p*
                               (let ((updated-orig (tc:apply-substitution filtered-local current-orig)))
                                 (or (not (mentions-hidden-p updated-orig))
                                     (can-discharge-hidden-pred-p
                                      env scope applied-givens hidden updated-orig
                                      (tc:compose-substitution-lists filtered-local
                                                                     (tc:compose-substitution-lists new-subs subs)))))))
                  (setf new-subs (tc:compose-substitution-lists filtered-local new-subs)))))))))))
