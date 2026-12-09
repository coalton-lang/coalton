(defpackage #:coalton-impl/typechecker/predicate-evidence
  (:use #:cl)
  (:local-nicknames
   (#:tc #:coalton-impl/typechecker/stage-1)
   (#:util #:coalton-impl/util))
  (:export
   #:make-reflection-scope              ; CONSTRUCTOR
   #:occurrence-guard                   ; GENERIC FUNCTION
   #:+hidden-obligation-max-depth+      ; CONSTANT
   #:predicate-and-evidence-variables   ; FUNCTION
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

(declaim (ftype (function (t (or null reflection-scope) t t t &optional t) boolean) can-discharge-hidden-pred-p))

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
                    (when watermark
                      (append (loop :for v :in ctx-vars
                                    :when (< (tc:tyvar-id v) watermark)
                                      :append (tc:type-variables (tc:apply-substitution subs v)))
                              (loop :for s :in subs
                                    :for from := (tc:substitution-from s)
                                    :when (< (tc:tyvar-id from) watermark)
                                      :append (tc:type-variables (tc:apply-substitution subs (tc:substitution-to s)))))))
            :test #'tc:ty=))
         (extended-p nil))
    (labels ((editable-var-p (v)
               (and (not (tc:tyvar-rigid-p v))
                    (member v ctx-vars :test #'tc:ty=)
                    (not (member v outer-vars :test #'tc:ty=))
                    (not (and reflection-watermark (< (tc:tyvar-id v) reflection-watermark)))
                    (or (null watermark) (>= (tc:tyvar-id v) watermark))))
             (orient-and-keep (raw unsealed-ev unsealed-eqs aliases current-blocked)
               (labels ((mentions-unsealed-p (ty)
                          (and unsealed-ev
                               (intersection unsealed-ev (tc:type-variables ty) :test #'tc:ty=)))
                        (mentions-hidden-p (ty)
                          (and hidden
                               (intersection hidden (tc:type-variables ty) :test #'tc:ty=)))
                        (unalias (ty)
                          (let ((ty (if unsealed-eqs (tc:apply-substitution unsealed-eqs ty) ty)))
                            (cond
                              ((not (mentions-unsealed-p ty)) ty)
                              ((cdr (assoc ty aliases :test #'tc:ty=)))
                              (t (tc:map-monotype-components #'unalias ty))))))
                 (loop :for s :in raw
                       :for from := (tc:substitution-from s)
                       :for to := (unalias (tc:substitution-to s))
                       :when (not (tc:ty= from to))
                         :if (and (editable-var-p from)
                                  (not (mentions-unsealed-p to))
                                  (not (and current-blocked
                                            (member from current-blocked :test #'tc:ty=)
                                            (mentions-hidden-p to))))
                           :collect (tc:make-substitution :from from :to to)
                         :else :if (and (typep to 'tc:tyvar)
                                        (editable-var-p to)
                                        (let ((from-unaliased (unalias from)))
                                          (and (not (mentions-unsealed-p from-unaliased))
                                               (not (and current-blocked
                                                         (member to current-blocked :test #'tc:ty=)
                                                         (mentions-hidden-p from-unaliased))))))
                           :collect (tc:make-substitution :from to :to (unalias from))))))
      (loop :for round :below tc:+fundep-max-depth+
            :for changed := nil
            :for current-blocked := (and blocked-hidden-vars
                                         (tc:union-tys blocked-hidden-vars
                                                       (tc:type-variables (tc:apply-substitution subs blocked-hidden-vars))))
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
                       (avail-for-solve expanded-givens)
                       (equations (tc:given-evidence-equations env applied-givens))
                       (unsealed-eqs
                         (when (and equations unsealed-ev)
                           (remove-if-not (lambda (s)
                                            (member (tc:substitution-from s) unsealed-ev :test #'tc:ty=))
                                          equations)))
                       (active (tc:apply-substitution subs ctx-preds))
                       (visible-vars
                         (set-difference (tc:union-tys (tc:type-variables active)
                                                       (tc:type-variables applied-givens))
                                         unsealed-ev
                                         :test #'tc:ty=))
                       (aliases
                         (when (and equations unsealed-ev)
                           (loop :for v :in visible-vars
                                 :for local-type := (tc:apply-substitution equations v)
                                 :when (intersection unsealed-ev (tc:type-variables local-type) :test #'tc:ty=)
                                   :collect (cons local-type v))))
                       (reflection-outer-vars (reflection-outer-variables scope subs))
                       (protected (remove-if #'editable-var-p
                                             (tc:type-variables (append active avail-for-solve arm-possible-fields))))
                       (freeze (loop :for v :in protected
                                     :unless (tc:tyvar-rigid-p v)
                                       :collect (tc:make-substitution
                                                 :from v
                                                 :to (tc:make-skolem :kind (tc:kind-of v)
                                                                     :source-name (tc:tyvar-source-name v)
                                                                     :allow-result-p (tc:tyvar-allow-result-p v)))))
                       (unfreeze (loop :for s :in freeze
                                       :collect (tc:make-substitution
                                                 :from (tc:substitution-to s)
                                                 :to (tc:substitution-from s))))
                       (active-vars (tc:type-variables active))
                       (private-given-vars
                         (set-difference given-vars (tc:type-variables applied-givens) :test #'tc:ty=))
                       (matchable
                         (when reflection-watermark
                           (loop :for s :in unfreeze
                                 :for v := (tc:substitution-to s)
                                 :when (and (>= (tc:tyvar-id v) reflection-watermark)
                                            (member v active-vars :test #'tc:ty=)
                                            (not (member v private-given-vars :test #'tc:ty=))
                                            (not (member v reflection-outer-vars :test #'tc:ty=))
                                            (not (and forbid-result-vars-p
                                                      (member v protected-result-vars :test #'tc:ty=))))
                                   :collect s)))
                       (frozen-active (tc:apply-substitution freeze active))
                       (frozen-avail (tc:apply-substitution freeze avail-for-solve))
                       (frozen-possible (when arm-possible-fields
                                          (tc:apply-substitution freeze (tc:apply-substitution subs arm-possible-fields))))
                       (frozen-eqs (when equations
                                     (tc:given-evidence-equations env applied-givens freeze)))
                       (supplier-eqs (if matchable
                                         (tc:compose-substitution-lists matchable frozen-eqs)
                                         frozen-eqs))
                       (untouchables (tc:apply-substitution freeze protected))
                       (raw-fd-subs
                         (when frozen-active
                           (handler-case
                               (nth-value 1 (tc:solve-fundeps env frozen-active nil
                                                              :available frozen-avail
                                                              :possible-fields frozen-possible
                                                              :given-equations frozen-eqs
                                                              :supplier-equations supplier-eqs
                                                              :untouchables untouchables))
                             (tc:coalton-internal-type-error ()
                               (loop :for p :in frozen-active
                                     :append (handler-case
                                                 (nth-value 1 (tc:solve-fundeps env (list p) nil
                                                                                :available frozen-avail
                                                                                :possible-fields frozen-possible
                                                                                :given-equations frozen-eqs
                                                                                :supplier-equations supplier-eqs
                                                                                :untouchables untouchables))
                                               (tc:coalton-internal-type-error () nil)))))))
                       (fd-subs
                         (loop :for s :in raw-fd-subs
                               :collect (tc:make-substitution
                                         :from (tc:substitution-from s)
                                         :to (tc:apply-substitution unfreeze (tc:substitution-to s)))))
                       (accepted
                         (remove-if (lambda (s)
                                      (tc:ty= (tc:apply-substitution subs (tc:substitution-from s))
                                              (tc:apply-substitution subs (tc:substitution-to s))))
                                    (orient-and-keep fd-subs unsealed-ev unsealed-eqs aliases current-blocked))))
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
         (all-given-preds (if equations
                              (append (cons pred expanded-givens)
                                      (tc:apply-substitution equations (cons pred expanded-givens)))
                              (cons pred expanded-givens)))
         (max-given-height (loop :for p :in all-given-preds
                                 :maximize (tc:predicate-height p height-cache))))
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
                  (let ((effective-p p))
                    (multiple-value-bind (ctx foundp inst)
                        (multiple-value-bind (ctx foundp inst) (tc:by-inst env p)
                          (if (or foundp (null equations))
                              (values ctx foundp inst)
                              (let ((rewritten (tc:apply-substitution equations p)))
                                (if (tc:type-predicate= p rewritten)
                                    (values nil nil nil)
                                    (progn
                                      (setf effective-p rewritten)
                                      (tc:by-inst env rewritten))))))
                      (and foundp
                           (not (tc:instance-recursion-blocked-p
                                 env inst effective-p stack fixed-vars max-given-height height-cache))
                           (multiple-value-bind (improved-ctx next-subs __)
                               (improve-instance-context-preds env scope givens ctx cur-subs :hidden all-hidden)
                             (declare (ignore __))
                             (let ((next-stack (acons inst effective-p stack)))
                               (every (lambda (cp) (prove cp next-stack next-subs))
                                      improved-ctx))))))))))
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
              (append given-evidence-vars
                      (when watermark
                        (append (loop :for v :in caller-vars
                                      :when (< (tc:tyvar-id v) watermark)
                                        :append (tc:type-variables (tc:apply-substitution subs v)))
                                (loop :for s :in subs
                                      :for from := (tc:substitution-from s)
                                      :when (< (tc:tyvar-id from) watermark)
                                        :append (tc:type-variables (tc:apply-substitution subs (tc:substitution-to s)))))))
              :test #'tc:ty=))
           (reflection-watermark (and scope (reflection-scope-watermark scope)))
           (reflection-outer-vars (reflection-outer-variables scope subs))
           (equations (tc:given-evidence-equations env applied-givens))
           (unsealed-evidence-vars
             (unless *in-can-discharge-hidden-pred-p*
               (set-difference given-evidence-vars hidden :test #'tc:ty=)))
           (unsealed-eqs
             (when (and equations unsealed-evidence-vars)
               (remove-if-not (lambda (s)
                                (member (tc:substitution-from s) unsealed-evidence-vars :test #'tc:ty=))
                              equations)))
           (visible-vars
             (set-difference caller-vars unsealed-evidence-vars :test #'tc:ty=))
           (unsealed-aliases
             (when (and equations unsealed-evidence-vars)
               (loop :for v :in visible-vars
                     :for local-type := (tc:apply-substitution equations v)
                     :when (intersection unsealed-evidence-vars (tc:type-variables local-type) :test #'tc:ty=)
                       :collect (cons local-type v))))
           (fixed-vars (tc:type-variables (append applied-preds expanded-givens)))
           (height-cache (make-hash-table :test #'eq))
           (all-given-preds (if equations
                                (append applied-preds expanded-givens
                                        (tc:apply-substitution equations (append applied-preds expanded-givens)))
                                (append applied-preds expanded-givens)))
           (max-given-height (loop :for p :in all-given-preds
                                   :maximize (tc:predicate-height p height-cache))))
      (labels ((equal-modulo-equations-p (left right)
                 (tc:ty= (tc:apply-substitution equations left)
                         (tc:apply-substitution equations right)))
               (mentions-hidden-p (obj)
                 (and hidden
                      (intersection hidden (tc:type-variables obj) :test #'tc:ty=)))
               (mentions-unsealed-p (obj)
                 (and unsealed-evidence-vars
                      (intersection unsealed-evidence-vars (tc:type-variables obj) :test #'tc:ty=)))
               (unalias-unsealed (ty)
                 (let ((ty (if unsealed-eqs (tc:apply-substitution unsealed-eqs ty) ty)))
                   (cond
                     ((not (mentions-unsealed-p ty)) ty)
                     ((cdr (assoc ty unsealed-aliases :test #'tc:ty=)))
                     (t (tc:map-monotype-components #'unalias-unsealed ty)))))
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
                           :for to := (unalias-unsealed (tc:substitution-to s))
                           :if (valid-binding-p from to)
                             :collect (tc:make-substitution :from from :to to)
                           :else :if (and (typep to 'tc:tyvar)
                                          (valid-binding-p to (unalias-unsealed from)))
                             :collect (tc:make-substitution :from to :to (unalias-unsealed from))))))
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
                                             (tc:union-tys p-vars cand-vars)))
                                (freeze (loop :for v :in non-editable
                                              :collect (tc:make-substitution
                                                        :from v
                                                        :to (tc:make-skolem :kind (tc:kind-of v)
                                                                            :source-name (tc:tyvar-source-name v)
                                                                            :allow-result-p (tc:tyvar-allow-result-p v)))))
                                (unfreeze (loop :for s :in freeze
                                                :collect (tc:make-substitution
                                                          :from (tc:substitution-to s)
                                                          :to (tc:substitution-from s))))
                                (matchable
                                  (when reflection-watermark
                                    (loop :for s :in unfreeze
                                          :for v := (tc:substitution-to s)
                                          :when (and (>= (tc:tyvar-id v) reflection-watermark)
                                                     (member v p-vars :test #'tc:ty=)
                                                     (not (member v given-evidence-vars :test #'tc:ty=))
                                                     (not (member v reflection-outer-vars :test #'tc:ty=))
                                                     (not (and forbid-result-vars-p
                                                               (member v protected-result-vars :test #'tc:ty=))))
                                            :collect s)))
                                (frozen-p (tc:apply-substitution freeze p))
                                (frozen-cands (tc:apply-substitution freeze candidate-givens))
                                (frozen-eqs (when equations
                                              (tc:given-evidence-equations env applied-givens freeze)))
                                (supplier-eqs (if matchable
                                                  (tc:compose-substitution-lists matchable frozen-eqs)
                                                  frozen-eqs)))
                           (and (or (not (eq supplier-eqs frozen-eqs))
                                    (some (complement #'tc:tyvar-rigid-p) (tc:type-variables frozen-p)))
                                (tc:possible-suppliers frozen-p frozen-cands supplier-eqs))))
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
                             (let ((rewritten-p (if equations (tc:apply-substitution equations p) p)))
                               (unless (or (tc:super-entail env applied-givens p)
                                           (and equations
                                                (tc:super-entail env
                                                                 (tc:apply-substitution equations applied-givens)
                                                                 rewritten-p))
                                           (has-possible-supplier-p p))
                                 (let ((effective-p p))
                                   (multiple-value-bind (ctx foundp inst) (tc:by-inst env p)
                                     (when (and (not foundp) equations (not (tc:type-predicate= rewritten-p p)))
                                       (multiple-value-setq (ctx foundp inst) (tc:by-inst env rewritten-p))
                                       (when foundp
                                         (setf effective-p rewritten-p)))
                                     (when (and foundp
                                                (not (tc:instance-recursion-blocked-p
                                                      env inst effective-p stack fixed-vars max-given-height height-cache)))
                                       (let ((next-stack (acons inst effective-p stack)))
                                         (dolist (cp ctx)
                                           (visit cp next-stack))))))))))))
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
                                   (freeze (loop :for v :in protected
                                                 :unless (tc:tyvar-rigid-p v)
                                                   :collect (tc:make-substitution
                                                             :from v
                                                             :to (tc:make-skolem :kind (tc:kind-of v)
                                                                                 :source-name (tc:tyvar-source-name v)
                                                                                 :allow-result-p (tc:tyvar-allow-result-p v)))))
                                   (unfreeze (loop :for s :in freeze
                                                   :collect (tc:make-substitution
                                                             :from (tc:substitution-to s)
                                                             :to (tc:substitution-from s))))
                                   (expanded-vars (tc:type-variables current-expanded))
                                   (matchable
                                     (when reflection-watermark
                                       (loop :for s :in unfreeze
                                             :for v := (tc:substitution-to s)
                                             :when (and (>= (tc:tyvar-id v) reflection-watermark)
                                                        (member v expanded-vars :test #'tc:ty=)
                                                        (not (member v given-evidence-vars :test #'tc:ty=))
                                                        (not (member v reflection-outer-vars :test #'tc:ty=))
                                                        (not (and forbid-result-vars-p
                                                                  (member v protected-result-vars :test #'tc:ty=))))
                                               :collect s)))
                                   (frozen-expanded (tc:apply-substitution freeze current-expanded))
                                   (frozen-avail (tc:apply-substitution freeze avail-for-solve))
                                   (frozen-possible (when arm-possible-fields
                                                      (tc:apply-substitution freeze (tc:apply-substitution local-subs arm-possible-fields))))
                                   (frozen-eqs (when equations
                                                 (tc:given-evidence-equations
                                                  env (tc:apply-substitution local-subs applied-givens) freeze)))
                                   (supplier-eqs (if matchable
                                                     (tc:compose-substitution-lists matchable frozen-eqs)
                                                     frozen-eqs))
                                   (untouchables (tc:apply-substitution freeze protected))
                                   (raw-global
                                     (when frozen-expanded
                                       (handler-case
                                           (nth-value 1 (tc:solve-fundeps env frozen-expanded nil
                                                                          :available frozen-avail
                                                                          :possible-fields frozen-possible
                                                                          :given-equations frozen-eqs
                                                                          :supplier-equations supplier-eqs
                                                                          :untouchables untouchables))
                                         (tc:coalton-internal-type-error ()
                                           (loop :for p :in frozen-expanded
                                                 :append (handler-case
                                                             (nth-value 1 (tc:solve-fundeps env (list p) nil
                                                                                            :available frozen-avail
                                                                                            :possible-fields frozen-possible
                                                                                            :given-equations frozen-eqs
                                                                                            :supplier-equations supplier-eqs
                                                                                            :untouchables untouchables))
                                                           (tc:coalton-internal-type-error ()
                                                             nil)))))))
                                   (global-subs
                                     (loop :for s :in raw-global
                                           :collect (tc:make-substitution
                                                     :from (tc:substitution-from s)
                                                     :to (tc:apply-substitution unfreeze (tc:substitution-to s)))))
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
                     (unsealed-evidence-vars
                       (unless *in-can-discharge-hidden-pred-p*
                         (set-difference given-evidence-vars hidden :test #'tc:ty=)))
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
