(defpackage #:coalton-impl/typechecker/unify
  (:use
   #:cl
   #:coalton-impl/typechecker/base
   #:coalton-impl/typechecker/type-errors
   #:coalton-impl/typechecker/types
   #:coalton-impl/typechecker/substitutions
   #:coalton-impl/typechecker/predicate)
  (:export
   #:unify                              ; FUNCTION
   #:unify-given                        ; FUNCTION
   #:unify-pattern-result               ; FUNCTION
   #:try-unify                          ; FUNCTION
   #:match                              ; FUNCTION
   #:predicate-mgu                      ; FUNCTION
   #:predicate-match                    ; FUNCTION
   #:predicate-match-impossible-p       ; PREDICATE
   #:match-impossible-p                 ; PREDICATE
   #:match-list                         ; FUNCTION
   #:match-list-p                       ; PREDICATE
   #:unify-list                         ; FUNCTION
   #:unify-scoped-outputs               ; FUNCTION
   ))

(in-package #:coalton-impl/typechecker/unify)

;;;
;;; Type unification
;;;

(defun unify (substs type1 type2)
  "Unify TYPE1 and TYPE2 under given substitutions, returning an updated substitution list"
  (let ((new-substs (mgu (apply-substitution substs type1)
                         (apply-substitution substs type2))))
    (compose-substitution-lists new-substs substs)))

(defun unify-given (subs result input refinable)
  "Accumulate a proven equality, allowing only REFINABLE skolems to change."
  (let* ((input (apply-substitution subs input))
         (result (apply-substitution subs result))
         (vars (loop :for var :in (type-variables (list input result))
                     :when (and (tyvar-rigid-p var)
                                (or (eq refinable ':all) (member var refinable :test #'ty=)))
                       :collect var)))
    (unless vars
      (return-from unify-given (unify subs result input)))
    (let* ((open (loop :for var :in vars
                       :collect (make-substitution :from var :to (fresh-type-renamer var))))
           (given (unify nil (apply-substitution open result) (apply-substitution open input)))
           (close nil))
      ;; Close the *surviving representative* of each still-abstract skolem.
      ;; Unification may have oriented an opened variable toward a fresh
      ;; constructor variable. Merely inverting OPEN leaves that type flexible.
      (dolist (sub open)
        (let ((rep (apply-substitution given (substitution-to sub))))
          (when (and (tyvar-p rep) (not (tyvar-rigid-p rep))
                     (not (find rep close :key #'substitution-from :test #'ty=)))
            (push (make-substitution :from rep :to (substitution-from sub)) close))))
      (compose-substitution-lists
       (loop :for sub :in (compose-substitution-lists (compose-substitution-lists close given) open)
             :for var := (substitution-from sub)
             :unless (or (find var open :key #'substitution-to :test #'ty=)
                         (ty= var (substitution-to sub)))
               :collect sub)
       subs))))

(defun unify-pattern-result (subs result input refinable)
  "A pattern may provide evidence about the indices of a known datatype,
never about its head. Ordinary unification still checks that head."
  (unless refinable
    (return-from unify-pattern-result (unify subs result input)))
  (let ((input (apply-substitution subs input))
        (result (apply-substitution subs result)))
    (compose-substitution-lists
     (if (and (tapp-p input)
              (ty= (first (flatten-type input)) (first (flatten-type result))))
         (unify-given nil result input refinable)
         (unify nil result input))
     subs)))

(defun try-unify (subs type1 type2 &optional refinable)
  "Try to unify TYPE1 and TYPE2 under SUBS.

Returns two values:
  1. The resulting substitutions, or the original substitutions on failure
  2. Whether unification succeeded."
  (declare (type substitution-list subs)
           (type ty type1 type2)
           (values substitution-list boolean))
  (handler-case
      (values (unify-pattern-result subs type1 type2 refinable) t)
    (coalton-internal-type-error ()
      (values subs nil))))

(defun function-keyword-entry (entries keyword)
  (declare (type keyword keyword)
           (values (or null keyword-ty-entry) &optional))
  (find keyword entries :key #'keyword-ty-entry-keyword :test #'eq))

(defun unary-function-type-as-arrow-type (type)
  "Return TYPE as a fully applied `Arrow` type when that encoding exists."
  (declare (type function-ty type)
           (values (or null tapp) &optional))
  (let ((input-type (first (function-ty-positional-input-types type)))
        (output-type (output-types-result-type (function-ty-output-types type))))
    (when (and (= 1 (length (function-ty-positional-input-types type)))
               (= 1 (length (function-ty-output-types type)))
               (null (function-ty-keyword-input-types type))
               (not (function-ty-keyword-open-p type))
               (not (typep input-type 'forall-ty))
               (not (typep output-type 'forall-ty)))
      (make-tapp
       :from (make-tapp
              :from *arrow-type*
              :to input-type)
       :to output-type))))

(defun ensure-compatible-function-types (type1 type2 condition)
  "Verify that two function types have compatible structure for unification.

Checks that positional arity, keyword count, output arity, and keyword-open-p
all match exactly.  Also checks that every keyword in type1 exists in type2.
Because the keyword counts are equal, this subset check implies set equality:
same count + type1 ⊆ type2 ⟹ type1 = type2 (as keyword sets).

One result-capable output variable may stand for an entire result pack,
including zero outputs (Void). Ordinary value variables cannot do so."
  (flet ((fail ()
           (error condition :type1 type1 :type2 type2)))
    (unless (= (length (function-ty-positional-input-types type1))
               (length (function-ty-positional-input-types type2)))
      (fail))
    (unless (= (length (function-ty-keyword-input-types type1))
               (length (function-ty-keyword-input-types type2)))
      (fail))
    (unless (or (= (length (function-ty-output-types type1))
                   (length (function-ty-output-types type2)))
                (some (lambda (outputs)
                        (and (= 1 (length outputs))
                             (tyvar-p (first outputs))
                             (tyvar-allow-result-p (first outputs))))
                      (list (function-ty-output-types type1)
                            (function-ty-output-types type2))))
      (fail))
    (unless (eq (function-ty-keyword-open-p type1)
                (function-ty-keyword-open-p type2))
      (fail))
    (dolist (entry (function-ty-keyword-input-types type1))
      (unless (function-keyword-entry (function-ty-keyword-input-types type2)
                                      (keyword-ty-entry-keyword entry))
        (fail)))))

(defun mgu-keyword-function-types (type1 type2)
  (let ((subs (unify-list nil
                          (function-ty-positional-input-types type1)
                          (function-ty-positional-input-types type2))))
    (dolist (entry1 (function-ty-keyword-input-types type1))
      (let ((entry2 (function-keyword-entry (function-ty-keyword-input-types type2)
                                            (keyword-ty-entry-keyword entry1))))
        (setf subs (unify subs (keyword-ty-entry-type entry1) (keyword-ty-entry-type entry2)))))
    (setf subs
          (unify subs
                 (output-types-result-type (function-ty-output-types type1))
                 (output-types-result-type (function-ty-output-types type2))))
    (if (and (function-ty-origin type1)
             (function-ty-origin type2))
        (unify subs (function-ty-origin type1) (function-ty-origin type2))
        subs)))

(defun match-keyword-function-types (type1 type2)
  ;; Match components independently and require their source bindings to agree.
  ;; Applying one component's solution to the next would make target variables
  ;; available for binding, turning one-way matching into unification.
  (reduce #'merge-substitution-lists
          (append
           (list (match-list (function-ty-positional-input-types type2)
                             (function-ty-positional-input-types type1)))
           (loop :for entry1 :in (function-ty-keyword-input-types type1)
                 :for entry2 := (function-keyword-entry (function-ty-keyword-input-types type2)
                                                        (keyword-ty-entry-keyword entry1))
                 :collect (match (keyword-ty-entry-type entry1) (keyword-ty-entry-type entry2)))
           (list (match (output-types-result-type (function-ty-output-types type1))
                        (output-types-result-type (function-ty-output-types type2)))))
          :initial-value nil))

(defun ensure-compatible-result-types (type1 type2 condition)
  (unless (= (length (result-ty-output-types type1))
             (length (result-ty-output-types type2)))
    (error condition :type1 type1 :type2 type2)))

(defun validate-forall-bijection-and-filter-subs (subs flex-vars skolems type1 type2)
  "Verify that FLEX-VARS map bijectively onto SKOLEMS under SUBS and no skolem escapes."
  (declare (type substitution-list subs)
           (type tyvar-list flex-vars skolems)
           (type ty type1 type2)
           (values substitution-list &optional))
  (let ((seen-skolems nil))
    (dolist (fv flex-vars)
      (let ((mapped (apply-substitution subs fv)))
        (unless (and (tyvar-p mapped)
                     (find mapped skolems :test #'ty=)
                     (not (find mapped seen-skolems :test #'ty=))
                     (equalp (kind-of fv) (kind-of mapped))
                     (eq (tyvar-allow-result-p fv) (tyvar-allow-result-p mapped)))
          (error 'unification-error :type1 type1 :type2 type2))
        (push mapped seen-skolems)))
    (let ((filtered
            (remove-if (lambda (s)
                         (find (substitution-from s) flex-vars :test #'ty=))
                       subs)))
      (dolist (s filtered)
        (when (intersection (type-variables (substitution-to s)) skolems :test #'ty=)
          (error 'unification-error :type1 type1 :type2 type2)))
      filtered)))

(defun mgu-forall-types (type1 type2)
  (declare (type forall-ty type1 type2)
           (values substitution-list &optional))
  (when (ty= type1 type2)
    (return-from mgu-forall-types nil))
  (unless (and (= (length (forall-ty-binders type1))
                  (length (forall-ty-binders type2)))
               (= (length (forall-ty-predicates type1))
                  (length (forall-ty-predicates type2))))
    (error 'unification-error :type1 type1 :type2 type2))
  (multiple-value-bind (qual1 skolems)
      (instantiate-forall-ty type1 :rigid-p t)
    (multiple-value-bind (qual2 flex-vars)
        (instantiate-forall-ty type2 :rigid-p nil)
      (let ((subs nil))
        (loop :for p1 :in (qualified-ty-predicates qual1)
              :for p2 :in (qualified-ty-predicates qual2)
              :do (unless (and (eq (ty-predicate-class p1) (ty-predicate-class p2))
                               (= (length (ty-predicate-types p1))
                                  (length (ty-predicate-types p2))))
                    (error 'unification-error :type1 type1 :type2 type2))
                  (setf subs (unify-list subs (ty-predicate-types p1) (ty-predicate-types p2))))
        (setf subs (unify subs (qualified-ty-type qual1) (qualified-ty-type qual2)))
        (validate-forall-bijection-and-filter-subs subs flex-vars skolems type1 type2)))))

(defun match-forall-types (type1 type2)
  (declare (type forall-ty type1 type2)
           (values substitution-list &optional))
  (when (ty= type1 type2)
    (return-from match-forall-types nil))
  (unless (and (= (length (forall-ty-binders type1))
                  (length (forall-ty-binders type2)))
               (= (length (forall-ty-predicates type1))
                  (length (forall-ty-predicates type2))))
    (error 'unification-error :type1 type1 :type2 type2))
  (multiple-value-bind (qual1 flex-vars)
      (instantiate-forall-ty type1 :rigid-p nil)
    (multiple-value-bind (qual2 skolems)
        (instantiate-forall-ty type2 :rigid-p t)
      (let ((subs nil))
        (loop :for p1 :in (qualified-ty-predicates qual1)
              :for p2 :in (qualified-ty-predicates qual2)
              :do (unless (and (eq (ty-predicate-class p1) (ty-predicate-class p2))
                               (= (length (ty-predicate-types p1))
                                  (length (ty-predicate-types p2))))
                    (error 'unification-error :type1 type1 :type2 type2))
                  (setf subs (merge-substitution-lists
                              subs
                              (match-list (ty-predicate-types p2) (ty-predicate-types p1)))))
        (setf subs (merge-substitution-lists
                    subs
                    (match (qualified-ty-type qual1) (qualified-ty-type qual2))))
        (validate-forall-bijection-and-filter-subs subs flex-vars skolems type1 type2)))))

(defun match-result-types (type1 type2)
  (match-list (result-ty-output-types type2) (result-ty-output-types type1)))

(defgeneric mgu (type1 type2)
  (:documentation "Returns a SUBSTITUTION-LIST of the most general substitutions required to unify TYPE1 and TYPE2.")
  (:method ((type1 tapp) (type2 tapp))
    (let* ((s1 (mgu (tapp-from type1)
                    (tapp-from type2)))
           (s2 (mgu (apply-substitution s1 (tapp-to type1))
                    (apply-substitution s1 (tapp-to type2)))))
      (compose-substitution-lists s2 s1)))
  (:method ((type1 tapp) (type2 function-ty))
    (let ((arrow-type2 (unary-function-type-as-arrow-type type2)))
      (if arrow-type2
          (mgu type1 arrow-type2)
          (error 'unification-error :type1 type1 :type2 type2))))
  (:method ((type1 function-ty) (type2 tapp))
    (let ((arrow-type1 (unary-function-type-as-arrow-type type1)))
      (if arrow-type1
          (mgu arrow-type1 type2)
          (error 'unification-error :type1 type1 :type2 type2))))
  (:method ((type1 function-ty) (type2 function-ty))
    (ensure-compatible-function-types type1 type2 'unification-error)
    (mgu-keyword-function-types type1 type2))
  (:method ((type1 forall-ty) (type2 forall-ty))
    (mgu-forall-types type1 type2))
  (:method ((type1 result-ty) (type2 result-ty))
    (ensure-compatible-result-types type1 type2 'unification-error)
    (unify-list nil (result-ty-output-types type1) (result-ty-output-types type2)))
  (:method ((type1 tyvar) (type2 ty))
    (bind-variable type1 type2))
  (:method ((type1 ty) (type2 tyvar))
    (bind-variable type2 type1))
  (:method ((type1 tycon) (type2 tycon))
    (if (ty= type1 type2)
        nil
        (error 'unification-error :type1 type1 :type2 type2)))
  (:method ((type1 ty) (type2 ty))
    (error 'unification-error :type1 type1 :type2 type2)))

(defvar *defer-rigid-equation* nil
  "During scoped FD comparison only, accept a protected leaf provisionally without binding it.")

(defvar *project-output-binding* nil
  "Project a flexible variable's binding before it can carry a protected input into another equation.")

(defun unify-scoped-outputs (subs left right protected &key independent)
  "Unify independent components normally. The second value requests a joint consistency check."
  (let ((blocked nil))
    (let ((*defer-rigid-equation*
            (lambda (var other)
              (when (or (member var protected :test #'ty=)
                        (and (tyvar-p other) (member other protected :test #'ty=)))
                (setf blocked t))))
          (*project-output-binding*
            (when independent
              (lambda (ty)
                (let ((shared (intersection (type-variables ty) protected :test #'ty=)))
                  (cond
                    ((null shared) ty)
                    (t (setf blocked t)
                       ;; The constructor and repeated positions are known, but
                       ;; a later application may not assign a caller variable.
                       (unless (tyvar-p ty)
                         (apply-substitution (loop :for v :in shared
                                                   :collect (make-substitution :from v :to (fresh-type-renamer v)))
                                             ty)))))))))
      (values (unify-list subs left right) blocked))))

(defun output-binding (var ty)
  (let ((ty (if *project-output-binding* (funcall *project-output-binding* ty) ty)))
    (when ty (list (make-substitution :from var :to ty)))))

(defun rigid-binding-conflict (var other)
  (unless (and *defer-rigid-equation* (funcall *defer-rigid-equation* var other))
    (error 'unification-error :type1 var :type2 other)))

(defun bind-variable (tyvar type)
  (cond
    ((and (tyvar-p type)
          (ty= type tyvar))
     nil)
    ((tyvar-rigid-p tyvar)
     (if (and (tyvar-p type) (not (tyvar-rigid-p type)))
         (bind-variable type tyvar)
         (rigid-binding-conflict tyvar type)))
    ((typep type 'forall-ty)
     (error 'unification-error :type1 tyvar :type2 type))
    ((and (typep type 'result-ty)
          (not (tyvar-allow-result-p tyvar)))
     (error 'unification-error :type1 tyvar :type2 type))
    ((tyvar-p type)
     (when (not (equalp (kind-of tyvar)
                        (kind-of type)))
       (error 'kind-mismatch-error
              :type tyvar
              :kind (kind-of type)))
     (when (and (tyvar-rigid-p type)
                (tyvar-allow-result-p type)
                (not (tyvar-allow-result-p tyvar)))
       (return-from bind-variable (rigid-binding-conflict tyvar type)))
     ;; Preserve the stricter representative when only one side may
     ;; unify with result packs, so ordinary value variables never
     ;; widen into result-pack variables through indirection.
     ;; Rigid variables must always remain the target, never the source.
     (cond
       ((tyvar-rigid-p type)
        (output-binding tyvar type))
       ((and (not (tyvar-allow-result-p tyvar))
             (tyvar-allow-result-p type))
        (list (make-substitution :from type :to tyvar)))
       ((and (tyvar-allow-result-p tyvar)
             (not (tyvar-allow-result-p type)))
        (list (make-substitution :from tyvar :to type)))
       (t
        (list (make-substitution :from tyvar :to type)))))
    ((find tyvar (type-variables type) :test #'ty=)
     (error 'infinite-type-unification-error :type type))
    ((not (equalp (kind-of tyvar)
                  (kind-of type)))
     (error 'kind-mismatch-error
            :type tyvar
            :kind (kind-of type)))
    (t (output-binding tyvar type))))

(defgeneric match (type1 type2)
  (:documentation "Returns a SUBSTITUTION-LIST which unifies TYPE1 to TYPE2

apply s type1 == type2")
  (:method ((type1 tapp) (type2 tapp))
    (let ((s1 (match (tapp-from type1) (tapp-from type2)))
          (s2 (match (tapp-to type1) (tapp-to type2))))
      (merge-substitution-lists s1 s2)))
  (:method ((type1 tapp) (type2 function-ty))
    (let ((arrow-type2 (unary-function-type-as-arrow-type type2)))
      (if arrow-type2
          (match type1 arrow-type2)
          (error 'unification-error :type1 type1 :type2 type2))))
  (:method ((type1 function-ty) (type2 tapp))
    (let ((arrow-type1 (unary-function-type-as-arrow-type type1)))
      (if arrow-type1
          (match arrow-type1 type2)
          (error 'unification-error :type1 type1 :type2 type2))))
  (:method ((type1 function-ty) (type2 function-ty))
    (ensure-compatible-function-types type1 type2 'unification-error)
    (match-keyword-function-types type1 type2))
  (:method ((type1 forall-ty) (type2 forall-ty))
    (match-forall-types type1 type2))
  (:method ((type1 result-ty) (type2 result-ty))
    (ensure-compatible-result-types type1 type2 'unification-error)
    (match-result-types type1 type2))
  (:method ((type1 tyvar) (type2 ty))
    (cond
      ((tyvar-rigid-p type1)
       (if (ty= type1 type2)
           nil
           (error 'unification-error :type1 type1 :type2 type2)))
      ((typep type2 'forall-ty)
       (error 'unification-error :type1 type1 :type2 type2))
      ((not (equalp (kind-of type1) (kind-of type2)))
       (error 'type-kind-mismatch-error :type1 type1 :type2 type2))
      ((and (not (tyvar-allow-result-p type1))
            (typep type2 'result-ty))
       (error 'unification-error :type1 type1 :type2 type2))
      ((and (not (tyvar-allow-result-p type1))
            (tyvar-p type2)
            (tyvar-allow-result-p type2))
       (error 'unification-error :type1 type1 :type2 type2))
      (t
       (list (make-substitution :from type1 :to type2)))))
  (:method ((type1 tycon) (type2 tycon))
    (if (ty= type1 type2)
        nil
        (error 'unification-error :type1 type1 :type2 type2)))
  (:method ((type1 ty) (type2 ty))
    (error 'unification-error :type1 type1 :type2 type2)))


;;;
;;; Predicate unification
;;;

(defun predicate-mgu (pred1 pred2)
  "Returns a SUBSTITUTION-LIST of the most general substitutions required to unify PRED1 and PRED2."
  (declare (type ty-predicate pred1 pred2))
  (unless (eql (ty-predicate-class pred1)
               (ty-predicate-class pred2))
    (error 'predicate-unification-error :pred1 pred1 :pred2 pred2))
  (handler-case
      (let ((subs nil))
        (loop :for pred-type1 :in (ty-predicate-types pred1)
              :for pred-type2 :in (ty-predicate-types pred2)
              :do (setf subs (unify subs pred-type1 pred-type2)))
        subs)
    (coalton-internal-type-error ()
      (error 'predicate-unification-error :pred1 pred1 :pred2 pred2))))

(defun match-impossible-p (type1 type2)
  "Returns true only if (MATCH TYPE1 TYPE2) is certain to fail."
  (declare (type ty type1 type2))
  (cond
    ((or (not (typep type1 '(or tycon tapp)))
         (not (typep type2 '(or tyvar tycon tapp))))
     nil)
    ((and (tapp-p type1) (tapp-p type2))
     (or (match-impossible-p (tapp-from type1) (tapp-from type2))
         (match-impossible-p (tapp-to type1) (tapp-to type2))))
    ((and (tycon-p type1) (tycon-p type2))
     (not (ty= type1 type2)))
    (t
     t)))

(defun predicate-match-impossible-p (pred1 pred2)
  "Returns true only if (PREDICATE-MATCH PRED1 PRED2) is certain to fail."
  (declare (type ty-predicate pred1 pred2))
  (or (not (eq (ty-predicate-class pred1)
               (ty-predicate-class pred2)))
      (loop :for type1 :in (ty-predicate-types pred1)
            :for type2 :in (ty-predicate-types pred2)
            :thereis (match-impossible-p type1 type2))))

(defun predicate-match (pred1 pred2 &optional subs)
  "Returns a SUBSTITUTION-LIST of the most general substitutions required to unify PRED1 to PRED2."
  (declare (type ty-predicate pred1 pred2)
           (type substitution-list subs))
  (when (or (not (eq (ty-predicate-class pred1)
                     (ty-predicate-class pred2)))
            (and (null subs)
                 (predicate-match-impossible-p pred1 pred2)))
    (error 'predicate-unification-error :pred1 pred1 :pred2 pred2))
  (handler-case
      (compose-substitution-lists
       (match-list (apply-substitution subs (ty-predicate-types pred2))
                   (apply-substitution subs (ty-predicate-types pred1)))
       subs)
    (coalton-internal-type-error ()
      (error 'predicate-unification-error :pred1 pred1 :pred2 pred2))))

(defun match-list (list1 list2)
  "Returns true if all of the types in LIST2 match the types in LIST1 pairwise"
  (declare (type ty-list list1)
           (type ty-list list2))
  (reduce #'merge-substitution-lists
          (loop :for t1 :in list1
                :for t2 :in list2

                :collect (match t2 t1))
          :initial-value nil))

(defun match-list-p (list1 list2)
  (handler-case (progn (match-list list1 list2) t)
    (coalton-internal-type-error () nil)))

(defun unify-list (subs list1 list2)
  (declare (type substitution-list subs)
           (type ty-list list1)
           (type ty-list list2))
  (loop :for t1 :in list1
        :for t2 :in list2

        :do (setf subs (unify subs t1 t2)))

  subs)
