(defpackage #:coalton-impl/analysis/analysis
  (:use
   #:cl
   #:coalton-impl/typechecker/base
   #:coalton-impl/analysis/pattern-exhaustiveness)
  (:import-from
   #:coalton-impl/analysis/unused-variables
   #:find-unused-variables)
  (:import-from
   #:coalton-impl/analysis/underapplied-values
   #:find-underapplied-values)
  (:import-from
   #:coalton-impl/analysis/discarded-results
   #:find-discarded-results)
  (:local-nicknames
   (#:preader #:coalton-impl/parser/reader)
   (#:source #:coalton-impl/source)
   (#:util #:coalton-impl/util)
   (#:type-string #:coalton-impl/typechecker/type-string)
   (#:tc #:coalton-impl/typechecker))
  (:export
   #:analyze-expression-patterns
   #:analyze-translation-unit))

(in-package #:coalton-impl/analysis/analysis)

(defun check-pattern-input (pattern input env &optional subs)
  ;; Inference may have specialized INPUT after checking this pattern.
  ;; Compare under the equations of this row only, never those of a sibling.
  ;; A variable tests nothing. Its binding may even generalize the input.
  (when (typep pattern '(or tc:pattern-var tc:pattern-wildcard))
    (return-from check-pattern-input subs))
  (let ((type (tc:qualified-ty-type (tc:pattern-type pattern))))
    (cond
      ((tc:ty= type input) subs)
      (t
       (multiple-value-bind (next possible) (tc:try-unify subs type input ':all)
         (unless possible
           (tc-error "Incompatible match pattern"
                     (source:note pattern "Pattern of type '~A' cannot match the scrutinee of type '~A'."
                                  (type-string:type-to-string type env)
                                  (type-string:type-to-string (tc:apply-substitution subs input) env))))
         next)))))

(defun check-binding-patterns (patterns inputs env)
  (let ((row (mapcar #'collapse-binding-patterns patterns)))
    (loop :with subs := nil
          :for pat :in row :for input :in inputs
          :do (setf subs (check-pattern-input pat input env subs)))
    (let ((missing (find-non-matching-value (list row) inputs env)))
      (unless (eq t missing)
        (tc-error "Non-exhaustive match"
                  (if (rest patterns)
                      (source:secondary-note (first patterns) "missing arguments ~w" (mapcar #'print-pattern missing))
                      (source:secondary-note (first patterns) "missing case ~w" (print-pattern (first missing)))))))))

(defun check-parameter-exhaustiveness (patterns function-type env)
  (when patterns
    (let ((inputs (tc:function-type-arguments (tc:qualified-ty-type function-type))))
      (check-binding-patterns patterns (subseq inputs 0 (length patterns)) env))))

(defun pattern-analysis-traversal (env)
  (flet ((analysis-match-traversal (node)
           (let ((scrutinee-type (tc:qualified-ty-type (tc:node-type
                                                        (tc:node-match-expr node))))
                 (patterns
                   ;; for exhaustiveness checking, we can collapse
                   ;; binding patterns, (@ VAR PAT) is part of an
                   ;; exhaustive match expression iff PAT is.
                   (loop :for branch :in (tc:node-match-branches node)
                         :for pat := (tc:node-match-branch-pattern branch)
                         :collect (collapse-binding-patterns pat))))
             (dolist (pattern patterns)
               (check-for-var-matching-constructor pattern env)
               (check-pattern-input pattern scrutinee-type env))

             (let ((exhaustive-or-missing
                     (find-non-matching-value (mapcar #'list patterns)
                                              (list scrutinee-type)
                                              env)))
               (unless (eq t exhaustive-or-missing)
                 (when (tc:node-match-binding-p node)
                   (tc-error "Non-exhaustive match"
                             (source:secondary-note (first patterns) "missing case ~w"
                                                    (print-pattern (first exhaustive-or-missing)))))
                 (let ((head-note (source:note node "non-exhaustive match"))
                       (tail-notes (if (first exhaustive-or-missing)
                                       (list (source:secondary-note
                                              node
                                              "missing case ~w"
                                              (print-pattern (first exhaustive-or-missing))))
                                       nil)))
                   (apply #'source:warn "non-exhaustive match" (list* head-note tail-notes))))
               (loop :for pattern :in patterns
                     :unless (useful-pattern-p patterns pattern env scrutinee-type) :do
                       (source:warn "Useless match case"
                                    (source:note pattern "useless match case")
                                    (source:note node "in this match"))))))

         (analysis-abstraction-traversal (node)
           (declare (type tc:node-abstraction node))
           (check-parameter-exhaustiveness (tc:node-abstraction-params node) (tc:node-type node) env))
         (analysis-bind-traversal (node)
           (declare (type tc:node-bind node))
           (check-binding-patterns (list (tc:node-bind-pattern node))
                                   (list (tc:qualified-ty-type (tc:node-type (tc:node-bind-expr node))))
                                   env)))

    (tc:make-traverse-block :include-reflected-operands-p t
                            :match #'analysis-match-traversal
                            :abstraction #'analysis-abstraction-traversal
                            :bind #'analysis-bind-traversal)))

(defun analyze-expression-patterns (node env)
  (tc:visit node (pattern-analysis-traversal env)))

(defun analyze-translation-unit (translation-unit env)
  "Perform analysis passes on TRANSLATION-UNIT, potentially producing errors or warnings."
  (declare (type tc:translation-unit translation-unit)
           (type tc:environment env))
  (let ((patterns (pattern-analysis-traversal env)))
    (loop :for define :in (tc:translation-unit-definitions translation-unit)
          :do (tc:visit (tc:toplevel-define-body define) patterns)
          :do (find-unused-variables define)
          :do (find-underapplied-values define)
          :do (find-discarded-results define)
          :do (check-parameter-exhaustiveness (tc:binding-parameters define) (tc:binding-type define) env))
    (loop :for instance :in (tc:translation-unit-instances translation-unit) :do
      (loop :for method :being :the :hash-value :of (tc:toplevel-define-instance-methods instance)
            :do (tc:visit (tc:instance-method-definition-body method) patterns)
            :do (find-underapplied-values method)
            :do (find-discarded-results method)
            :do (check-parameter-exhaustiveness (tc:binding-parameters method) (tc:binding-type method) env)))))

(defstruct (printed-wildcard-pattern
            (:constructor make-printed-wildcard-pattern ())))

(defmethod print-object ((obj printed-wildcard-pattern) stream)
  (write-char #\_ stream)
  obj)

(defstruct (printed-tuple-pattern
            (:constructor make-printed-tuple-pattern (elements)))
  (elements nil :type list :read-only t))

(defmethod print-object ((obj printed-tuple-pattern) stream)
  (write-string "#[" stream)
  (loop :for elem :in (printed-tuple-pattern-elements obj)
        :for firstp := t :then nil
        :do (unless firstp
              (write-char #\Space stream))
            (write elem :stream stream))
  (write-char #\] stream)
  obj)

(defgeneric print-pattern (pat)
  (:method ((pat tc:pattern-constructor))
    (let ((name (tc:pattern-constructor-name pat))
          (subpats (tc:pattern-constructor-patterns pat)))
      (if (eql (preader:tuple-symbol-arity name) (length subpats))
          (make-printed-tuple-pattern (mapcar #'print-pattern subpats))
          (cons name (mapcar #'print-pattern subpats)))))

  (:method ((pat tc:pattern-wildcard))
    (make-printed-wildcard-pattern)))

(defgeneric check-for-var-matching-constructor (pat env)
  (:method ((pat tc:pattern-var) env)
    (declare (type tc:environment env))

    (let ((ctor (tc:lookup-constructor env (tc:pattern-var-orig-name pat) :no-error t)))
      (when ctor
        (source:warn "Pattern warning"
                     (source:note pat "pattern variable matches constructor name")))))

  (:method ((pat tc:pattern-literal) env)
    (declare (ignore env)))

  (:method ((pat tc:pattern-wildcard) env)
    (declare (ignore env)))

  (:method ((pat tc:pattern-binding) env)
    (check-for-var-matching-constructor (tc:pattern-binding-var pat) env)
    (check-for-var-matching-constructor (tc:pattern-binding-pattern pat) env))

  (:method ((pat tc:pattern-constructor) env)
    (loop :for pat :in (tc:pattern-constructor-patterns pat)
          :do (check-for-var-matching-constructor pat env))))
