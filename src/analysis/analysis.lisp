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
   (#:tc #:coalton-impl/typechecker))
  (:export
   #:analyze-translation-unit))

(in-package #:coalton-impl/analysis/analysis)

(defun check-pattern-exhaustiveness (pattern env)
  (declare (type tc:pattern pattern)
           (type tc:environment env))
  (let* ((pattern (collapse-binding-patterns pattern))
         (pattern-type (tc:qualified-ty-type (tc:pattern-type pattern)))
         (missing
           (find-non-matching-value
            ;; binding patterns can be collapsed in exhaustiveness check
            (list (list (collapse-binding-patterns pattern)))
            (list pattern-type)
            env)))
    (unless (eq t missing)
      (tc-error "Non-exhaustive match"
                (source:secondary-note pattern "missing case ~w"
                                       (print-pattern (first missing)))))))

(defun analyze-translation-unit (translation-unit env)
  "Perform analysis passes on TRANSLATION-UNIT, potentially producing errors or warnings."
  (declare (type tc:translation-unit translation-unit)
           (type tc:environment env))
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
             (loop :for pattern :in patterns
                   :do (check-for-var-matching-constructor pattern env))

             (let ((exhaustive-or-missing
                     (find-non-matching-value (mapcar #'list patterns)
                                              (list scrutinee-type)
                                              env)))
               (unless (eq t exhaustive-or-missing)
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
           (loop :for pattern :in (tc:node-abstraction-params node)
                 :do (check-pattern-exhaustiveness pattern env)))
         (analysis-bind-traversal (node)
           (declare (type tc:node-bind node))
           (check-pattern-exhaustiveness (tc:node-bind-pattern node) env)))

    (let ((analysis-traverse-block
            (tc:make-traverse-block
             :match #'analysis-match-traversal
             :abstraction #'analysis-abstraction-traversal
             :bind #'analysis-bind-traversal)))

      ;; Run analysis on definitions
      (loop :for define :in (tc:translation-unit-definitions translation-unit)
            :do (tc:visit (tc:toplevel-define-body define) analysis-traverse-block)
            :do (find-unused-variables define)
            :do (find-underapplied-values define)
            :do (find-discarded-results define)
            :do (loop :for pattern :in (tc:binding-parameters define)
                      :do (check-pattern-exhaustiveness pattern env)))

      ;; Run analysis on instance definitions
      (loop :for instance :in (tc:translation-unit-instances translation-unit) :do
        (loop :for method :being :the :hash-value :of (tc:toplevel-define-instance-methods instance)
              :do (tc:visit (tc:instance-method-definition-body method) analysis-traverse-block)
              :do (find-underapplied-values method)
              :do (find-discarded-results method)
              :do (loop :for pattern :in (tc:binding-parameters method)
                        :do (check-pattern-exhaustiveness pattern env)))))))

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
