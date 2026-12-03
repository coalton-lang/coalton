(defpackage #:coalton-impl/global-lexical
  (:use #:cl)
  (:export
   #:get-top-level-binding
   #:ensure-top-level-constant
   #:define-global-lexical
   #:define-global-constant))

(in-package #:coalton-impl/global-lexical)

;;;; Global environments:

;;; The global environment contains top level bindings.
(defstruct global-environment
  ;; A map from variable names to their top level bindings.
  (bindings (make-hash-table :test #'eq) :type hash-table))


(defvar *top-level-environment* (make-global-environment)
  "The current global top level environment.")

(declaim (type global-environment *top-level-environment*))

;;;; Top level bindings:
;;;;
;;;; Each global lexical variable has one binding object per environment.
;;;; DEFINE-GLOBAL-LEXICAL uses LOAD-TIME-VALUE to look it up once rather than
;;;; search the hash table on every read. Initialization and redefinition write
;;;; to the same object's VALUE slot, so compiled readers see the new value.
;;;;
;;;; The mutable slot matters for forward references. For example, a derived
;;;; Eq method can be compiled while its dictionary binding still holds the
;;;; unbound marker. With the old nested conses, SBCL 2.6.0 inferred that the
;;;; read could return only that marker and compiled a type error into the
;;;; method. The slot holds values of any type; the generated THE assertion
;;;; checks the value read when the method runs, not the initial marker.

(defstruct (top-level-binding (:constructor make-top-level-binding (name)))
  (name nil :type symbol :read-only t)
  (value ':|@@unbound@@|))

#+sbcl
(declaim (sb-ext:freeze-type top-level-binding))

(declaim (ftype (function (symbol global-environment) top-level-binding) get-top-level-binding))

;;; Get the top level binding for NAME in ENVIRONMENT.
(defun get-top-level-binding (name environment)
  (let ((bindings (global-environment-bindings environment)))
    (or (gethash name bindings)
        (setf (gethash name bindings)
              (make-top-level-binding name)))))

(defun ensure-top-level-constant (name environment thunk)
  "Return the value of NAME in ENVIRONMENT, initializing it with THUNK if unbound."
  (declare (type symbol name)
           (type global-environment environment)
           (type function thunk))
  (let ((binding (get-top-level-binding name environment)))
    (if (eq (top-level-binding-value binding) ':|@@unbound@@|)
        (setf (top-level-binding-value binding) (funcall thunk))
        (top-level-binding-value binding))))

(defmacro define-global-lexical (var type)
  `(progn
     (define-symbol-macro ,var
         (the ,type
              (top-level-binding-value (load-time-value
                                        (get-top-level-binding ',var *top-level-environment*)))))))

(defmacro define-global-constant (var type init-form)
  `(progn
     (define-symbol-macro ,var
         (the ,type
              (load-time-value
               (ensure-top-level-constant
                ',var
                *top-level-environment*
                (lambda () ,init-form))
               t)))
     (ensure-top-level-constant
      ',var
      *top-level-environment*
      (lambda () ,init-form))))
