;;; Define these classes in ASDF so :ct-file and :coalton-file resolve
;;; when reading system definitions, independently of compilation.

(in-package :asdf)

;; Lisp syntax with the Coalton readtable.
(defclass ct-file (cl-source-file)
  ((type :initform "ct")))

;; Native Coalton syntax.
(defclass coalton-file (cl-source-file)
  ((type :initform "coal")))
