(defpackage #:mine/protocol/forms
  (:use #:cl)
  (:export #:encode-protocol-sexp #:write-protocol-form #:read-protocol-form))

(in-package #:mine/protocol/forms)

(defun encode-protocol-sexp (object)
  "Encode protocol data independently of the user's printer settings."
  (with-standard-io-syntax
    (let ((*print-case* ':downcase))
      (prin1-to-string object))))

(defun write-protocol-form (stream object)
  (write-line (encode-protocol-sexp object) stream)
  (finish-output stream))

(defun read-protocol-form (stream)
  "Read one data form from a character pipe, or NIL when the peer closes it."
  (with-standard-io-syntax
    (let ((*read-eval* nil))
      (read stream nil nil))))
