;;; Compiler operations for the component classes in coalton-asdf-classes.lisp.

(in-package :asdf)

;; Compiling or loading a .ct file reads it once through the source
;; text cache, rather than once per Coalton form and extracted name.

(defmethod perform :around ((o compile-op) (c ct-file))
  (let ((*readtable* (named-readtables:ensure-readtable 'coalton:coalton))
        (coalton-impl/source::*source-external-format*
         (component-external-format c)))
    (coalton-impl/source:with-source-text-cache
      (call-next-method))))

(defmethod perform :around ((o load-source-op) (c ct-file))
  (let ((*readtable* (named-readtables:ensure-readtable 'coalton:coalton))
        (coalton-impl/source::*source-external-format*
         (component-external-format c)))
    (coalton-impl/source:with-source-text-cache
      (call-next-method))))


(defmethod perform ((o compile-op) (c coalton-file))
  (let ((coal-file (first (input-files o c)))
        (fasl-file (first (output-files o c))))
    (call-with-around-compile-hook
     c (lambda (&rest flags)
         (declare (ignore flags))
         (coalton-impl/entry:compile (coalton-impl/source:make-source-file coal-file)
                                     :load nil
                                     :output-file fasl-file)))))
