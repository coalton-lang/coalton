;;; Coalton ASDF extensions
;;;
;;; Add a defsystem-depends-on clause to your .asd file:
;;;
;;;     (asdf:defsystem "xyzzy"
;;;       ...
;;;       :defsystem-depends-on ("coalton-asdf")
;;;       ...)
;;;
;;; and coalton source files using the :coalton-file keyword:
;;;
;;;       ...
;;;       :components ((:file "package")
;;;                    (:coalton-file "array")
;;;                    ...))

(asdf:defsystem "coalton-asdf"
  :description "Coalton ASDF extensions"
  :author "Coalton contributors (https://github.com/coalton-lang/coalton)"
  :license "MIT"
  :version (:read-file-form "VERSION.txt")
  :depends-on ("coalton-asdf/classes"
               "coalton-compiler"
               "named-readtables")
  :components ((:file "coalton-asdf")))

(asdf:defsystem "coalton-asdf/classes"
  :description "ASDF component classes for inspecting Coalton systems without a compiler."
  :version (:read-file-form "VERSION.txt")
  :components ((:file "coalton-asdf-classes")))
