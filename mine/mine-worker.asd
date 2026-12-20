;;; Reading mine.asd itself requires the compiler-enabled coalton-asdf.
;;; Keep the project reader and its dependencies loadable in plain Miser.

(asdf:defsystem "mine-worker"
  :description "Common Lisp support for Mine's embedded workers."
  :pathname "src/"
  :components ((:file "protocol/forms")
               (:file "runtime/asdf-setup")))

(asdf:defsystem "mine-worker/project-reader"
  :description "Inspect ASDF system definitions without loading Coalton."
  :depends-on ("mine-worker" "coalton-asdf/classes")
  :pathname "src/runtime/"
  :components ((:file "project")))
