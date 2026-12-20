;;; The Coalton compiler. See coalton.asd for the toplevel Coalton package.
;;; Keep Coalton definitions in coalton/library: even a COALTON-TOPLEVEL
;;; in a Lisp file would tie the compiler FASL to one mode.

(asdf:defsystem "coalton-compiler"
  :description "The Coalton compiler."
  :author "Coalton contributors (https://github.com/coalton-lang/coalton)"
  :license "MIT"
  :version (:read-file-form "VERSION.txt")

  :around-compile (lambda (compile)
                    (let (#+sbcl (sb-ext:*derive-function-types* t)
                          #+sbcl (sb-ext:*block-compile-default* :specified))
                      (funcall compile)))
  :depends-on ("alexandria"
               "concrete-syntax-tree"
               ;; Some 0.9.0 snapshots lack ECLECTOR.READER:STATE-VALUE.
               (:version "eclector" "0.10.0")
               "eclector-concrete-syntax-tree"
               "named-readtables"
               "trivial-gray-streams")
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "settings")
               (:file "utilities")
               (:file "source")
               (:file "global-lexical")
               (:file "constants")
               (:module "algorithm"
                :serial t
                :components ((:file "tarjan-scc")
                             (:file "avl-tree")
                             (:file "immutable-map")
                             (:file "immutable-listmap")
                             (:file "package")))
               (:module "parser"
                :serial t
                :components ((:file "base")
                             (:file "cursor")
                             (:file "reader")
                             (:file "types")
                             (:file "pattern")
                             (:file "macro")
                             (:file "expression")
                             (:file "toplevel")
                             (:file "collect")
                             (:file "renamer")
                             (:file "binding")
                             (:file "type-definition")
                             (:file "package")))
               (:module "runtime"
                :serial t
                :components ((:file "function")
                             (:file "optional")
                             (:file "resumption")
                             (:file "lazy-field")
                             (:file "package")))
               (:module "typechecker"
                :serial t
                :components ((:file "base")
                             (:file "kinds")
                             (:file "types")
                             (:file "substitutions")
                             (:file "predicate")
                             (:file "scheme")
                             (:file "type-errors")
                             (:file "unify")
                             (:file "fundeps")
                             (:file "environment")
                             (:file "type-string")
                             (:file "variance")

                             (:module "redef-detection"
                              :pathname "../redef-detection/"
                              :serial t
                              :components ((:file "dependencies")
                                           (:file "compatibility")
                                           (:file "conditions")
                                           (:file "package")))

                             (:file "lisp-type")
                             (:file "context-reduction")
                             (:file "stage-1")
                             (:file "predicate-evidence")
                             (:file "pattern")
                             (:file "expression")
                             (:file "control-flow")
                             (:file "traverse")
                             (:file "toplevel")
                             (:file "binding")
                             (:file "accessor")
                             (:file "partial-type-env")
                             (:file "parse-type")
                             (:file "derive")
                             (:file "define-type")
                             (:file "define-class")
                             (:file "tc-env")
                             (:file "define")
                             (:file "define-instance")
                             (:file "specialize")
                             (:file "translation-unit")
                             (:file "package")))
               (:module "analysis"
                :serial t
                :components ((:file "pattern-exhaustiveness")
                             (:file "unused-variables")
                             (:file "underapplied-values")
                             (:file "discarded-results")
                             (:file "shadowing")
                             (:file "analysis")
                             (:file "package")))
               (:module "codegen"
                :serial t
                :components ((:file "pattern")
                             (:file "ast")
                             (:file "traverse")
                             (:file "transformations")
                             (:file "ast-substitutions")
                             (:file "resolve-instance")
                             (:file "resolve-instance-synthesized")
                             (:file "typecheck-node")
                             (:file "hoister")
                             (:file "codegen-match")
                             (:file "translate-expression")
                             (:file "translate-instance")
                             (:file "struct-or-class")
                             (:file "codegen-exception")
                             (:file "codegen-type-definition")
                             (:file "codegen-expression")
                             (:file "codegen-class")
                             (:file "intrinsic-applications")

                             ;; Optimizations
                             (:file "constant-propagation")
                             (:file "inliner")
                             (:file "effects")
                             (:file "lawnmower")
                             (:file "scalar-replacement")
                             (:file "calling-convention")
                             (:file "calling-convention-sbcl"
                              :if-feature (:and :sbcl (:or :x86-64 :arm64)))
                             (:file "specializer")
                             (:file "monomorphize")
                             (:file "keyword-calls")
                             (:file "optimizer")

                             ;; Entry points
                             (:file "program")
                             (:file "package")))
               (:file "unlock-package" :if-feature :sb-package-locks)
               (:file "entry")
               (:file "reader")
               (:file "debug")
               (:file "faux-macros")
               (:file "define-coalton-macro")
               (:file "language-macros")
               (:file "strip")
               (:file "lock-package" :if-feature :sb-package-locks)))
