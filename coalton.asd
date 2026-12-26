;;; This is coalton.asd, the toplevel coalton system definition.
;;;
;;; While it would be more convenient to put all of Coalton's
;;; dependencies into a single file, the need to define an ASDF
;;; extension for Coalton source files prevents that. Specifically,
;;; coalton/library's system definition contains a
;;; :defsystem-depends-on clause, and though it would be nice to to be
;;; able call that dependency 'coalton/asdf', ASDF signals a
;;; circular dependency error, claiming that it depends on 'coalton'.
;;;
;;; The asdf extension in turn requires access to the compiler. so
;;; coalton-asdf and coalton-compiler live in their own .asd files.

(asdf:defsystem "coalton"
  :description "An efficient, statically typed functional programming language that supercharges Common Lisp. "
  :author "Coalton contributors (https://github.com/coalton-lang/coalton)"
  :license "MIT"
  :version (:read-file-form "VERSION.txt")
  :in-order-to ((asdf:test-op (asdf:test-op "coalton/tests")))
  :depends-on ("coalton-compiler"
               "coalton/library"))

(asdf:defsystem "coalton/library"
  :description "The Coalton standard library."
  :author "Coalton contributors (https://github.com/coalton-lang/coalton)"
  :license "MIT"
  :version (:read-file-form "VERSION.txt")
  :around-compile (lambda (compile)
                    (let (#+sbcl (sb-ext:*derive-function-types* t)
                          #+sbcl (sb-ext:*block-compile-default* :specified)
                          ;; The lisp-toplevel form is currently
                          ;; restricted to standard library
                          ;; implementation by checking for the
                          ;; presence of this feature.
                          (*features* (cons ':coalton-lisp-toplevel *features*)))
                      (funcall compile)))
  :defsystem-depends-on ("coalton-asdf")
  :depends-on ("coalton-compiler"
               "coalton/hashtable-shim"
               "alexandria"
               "float-features"
               "trivial-garbage")
  :pathname "library/"
  :serial t
  :components ((:file "set-float-traps")
               (:ct-file "intrinsic-applications")
               (:ct-file "utils")
               (:ct-file "types")
               (:ct-file "primitive-types")
               (:ct-file "classes")
               (:ct-file "builtin")
               (:ct-file "show")
               (:module "internal"
                :serial t
                :components ((:module "rbit"
                              :serial t
                              :components
                              ((:file "package")
                               (:file "portable"
                                :if-feature (:not (:and :sbcl :arm64)))
                               (:file "sbcl-arm64"
                                :if-feature (:and :sbcl :arm64))))))
               (:file "hash-defining-macros")
               (:ct-file "hash")
               (:file "derivers")
               (:ct-file "functions")
               (:ct-file "boolean")
               (:ct-file "bits")
               (:ct-file "symbol")
               (:module "math"
                :serial t
               :components ((:ct-file "arith")
                             (:file "num-defining-macros")
                             (:ct-file "num")
                             (:ct-file "bounded")
                             (:ct-file "conversions")
                             (:ct-file "fraction")
                             (:ct-file "integral")
                             (:ct-file "real")
                             (:ct-file "complex")
                             (:ct-file "elementary")
                             (:file "package")))
               (:ct-file "bits-fields")
               (:ct-file "randomaccess")
               (:ct-file "cell")
               (:ct-file "tuple")
               (:ct-file "optional")
               (:ct-file "iterator")
               (:ct-file "result")
               (:ct-file "lisparray")
               (:ct-file "list")
               (:module "internal-random"
                :pathname "internal/random/"
                :serial t
                :components ((:file "package")
                             (:file "sbcl"
                              :if-feature (:and :sbcl :64-bit))
                             (:file "portable"
                              :if-feature (:not (:and :sbcl :64-bit)))
                             (:file "entropy-sbcl-unix"
                              :if-feature (:and :sbcl :unix))
                             (:file "entropy-sbcl-win32"
                              :if-feature (:and :sbcl :win32))
                             (:file "entropy-miser"
                              :if-feature :miser)
                             (:file "entropy-portable"
                              :if-feature (:not (:or :sbcl :miser)))))
               (:module "random"
                :serial t
                :components ((:ct-file "source")
                             (:ct-file "distribution")
                             (:ct-file "ziggurat-tables")
                             (:ct-file "ziggurat")
                             (:ct-file "sequence")))
               (:module "experimental"
                :serial t
                :components ((:ct-file "loops")
                             (:file "package")))
               (:ct-file "vector")
               (:ct-file "char")
               (:ct-file "string")
               (:ct-file "format")
               (:ct-file "slice")
               (:ct-file "hashtable")
               (:ct-file "iterator-hashtable")
               (:ct-file "hashmap")
               (:ct-file "queue")
               (:module "monad"
                :serial t
                :components ((:ct-file "classes")
                             (:ct-file "identity")
                             (:ct-file "state")
                             (:ct-file "statet")
                             (:ct-file "environment")
                             (:ct-file "resultt")
                             (:ct-file "optionalt")
                             (:ct-file "free")
                             (:ct-file "freet")))
               ;; Unfortunately this had to be split from the rest of the
               ;; experimental files because of intermediate dependencies.
               (:module "experimental-do-control"
                :pathname "experimental/"
                :serial t
                :components ((:ct-file "do-control-core")
                             (:ct-file "do-control-loops")
                             (:ct-file "do-control-loops-adv")))
               (:ct-file "ordtree")
               (:ct-file "ordmap")
               (:ct-file "seq")
               (:ct-file "system")
               (:ct-file "exception")
               (:ct-file "file")

               (:file "prelude")))

(asdf:defsystem "coalton/xmath"
  :description "Extended mathematics library for Coalton."
  :author "Coalton contributors (https://github.com/coalton-lang/coalton)"
  :license "MIT"
  :version (:read-file-form "VERSION.txt")
  :around-compile (lambda (compile)
                    (let (#+sbcl (sb-ext:*derive-function-types* t)
                          #+sbcl (sb-ext:*block-compile-default* :specified))
                      (funcall compile)))
  :defsystem-depends-on ("coalton-asdf")
  :depends-on ("coalton"
               "computable-reals")
  :pathname "xmath/"
  :serial t
  :components ((:ct-file "dyadic")
               (:ct-file "dual")
               (:ct-file "hyperdual")
               (:ct-file "fft")
               (:module "big-float"
                :serial t
                :components ((:file "package")
                             (:file "portable-big-float-macros")
                             (:ct-file "enclosures")
                             (:ct-file "impl-default")))
               (:module "computable-reals"
                :serial t
                :components ((:ct-file "computable-reals")))
               (:ct-file "real-algebraic")
               (:ct-file "polynomial")
               (:ct-file "ratio")
               (:ct-file "power-series")
               (:ct-file "matrix")
               (:ct-file "semiring-graph")
               (:ct-file "matrix-workspace")
               (:ct-file "normal-form")
               (:ct-file "lattice")
               (:ct-file "pslq")
               (:ct-file "differential")
               (:ct-file "groebner")
               (:ct-file "modular")
               (:ct-file "integer-factorization")
               (:ct-file "quotient")
               (:ct-file "finite-field")
               (:ct-file "polynomial-factor")
               (:ct-file "number-field")
               (:ct-file "recurrence")
               (:ct-file "quaternion")
               (:ct-file "clifford-algebra")))

(asdf:defsystem "coalton/graphics/raylib"
  :description "Raylib 6.2 desktop backend using CFFI."
  :license "MIT"
  ;; Also the compatibility name for cffi-fsbv on newer CFFI versions.
  :depends-on ("cffi-libffi")
  :pathname "graphics/"
  :components ((:file "raylib")))

(asdf:defsystem "coalton/graphics"
  :description "Interactive two-dimensional graphics for Coalton and Common Lisp."
  :license "MIT"
  :defsystem-depends-on ("coalton-asdf")
  :depends-on ("coalton" "coalton/graphics/raylib" "alexandria")
  :pathname "graphics/"
  :serial t
  :components ((:file "runtime")
               (:ct-file "graphics")))

(asdf:defsystem "coalton/threads"
  :description "Threads, synchronization primitives, and work-stealing task parallelism for Coalton (SBCL only)."
  :author "Coalton contributors (https://github.com/coalton-lang/coalton)"
  :license "MIT"
  :version (:read-file-form "VERSION.txt")
  :around-compile (lambda (compile)
                    (let (#+sbcl (sb-ext:*derive-function-types* t)
                          #+sbcl (sb-ext:*block-compile-default* :specified))
                      (funcall compile)))
  :defsystem-depends-on ("coalton-asdf")
  ;; The backend for the Lisp implementation comes first, so that an
  ;; unsupported implementation fails before the other dependencies
  ;; are loaded.
  :depends-on ((:feature :sbcl "coalton/threads/sbcl")
               (:feature (:not :sbcl) "coalton/threads/unsupported")
               "coalton")
  :pathname "threads/"
  :serial t
  :components ((:module "runtime"
                :serial t
                :components ((:file "package")
                             (:file "idle-statistics")
                             (:file "primitives")
                             (:file "deque")
                             (:file "job")
                             (:file "pool")
                             (:file "api")
                             (:file "sort")
                             (:file "thread")))
               (:ct-file "thread")
               (:ct-file "mutex")
               (:ct-file "condition-variable")
               (:ct-file "semaphore")
               (:ct-file "atomic")
               (:ct-file "channel")
               (:ct-file "parallel")))

(asdf:defsystem "coalton/threads/sbcl"
  :description "The backend of coalton/threads for SBCL."
  :author "Coalton contributors (https://github.com/coalton-lang/coalton)"
  :license "MIT"
  :version (:read-file-form "VERSION.txt")
  :depends-on ("sb-concurrency")
  :pathname "threads/backend/"
  :serial t
  :components ((:file "package")
               (:file "sbcl")))

(asdf:defsystem "coalton/threads/unsupported"
  :description "Signals an error on Lisp implementations that coalton/threads does not support."
  :author "Coalton contributors (https://github.com/coalton-lang/coalton)"
  :license "MIT"
  :version (:read-file-form "VERSION.txt")
  :pathname "threads/backend/"
  :components ((:file "unsupported")))

(asdf:defsystem "coalton/threads/benchmarks"
  :description "Benchmarks of coalton/threads. Run with (coalton/threads/benchmarks:run-benchmarks)."
  :author "Coalton contributors (https://github.com/coalton-lang/coalton)"
  :license "MIT"
  :version (:read-file-form "VERSION.txt")
  :defsystem-depends-on ("coalton-asdf")
  :depends-on ("coalton"
               "coalton/threads")
  :pathname "threads/"
  :components ((:ct-file "benchmarks")))

(asdf:defsystem "coalton/library/big-float"
  :description "Deprecated. Use coalton/xmath."
  :author "Coalton contributors (https://github.com/coalton-lang/coalton)"
  :license "MIT"
  :version (:read-file-form "VERSION.txt")
  :depends-on ("coalton/xmath"))

(asdf:defsystem "coalton/library/computable-reals"
  :description "Deprecated. Use coalton/xmath."
  :author "Coalton contributors (https://github.com/coalton-lang/coalton)"
  :license "MIT"
  :version (:read-file-form "VERSION.txt")
  :depends-on ("coalton/xmath"))

(asdf:defsystem "coalton/library/algorithms"
  :description "Deprecated. Use coalton/xmath."
  :author "Coalton contributors (https://github.com/coalton-lang/coalton)"
  :license "MIT"
  :version (:read-file-form "VERSION.txt")
  :depends-on ("coalton/xmath"))

(asdf:defsystem "coalton/testing"
  :author "Coalton contributors (https://github.com/coalton-lang/coalton)"
  :license "MIT"
  :version (:read-file-form "VERSION.txt")
  :depends-on ("coalton"
               "alexandria"
               "fiasco")
  :pathname "src/testing/"
  :serial t
  :components ((:file "package")
               (:file "coalton-native-test-utils")))

;;; we need to inspect the sbcl version in order to decide which version of the hashtable shim to load,
;;; because 2.1.12 includes (or will include) a bugfix that allows a cleaner, more maintainable
;;; implementation.

#+sbcl
(cl:handler-case
    (cl:progn
      (sb-ext:assert-version->= 2 2 2)
      (cl:pushnew ':sbcl-post-2-2-2 cl:*features*))
  (cl:error (c)
    (declare (ignore c))
    (cl:pushnew ':sbcl-pre-2-2-2 cl:*features*)))

(asdf:defsystem "coalton/hashtable-shim"
  :description "Shim over Common Lisp hash tables with custom hash functions, for use by the Coalton standard library."
  :author "Coalton contributors (https://github.com/coalton-lang/coalton)"
  :license "MIT"
  :version (:read-file-form "VERSION.txt")
  :pathname "src/hashtable-shim"
  :serial t
  :components ((:file "defs")
               (:file "impl-sbcl" :if-feature :sbcl)
               (:file "hash-table" :if-feature (:not :sbcl))
               (:file "impl-custom" :if-feature (:not :sbcl))))

(asdf:defsystem "coalton/doc"
  :description "Documentation generator for Coalton"
  :author "Coalton contributors (https://github.com/coalton-lang/coalton)"
  :license "MIT"
  :version (:read-file-form "VERSION.txt")
  :depends-on ("coalton"
               "coalton/xmath"
               (:feature :sbcl "coalton/threads")
               "alexandria"
               "html-entities"
               "spinneret"
               "uiop")
  :around-compile (lambda (compile)
                    (let (#+sbcl (sb-ext:*derive-function-types* t))
                      (funcall compile)))
  :pathname "src/doc"
  :serial t
  :components ((:file "base")
               (:file "environment")
               (:file "model")
               (:file "string")
               (:file "markdown")
               (:file "html")
               (:file "hugo")
               (:file "main")))

(asdf:defsystem "coalton/tests"
  :description "Tests for COALTON."
  :author "Coalton contributors (https://github.com/coalton-lang/coalton)"
  :license "MIT"
  :defsystem-depends-on ("coalton-asdf")
  :depends-on ("coalton"
               "coalton/doc"
               "coalton/xmath"
               "coalton/testing"
               (:feature :sbcl "coalton/threads")
               "alexandria"
               "cl-ppcre"
               "concrete-syntax-tree"
               "eclector-concrete-syntax-tree"
               "fiasco"
               "named-readtables"
               "quil-coalton/tests"
               "thih-coalton/tests")
  :perform (asdf:test-op (o s)
                         (unless (symbol-call :coalton-tests :run-coalton-tests)
                           (error "Tests failed")))
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "loader")
               (:file "utilities")
               (:file "source-tests")
               (:file "preserve-case-tests")
               (:file "tarjan-scc-tests")
               (:file "avl-tree-tests")
               (:file "reader-tests")
               (:file "error-tests")
               (:module "parser"
                :serial t
                :components ((:file "cursor-tests")))
               (:file "entry-tests")
               (:file "codegen-pattern-tests")
               (:file "codegen-correctness-tests")
               (:file "scalar-replacement-tests")
               (:file "toplevel-tests")
               (:file "doc-tests")
               (:file "type-inference-tests")
               (:file "fundep-tests")
               (:file "fundep-fib-test")
               (:ct-file "runtime-tests")
               (:module "typechecker"
                :serial t
                :components ((:file "lisp-type-tests")
                             (:file "traverse-tests")
                             (:file "dictionary-resolution-tests")))
               (:ct-file "gadt-tests")
               (:file "environment-persist-tests")
               (:file "strip-tests")
               (:file "overlap-tests")
               (:file "coalton-tests")
               (:file "shortcut-tailcall-tests")
               (:file "slice-tests")
               (:ct-file "float-tests")
               (:ct-file "dual-tests")
               (:ct-file "hyperdual-tests")
               (:ct-file "quantize-tests")
               (:ct-file "xmath-tests")
               (:ct-file "semiring-graph-tests")
               (:ct-file "lattice-tests")
               (:ct-file "integer-factorization-tests")
               (:ct-file "quotient-tests")
               (:ct-file "finite-field-tests")
               (:ct-file "polynomial-factor-tests")
               (:ct-file "real-algebraic-tests")
               (:file "hashtable-tests")
               (:file "hashmap-tests")
               (:file "iterator-tests")
               (:file "call-coalton-from-lisp")
               (:file "bits-tests")
               (:file "vector-tests")
               (:file "queue-tests")
               (:file "string-tests")
               (:file "format-tests")
               (:file "optional-tests")
               (:file "ordtree-tests")
               (:file "ordmap-tests")
               (:file "recursive-let-tests")
               (:file "multiple-values-tests")
               (:file "class-tests")
               (:file "struct-tests")
               (:file "type-alias-tests")
               (:file "list-tests")
               (:file "lisparray-tests")
               (:file "random-tests")
               (:file "seq-tests")
               (:file "pattern-matching-tests")
               (:file "looping-native-tests")
               (:ct-file "monomorphizer-tests")
               (:ct-file "lawnmower-tests")
               (:ct-file "inliner-tests")
               (:file "inliner-tests-1") ; must come after inliner-tests
               (:ct-file "deriver-tests")
               (:ct-file "file-tests")
               (:ct-file "multibyte-tests")
               (:ct-file "experimental-tests")
               (:file "exceptions")
               (:module "threads"
                :if-feature :sbcl
                :serial t
                :components ((:file "package")
                             (:file "support-sbcl" :if-feature :sbcl)
                             (:file "runtime-tests")
                             (:ct-file "api-tests")))
               (:module "monad"
                :serial t
                :components ((:ct-file "optionalt")
                             (:ct-file "resultt")
                             (:ct-file "environment")
                             (:ct-file "statet")))
               (:module "algorithms-tests"
                :serial t
                :components ((:file "fft-tests")))
               (:module "redef-detection"
                :serial t
                :components ((:file "interactive-tests")))))
