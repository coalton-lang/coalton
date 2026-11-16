;;;; package.lisp

(fiasco:define-test-package #:coalton-tests
  (:documentation "Tests for the COALTON system.")
  (:use
   #:cl)
  (:local-nicknames
   (#:util #:coalton-impl/util)
   (#:algo #:coalton-impl/algorithm)
   (#:avl #:coalton-impl/algorithm/avl-tree)
   (#:parser #:coalton-impl/parser)
   (#:source #:coalton-impl/source)
   (#:tc #:coalton-impl/typechecker)
   (#:env #:coalton-impl/typechecker/environment)
   (#:ast #:coalton-impl/codegen/ast)
   (#:traverse #:coalton-impl/codegen/traverse)
   (#:analysis #:coalton-impl/analysis)
   (#:entry #:coalton-impl/entry))
  (:export
   #:run-coalton-tests
   #:run-test-file
   #:run-test))

(defpackage #:coalton-native-tests
  (:documentation "Tests for the COALTON system, written in Coalton.")
  (:use #:coalton-testing)
  (:local-nicknames
   (#:types #:coalton/types)
   (#:math #:coalton/math)
   (#:ra #:coalton/xmath/real-algebraic)
   (#:dual #:coalton/math/dual)
   (#:hyperdual #:coalton/math/hyperdual)
   (#:big-float #:coalton/big-float)
   (#:bits #:coalton/bits)
   (#:char #:coalton/char)
   (#:string #:coalton/string)
   (#:format #:coalton/format)
   (#:vector #:coalton/vector)
   (#:queue #:coalton/queue)
   (#:slice #:coalton/slice)
   (#:hashtable #:coalton/hashtable)
   (#:hashmap #:coalton/hashmap)
   (#:cell #:coalton/cell)
   (#:iter #:coalton/iterator)
   (#:list #:coalton/list)
   (#:array #:coalton/lisparray)
   (#:ordtree #:coalton/ordtree)
   (#:ordmap #:coalton/ordmap)
   (#:result #:coalton/result)
   (#:exception #:coalton/exception)
   (#:seq #:coalton/seq)
   (#:file #:coalton/file)
   (#:rand #:coalton/random)
   (#:creal #:coalton/computable-reals)
   (#:experimental #:coalton/experimental)
   (#:st #:coalton/monad/state)
   (#:m-id #:coalton/monad/identity)
   (#:m-opt #:coalton/monad/optionalt)
   (#:m-res #:coalton/monad/resultt)
   (#:m-env #:coalton/monad/environment)
   (#:m-stt #:coalton/monad/statet)
   (#:fft #:coalton/xmath/fft)))

(in-package #:coalton-native-tests)

(coalton-fiasco-init #:coalton-tests)
