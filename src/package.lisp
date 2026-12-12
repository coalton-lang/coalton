(in-package #:cl-user)

(defpackage #:coalton
  (:documentation "Public interface to COALTON.")
  (:use)                                ; Keep the package clean!

  (:import-from
   #:common-lisp
   #:in-package
   #:defpackage
   #:Type)
  (:export
   #:in-package
   #:defpackage)

  (:export
   #:defmacro
   #:define-expression-macro
   #:define-toplevel-macro)

  (:export #:call-coalton-function)

  (:export
   #:coalton-toplevel
   #:coalton-codegen
   #:coalton-codegen-ast
   #:coalton-codegen-types
   #:pprint-coalton-codegen
   #:pprint-coalton-codegen-ast
   #:pprint-coalton-codegen-types
   #:coalton
   #:declare
   #:define
   #:define-type
   #:define-type-alias
   #:define-exception
   #:define-resumption
   #:define-struct
   #:define-class
   #:define-instance
   #:repr
   #:derive
   #:lisp-toplevel
   #:monomorphize
   #:inline
   #:noinline
   #:abi
   #:overlap
   #:likely
   #:unlikely
   #:specialize
   #:deprecation-warning
   #:shadowing-warning
   #:unable-to-codegen)

  ;; Early Types
  (:export
   #:-> #:→
   #:=> #:⇒
   #:forall
   #:∀
   #:Type
   #:Unit
   #:Boolean #:True #:False
   #:Char
   #:Bit
   #:U8
   #:U16
   #:U32
   #:U64
   #:I8
   #:I16
   #:I32
   #:I64
   #:Integer
   #:IFix
   #:UFix
   #:F32
   #:F64
   #:Single-Float                       ; deprecated
   #:Double-Float                       ; deprecated
   #:String
   #:Fraction
   #:Arrow
   #:List #:Cons #:Nil
   #:Optional #:Some #:None)

  ;; Primitive Syntax
  (:export
   #:fn
   #:&key
   #:match
   #:type-of
   #:throw
   #:resume-to
   #:resumable
   #:catch
   #:handle
   #:protect
   #:dynamic-bind
   #:let
   #:let*
   #:rec
   #:=                                  ; Syntax
   #:lisp
   #:<-                                 ; Syntax
   #:_
   #:values
   #:return
   #:the
   #:for
   #:for*
   #:break
   #:continue
   )

  ;; Macros
  (:export
   #:if
   #:when
   #:unless
   #:and
   #:or
   #:cond
   #:as
   #:try-as
   #:unwrap-as
   #:need
   #:nest
   #:pipe
   #:.<
   #:.>
   #:make-list
   #:to-boolean
   #:do
   #:progn
   #:assert)

  (:export
   #:print-value-db
   #:print-type-db
   #:print-class-db
   #:print-instance-db
   #:print-specializations
   #:lookup-code
   #:lookup-class
   #:lookup-type
   #:lookup-runtime-type
   #:lookup-fundeps
   #:describe-type-of
   #:describe-type-alias
   #:set-type-printing-mode
   #:kind-of
   #:strip-compiler-metadata
   #:compiler-metadata-stripped-error
   #:compiler-metadata-stripped-error-operation)

  (:intern
   #:seq
   #:bind
   #:Boolean/True
   #:Boolean/False
   #:Unit/Unit))

(defpackage #:coalton++
  (:documentation "Experimental features of Coalton.")
  (:use)
  (:export
   #:unsafe))
