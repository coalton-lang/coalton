(defpackage #:coalton-impl/typechecker/environment
  (:use
   #:cl
   #:coalton-impl/algorithm
   #:coalton-impl/typechecker/base
   #:coalton-impl/typechecker/type-errors
   #:coalton-impl/typechecker/types
   #:coalton-impl/typechecker/predicate
   #:coalton-impl/typechecker/scheme
   #:coalton-impl/typechecker/unify)
  (:import-from
   #:coalton-impl/util
   #:project-elements)
  (:import-from
   #:coalton-impl/typechecker/substitutions
   #:apply-substitution
   #:make-substitution
   #:substitution-from
   #:substitution-to
   #:substitution-list
   #:compose-substitution-lists)
  (:import-from
   #:coalton-impl/typechecker/fundeps
   #:fundep
   #:fundep-from
   #:fundep-to
   #:fundep-list
   #:generic-closure
   #:+fundep-max-depth+)
  (:local-nicknames
   (#:avl #:coalton-impl/algorithm/avl-tree)
   (#:util #:coalton-impl/util)
   (#:source #:coalton-impl/source)
   (#:parser #:coalton-impl/parser))
  (:export
   #:*update-hook*                          ; VARIABLE
   #:value-environment                      ; STRUCT
   #:explicit-repr                          ; TYPE
   #:variance-list                          ; TYPE
   #:type-entry                             ; STRUCT
   #:make-type-entry                        ; CONSTRUCTOR
   #:type-entry-name                        ; ACCESSOR
   #:type-entry-source-name                 ; ACCESSOR
   #:type-entry-runtime-type                ; ACCESSOR
   #:type-entry-type                        ; ACCESSOR
   #:type-entry-tyvars                      ; ACCESSOR
   #:type-entry-variances                   ; ACCESSOR
   #:type-entry-constructors                ; ACCESSOR
   #:type-entry-explicit-repr               ; ACCESSOR
   #:type-entry-enum-repr                   ; ACCESSOR
   #:type-entry-newtype                     ; ACCESSOR
   #:type-entry-exception-p                 ; ACCESSOR
   #:type-entry-resumption-p                ; ACCESSOR
   #:type-entry-gadt-p                      ; ACCESSOR
   #:type-environment                       ; STRUCT
   #:constructor-entry                      ; STRUCT
   #:make-constructor-entry                 ; ACCESSOR
   #:constructor-entry-name                 ; ACCESSOR
   #:constructor-entry-source-name          ; ACCESSOR
   #:constructor-entry-arity                ; ACCESSOR
   #:constructor-entry-constructs           ; ACCESSOR
   #:constructor-entry-classname            ; ACCESSOR
   #:constructor-entry-compressed-repr      ; ACCESSOR
   #:constructor-entry-gadt-p               ; ACCESSOR
   #:constructor-entry-list                 ; TYPE
   #:constructor-environment                ; STRUCT
   #:type-alias-entry                       ; STRUCT
   #:make-type-alias-entry                  ; CONSTRUCTOR
   #:type-alias-entry-name                  ; ACCESSOR
   #:type-alias-entry-source-name           ; ACCESSOR
   #:type-alias-entry-tyvars                ; ACCESSOR
   #:type-alias-entry-type                  ; ACCESSOR
   #:type-alias-entry-list                  ; ACCESSOR
   #:type-alias-environment                 ; STRUCT
   #:struct-field                           ; STRUCT
   #:make-struct-field                      ; CONSTRUCTOR
   #:struct-field-name                      ; ACCESSOR
   #:struct-field-type                      ; ACCESSOR
   #:struct-field-index                     ; ACCESSOR
   #:struct-field-list                      ; TYPE
   #:struct-field-accessor-name              ; FUNCTION
   #:struct-entry                           ; STRUCT
   #:make-struct-entry                      ; CONSTRUCTOR
   #:struct-entry-name                      ; ACCESSOR
   #:struct-entry-source-name               ; ACCESSOR
   #:struct-entry-fields                    ; ACCESSOR
   #:struct-entry-list                      ; TYPE
   #:struct-environment                     ; STRUCT
   #:get-field                              ; FUNCTION
   #:ty-class-method                        ; STRUCT
   #:make-ty-class-method                   ; CONSTRUCTOR
   #:ty-class-method-name                   ; ACCESSOR
   #:ty-class-method-type                   ; ACCESSOR
   #:ty-class-method-outer-tvars            ; ACCESSOR
   #:ty-class-method-explicit-tvars         ; ACCESSOR
   #:ty-class                               ; STRUCT
   #:make-ty-class                          ; CONSTRUCTOR
   #:ty-class-name                          ; ACCESSOR
   #:ty-class-source-name                   ; ACCESSOR
   #:ty-class-predicate                     ; ACCESSOR
   #:ty-class-superclasses                  ; ACCESSOR
   #:ty-class-class-variables               ; ACCESSOR
   #:ty-class-fundeps                       ; ACCESSOR
   #:ty-class-unqualified-methods           ; ACCESSOR
   #:ty-class-codegen-sym                   ; ACCESSOR
   #:ty-class-superclass-dict               ; ACCESSOR
   #:ty-class-superclass-map                ; ACCESSOR
   #:ty-class-list                          ; TYPE
   #:class-environment                      ; STRUCT
   #:ty-class-instance                      ; STRUCT
   #:make-ty-class-instance                 ; CONSTRUCTOR
   #:ty-class-instance-constraints          ; ACCESSOR
   #:ty-class-instance-predicate            ; ACCESSOR
   #:ty-class-instance-codegen-sym          ; ACCESSOR
   #:ty-class-instance-overlap-p            ; ACCESSOR
   #:ty-class-instance-derived-p            ; ACCESSOR
   #:lookup-class-instance-by-head         ; FUNCTION
   #:class-has-overlap-p                    ; FUNCTION
   #:*instance-selection-hook*             ; VARIABLE
   #:*defer-instance-validation*           ; VARIABLE
   #:*changed-instance-classes*            ; VARIABLE
   #:register-instance-selections          ; FUNCTION
   #:validate-instance-selections          ; FUNCTION
   #:ty-class-instance-method-codegen-syms  ; ACCESSOR
   #:ty-class-instance-method-codegen-inline-p ; ACCESSOR
   #:ty-class-instance-location             ; ACCESSOR
   #:finalize-instance-signatures           ; FUNCTION
   #:instance-dictionary-signature          ; FUNCTION
   #:instantiate-instance-context           ; FUNCTION
   #:instantiate-superclasses               ; FUNCTION
   #:superclass-closure                     ; FUNCTION
   #:instance-superclass-obligations        ; FUNCTION
   #:predicate-height                       ; FUNCTION
   #:max-predicate-height                   ; FUNCTION
   #:max-class-instance-head-height         ; FUNCTION
   #:predicate-embeds-p                     ; FUNCTION
   #:instance-recursion-blocked-p           ; FUNCTION
   #:ty-class-instance-list                 ; TYPE
   #:instance-environment                   ; STRUCT
   #:instance-environment-instances         ; ACCESSOR
   #:function-env-entry                     ; STRUCT
   #:make-function-env-entry                ; CONSTRUCTOR
   #:function-env-entry-p                   ; FUNCTION
   #:function-env-entry-name                ; ACCESSOR
   #:function-env-entry-arity               ; ACCESSOR
   #:function-env-entry-inline-p            ; ACCESSOR
   #:function-env-entry-primary-convention  ; ACCESSOR
   #:function-env-entry-entrypoints         ; ACCESSOR
   #:function-env-entry-keyword-template    ; ACCESSOR
   #:abi-leaf                               ; STRUCT
   #:make-abi-leaf                          ; CONSTRUCTOR
   #:abi-leaf-p                             ; FUNCTION
   #:abi-leaf-type                          ; ACCESSOR
   #:abi-product                            ; STRUCT
   #:make-abi-product                       ; CONSTRUCTOR
   #:abi-product-p                          ; FUNCTION
   #:abi-product-type                       ; ACCESSOR
   #:abi-product-constructor                ; ACCESSOR
   #:abi-product-type-name                  ; ACCESSOR
   #:abi-product-fields                     ; ACCESSOR
   #:abi-sum-variant                        ; STRUCT
   #:make-abi-sum-variant                   ; CONSTRUCTOR
   #:abi-sum-variant-p                      ; FUNCTION
   #:abi-sum-variant-constructor            ; ACCESSOR
   #:abi-sum-variant-tag-value              ; ACCESSOR
   #:abi-sum-variant-field-layouts          ; ACCESSOR
   #:abi-sum-variant-slot-indices           ; ACCESSOR
   #:abi-sum                                ; STRUCT
   #:make-abi-sum                           ; CONSTRUCTOR
   #:abi-sum-p                              ; FUNCTION
   #:abi-sum-type                           ; ACCESSOR
   #:abi-sum-type-name                      ; ACCESSOR
   #:abi-sum-tag-type                       ; ACCESSOR
   #:abi-sum-payload-types                  ; ACCESSOR
   #:abi-sum-variants                       ; ACCESSOR
   #:abi-multi-value                        ; STRUCT
   #:make-abi-multi-value                   ; CONSTRUCTOR
   #:abi-multi-value-p                      ; FUNCTION
   #:abi-multi-value-type                   ; ACCESSOR
   #:abi-multi-value-components             ; ACCESSOR
   #:entrypoint-spec                        ; STRUCT
   #:make-entrypoint-spec                   ; CONSTRUCTOR
   #:entrypoint-spec-p                      ; FUNCTION
   #:entrypoint-spec-convention             ; ACCESSOR
   #:entrypoint-spec-symbol                 ; ACCESSOR
   #:entrypoint-spec-arity                  ; ACCESSOR
   #:entrypoint-spec-input-layouts          ; ACCESSOR
   #:entrypoint-spec-output-layout          ; ACCESSOR
   #:entrypoint-spec-function-type          ; ACCESSOR
   #:function-environment                   ; STRUCT
   #:name-entry                             ; STRUCT
   #:make-name-entry                        ; CONSTRUCTOR
   #:name-entry-name                        ; ACCESSOR
   #:name-entry-type                        ; ACCESSOR
   #:name-environment                       ; STRUCT
   #:method-inline-environment              ; STRUCT
   #:code-environment                       ; STRUCT
   #:specialization-entry                   ; STRUCT
   #:make-specialization-entry              ; CONSTRUCTOR
   #:specialization-entry-from              ; ACCESSOR
   #:specialization-entry-to                ; ACCESSOR
   #:specialization-entry-to-ty             ; ACCESSOR
   #:specialization-entry-list              ; TYPE
   #:specialization-environment             ; STRUCT
   #:environment                            ; STRUCT
   #:make-default-environment               ; FUNCTION
   #:environment-value-environment          ; ACCESSOR
   #:environment-type-environment           ; ACCESSOR
   #:environment-type-alias-environment     ; ACCESSOR
   #:environment-constructor-environment    ; ACCESSOR
   #:environment-class-environment          ; ACCESSOR
   #:environment-fundep-environment         ; ACCESSOR
   #:environment-instance-environment       ; ACCESSOR
   #:environment-function-environment       ; ACCESSOR
   #:environment-name-environment           ; ACCESSOR
   #:environment-method-inline-environment  ; ACCESSOR
   #:environment-code-environment           ; ACCESSOR
   #:environment-specialization-environment ; ACCESSOR
   #:lookup-value-type                      ; FUNCTION
   #:set-value-type                         ; FUNCTION
   #:unset-value-type                       ; FUNCTION
   #:lookup-type                            ; FUNCTION
   #:set-type                               ; FUNCTION
   #:lookup-constructor                     ; FUNCTION
   #:set-constructor                        ; FUNCTION
   #:unset-constructor                      ; FUNCTION
   #:lookup-type-alias                      ; FUNCTION
   #:set-type-alias                         ; FUNCTION
   #:unset-type-alias                       ; FUNCTION
   #:lookup-struct                          ; FUNCTION
   #:set-struct                             ; FUNCTION
   #:unset-struct                           ; FUNCTION
   #:set-constructor                        ; FUNCTION
   #:unset-constructor                      ; FUNCTION
   #:lookup-class                           ; FUNCTION
   #:set-class                              ; FUNCTION
   #:lookup-function                        ; FUNCTION
   #:set-function                           ; FUNCTION
   #:unset-function                         ; FUNCTION
   #:lookup-name                            ; FUNCTION
   #:set-name                               ; FUNCTION
   #:unset-name                             ; FUNCTION
   #:lookup-class-instances                 ; FUNCTION
   #:lookup-class-instance                  ; FUNCTION
   #:synthesized-class-instance-constraints ; FUNCTION
   #:lookup-instance-by-codegen-sym         ; FUNCTION
   #:lookup-function-source-parameter-names ; FUNCTION
   #:set-function-source-parameter-names    ; FUNCTION
   #:unset-function-source-parameter-names  ; FUNCTION
   #:constructor-arguments                  ; FUNCTION
   #:constructor-physical-arity             ; FUNCTION
   #:add-instance                           ; FUNCTION
   #:set-method-inline                      ; FUNCTION
   #:lookup-method-inline                   ; FUNCTION
   #:set-code                               ; FUNCTION
   #:lookup-code                            ; FUNCTION
   #:lookup-reusable-code                   ; FUNCTION
   #:add-specialization                     ; FUNCTION
   #:lookup-specialization                  ; FUNCTION
   #:lookup-specialization-by-type          ; FUNCTION
   #:lookup-fundep-environment              ; FUNCTION
   #:initialize-fundep-environment          ; FUNCTION
   #:collect-fundep-vars                    ; FUNCTION
   #:given-superclass-expansions            ; FUNCTION
   #:instantiate-context-superclasses       ; FUNCTION
   #:refine-given-superclasses              ; FUNCTION
   #:open-declared-givens                   ; FUNCTION
   #:pattern-given-equations                ; FUNCTION
   #:given-evidence-equations               ; FUNCTION
   #:given-predicate=                       ; FUNCTION
   #:context-superclasses                   ; FUNCTION
   #:*given-superclass-expansions*          ; VARIABLE
   #:update-instance-fundeps                ; FUNCTION
   #:check-instance-fundep-consistency      ; FUNCTION
   #:scoped-fundep-substitutions            ; FUNCTION
   #:choice-equation-variables              ; FUNCTION
   #:choice-comparison-dependencies         ; FUNCTION
   #:ready-alias-variables                  ; FUNCTION
   #:ready-dependency-variables             ; FUNCTION
   #:enclosing-variable-representatives     ; FUNCTION
   #:freeze-variables                       ; FUNCTION
   #:pattern-input-scope                    ; FUNCTION
   #:scoped-caller-variables                ; FUNCTION
   #:improve-instance-parameters            ; FUNCTION
   #:context-has-fundeps-p                  ; FUNCTION
   #:distinct-superclass-predicates         ; FUNCTION
   #:possible-suppliers                     ; FUNCTION
   #:solve-fundeps                          ; FUNCTION
   #:max-type-variable-id                   ; FUNCTION
   #:synchronize-type-variable-counter      ; FUNCTION
   #:extract-delivery-metadata              ; FUNCTION
   ))

;;;;
;;;; Coalton Type Checker Environment
;;;;
;;;; This module maintains the global type checking environment, which
;;;; contains all information about types, functions, classes,
;;;; instances, and other compiler state.
;;;;
;;;; Environment contents:
;;;;
;;;; - Value types: Type signatures for functions and variables
;;;; - Type definitions: User-defined types (algebraic data types, type aliases)
;;;; - Type classes: Class definitions with their methods and superclasses  
;;;; - Type instances: Implementations of type classes for specific types
;;;; - Constructor information: Data constructors and their types
;;;; - Function metadata: Arity, inlining directives, specializations
;;;;
;;;; The global environment root is:
;;;;
;;;;   coalton-impl/entry:*global-environment*
;;;;
;;;; Environments are generally treated immutably, in that the various
;;;; functions defined here return new environments.
;;;;
;;;; The *update-hook* variable allows recording environment modifications
;;;; during compilation. When compilation finishes, the update log is used to
;;;; generate code that will replay the same modifications at load time.
;;;;

(in-package #:coalton-impl/typechecker/environment)

;;; *update-hook* may be bound to a function that is called whenever
;;; an environment is updated.
;;;
;;; The bound function must accept 2 arguments:
;;;
;;; - the symbol naming the environment update function
;;; - that function's arg list
;;;
;;; The environment itself, which is always the first argument to an
;;; update function, is not provided in the arg list: just the update
;;; values.

(defvar *update-hook*)

(defmacro define-env-updater (name arg-list &body body)
  "Wrap a function that mutates an environment so that the environment update notification hook is called with the function's name and arg list whenever the function is called."
  `(defun ,name (&rest args)
     (declare (values environment &optional))
     (when (boundp '*update-hook*)
       (funcall *update-hook* ',name (cdr args)))
     (destructuring-bind ,arg-list args ,@body)))

;;;
;;; Value type environments
;;;

(defstruct (value-environment (:include immutable-map)))

#+(and sbcl coalton-release)
(declaim (sb-ext:freeze-type value-environment))

(defmethod apply-substitution (subst-list (env value-environment))
  (immutable-map-image (lambda (value) (apply-substitution subst-list value)) env #'make-value-environment))

(defmethod type-variables ((env value-environment))
  (let ((out nil))
    (do-immutable-map (name type env)
      (declare (ignore name))
      (setf out (append (type-variables type) out)))
    (remove-duplicates out :test #'ty=)))

;;;
;;; Type environments
;;;

(deftype explicit-repr ()
  '(or null
    (member :enum :lisp :transparent)
    (cons (eql :native) (cons t null))))

(defun variance-list-p (x)
  (and (alexandria:proper-list-p x)
       (every (lambda (variance)
                (member variance '(:covariant :contravariant :invariant) :test #'eq))
              x)))

(deftype variance-list ()
  '(satisfies variance-list-p))

(defstruct type-entry
  (name          (util:required 'name)          :type symbol                    :read-only t)
  (source-name   nil                            :type (or null string)          :read-only t)
  (runtime-type  (util:required 'runtime-type)  :type t                         :read-only t)
  (type          (util:required 'type)          :type ty                        :read-only t)
  (tyvars        (util:required 'tyvars)        :type tyvar-list                :read-only t)
  ;; Variance of each type parameter in declaration order.
  ;; Entries are one of :COVARIANT, :CONTRAVARIANT, or :INVARIANT.
  ;; Used by relaxed value restriction when deciding whether weak variables
  ;; from expansive bindings can be generalized.
  (variances     (util:required 'variances)     :type variance-list             :read-only t)
  (constructors  (util:required 'constructors)  :type util:symbol-list          :read-only t)
  ;; An explicit repr defined in the source, or nil if none was
  ;; supplied. Computed repr will be reflected in ENUM-REPR, NEWTYPE,
  ;; and/or RUNTIME-TYPE.
  (explicit-repr (util:required 'explicit-repr) :type explicit-repr              :read-only t)

  ;; If this is true then the type is compiled to a more effecient
  ;; enum representation at runtime
  (enum-repr     (util:required 'enum-repr)     :type boolean                    :read-only t)

  ;; If this is true then the type does not exist at runtime See
  ;; https://wiki.haskell.org/Newtype
  ;;
  ;; A type cannot be both enum repr and a newtype
  ;;
  ;; A type that is a newtype has another Coalton type as its
  ;; runtime-type instead of a lisp type. This is to avoid issues with
  ;; recursive newtypes.
  (newtype    (util:required 'newtype)           :type boolean                   :read-only t)
  (docstring  (util:required 'docstring)         :type (or null string)          :read-only t)
  (location   nil                                :type (or null source:location) :read-only t)
  (exception-p nil                               :type boolean                   :read-only nil)
  (resumption-p nil                              :type boolean                   :read-only nil)
  (gadt-p       nil                              :type boolean                   :read-only t))

(defmethod source:location ((self type-entry))
  (type-entry-location self))

(defmethod source:docstring ((self type-entry))
  (type-entry-docstring self))

(defmethod make-load-form ((self type-entry) &optional env)
  (make-load-form-saving-slots self :environment env))

(defmethod kind-of ((entry type-entry))
  (kind-of (type-entry-type entry)))

#+(and sbcl coalton-release)
(declaim (sb-ext:freeze-type type-entry))

(defstruct (type-environment (:include immutable-map)))

#+(and sbcl coalton-release)
(declaim (sb-ext:freeze-type type-environment))

(defun make-default-type-environment ()
  "Create a TYPE-ENVIRONMENT containing early types."
  (make-type-environment
   :data (avl:make-avl-map
          ;; Early Types
          ('coalton:Boolean
           (make-type-entry
            :name 'coalton:Boolean
            :source-name "Boolean"
            :runtime-type 'cl:boolean
            :type *boolean-type*
            :tyvars nil
            :variances nil
            :constructors '(coalton:True coalton:False)
            :explicit-repr '(:native cl:boolean)
            :enum-repr t
            :newtype nil
            :docstring "Either true or false, internally represented by `cl:t` and `cl:nil` respectively."))

          ('coalton:Unit
           (make-type-entry
            :name 'coalton:Unit
            :source-name "Unit"
            :runtime-type 'coalton-impl/constants:lisp-type-of-unit
            :type *unit-type*
            :tyvars nil
            :variances nil
            :constructors '(coalton:Unit)
            :explicit-repr :enum
            :enum-repr t
            :newtype nil
            :docstring "The \"unit\" type whose only member is the value `Unit`."))

          ('coalton:Char
           (make-type-entry
            :name 'coalton:Char
            :source-name "Char"
            :runtime-type 'cl:character
            :type *char-type*
            :tyvars nil
            :variances nil
            :constructors nil
            :explicit-repr '(:native cl:character)
            :enum-repr nil
            :newtype nil
            :docstring "A character represented by a Common Lisp `cl:character`."))

          ('coalton:Integer
           (make-type-entry
            :name 'coalton:Integer
            :source-name "Integer"
            :runtime-type 'cl:integer
            :type *integer-type*
            :tyvars nil
            :variances nil
            :constructors nil
            :explicit-repr '(:native cl:integer)
            :enum-repr nil
            :newtype nil
            :docstring "Integer of unbounded size. Represented by a Common Lisp `cl:integer`."))

          ('coalton:F32
           (make-type-entry
            :name 'coalton:F32
            :source-name "F32"
            :runtime-type 'cl:single-float
            :type *single-float-type*
            :tyvars nil
            :variances nil
            :constructors nil
            :explicit-repr '(:native cl:single-float)
            :enum-repr nil
            :newtype nil
            :docstring "Single-precision floating point number (32 bits in size). Represented by a Common Lisp `cl:single-float`."))

          ('coalton:F64
           (make-type-entry
            :name 'coalton:F64
            :source-name "F64"
            :runtime-type 'cl:double-float
            :type *double-float-type*
            :tyvars nil
            :variances nil
            :constructors nil
            :explicit-repr '(:native cl:double-float)
            :enum-repr nil
            :newtype nil
            :docstring "Double-precision floating point number (64 bits in size). Represented by a Common Lisp `cl:double-float`."))

          ('coalton:String
           (make-type-entry
            :name 'coalton:String
            :source-name "String"
            :runtime-type 'cl:string
            :type *string-type*
            :tyvars nil
            :variances nil
            :constructors nil
            :explicit-repr '(:native cl:string)
            :enum-repr nil
            :newtype nil
            :docstring "String of characters. Represented by Common Lisp `cl:string`."))

          ('coalton:Fraction
           (make-type-entry
            :name 'coalton:Fraction
            :source-name "Fraction"
            :runtime-type 'cl:rational
            :type *fraction-type*
            :tyvars nil
            :variances nil
            :constructors nil
            :explicit-repr '(:native cl:rational)
            :enum-repr nil
            :newtype nil
            :docstring "A ratio of integers always in reduced form. Represented by a Common Lisp `cl:rational`."))

          ('coalton:Arrow
           (make-type-entry
            :name 'coalton:Arrow
            :source-name "Arrow"
            :runtime-type nil
            :type *arrow-type*
            :tyvars nil
            :variances '(:contravariant :covariant)
            :constructors nil
            :explicit-repr nil
            :enum-repr nil
            :newtype nil
            :docstring "A named constructor for function types. `Arrow :a :b` is equivalent to `:a -> :b`."))

          ('coalton:List
           (make-type-entry
            :name 'coalton:List
            :source-name "List"
            :runtime-type 'cl:list
            :type *list-type*
            :tyvars (list (make-variable))
            :variances '(:covariant)
            :constructors '(coalton:Cons coalton:Nil)
            :explicit-repr '(:native cl:list)
            :enum-repr nil
            :newtype nil
            :docstring "Homogeneous list of objects. Represented as a typical Common Lisp chain of `cl:cons` (or `cl:nil`)."))

          ('coalton:Optional
           (make-type-entry
            :name 'coalton:Optional
            :source-name "Optional"
            :runtime-type 'cl:t
            :type *optional-type*
            :tyvars (list (make-variable))
            :variances '(:covariant)
            :constructors '(coalton:Some coalton:None)
            :explicit-repr '(:native cl:t)
            :enum-repr nil
            :newtype nil
            :docstring "A type that allows indicating the presence or absence of a value. The underlying representation does not allocate when a value is present (i.e., with `Some`).")))))

;;;
;;; Constructor environment
;;;

(defstruct constructor-entry
  (name            (util:required 'name)            :type symbol                         :read-only t)
  (source-name     nil                              :type (or null string)               :read-only t)
  (arity           (util:required 'arity)           :type alexandria:non-negative-fixnum :read-only t)
  (constructs      (util:required 'constructs)      :type symbol                         :read-only t)
  (classname       (util:required 'classname)       :type symbol                         :read-only t)
  (docstring       (util:required 'docstring)       :type (or string null)               :read-only t)

  ;; If this constructor constructs a compressed-repr type then
  ;; compressed-repr is the runtime value of this nullary constructor
  (compressed-repr (util:required 'compressed-repr) :type t                              :read-only t)
  (gadt-p          nil                              :type boolean                        :read-only t))

(defmethod source:docstring ((self constructor-entry))
  (constructor-entry-docstring self))

(defmethod make-load-form ((self constructor-entry) &optional env)
  (make-load-form-saving-slots self :environment env))

#+(and sbcl coalton-release)
(declaim (sb-ext:freeze-type constructor-entry))

(util:define-list-type constructor-entry-list constructor-entry-p)

(defstruct (constructor-environment (:include immutable-map)))

(defun make-default-constructor-environment ()
  "Create a TYPE-ENVIRONMENT containing early constructors"
  (make-constructor-environment
   :data (avl:make-avl-map
          ;; Early Constructors
          ('coalton:True
           (make-constructor-entry
            :name 'coalton:True
            :source-name "True"
            :arity 0
            :constructs 'coalton:Boolean
            :classname 'coalton::Boolean/True
            :docstring "Boolean `True`"
            :compressed-repr 't))

          ('coalton:False
           (make-constructor-entry
            :name 'coalton:False
            :source-name "False"
            :arity 0
            :constructs 'coalton:Boolean
            :classname 'coalton::Boolean/False
            :docstring "Boolean `False`"
            :compressed-repr 'nil))

          ('coalton:Unit
          (make-constructor-entry
            :name 'coalton:Unit
            :source-name "Unit"
            :arity 0
            :constructs 'coalton:Unit
            :classname 'coalton::Unit/Unit
            :docstring "`Unit` is the explicit one-value unit type, distinct from zero-value returns `()`."
            :compressed-repr coalton-impl/constants:+value-of-unit+))

          ('coalton:Cons
           (make-constructor-entry
            :name 'coalton:Cons
            :source-name "Cons"
            :arity 2
            :constructs 'coalton:List
            :classname nil
            :docstring "`Cons` represents a `List` containing a first element (`car`) and a nested `Cons` (`cdr`)."
            :compressed-repr 'nil))

          ('coalton:Nil
           (make-constructor-entry
            :name 'coalton:Nil
            :source-name "Nil"
            :arity 0
            :constructs 'coalton:List
            :classname nil
            :docstring "`Nil` represents an empty `List`."
            :compressed-repr 'nil))

          ('coalton:Some
           (make-constructor-entry
            :name 'coalton:Some
            :source-name "Some"
            :arity 1
            :constructs 'coalton:Optional
            :classname nil
            :docstring "`Some` expresses the presence of a meaningful value."
            :compressed-repr 'nil))

          ('coalton:None
           (make-constructor-entry
            :name 'coalton:None
            :source-name "None"
            :arity 0
            :constructs 'coalton:Optional
            :classname nil
            :docstring "`None` expresses the absence of a meaningful value."
            :compressed-repr 'nil)))))

#+(and sbcl coalton-release)
(declaim (sb-ext:freeze-type constructor-environment))

;;;
;;; Type alias environment
;;;

(defstruct type-alias-entry
  (name      (util:required 'name)      :type symbol           :read-only t)
  (source-name nil                      :type (or null string) :read-only t)
  (tyvars    (util:required 'tyvars)    :type tyvar-list       :read-only t)
  (type      (util:required 'type)      :type ty               :read-only t)
  (docstring (util:required 'docstring) :type (or null string) :read-only t))

(defmethod source:docstring ((self type-alias-entry))
  (type-alias-entry-docstring self))

(defmethod make-load-form ((self type-alias-entry) &optional env)
  (make-load-form-saving-slots self :environment env))

#+(and sbcl coalton-release)
(declaim (sb-ext:freeze-type type-alias-entry))

(util:define-list-type type-alias-entry-list type-alias-entry-p)

(defstruct (type-alias-environment (:include immutable-map)))

#+(and sbcl coalton-release)
(declaim (sb-ext:freeze-type type-alias-environment))

;;;
;;; Struct environment
;;;

(defstruct struct-field
  (name      (util:required 'name)      :type string            :read-only t)
  (type      (util:required 'type)      :type ty                :read-only t)
  (index     (util:required 'index)     :type fixnum            :read-only t)
  (docstring (util:required 'docstring) :type (or null string)  :read-only t))

(defmethod source:docstring ((self struct-field))
  (struct-field-docstring self))

(defmethod make-load-form ((self struct-field) &optional env)
  (make-load-form-saving-slots self :environment env))

(util:define-list-type struct-field-list struct-field-p)

(defun struct-field-accessor-name (name index)
  "Return the generated reader name for field INDEX of struct NAME."
  (declare (type symbol name)
           (type fixnum index)
           (values symbol &optional))
  (util:mksym (symbol-package name) name "/" name "-_" index))

(defstruct struct-entry
  (name      (util:required 'name)      :type symbol            :read-only t)
  (source-name nil                      :type (or null string)  :read-only t)
  (fields    (util:required 'fields)    :type struct-field-list :read-only t)
  (docstring (util:required 'docstring) :type (or null string)  :read-only t))

(defmethod source:docstring ((self struct-entry))
  (struct-entry-docstring self))

(defmethod make-load-form ((self struct-entry) &optional env)
  (make-load-form-saving-slots self :environment env))

(util:define-list-type struct-entry-list struct-entry-p)

(defun get-field (struct-entry name &key no-error)
  (or (some (lambda (field)
              (when (string-equal (struct-field-name field) name)
                field))
            (struct-entry-fields struct-entry))
      (unless no-error
        (util:coalton-bug "Unknown field ~S" name))))

(defstruct (struct-environment (:include immutable-map)))

;;;
;;; Class environment
;;;

(defstruct ty-class-method
  (name      (util:required 'name)      :type symbol           :read-only t)
  (type      (util:required 'type)      :type ty-scheme        :read-only t)
  ;; Class-head binders that should be in scope in instance method bodies
  ;; before any method-local explicit FORALL binders are introduced.
  (outer-tvars nil                       :type list             :read-only t)
  ;; Method-local explicit FORALL binders, kept in source order so instance
  ;; methods can preserve their scoped names when typechecking nested declares.
  (explicit-tvars nil                    :type list             :read-only t)
  (docstring (util:required 'docstring) :type (or null string) :read-only t))

(defmethod source:docstring ((self ty-class-method))
  (ty-class-method-docstring self))

(defmethod make-load-form ((self ty-class-method) &optional env)
  (make-load-form-saving-slots self :environment env))

(util:define-list-type ty-class-method-list ty-class-method-p)

(defstruct ty-class
  (name                (util:required 'name)                :type symbol              :read-only t)
  (source-name         nil                                  :type (or null string)    :read-only t)
  (predicate           (util:required 'predicate)           :type ty-predicate        :read-only t)
  (superclasses        (util:required 'superclasses)        :type ty-predicate-list   :read-only t)
  (class-variables     (util:required 'class-variables)     :type util:symbol-list    :read-only t)
  (fundeps             (util:required 'fundeps)             :type fundep-list         :read-only t)

  ;; Methods of the class containing the same tyvars in PREDICATE for
  ;; use in pretty printing
  (unqualified-methods (util:required 'unqualified-methods) :type ty-class-method-list :read-only t)
  (codegen-sym         (util:required 'codegen-sym)         :type symbol               :read-only t)
  (superclass-dict     (util:required 'superclass-dict)     :type list                 :read-only t)
  (superclass-map      (util:required 'superclass-map)      :type list                 :read-only t)
  (docstring           (util:required 'docstring)           :type (or null string)     :read-only t)
  (location            (util:required 'location)            :type source:location      :read-only t))

(defmethod source:location ((self ty-class))
  (ty-class-location self))

(defmethod source:docstring ((self ty-class))
  (ty-class-docstring self))

(defmethod make-load-form ((self ty-class) &optional env)
  (make-load-form-saving-slots self :environment env))

#+(and sbcl coalton-release)
(declaim (sb-ext:freeze-type ty-class))

(util:define-list-type ty-class-list ty-class-p)

(defmethod apply-substitution (subst-list (class ty-class))
  (declare (type substitution-list subst-list)
           (values ty-class &optional))
  (make-ty-class
   :name (ty-class-name class)
   :source-name (ty-class-source-name class)
   :predicate (apply-substitution subst-list (ty-class-predicate class))
   :superclasses (apply-substitution subst-list (ty-class-superclasses class))
   :class-variables (ty-class-class-variables class)
   :fundeps (ty-class-fundeps class)
   :unqualified-methods (mapcar (lambda (method)
                                  (make-ty-class-method :name (ty-class-method-name method)
                                                        :type (apply-substitution subst-list (ty-class-method-type method))
                                                        :outer-tvars (apply-substitution subst-list (ty-class-method-outer-tvars method))
                                                        :explicit-tvars (apply-substitution subst-list (ty-class-method-explicit-tvars method))
                                                        :docstring (ty-class-method-docstring method)))
                                (ty-class-unqualified-methods class))
   :codegen-sym (ty-class-codegen-sym class)
   :superclass-dict (mapcar (lambda (entry)
                              (cons (apply-substitution subst-list (car entry))
                                    (cdr entry)))
                            (ty-class-superclass-dict class))
   :superclass-map (ty-class-superclass-map class)
   :docstring (source:docstring class)
   :location (source:location class)))

(defstruct (class-environment (:include immutable-map)))

#+(and sbcl coalton-release)
(declaim (sb-ext:freeze-type class-environment))

;;;
;;; Fundep Environment
;;;

(defstruct (fundep-environment (:include immutable-map)))

#+(and sbcl coalton-release)
(declaim (sb-ext:freeze-type fundep-environment))

;;;
;;; Instance environment
;;;

(defstruct ty-class-instance
  (overlap-p               nil                                      :type boolean              :read-only t)
  (derived-p               nil                                      :type boolean              :read-only t)
  (constraints             (util:required 'constraints)             :type ty-predicate-list      :read-only t)
  (predicate               (util:required 'predicate)               :type ty-predicate           :read-only t)
  (codegen-sym             (util:required 'codegen-sym)             :type symbol                 :read-only t)
  (method-codegen-syms     (util:required 'method-codegen-syms)     :type util:symbol-list       :read-only t)
  (method-codegen-inline-p (util:required 'method-codegen-inline-p) :type list                   :read-only t)
  (docstring               (util:required 'docstring)               :type (or null string)       :read-only t)
  (location                nil                                      :type (or null source:location) :read-only t)
  ;; (HEAD . ORDERED-DICTIONARY-PARAMETERS). New declarations start with the
  ;; source context, then finalize it together before the environment is published.
  ;; NIL means missing metadata, not a nullary constructor (which stores (HEAD)).
  (dictionary-signature    nil :type ty-predicate-list))

(defun instance-dictionary-signature (instance)
  "Return the compiled head and ordered parameters, even for a nullary dictionary."
  (declare (type ty-class-instance instance)
           (values cons &optional))
  (let ((signature (and (slot-boundp instance 'dictionary-signature)
                        (ty-class-instance-dictionary-signature instance))))
    (unless (consp signature)
      (error "No compiled dictionary signature for ~S. Recompile its provider and clients."
             (ty-class-instance-predicate instance)))
    signature))

(defun instantiate-instance-context (instance pred)
  "Return the compiled dictionary parameters at the wanted instance head PRED."
  (let ((signature (instance-dictionary-signature instance)))
    ;; Context-only variables are local to this use of the instance, too.
    (when (cdr signature)
      (destructuring-bind (head . context) (fresh-preds signature)
        (apply-substitution (predicate-match head pred) context)))))

(defun same-function-shape-p (left right)
  (and (eq (function-ty-keyword-open-p left) (function-ty-keyword-open-p right))
       (= (length (function-ty-positional-input-types left)) (length (function-ty-positional-input-types right)))
       (= (length (function-ty-output-types left)) (length (function-ty-output-types right)))
       (equal (mapcar #'keyword-ty-entry-keyword (function-ty-keyword-input-types left))
              (mapcar #'keyword-ty-entry-keyword (function-ty-keyword-input-types right)))))

(defun type-children (ty)
  "Return the immediate child types of TY."
  (declare (type ty ty)
           (values ty-list &optional))
  (typecase ty
    (tapp
     (list (tapp-from ty) (tapp-to ty)))
    (function-ty
     (append (function-ty-positional-input-types ty)
             (mapcar #'keyword-ty-entry-type (function-ty-keyword-input-types ty))
             (function-ty-output-types ty)))
    (result-ty
     (result-ty-output-types ty))
    (forall-ty
     (append (mapcan (lambda (pred) (copy-list (ty-predicate-types pred)))
                     (forall-ty-predicates ty))
             (list (forall-ty-body ty))))
    (otherwise nil)))

(defun binder-captures-p (ty container)
  (declare (type ty ty container)
           (values boolean &optional))
  (and (forall-ty-p container)
       (not (null (intersection (type-variables ty)
                                (forall-ty-binders container)
                                :test #'ty=)))))

(defun type-height (ty &optional cache)
  (declare (type ty ty)
           (type (or null hash-table) cache)
           (values fixnum &optional))
  (let ((children (type-children ty)))
    (unless children
      (return-from type-height 1))
    (when cache
      (multiple-value-bind (cached foundp)
          (gethash ty cache)
        (when foundp
          (return-from type-height cached))))
    (let* ((cache (or cache (make-hash-table :test #'eq)))
           (height (1+ (loop :for child :in children
                             :maximize (type-height child cache)))))
      (setf (gethash ty cache) height)
      height)))

(defun predicate-height (pred &optional cache)
  (declare (type ty-predicate pred)
           (type (or null hash-table) cache)
           (values fixnum &optional))
  (let ((cache (or cache (make-hash-table :test #'eq))))
    (loop :for ty :in (ty-predicate-types pred)
          :maximize (type-height ty cache))))

(defun max-class-instance-head-height (env class &optional height-cache)
  (declare (type environment env)
           (type symbol class)
           (type (or null hash-table) height-cache)
           (values fixnum &optional))
  (let ((height-cache (or height-cache (make-hash-table :test #'eq)))
        (pending (list class))
        (visited nil)
        (max-height 0))
    (loop :while pending
          :for current := (pop pending)
          :unless (member current visited :test #'eq)
            :do (push current visited)
                (let ((class-entry (lookup-class env current :no-error t)))
                  (when class-entry
                    (dolist (super (ty-class-superclasses class-entry))
                      (push (ty-predicate-class super) pending))))
                (dolist (inst (lookup-class-instances env current :no-error t))
                  (setf max-height
                        (max max-height
                             (predicate-height (ty-class-instance-predicate inst)
                                               height-cache)))
                  (dolist (constraint (ty-class-instance-constraints inst))
                    (push (ty-predicate-class constraint) pending))
                  (dolist (constraint (cdr (instance-dictionary-signature inst)))
                    (push (ty-predicate-class constraint) pending))))
    max-height))

(defun type-proper-subterm-p (needle haystack &optional height-cache)
  "Does NEEDLE occur as a proper subterm of HAYSTACK?"
  (declare (type ty needle haystack)
           (type (or null hash-table) height-cache)
           (values boolean &optional))
  (let ((height-cache (or height-cache (make-hash-table :test #'eq))))
    (and (< (type-height needle height-cache) (type-height haystack height-cache))
         (not (binder-captures-p needle haystack))
         (some (lambda (child)
                 (or (ty= needle child)
                     (type-proper-subterm-p needle child height-cache)))
               (type-children haystack)))))

(defun predicate-arguments-proper-subterms-p (derived-pred container-pred)
  "Is every type argument of DERIVED-PRED a proper subterm of an argument of CONTAINER-PRED?"
  (declare (type ty-predicate derived-pred container-pred)
           (values boolean &optional))
  (let ((height-cache (make-hash-table :test #'eq)))
    (and (consp (ty-predicate-types derived-pred))
         (every (lambda (derived-arg)
                  (some (lambda (container-arg)
                          (type-proper-subterm-p derived-arg container-arg height-cache))
                        (ty-predicate-types container-pred)))
                (ty-predicate-types derived-pred)))))

(defun type-embeds-p (earlier later fixed-vars &optional height-cache)
  "Does EARLIER homeomorphically embed into LATER with FIXED-VARS kept distinct?"
  (declare (type ty earlier later)
           (type tyvar-list fixed-vars)
           (type (or null hash-table) height-cache)
           (values boolean &optional))
  (let ((memo (make-hash-table :test #'equal))
        (height-cache (or height-cache (make-hash-table :test #'eq))))
    (labels ((embeds-p (earlier later)
               (let ((key (cons earlier later)))
                 (multiple-value-bind (cached foundp)
                     (gethash key memo)
                   (when foundp
                     (return-from embeds-p cached))
                   (let ((earlier-height (type-height earlier height-cache))
                         (later-height (type-height later height-cache)))
                     (when (> earlier-height later-height)
                       (return-from embeds-p (setf (gethash key memo) nil)))
                     (setf (gethash key memo)
                           (or
                            ;; Diving: EARLIER embeds into an immediate child of LATER.
                            (and (not (binder-captures-p earlier later))
                                 (some (lambda (child) (embeds-p earlier child))
                                       (type-children later)))
                            ;; Coupling / leaf match at the root.
                            (typecase earlier
                              (tyvar
                               (and (tyvar-p later)
                                    (if (member earlier fixed-vars :test #'ty=)
                                        (ty= earlier later)
                                        (not (member later fixed-vars :test #'ty=)))))
                              ((or tycon tgen)
                               (ty= earlier later))
                              (tapp
                               (and (tapp-p later)
                                    (embeds-p (tapp-from earlier) (tapp-from later))
                                    (embeds-p (tapp-to earlier) (tapp-to later))))
                              (function-ty
                               (and (function-ty-p later)
                                    (same-function-shape-p earlier later)
                                    (every #'embeds-p
                                           (type-children earlier)
                                           (type-children later))))
                              (result-ty
                               (and (result-ty-p later)
                                    (= (length (result-ty-output-types earlier))
                                       (length (result-ty-output-types later)))
                                    (every #'embeds-p
                                           (result-ty-output-types earlier)
                                           (result-ty-output-types later))))
                              (forall-ty
                               (and (forall-ty-p later)
                                    (= (length (forall-ty-predicates earlier))
                                       (length (forall-ty-predicates later)))
                                    (call-with-aligned-forall-binders
                                     earlier later
                                     (lambda (qual1 qual2)
                                       (and (every (lambda (p1 p2)
                                                     (predicate-embeds-p p1 p2 fixed-vars height-cache))
                                                   (qualified-ty-predicates qual1)
                                                   (qualified-ty-predicates qual2))
                                            (embeds-p (qualified-ty-type qual1)
                                                      (qualified-ty-type qual2)))))))))))))))
      (embeds-p earlier later))))

(defun predicate-embeds-p (earlier later fixed-vars &optional height-cache)
  "Does EARLIER homeomorphically embed into LATER with FIXED-VARS kept distinct?"
  (declare (type ty-predicate earlier later)
           (type tyvar-list fixed-vars)
           (type (or null hash-table) height-cache)
           (values boolean &optional))
  (let ((height-cache (or height-cache (make-hash-table :test #'eq))))
    (and (eq (ty-predicate-class earlier)
             (ty-predicate-class later))
         (= (length (ty-predicate-types earlier))
            (length (ty-predicate-types later)))
         (every (lambda (a b) (type-embeds-p a b fixed-vars height-cache))
                (ty-predicate-types earlier)
                (ty-predicate-types later)))))

(defun predicate-key (pred fixed-vars sentinel)
  "Quantify variables in PRED not in FIXED-VARS to test equivalence up to renaming."
  (declare (type ty-predicate pred)
           (type tyvar-list fixed-vars)
           (type tyvar sentinel)
           (values ty-scheme &optional))
  (quantify (set-difference (type-variables pred) fixed-vars :test #'ty=)
            (qualify (list pred) sentinel)))

(defun superclass-view-key (pred)
  (list (ty-predicate-class pred) (ty-predicate-types pred) (ty-predicate-superclass-evidence pred)))

(defun distinct-superclass-predicates (env preds superclasses &key superclasses-first preserve-context)
  "Visit each distinct predicate and its actual fields once, in first-path order."
  (unless preds (return-from distinct-superclass-predicates nil))
  (let ((seen (make-hash-table :test #'equalp)) (ordered nil)
        (scoped (and preserve-context (some #'predicate-context preds))))
    (labels ((visit (p)
               (let* ((head (superclass-view-key p)) (key (if scoped (cons (predicate-context p) head) head)))
                 (unless (gethash key seen)
                   (setf (gethash key seen) t)
                   (unless superclasses-first (push p ordered))
                   (dolist (field (funcall superclasses (lookup-class env (ty-predicate-class p)) p))
                     (visit (if scoped (inherit-predicate-context p field) field)))
                   (when superclasses-first (push p ordered))))))
      (mapc #'visit preds))
    (nreverse ordered)))

(defun superclass-closure (env pred)
  "Return PRED and its distinct superclass views in declaration-path order."
  (declare (type environment env) (type ty-predicate pred) (values ty-predicate-list))
  (if (ty-class-superclasses (lookup-class env (ty-predicate-class pred)))
      (distinct-superclass-predicates env (list pred) #'context-superclasses)
      (list pred)))

(defun instance-superclass-obligations (env pred instance-context)
  "Instantiate and fundep-improve the direct superclass obligations of PRED."
  (declare (type environment env)
           (type ty-predicate pred)
           (type ty-predicate-list instance-context)
           (values ty-predicate-list &optional))
  (let* ((raw-supers (instantiate-superclasses
                      (lookup-class env (ty-predicate-class pred))
                      pred))
         (super-subs (when raw-supers
                       (handler-case
                           (nth-value 1 (solve-fundeps env (append raw-supers instance-context) nil))
                         (coalton-internal-type-error () nil)))))
    (apply-substitution super-subs raw-supers)))

(defun type-disagreement-height (left right height-cache)
  "Measure the remaining height mismatch after cancelling paired type structure.
This is a progress measure, not a test for type equality."
  (declare (type ty left right)
           (type hash-table height-cache)
           (values fixnum &optional))
  (let ((memo (make-hash-table :test #'equal)))
    (labels ((measure (left right)
               (let ((ls (type-children left))
                     (rs (type-children right)))
                 (cond
                   ((and ls (eq (class-of left) (class-of right)) (= (length ls) (length rs)))
                    (loop :for l :in ls :for r :in rs :maximize (distance l r)))
                   ((and (null ls) (null rs) (ty= left right)) 0)
                   (t (max (type-height left height-cache) (type-height right height-cache))))))
             (distance (left right)
               (if (eq left right)
                   0
                   (let ((key (cons left right)))
                     (or (gethash key memo)
                         (setf (gethash key memo) (measure left right)))))))
      (distance left right))))

(defun head-equality-distances (head pred height-cache)
  "One distance per repeated variable occurrence in HEAD; NIL if its operands
are not yet exposed in PRED. These observations guide search, never selection."
  (declare (type ty-predicate head pred)
           (type hash-table height-cache)
           (values list &optional))
  (let ((bindings nil)
        (distances nil))
    (labels ((visit (pattern ty)
               (cond
                 ((tyvar-p pattern)
                  (let ((first (assoc pattern bindings :test #'ty=)))
                    (if first
                        (push (and ty (cdr first)
                                   (type-disagreement-height (cdr first) ty height-cache))
                              distances)
                        (push (cons pattern ty) bindings))))
                 (t
                  (loop :with children := (and ty (type-children ty))
                        :for child :in (type-children pattern)
                        :do (visit child (pop children)))))))
      (mapc #'visit (ty-predicate-types head) (ty-predicate-types pred)))
    distances))

(defun instance-input-progress-p (instance pred ancestors height-cache)
  "Did the gap between any two carried inputs narrow since each visit in ANCESTORS?"
  (declare (type ty-class-instance instance)
           (type ty-predicate pred)
           (type ty-predicate-list ancestors)
           (type hash-table height-cache)
           (values boolean &optional))
  (destructuring-bind (head . parameters) (instance-dictionary-signature instance)
    (let ((carried (intersection (type-variables head) (type-variables parameters) :test #'ty=)))
      (when (cdr carried)
        (flet ((gaps (goal)
                 (let* ((inputs (apply-substitution (predicate-match head goal) carried))
                        (heights (mapcar (lambda (ty) (type-height ty height-cache)) inputs)))
                   ;; A prerequisite can move a carried input into a tested position.
                   ;; Keep both directions: trading places is different from moving
                   ;; farther apart on the same side.
                   (loop :for (h . rest) :on heights
                         :append (loop :for k :in rest
                                       :collect (max 0 (- h k))
                                       :collect (max 0 (- k h)))))))
          (let ((current (gaps pred)))
            (every (lambda (old) (some #'< current (gaps old))) ancestors)))))))

(defun instance-equality-progress-p (env instance pred stack height-cache)
  "Has a tested equality or one of its possible inputs improved on each prior visit?"
  (declare (type environment env)
           (type (or ty-class-instance symbol) instance)
           (type ty-predicate pred)
           (type list stack)
           (type hash-table height-cache)
           (values boolean &optional))
  (when (symbolp instance)
    (return-from instance-equality-progress-p nil))
  (let ((others (remove instance (lookup-class-instances env (ty-predicate-class pred)) :test #'eq)))
    (flet ((distances (goal)
             (loop :for other :in others
                   :append (head-equality-distances (ty-class-instance-predicate other)
                                                    goal height-cache)))
           (closer-p (new old)
             (and new (or (null old) (< new old)))))
      (let ((current (distances pred)))
        (when (some #'identity current)
          ;; Against each ancestor, at least one of a fixed number of nonnegative
          ;; distances must strictly decrease. A plateau alone is not progress.
          (let ((stalled (loop :for (old-inst . old) :in stack
                               :when (and (eq instance old-inst)
                                          (not (some #'closer-p current (distances old))))
                                 :collect old)))
            (or (null stalled)
                (instance-input-progress-p instance pred stalled height-cache))))))))

(defun instance-recursion-blocked-p (env instance pred stack fixed-vars max-given-height
                                     &optional height-cache)
  "Stop on a repeated goal, or on growth with no progress around the cycle."
  (declare (type environment env)
           (type (or ty-class-instance symbol) instance)
           (type ty-predicate pred)
           (type list stack)
           (type tyvar-list fixed-vars)
           (type fixnum max-given-height)
           (type (or null hash-table) height-cache)
           (values boolean &optional))
  (unless (assoc instance stack)
    (return-from instance-recursion-blocked-p nil))
  (let* ((height-cache (or height-cache (make-hash-table :test #'eq)))
         (sentinel (make-variable))
         (key (predicate-key pred fixed-vars sentinel))
         (height (predicate-height pred height-cache)))
    (or (loop :for (old-inst . old) :in stack
              :thereis (and (eq instance old-inst)
                            (ty-scheme= key (predicate-key old fixed-vars sentinel))))
        (and (> height (+ max-given-height
                          (if (symbolp instance)
                              0
                              (max-class-instance-head-height env (ty-predicate-class pred)
                                                              height-cache))))
             (loop :for (old-inst . old) :in stack
                   :thereis (and (eq instance old-inst)
                                 (> height (predicate-height old height-cache))
                                 (predicate-embeds-p old pred fixed-vars height-cache)))
             ;; A different class on this path may be approaching its base
             ;; case. Check every step back to the last use of INSTANCE.
             (loop :for ((inst . goal) . history) :on (acons instance pred stack)
                   :never (instance-equality-progress-p env inst goal history height-cache)
                   :until (eq (caar history) instance))))))

(defstruct expansion-frame
  (depth            0                         :type fixnum            :read-only t)
  (pred             (util:required 'pred)     :type ty-predicate      :read-only t)
  (key              (util:required 'key)      :type ty-scheme         :read-only t)
  (instance         (util:required 'instance) :type ty-class-instance :read-only t)
  (constraint-index nil                       :type (or null fixnum)  :read-only t))

#+(and sbcl coalton-release)
(declaim (sb-ext:freeze-type expansion-frame))

(defun valid-derived-cycle-p (prior pred key stack)
  "Return T when revisiting PRIOR at PRED closes a structural cycle of derived datatype instances."
  (declare (type expansion-frame prior)
           (type ty-predicate pred)
           (type ty-scheme key)
           (type list stack)
           (values boolean &optional))
  (flet ((derived-frame-p (frame)
           (ty-class-instance-derived-p (expansion-frame-instance frame))))
    (when (ty-scheme= key (expansion-frame-key prior))
      (let* ((cycle-frames (ldiff stack (cdr (member prior stack :test #'eq))))
             (last-derived (find-if #'derived-frame-p cycle-frames :from-end t))
             (initial-derived-pred (and last-derived
                                        (if (eq last-derived prior)
                                            pred
                                            (expansion-frame-pred last-derived)))))
        (when initial-derived-pred
          (loop :with target-derived-pred := initial-derived-pred
                :for frame :in cycle-frames
                :do (cond
                      ((derived-frame-p frame)
                       (setf target-derived-pred (expansion-frame-pred frame)))
                      ((not (predicate-arguments-proper-subterms-p
                             target-derived-pred
                             (expansion-frame-pred frame)))
                       (return nil)))
                :finally (return t)))))))

(defun expand-context (context env &optional root-instance)
  "Choose dictionary parameters for a new instance in its defining environment."
  (declare (type ty-predicate-list context)
           (type environment env)
           (type (or null ty-class-instance) root-instance)
           (values ty-predicate-list &optional))
  (unless context
    (return-from expand-context nil))

  ;; Derived instances on recursive datatypes synthesize field constraints that
  ;; cycle back to the derived heads. User-written circular or growing
  ;; prerequisites are not evidence and must remain obligations.
  (let* ((root-pred (and root-instance (ty-class-instance-predicate root-instance)))
         (fixed-vars (type-variables (if root-pred
                                         (cons root-pred context)
                                         context)))
         (sentinel (make-variable)))
    (labels ((find-matching-frame (instance constraint-index pred key stack)
               (or (find-if (lambda (frame)
                              (and (eq instance (expansion-frame-instance frame))
                                   (ty-scheme= key (expansion-frame-key frame))))
                            stack)
                   (find-if (lambda (frame)
                              (and (eq instance (expansion-frame-instance frame))
                                   (or (null (expansion-frame-constraint-index frame))
                                       (null constraint-index)
                                       (= constraint-index (expansion-frame-constraint-index frame)))
                                   (predicate-embeds-p (expansion-frame-pred frame) pred fixed-vars)))
                            stack)))
             (retain-at (prior depth stack pred)
               (let ((retain-depth (max 1 (expansion-frame-depth prior))))
                 (if (= depth retain-depth)
                     (list pred)
                     (throw (find retain-depth stack :key #'expansion-frame-depth :test #'=)
                            nil))))
             (expand (pred stack depth constraint-index)
               (let* ((key (predicate-key pred fixed-vars sentinel))
                      (instance (lookup-class-instance env pred :no-error t)))
                 (unless instance
                   (let ((root-prior (and (> depth 1)
                                          root-instance
                                          (predicate-subsumes-p root-pred pred)
                                          (find-matching-frame root-instance constraint-index pred key stack))))
                     (return-from expand
                       (if root-prior
                           (retain-at root-prior depth stack pred)
                           (list pred)))))
                 (let ((prior (find-matching-frame instance constraint-index pred key stack)))
                   (when prior
                     (when (valid-derived-cycle-p prior pred key stack)
                       (return-from expand nil))
                     (return-from expand (retain-at prior depth stack pred)))
                   (let* ((frame (make-expansion-frame
                                  :depth depth
                                  :pred pred
                                  :key key
                                  :instance instance
                                  :constraint-index constraint-index))
                          (next-stack (cons frame stack))
                          (required-preds (instantiate-instance-context instance pred))
                          (super-preds (instance-superclass-obligations env pred required-preds))
                          (given-supers (when super-preds
                                          (mapcan (lambda (p) (superclass-closure env p))
                                                  required-preds))))
                     (catch frame
                       ;; A candidate instance cannot discharge PRED if building its
                       ;; own superclass dictionaries cycles back into STACK.
                       (dolist (super super-preds)
                         (unless (member super given-supers :test #'type-predicate=)
                           (expand super next-stack (1+ depth) nil)))
                       (return-from expand
                         (loop :for required :in required-preds
                               :for child-index :from 0
                               :for next-index := (if (ty-class-instance-derived-p instance)
                                                      child-index
                                                      (or constraint-index child-index))
                               :append (expand required next-stack (1+ depth) next-index))))
                     (list pred))))))
      (let ((initial-stack
              (when root-instance
                (list (make-expansion-frame
                       :depth 0
                       :pred root-pred
                       :key (predicate-key root-pred fixed-vars sentinel)
                       :instance root-instance
                       :constraint-index nil)))))
        (remove-duplicates
         (loop :for pred :in context
               :for top-index :from 0
               :append (expand pred initial-stack 1 top-index))
         :test #'type-predicate=)))))

(defun finalize-instance-signatures (instances env)
  ;; Expand the whole batch before installing any signature, so forward
  ;; references and recursive derived instances do not depend on source order.
  (let ((contexts (loop :for instance :in instances
                        :collect (expand-context (ty-class-instance-constraints instance)
                                                 env
                                                 instance))))
    (loop :for instance :in instances
          :for context :in contexts
          :do (setf (ty-class-instance-dictionary-signature instance)
                    (cons (ty-class-instance-predicate instance) context)))))

(defmethod source:docstring ((self ty-class-instance))
  (ty-class-instance-docstring self))

(defmethod source:location ((self ty-class-instance))
  (ty-class-instance-location self))

(defmethod make-load-form ((self ty-class-instance) &optional env)
  (make-load-form-saving-slots self :environment env))

#+(and sbcl coalton-release)
(declaim (sb-ext:freeze-type ty-class-instance))

(util:define-list-type ty-class-instance-list ty-class-instance-p)

#+(and sbcl coalton-release)
(declaim (sb-ext:freeze-type ty-class-instance-list))

(defmethod apply-substitution (subst-list (instance ty-class-instance))
  (declare (type substitution-list subst-list)
           (values ty-class-instance &optional))
  (let ((signature (apply-substitution subst-list (instance-dictionary-signature instance))))
    (make-ty-class-instance
     :overlap-p (ty-class-instance-overlap-p instance)
     :derived-p (ty-class-instance-derived-p instance)
     :constraints (apply-substitution subst-list (ty-class-instance-constraints instance))
     :predicate (car signature)
     :dictionary-signature signature
     :codegen-sym (ty-class-instance-codegen-sym instance)
     :method-codegen-syms (ty-class-instance-method-codegen-syms instance)
     :method-codegen-inline-p (ty-class-instance-method-codegen-inline-p instance)
     :docstring (ty-class-instance-docstring instance)
     :location (ty-class-instance-location instance))))

(defstruct instance-environment
  ;; Compiled choices, indexed by class. Kept in the persistent environment so
  ;; failed compilation or FASL loading cannot partially install assumptions.
  (selections   (make-immutable-listmap) :type immutable-listmap :read-only t)
  (instances    (make-immutable-listmap) :type immutable-listmap :read-only t)
  (codegen-syms (make-immutable-map)     :type immutable-map     :read-only t))

#+(and sbcl coalton-release)
(declaim (sb-ext:freeze-type instance-environment))

;;;
;;; Function environment
;;;
;;; A function's ABI layout tree describes how each logical Coalton parameter or
;;; return type is lowered into physical worker parameters or return values:
;;;
;;;   - ABI-LEAF:        Passed or returned as a single value without structural
;;;                      unpacking (e.g., scalars, functions, lists, type variables,
;;;                      or composite parameters that escape as whole values).
;;;   - ABI-PRODUCT:     A single-constructor product type (`define-struct` or
;;;                      single-constructor `define-type` such as `Tuple`) flattened
;;;                      into its constituent field layouts.
;;;   - ABI-SUM:         A non-recursive multi-constructor sum return type (such as
;;;                      `Optional` or `Result`) returned as `(values tag slot_0 ...)`
;;;                      where variants share payload slots of identical type.
;;;   - ABI-MULTI-VALUE: An explicit multi-output return pack (`A * B -> C * D` or
;;;                      `Void`) lowered to the concatenation of its component layouts.

(defstruct abi-leaf
  "An ABI layout node representing a single unsplit value of Coalton type TYPE."
  (type (util:required 'type) :type ty :read-only t))

(defmethod make-load-form ((self abi-leaf) &optional env)
  (make-load-form-saving-slots self :environment env))

#+(and sbcl coalton-release)
(declaim (sb-ext:freeze-type abi-leaf))

(defstruct abi-product
  "An ABI layout node representing a single-constructor product type flattened
into its constituent field layouts."
  ;; The logical Coalton type of the product (e.g., `(Tuple U64 F64)`).
  (type        (util:required 'type)        :type ty     :read-only t)
  ;; The single constructor symbol that builds this product (e.g., `coalton:Tuple`).
  (constructor (util:required 'constructor) :type symbol :read-only t)
  ;; The type constructor name (e.g., `coalton:Tuple`).
  (type-name   (util:required 'type-name)   :type symbol :read-only t)
  ;; Ordered list of child ABI layout nodes, one per constructor field.
  (fields      (util:required 'fields)      :type list   :read-only t))

(defmethod make-load-form ((self abi-product) &optional env)
  (make-load-form-saving-slots self :environment env))

#+(and sbcl coalton-release)
(declaim (sb-ext:freeze-type abi-product))

(defstruct abi-sum-variant
  "Metadata for one constructor variant within an unpacked ABI-SUM return layout."
  ;; The constructor symbol for this variant (e.g., `coalton:Some` or `coalton:None`).
  (constructor   (util:required 'constructor)   :type symbol :read-only t)
  ;; The runtime discriminant value emitted in the leading tag return slot:
  ;; `'coalton:True` / `'coalton:False` for 2-variant sums, or a 0-based `UFix`
  ;; integer index for 3-to-8-variant sums.
  (tag-value     (util:required 'tag-value)     :type t      :read-only t)
  ;; ABI layout nodes for the constructor's fields (each `abi-leaf` or `abi-product`).
  (field-layouts (util:required 'field-layouts) :type list   :read-only t)
  ;; 0-based indices into the parent `abi-sum-payload-types` vector indicating
  ;; which shared return payload slots hold this variant's flattened leaf values.
  (slot-indices  (util:required 'slot-indices)  :type list   :read-only t))

(defmethod make-load-form ((self abi-sum-variant) &optional env)
  (make-load-form-saving-slots self :environment env))

#+(and sbcl coalton-release)
(declaim (sb-ext:freeze-type abi-sum-variant))

(defstruct abi-sum
  "An ABI layout node for a multi-constructor sum return type lowered to
`(cl:values tag payload_0 ... payload_{m-1})`."
  ;; The logical Coalton sum type (e.g., `(Optional U64)` or `(Result Err (Tuple A B))`).
  (type          (util:required 'type)          :type ty     :read-only t)
  ;; The type constructor name (e.g., `coalton:Optional`).
  (type-name     (util:required 'type-name)     :type symbol :read-only t)
  ;; Coalton type of the discriminant return value (`Boolean` for 2 variants, `UFix` for 3..8).
  (tag-type      (util:required 'tag-type)      :type ty     :read-only t)
  ;; Flat list of concrete leaf Coalton types for the shared payload return slots.
  ;; Variants with identical leaf types reuse the same slot index.
  (payload-types (util:required 'payload-types) :type list   :read-only t)
  ;; Ordered list of `abi-sum-variant` descriptors, one per constructor of `type-name`.
  (variants      (util:required 'variants)      :type list   :read-only t))

(defmethod make-load-form ((self abi-sum) &optional env)
  (make-load-form-saving-slots self :environment env))

#+(and sbcl coalton-release)
(declaim (sb-ext:freeze-type abi-sum))

(defstruct abi-multi-value
  "An ABI layout node for an explicit multi-output function return (`result-ty`)."
  ;; The logical `result-ty` of the function.
  (type       (util:required 'type)       :type ty   :read-only t)
  ;; Ordered list of child ABI layout nodes, one per output in `result-ty-output-types`
  ;; (empty for `Void` / zero-value returns).
  (components (util:required 'components) :type list :read-only t))

(defmethod make-load-form ((self abi-multi-value) &optional env)
  (make-load-form-saving-slots self :environment env))

#+(and sbcl coalton-release)
(declaim (sb-ext:freeze-type abi-multi-value))

(defstruct entrypoint-spec
  "Specification of one compiled worker entrypoint (e.g., `F%UNPACKED` or `F%UNBOXED`)
associated with a top-level Coalton function."
  ;; Calling convention keyword for this worker (e.g., `:unpacked` or `:unboxed`).
  (convention    (util:required 'convention)    :type keyword :read-only t)
  ;; The Common Lisp function symbol bound to this worker entrypoint.
  (symbol        (util:required 'symbol)        :type symbol  :read-only t)
  ;; Total number of flattened positional parameters accepted by `symbol`.
  (arity         (util:required 'arity)         :type fixnum  :read-only t)
  ;; List of ABI layout nodes corresponding 1-to-1 with the canonical function's
  ;; positional parameters (including leading typeclass dictionary parameters).
  (input-layouts (util:required 'input-layouts) :type list    :read-only t)
  ;; ABI layout node describing how the canonical return value is unmarshaled.
  (output-layout (util:required 'output-layout) :type t       :read-only t)
  ;; Physical `function-ty` of the worker after flattening inputs and outputs.
  (function-type (util:required 'function-type) :type ty      :read-only t))

(defmethod make-load-form ((self entrypoint-spec) &optional env)
  (make-load-form-saving-slots self :environment env))

#+(and sbcl coalton-release)
(declaim (sb-ext:freeze-type entrypoint-spec))

(defstruct function-env-entry
  "Environment record for a compiled top-level Coalton function or instance method."
  ;; Canonical function symbol (always bound to the `:lisp` boxed entrypoint).
  (name               (util:required 'name)     :type symbol  :read-only t)
  ;; Positional arity of the canonical `:lisp` entrypoint (including dictionaries).
  (arity              (util:required 'arity)    :type fixnum  :read-only t)
  ;; True when the function was declared `(inline)`.
  (inline-p           (util:required 'inline-p) :type boolean :read-only t)
  ;; Highest-priority calling convention available for this function
  ;; (`:lisp`, `:unpacked`, or `:unboxed`).
  (primary-convention ':lisp                    :type keyword :read-only t)
  ;; List of specialized `entrypoint-spec`s generated for this function, ordered
  ;; from lowest to highest priority (excluding the canonical `:lisp` entrypoint).
  (entrypoints        nil                       :type list    :read-only t)
  ;; Unoptimized codegen wrapper, including defaults, for compiling direct calls.
  (keyword-template   nil                                     :read-only t)
  ;; When executable lowering fixed a polymorphic keyword target, keep the
  ;; earlier IR for callers that may specialize it differently.
  (reusable-code      nil                                     :read-only t))

(defmethod make-load-form ((self function-env-entry) &optional env)
  (make-load-form-saving-slots self :environment env))

#+(and sbcl coalton-release)
(declaim (sb-ext:freeze-type function-env-entry))

(util:define-list-type function-env-entry-list function-env-entry-p)

(defstruct (function-environment (:include immutable-map)))

#+(and sbcl coalton-release)
(declaim (sb-ext:freeze-type function-environment))

;;;
;;; Name environment
;;;

(defstruct name-entry
  (name      (util:required 'name)      :type symbol                               :read-only t)
  (type      (util:required 'type)      :type (member :value :method :constructor) :read-only t)
  (docstring (util:required 'docstring) :type (or null string)                     :read-only t)
  (location  (util:required 'location)  :type source:location                      :read-only t))

(defmethod source:location ((self name-entry))
  (name-entry-location self))

(defmethod source:docstring ((self name-entry))
  (name-entry-docstring self))

(defmethod make-load-form ((self name-entry) &optional env)
  (make-load-form-saving-slots self :environment env))

#+(and sbcl coalton-release)
(declaim (sb-ext:freeze-type name-entry))

(defstruct (name-environment (:include immutable-map)))

#+(and sbcl coalton-release)
(declaim (sb-ext:freeze-type name-environment))

;;;
;;; Method Inline environment
;;;

(defstruct (method-inline-environment (:include immutable-map)))

#+(and sbcl coalton-release)
(declaim (sb-ext:freeze-type method-inline-environment))

;;;
;;; Code environment
;;;

(defstruct (code-environment (:include immutable-map)))

#+(and sbcl coalton-release)
(declaim (sb-ext:freeze-type code-environment))

;;;
;;; Specialization Environment
;;;

(defstruct specialization-entry
  (from (util:required 'from)   :type symbol :read-only t)
  (to (util:required 'to)       :type symbol :read-only t)
  (to-ty (util:required 'to-ty) :type ty     :read-only t))

(defmethod make-load-form ((self specialization-entry) &optional env)
  (make-load-form-saving-slots self :environment env))

(util:define-list-type specialization-entry-list specialization-entry-p)

(defstruct (specialization-environment (:include immutable-listmap)))

;;;
;;; Source name environment
;;;
;; maps the names of user-defined functions to a list of their user-supplied parameter names, for
;; documentation generation.

(defstruct (source-name-environment (:include immutable-map)))

;;;
;;; Environment
;;;

(defmacro define-environment (&rest sub-environments)
  "Define the environment structure, default constructor, and copy-with updater.
Each sub-environment names its slot and type, optionally followed by a default
constructor instead of MAKE-<name>."
  (let ((slots
          (loop :for specification :in sub-environments
                :for (name constructor) := (alexandria:ensure-list specification)
                :collect (list name
                               (alexandria:make-keyword name)
                               (util:mksym (symbol-package name) "ENVIRONMENT-" name)
                               (or constructor
                                   (util:mksym (symbol-package name) "MAKE-" name))))))
    `(progn
       (defstruct environment
         ,@(loop :for (name) :in slots
                 :collect `(,name (util:required ',name) :type ,name :read-only t)))
       (defun make-default-environment ()
         (declare (values environment))
         (make-environment
          ,@(loop :for (name keyword accessor constructor) :in slots
                  :append `(,keyword (,constructor)))))
       (defun update-environment
           (env &key
                  ,@(loop :for (name keyword accessor) :in slots
                          :collect `(,name (,accessor env))))
         (declare (type environment env)
                  ,@(loop :for (name) :in slots
                          :collect `(type ,name ,name))
                  (values environment))
         (make-environment
          ,@(loop :for (name keyword) :in slots
                  :append `(,keyword ,name)))))))

(define-environment
  value-environment
  (type-environment make-default-type-environment)
  (constructor-environment make-default-constructor-environment)
  type-alias-environment
  struct-environment
  class-environment
  fundep-environment
  instance-environment
  function-environment
  name-environment
  method-inline-environment
  code-environment
  specialization-environment
  source-name-environment)

(defmethod print-object ((env environment) stream)
  (declare (type stream stream)
           (type environment env))
  (print-unreadable-object (env stream :type t :identity t)))


(defmethod make-load-form ((self environment) &optional env)
  (make-load-form-saving-slots self :environment env))

#+(and sbcl coalton-release)
(declaim (sb-ext:freeze-type environment))

;;;
;;; Methods
;;;

(defmethod apply-substitution (subst-list (env environment))
  (declare (type substitution-list subst-list)
           (type environment env)
           (values environment &optional))
  (update-environment env
                      :value-environment
                      (apply-substitution
                       subst-list
                       (environment-value-environment env))))

(defmethod type-variables ((env environment))
  (type-variables (environment-value-environment env)))

(defun max-type-variable-id (objects)
  "Return the greatest tyvar ID in a sequence of typechecker objects, or -1.
Scan shared structures only once."
  (declare (type sequence objects)
           (values fixnum &optional))
  (let ((max-id -1)
        (visited (make-hash-table :test #'eq)))
    (labels ((scan (object)
               (when (gethash object visited)
                 (return-from scan nil))
               (setf (gethash object visited) t)
               (typecase object
                 (null nil)
                 (tyvar
                  (setf max-id (max max-id (tyvar-id object)))
                  (scan (ty-alias object)))
                 (tycon
                  (scan (ty-alias object)))
                 (tgen
                  (scan (ty-alias object)))
                 (tapp
                  (scan (ty-alias object))
                  (scan (tapp-from object))
                  (scan (tapp-to object)))
                 (keyword-ty-entry
                  (scan (keyword-ty-entry-type object)))
                 (function-ty
                  (scan (ty-alias object))
                  (scan (function-ty-positional-input-types object))
                  (scan (function-ty-keyword-input-types object))
                  (scan (function-ty-origin object))
                  (scan (function-ty-output-types object)))
                 (result-ty
                  (scan (ty-alias object))
                  (scan (result-ty-output-types object)))
                 (forall-ty
                  (scan (ty-alias object))
                  (scan (forall-ty-binders object))
                  (scan (forall-ty-type object)))
                 (qualified-ty
                  (scan (qualified-ty-predicates object))
                  (scan (qualified-ty-type object)))
                 (ty-predicate
                  (scan (ty-predicate-types object))
                  (scan (ty-predicate-superclass-evidence object)))
                 (ty-scheme
                  (scan (ty-scheme-type object)))
                 (type-entry
                  (scan (type-entry-runtime-type object))
                  (scan (type-entry-type object))
                  (scan (type-entry-tyvars object)))
                 (type-alias-entry
                  (scan (type-alias-entry-type object))
                  (scan (type-alias-entry-tyvars object)))
                 (struct-field
                  (scan (struct-field-type object)))
                 (struct-entry
                  (scan (struct-entry-fields object)))
                 (ty-class-method
                  (scan (ty-class-method-type object))
                  (scan (ty-class-method-outer-tvars object))
                  (scan (ty-class-method-explicit-tvars object)))
                 (ty-class
                  (scan (ty-class-predicate object))
                  (scan (ty-class-superclasses object))
                  (scan (ty-class-unqualified-methods object))
                  (scan (ty-class-superclass-dict object)))
                 (ty-class-instance
                  (scan (ty-class-instance-constraints object))
                  (scan (instance-dictionary-signature object)))
                 (instance-environment
                  (scan (instance-environment-instances object))
                  (scan (instance-environment-selections object)))
                 (specialization-entry
                  (scan (specialization-entry-to-ty object)))
                 (abi-leaf
                  (scan (abi-leaf-type object)))
                 (abi-product
                  (scan (abi-product-type object))
                  (scan (abi-product-fields object)))
                 (abi-sum-variant
                  (scan (abi-sum-variant-field-layouts object)))
                 (abi-sum
                  (scan (abi-sum-type object))
                  (scan (abi-sum-tag-type object))
                  (scan (abi-sum-payload-types object))
                  (scan (abi-sum-variants object)))
                 (abi-multi-value
                  (scan (abi-multi-value-type object))
                  (scan (abi-multi-value-components object)))
                 (entrypoint-spec
                  (scan (entrypoint-spec-input-layouts object))
                  (scan (entrypoint-spec-output-layout object))
                  (scan (entrypoint-spec-function-type object)))
                 (function-env-entry
                  (scan (function-env-entry-entrypoints object))
                  (when (function-env-entry-keyword-template object)
                    (scan (type-variables (function-env-entry-keyword-template object))))
                  (when (function-env-entry-reusable-code object)
                    (scan (type-variables (function-env-entry-reusable-code object)))))
                 (immutable-map
                  (do-immutable-map (_ value object)
                    (declare (ignore _))
                    (scan value)))
                 (immutable-listmap
                  (avl:do-avl (_ value (immutable-listmap-data object))
                    (declare (ignore _))
                    (scan value)))
                 (environment
                  (scan (environment-value-environment object))
                  (scan (environment-type-environment object))
                  (scan (environment-constructor-environment object))
                  (scan (environment-type-alias-environment object))
                  (scan (environment-struct-environment object))
                  (scan (environment-class-environment object))
                  (scan (environment-instance-environment object))
                  (scan (environment-function-environment object))
                  (scan (environment-specialization-environment object)))
                 (cons
                  (scan (car object))
                  (scan (cdr object)))
                 (simple-vector
                  (map nil #'scan object))
                 (t nil))))
      (map nil #'scan objects))
    max-id))

(defun synchronize-type-variable-counter (env)
  "Advance `*next-variable-id*` past tyvar IDs in a restored environment.
Older compiled updates call this after replay. New updates carry their own bound."
  (declare (type environment env)
           (values null &optional))
  (ensure-next-variable-id-at-least (max-type-variable-id (list env))))

(defun extract-delivery-metadata (env)
  "Extract compact runtime source-name maps and Coalton symbol sets from ENV
before compiler metadata is stripped.

Returns four EQ hash tables:
  1. TYPE-SOURCE-NAMES: type symbol -> source-cased name (only when differing from SYMBOL-NAME)
  2. CLASS-SOURCE-NAMES: class symbol -> source-cased name (only when differing from SYMBOL-NAME)
  3. COALTON-SYMBOLS: set of Coalton-defined symbols across all packages
  4. COALTON-TYPE-NAMES: set of Coalton-defined Lisp type/struct/class names"
  (declare (type environment env)
           (values hash-table hash-table hash-table hash-table &optional))
  (let ((type-source-names (make-hash-table :test #'eq))
        (class-source-names (make-hash-table :test #'eq))
        (coalton-symbols (make-hash-table :test #'eq))
        (coalton-type-names (make-hash-table :test #'eq)))
    (flet ((record-symbol (sym)
             (when (symbolp sym)
               (setf (gethash sym coalton-symbols) t)))
           (record-type-name (sym)
             (when (symbolp sym)
               (setf (gethash sym coalton-symbols) t
                     (gethash sym coalton-type-names) t))))
      (do-immutable-map (sym entry (environment-name-environment env))
        (declare (ignore entry))
        (record-symbol sym))

      (do-immutable-map (sym entry (environment-value-environment env))
        (declare (ignore entry))
        (record-symbol sym))

      (do-immutable-map (sym entry (environment-function-environment env))
        (record-symbol sym)
        (dolist (spec (function-env-entry-entrypoints entry))
          (record-symbol (entrypoint-spec-symbol spec))))

      (do-immutable-map (sym entry (environment-type-environment env))
        (record-type-name sym)
        (let ((source-name (type-entry-source-name entry)))
          (when (and source-name
                     (not (string= source-name (symbol-name sym))))
            (setf (gethash sym type-source-names) source-name)))
        (dolist (ctor (type-entry-constructors entry))
          (record-symbol ctor)))

      (do-immutable-map (sym entry (environment-constructor-environment env))
        (record-symbol sym)
        (let ((classname (constructor-entry-classname entry)))
          (when classname
            (record-type-name classname)
            (let ((pkg (symbol-package classname)))
              (when pkg
                (loop :for i :from 0
                      :for reader := (find-symbol (format nil "~A-_~D" (symbol-name classname) i) pkg)
                      :while reader
                      :do (record-symbol reader)))))))

      (do-immutable-map (sym entry (environment-struct-environment env))
        (record-type-name sym)
        (let ((pkg (symbol-package sym)))
          (when pkg
            (dolist (field (struct-entry-fields entry))
              (let ((accessor (find-symbol (format nil "~A/~A-_~D"
                                                   (symbol-name sym)
                                                   (symbol-name sym)
                                                   (struct-field-index field))
                                           pkg)))
                (when accessor
                  (record-symbol accessor)))))))

      (do-immutable-map (sym entry (environment-class-environment env))
        (record-symbol sym)
        (let ((source-name (ty-class-source-name entry)))
          (when (and source-name
                     (not (string= source-name (symbol-name sym))))
            (setf (gethash sym class-source-names) source-name)))
        (let* ((codegen-sym (ty-class-codegen-sym entry))
               (pkg (and codegen-sym (symbol-package codegen-sym))))
          (when codegen-sym
            (record-type-name codegen-sym))
          (when pkg
            (dolist (pair (ty-class-superclass-dict entry))
              (let ((reader (find-symbol (format nil "~A-~A"
                                                 (symbol-name codegen-sym)
                                                 (symbol-name (cdr pair)))
                                         pkg)))
                (when reader
                  (record-symbol reader)))))
          (dolist (method (ty-class-unqualified-methods entry))
            (let ((method-name (ty-class-method-name method)))
              (record-symbol method-name)
              (when pkg
                (let ((reader (find-symbol (format nil "~A-~A"
                                                   (symbol-name codegen-sym)
                                                   (symbol-name method-name))
                                           pkg)))
                  (when reader
                    (record-symbol reader))))))))

      (let ((ienv (environment-instance-environment env)))
        (avl:do-avl (_ instances (immutable-listmap-data (instance-environment-instances ienv)))
          (declare (ignore _))
          (dolist (inst instances)
            (record-symbol (ty-class-instance-codegen-sym inst))
            (dolist (msym (ty-class-instance-method-codegen-syms inst))
              (record-symbol msym))))
        (do-immutable-map (sym entry (instance-environment-codegen-syms ienv))
          (declare (ignore entry))
          (record-symbol sym)))

      (do-immutable-map (sym entry (environment-type-alias-environment env))
        (declare (ignore entry))
        (record-symbol sym)))
    (values type-source-names class-source-names coalton-symbols coalton-type-names)))

;;;
;;; Functions
;;;

(declaim (ftype (function (environment symbol &key (:no-error t)) (or ty-scheme null)) lookup-value-type))
(defun lookup-value-type (env symbol &key no-error)
  "Look up the type scheme for a value binding (function or variable) in the environment.

ENV is the type checking environment to search.
SYMBOL is the name of the binding to look up.
NO-ERROR, if true, returns NIL instead of signaling an error when the binding is not found.

Returns the type scheme (ty-scheme) associated with the binding, or NIL if not found and NO-ERROR is true.
Type schemes include quantification information (∀ variables) and constraints.

This is the primary interface for retrieving function and variable types during type checking.
The returned scheme can be instantiated with fresh type variables to get a concrete type for
use in type inference.

Examples:
  (lookup-value-type env 'my-function)     ; Returns scheme like ∀ a. a -> a -> Boolean  
  (lookup-value-type env 'undefined :no-error t) ; Returns NIL if 'undefined not defined

Signals a coalton-bug error if the binding is not found and NO-ERROR is false (the default)."
  (declare (type environment env)
           (type symbol symbol))
  (or (immutable-map-lookup (environment-value-environment env) symbol)
      (unless no-error
        (util:coalton-bug "Unknown binding ~S" symbol))))

(define-env-updater set-value-type (env symbol value)
  (declare (type environment env)
           (type symbol symbol)
           (type ty-scheme value))

  ;; Schemes stored in the environment are not allowed to have any free variables.
  (when (type-variables value)
    (util:coalton-bug "Unable to add type with free variables to environment ~S" value))

  (update-environment
   env
   :value-environment (immutable-map-set
                       (environment-value-environment env)
                       symbol
                       value
                       #'make-value-environment)))

(define-env-updater unset-value-type (env symbol)
  (declare (type environment env)
           (type symbol symbol))

  (update-environment
   env
   :value-environment (immutable-map-remove
                       (environment-value-environment env)
                       symbol
                       #'make-value-environment)))

(declaim (ftype (function (environment symbol &key (:no-error t)) (or type-entry null)) lookup-type))
(defun lookup-type (env symbol &key no-error)
  "Look up a type definition (algebraic data type, struct, etc.) in the environment.

ENV is the type checking environment to search.
SYMBOL is the name of the type to look up.
NO-ERROR, if true, returns NIL instead of signaling an error when the type is not found.

Returns a type-entry containing:
- The type constructor and its kind
- Information about data constructors and their arities
- Runtime representation details (structs, enums, newtypes)
- Whether the type is an exception or resumption type

This is used during type checking to resolve type constructor references and
validate that types are properly defined before use.

Examples:
  (lookup-type env 'Maybe)     ; Returns type-entry for Maybe type constructor
  (lookup-type env 'NoSuchType :no-error t) ; Returns NIL if not defined

Signals a coalton-bug error if the type is not found and NO-ERROR is false (the default)."
  (declare (type environment env)
           (type symbol symbol))
  (or (immutable-map-lookup (environment-type-environment env) symbol)
      (unless no-error
        (util:coalton-bug "Unknown type ~S" symbol))))

(define-env-updater set-type (env symbol value)
  (declare (type environment env)
           (type symbol symbol)
           (type type-entry value))
  (update-environment
   env
   :type-environment (immutable-map-set
                      (environment-type-environment env)
                      symbol
                      value
                      #'make-type-environment)))

(defun lookup-constructor (env symbol &key no-error)
  (declare (type environment env)
           (type symbol symbol))
  (or (immutable-map-lookup (environment-constructor-environment env) symbol)
      (unless no-error
        (util:coalton-bug "Unknown constructor ~S." symbol))))

(define-env-updater set-constructor (env symbol value)
  (declare (type environment env)
           (type symbol symbol)
           (type constructor-entry value))
  (update-environment
   env
   :constructor-environment (immutable-map-set
                             (environment-constructor-environment env)
                             symbol
                             value
                             #'make-constructor-environment)))

(define-env-updater unset-constructor (env symbol)
  (declare (type environment env)
           (type symbol symbol))
  (update-environment
   env
   :constructor-environment (immutable-map-remove
                             (environment-constructor-environment env)
                             symbol
                             #'make-constructor-environment)))

(defun lookup-type-alias (env symbol &key no-error)
  (declare (type environment env)
           (type symbol symbol))
  (or (immutable-map-lookup (environment-type-alias-environment env) symbol)
      (unless no-error
        (util:coalton-bug "Unknown type-alias ~S" symbol))))

(define-env-updater set-type-alias (env symbol value)
  (declare (type environment env)
           (type symbol symbol)
           (type type-alias-entry value))
  (update-environment
   env
   :type-alias-environment (immutable-map-set
                            (environment-type-alias-environment env)
                            symbol
                            value
                            #'make-type-alias-environment)))

(define-env-updater unset-type-alias (env symbol)
  (declare (type environment env)
           (type symbol symbol))
  (update-environment
   env
   :type-alias-environment (immutable-map-remove
                            (environment-type-alias-environment env)
                            symbol
                            #'make-type-alias-environment)))

(defun lookup-struct (env symbol &key no-error)
  (declare (type environment env)
           (type symbol symbol))
  (or (immutable-map-lookup (environment-struct-environment env) symbol)
      (unless no-error
        (util:coalton-bug "Unknown struct ~S" symbol))))

(define-env-updater set-struct (env symbol value)
  (declare (type environment env)
           (type symbol symbol)
           (type struct-entry value))
  (update-environment
   env
   :struct-environment (immutable-map-set
                        (environment-struct-environment env)
                        symbol
                        value
                        #'make-struct-environment)))

(define-env-updater unset-struct (env symbol)
  (declare (type environment env)
           (type symbol symbol))
  (update-environment
   env
   :struct-environment (immutable-map-remove
                        (environment-struct-environment env)
                        symbol
                        #'make-struct-environment)))

(defun lookup-class (env symbol &key no-error)
  (declare (type environment env)
           (type symbol symbol))
  (or (immutable-map-lookup (environment-class-environment env) symbol)
      (unless no-error
        (util:coalton-bug "Unknown class ~S." symbol))))

(define-env-updater set-class (env symbol value)
  (declare (type environment env)
           (type symbol symbol)
           (type ty-class value))
  (update-environment
   env
   :class-environment (immutable-map-set
                       (environment-class-environment env)
                       symbol
                       value
                       #'make-class-environment)))

(defun lookup-function (env symbol &key no-error)
  (declare (type environment env)
           (type symbol symbol))
  (or (immutable-map-lookup (environment-function-environment env) symbol)
      (unless no-error
        (util:coalton-bug "Unknown function ~S." symbol))))

(define-env-updater set-function (env symbol value)
  (declare (type environment env)
           (type symbol symbol)
           (type function-env-entry value))
  (update-environment
   env
   :function-environment (immutable-map-set
                          (environment-function-environment env)
                          symbol
                          value
                          #'make-function-environment)))

(define-env-updater unset-function (env symbol)
  (declare (type environment env)
           (type symbol symbol))
  (update-environment
   env
   :function-environment (immutable-map-remove
                          (environment-function-environment env)
                          symbol
                          #'make-function-environment)))

(defun lookup-name (env symbol &key no-error)
  (declare (type environment env)
           (type symbol symbol))
  (or (immutable-map-lookup (environment-name-environment env) symbol)
      (unless no-error
        (error "Unknown name ~S." symbol))))

(define-env-updater set-name (env symbol value)
  (declare (type environment env)
           (type symbol symbol)
           (type name-entry value))
  (let ((old-value (lookup-name env symbol :no-error t)))
    (when (and old-value (not (equalp (name-entry-type old-value) (name-entry-type value))))
      (error "Unable to change the type of name ~S from ~A to ~A."
             symbol
             (name-entry-type old-value)
             (name-entry-type value)))
    (if old-value
        env
        (update-environment
         env
         :name-environment (immutable-map-set
                            (environment-name-environment env)
                            symbol
                            value
                            #'make-name-environment)))))

(define-env-updater unset-name (env symbol)
  (declare (type environment env)
           (type symbol symbol))
  (update-environment
   env
   :name-environment (immutable-map-remove
                      (environment-name-environment env)
                      symbol
                      #'make-name-environment)))

(defun lookup-class-instances (env class &key no-error)
  (declare (type environment env)
           (type symbol class)
           (values list &optional))
  (immutable-listmap-lookup (instance-environment-instances (environment-instance-environment env)) class :no-error no-error))

(defun synthesized-class-instance-constraints (pred)
  "Return compiler-synthesized constraints for PRED when applicable.

This currently covers structural `RuntimeRepr` instances for function types
that cannot be expressed as ordinary source instances.

Returns two values:
1. A list of prerequisite predicates.
2. A boolean indicating whether a synthesized instance exists."
  (declare (type ty-predicate pred)
           (values ty-predicate-list boolean &optional))
  (let ((types-package (cl:find-package "COALTON/TYPES")))
    (unless (and types-package
                 (= 1 (length (ty-predicate-types pred))))
      (return-from synthesized-class-instance-constraints (values nil nil)))
    (let* ((runtime-repr (cl:find-symbol "RUNTIMEREPR" types-package))
           (head-type (first (ty-predicate-types pred)))
           (location (source:location pred)))
      (declare (ignore location))
      (unless (typep head-type 'function-ty)
        (return-from synthesized-class-instance-constraints (values nil nil)))
      (if (eq (ty-predicate-class pred) runtime-repr)
          (values nil t)
          (values nil nil)))))

(defvar *instance-selection-hook* nil
  "NIL or a function collecting assumptions made during instance selection.
Called with (PREDICATE INSTANCE) when a stable instance is selected, or with
(:CLOSED-CLASS CLASS-NAME) when an optimizer relies on the absence of marked
instances in a class and its superclasses. Bind around compilation to collect
these assumptions for registration in the resulting environment. Validation
binds this to NIL so that checking an assumption does not record another one.")

(defvar *defer-instance-validation* nil
  "When true, ADD-INSTANCE postpones validation of recorded instance choices.
This allows a compilation unit's instance updates to be checked together.
Overlap permissions and functional dependencies are still checked immediately.
The caller must bind *CHANGED-INSTANCE-CLASSES* to NIL and validate its classes
with VALIDATE-INSTANCE-SELECTIONS before publishing the completed environment.")

(defvar *changed-instance-classes* nil
  "Class names modified by ADD-INSTANCE while validation is deferred.
ADD-INSTANCE accumulates names with PUSHNEW. Bind to NIL for each batch of
updates; use the final list to validate recorded choices in the resulting
environment before installing it. See *DEFER-INSTANCE-VALIDATION*.")

(defun same-simple-predicate-p (left right)
  "Recognize identical trees of constructors, variables and applications without freshening."
  (declare (type ty-predicate left right)
           (values boolean &optional))
  (labels ((simple-type-p (type)
             (or (tycon-p type)
                 (tyvar-p type)
                 (and (tapp-p type)
                      (simple-type-p (tapp-from type))
                      (simple-type-p (tapp-to type))))))
    (and (every #'simple-type-p (ty-predicate-types left))
         (type-predicate= left right))))

(defun predicate-subsumes-p (general specific)
  (and (not (predicate-match-impossible-p general specific))
       (or (same-simple-predicate-p general specific)
           (handler-case
               (progn (predicate-match (fresh-pred general) (fresh-pred specific)) t)
             (predicate-unification-error () nil)))))

(defun same-instance-head-p (left right)
  (and (predicate-subsumes-p left right)
       (predicate-subsumes-p right left)))

(defun instance-more-specific-p (left right)
  (let ((left (ty-class-instance-predicate left))
        (right (ty-class-instance-predicate right)))
    (and (not (eq left right))
         (predicate-subsumes-p right left)
         (not (predicate-subsumes-p left right)))))

(defun lookup-class-instance-by-head (env pred &key no-error)
  "Find a definition, rather than select evidence for a wanted constraint."
  (or (find pred (lookup-class-instances env (ty-predicate-class pred) :no-error t)
            :key #'ty-class-instance-predicate :test #'same-instance-head-p)
      (unless no-error (error "Unknown instance definition ~S" pred))))

(defun class-has-overlap-p (env class &optional seen)
  "Whether CLASS or any of its superclasses permits overlapping evidence."
  (unless (member class seen)
    (let ((overlap-p
            (or (some #'ty-class-instance-overlap-p
                      (lookup-class-instances env class :no-error t))
                (some (lambda (pred)
                        (class-has-overlap-p env (ty-predicate-class pred) (cons class seen)))
                      (ty-class-superclasses (lookup-class env class))))))
      ;; Optimizers depend on this negative fact too. Marking the class later
      ;; must invalidate code that was allowed to discard its dictionaries.
      (when (and (not overlap-p) *instance-selection-hook*)
        (funcall *instance-selection-hook* :closed-class class))
      overlap-p)))

(defun lookup-class-instance-in-list (pred instances &key no-error)
  "Select the unique most-specific matching head, independently of context.
Marked instances are open to future specialization: never discharge a wanted
predicate containing inference variables through such an instance."
  (let* ((matches
           (loop :for instance :in instances
                 :when (predicate-subsumes-p (ty-class-instance-predicate instance) pred)
                   :collect instance))
         (winners
           (remove-if (lambda (instance)
                        (some (lambda (other) (instance-more-specific-p other instance)) matches))
                      matches)))
    (when (and (cdr winners) (null (type-variables pred)))
      (error 'ambiguous-instance-error :pred pred
             :instances (mapcar #'ty-class-instance-predicate winners)))
    (when (and (= 1 (length winners))
               (not (and (type-variables pred)
                         (ty-class-instance-overlap-p (first winners)))))
      (let* ((instance (first winners))
             (subs (predicate-match (ty-class-instance-predicate instance) pred)))
        (when *instance-selection-hook*
          ;; Revalidation needs the head, not the proof scope of the use
          ;; that selected it. Those local witnesses must not enter a FASL.
          (funcall *instance-selection-hook*
                   (if (and (eq (type-of pred) 'ty-predicate) (null (ty-predicate-superclass-evidence pred)))
                       pred
                       (make-ty-predicate :class (ty-predicate-class pred) :types (ty-predicate-types pred)
                                          :location (source:location pred)))
                   instance))
        (return-from lookup-class-instance-in-list (values instance subs))))
    (unless no-error
      (error "No stable instance for predicate ~S; retain its class constraint" pred))))

(defun lookup-class-instance (env pred &key no-error)
  (declare (type environment env))
  (let* ((pred-class (ty-predicate-class pred))
         (instances (lookup-class-instances env pred-class :no-error no-error)))
    (lookup-class-instance-in-list pred instances :no-error no-error)))

(defun lookup-instance-by-codegen-sym (env codegen-sym &key no-error)
  (declare (type environment env)
           (type symbol codegen-sym))

  (or (immutable-map-lookup (instance-environment-codegen-syms (environment-instance-environment env)) codegen-sym)
   (unless no-error
     (error "Unknown instance with codegen-sym ~A" codegen-sym))))

(defun lookup-function-source-parameter-names (env function-name)
  (declare (type environment env)
           (type symbol function-name)
           (values parser:pattern-list &optional))
  (values (immutable-map-lookup (environment-source-name-environment env) function-name)))

(define-env-updater set-function-source-parameter-names (env function-name source-parameter-names)
  (declare (type environment env)
           (type symbol function-name)
           (type parser:pattern-list source-parameter-names))
  (update-environment
   env
   :source-name-environment (immutable-map-set (environment-source-name-environment env)
                                               function-name
                                               source-parameter-names
                                               #'make-source-name-environment)))

(define-env-updater unset-function-source-parameter-names (env function-name)
  (declare (type environment env)
           (type symbol function-name))
  (update-environment
   env
   :source-name-environment (immutable-map-remove (environment-source-name-environment env)
                                                  function-name
                                                  #'make-source-name-environment)))


(defun constructor-arguments (name env)
  (declare (type symbol name)
           (type environment env)
           (values ty-list &optional))
  (function-type-arguments (lookup-value-type env name)))

(defun constructor-physical-arity (ctor env)
  "Return the physical runtime arity (dictionary fields plus visible fields) of CTOR."
  (declare (type constructor-entry ctor)
           (type environment env)
           (values alexandria:non-negative-fixnum &optional))
  (let ((scheme (lookup-value-type env (constructor-entry-name ctor))))
    (+ (length (qualified-ty-predicates (ty-scheme-type scheme)))
       (constructor-entry-arity ctor))))

(defun instance-signature= (left right)
  "Compare the ordered dictionary ABI, including variables shared with the head."
  (let ((left-preds (instance-dictionary-signature left))
        (right-preds (instance-dictionary-signature right)))
    (and (eq (ty-class-instance-overlap-p left) (ty-class-instance-overlap-p right))
         (eq (ty-class-instance-derived-p left) (ty-class-instance-derived-p right))
         (eq (ty-class-instance-codegen-sym left) (ty-class-instance-codegen-sym right))
         (= (length left-preds) (length right-preds))
         (every (lambda (a b)
                  (and (eq (ty-predicate-class a) (ty-predicate-class b))
                       (= (length (ty-predicate-types a)) (length (ty-predicate-types b)))))
                left-preds right-preds)
         (flet ((signature (preds)
                  (let ((ty (make-function-ty
                             :positional-input-types (mapcan (lambda (p) (copy-list (ty-predicate-types p))) preds)
                             :output-types nil)))
                    (quantify (type-variables ty) (qualify nil ty)))))
           ;; Identical variables give a consistent renaming across the
           ;; whole signature. Otherwise compare all parameters together.
           (or (every #'same-simple-predicate-p left-preds right-preds)
               (ty-scheme= (signature left-preds) (signature right-preds)))))))

(defun validate-instance-selection (env selection)
  (destructuring-bind (pred previous origin) selection
    (when (eq pred :closed-class)
      (let ((*instance-selection-hook* nil))
        (when (class-has-overlap-p env previous)
          (error 'stale-instance-selection-error :pred previous :origin origin)))
      (return-from validate-instance-selection))
    (let* ((*instance-selection-hook* nil)
           (current (handler-case (lookup-class-instance env pred :no-error t)
                      (ambiguous-instance-error () nil))))
      (unless (and current (instance-signature= current previous))
        (error 'stale-instance-selection-error :pred pred :origin origin)))))

(defun validate-instance-selections (env &optional class)
  (let ((selections (instance-environment-selections (environment-instance-environment env))))
    (if class
        (dolist (selection (immutable-listmap-lookup selections class :no-error t))
          (validate-instance-selection env selection))
        (immutable-listmap-foreach
         (lambda (class selections)
           (declare (ignore class))
           (dolist (selection selections) (validate-instance-selection env selection)))
         selections)))
  env)

(define-env-updater register-instance-selections (env selections)
  ;; The update hook captures SELECTIONS for load-time replay before we
  ;; filter out duplicates below. A single form (e.g., the ziggurat tables)
  ;; can record thousands of selections. When writing a FASL, ECL's native
  ;; compiler can overflow its binding stack recursing down the CDR chain
  ;; of such a quoted list. A vector keeps the nesting depth independent
  ;; of the number of selections.
  (declare (type simple-vector selections))
  (let* ((instances (environment-instance-environment env))
         (recorded (instance-environment-selections instances)))
    (loop :for selection :across selections :do
      (let ((class (if (eq (first selection) :closed-class)
                       (second selection)
                       (ty-predicate-class (first selection)))))
        (unless (find selection (immutable-listmap-lookup recorded class :no-error t)
                      :test (lambda (a b)
                              (if (or (eq (first a) :closed-class) (eq (first b) :closed-class))
                                  (and (eq (first a) (first b)) (eq (second a) (second b)))
                                  (and (same-instance-head-p (first a) (first b))
                                       (instance-signature= (second a) (second b))))))
          (validate-instance-selection env selection)
          (setf recorded (immutable-listmap-push recorded class selection)))))
    (update-environment env :instance-environment
                        (make-instance-environment
                         :instances (instance-environment-instances instances)
                         :codegen-syms (instance-environment-codegen-syms instances)
                         :selections recorded))))

(define-env-updater add-instance (env class value)
  (declare (type environment env)
           (type symbol class)
           (type ty-class-instance value))
  ;; Do not guess the ABI of a loaded instance from its source constraints.
  (instance-dictionary-signature value)
  (lookup-class env class)
  (let ((replacement nil)
        (instances (environment-instance-environment env)))
    ;; Check every neighbor, even when replacing an existing definition: removing
    ;; an overlap marker must not silently leave an unmarked overlapping pair.
    (loop :with pred := (ty-class-instance-predicate value)
          :for inst :in (lookup-class-instances env class :no-error t)
          :for other := (ty-class-instance-predicate inst)
          :for index :from 0
          :unless (disjoint-instance-heads-p pred other)
            :do (cond
                  ((same-instance-head-p pred other)
                   (setf replacement index))
                  ((handler-case
                       (progn (predicate-mgu (fresh-pred pred) (fresh-pred other)) t)
                     (predicate-unification-error () nil))
                   (unless (and (ty-class-instance-overlap-p value)
                                (ty-class-instance-overlap-p inst))
                     (error 'overlapping-instance-error :inst1 pred :inst2 other)))))
    (let ((new-env
            (update-environment
             env :instance-environment
             (make-instance-environment
              :selections (instance-environment-selections instances)
              :instances (if replacement
                             (immutable-listmap-replace (instance-environment-instances instances)
                                                        class replacement value)
                             (immutable-listmap-push (instance-environment-instances instances) class value))
              :codegen-syms (immutable-map-set (instance-environment-codegen-syms instances)
                                             (ty-class-instance-codegen-sym value) value)))))
      (if *defer-instance-validation*
          (pushnew class *changed-instance-classes*)
          (validate-instance-selections new-env class))
      new-env)))

(define-env-updater set-method-inline (env method instance codegen-sym)
  (declare (type environment env)
           (type symbol method instance codegen-sym))
  (update-environment
   env
   :method-inline-environment
   (immutable-map-set
    (environment-method-inline-environment env)
    (cons method instance)
    codegen-sym
    #'make-method-inline-environment)))

(defun lookup-method-inline (env method instance &key no-error)
  (declare (type environment env)
           (type symbol method instance)
           (values symbol))
  (or
   (immutable-map-lookup
    (environment-method-inline-environment env)
    (cons method instance))
   (unless no-error
     (error "Unable to find inline method for method ~A on instance ~S." method instance))))

(define-env-updater set-code (env name code)
  (declare (type environment env)
           (type symbol name)
           (type t code))
  (update-environment
   env
   :code-environment
   (immutable-map-set
    (environment-code-environment env)
    name
    code
    #'make-code-environment)))

(defun lookup-code (env name &key no-error)
  (declare (type environment env)
           (type symbol name)
           (values t))
  (or
   (immutable-map-lookup
    (environment-code-environment env)
    name)
   (unless no-error
     (error "Unable to find code for function ~A." name))))

(defun lookup-reusable-code (env name &key no-error)
  (alexandria:when-let ((entry (lookup-function env name :no-error t)))
    (alexandria:when-let ((code (function-env-entry-reusable-code entry)))
      (return-from lookup-reusable-code code)))
  (lookup-code env name :no-error no-error))

(define-env-updater add-specialization (env entry)
  (declare (type environment env)
           (type specialization-entry entry))

  (let* ((from (specialization-entry-from entry))
         (to (specialization-entry-to entry))
         (to-ty (specialization-entry-to-ty entry))

         (to-scheme (quantify (type-variables to-ty)
                              (qualify nil to-ty))))

    (loop :for elem :in (immutable-listmap-lookup (environment-specialization-environment env) from :no-error t)
          :for index :from 0
          :do
      (let* ((type (specialization-entry-to-ty elem))
             (scheme (quantify (type-variables type)
                               (qualify nil type))))

        (when (ty-scheme= to-scheme scheme)
          (return-from add-specialization
            (update-environment env
                                :specialization-environment
                                (immutable-listmap-replace
                                 (environment-specialization-environment env)
                                 from
                                 index
                                 entry
                                 #'make-specialization-environment))))

        (when (handler-case
                  (progn
                    (unify nil to-ty (qualified-ty-type (fresh-inst scheme)))
                    t)
                (coalton-internal-type-error () nil))
          (error 'overlapping-specialization-error
                 :new to
                 :existing (specialization-entry-to elem)))))

    (update-environment env
                        :specialization-environment
                        (immutable-listmap-push
                         (environment-specialization-environment env)
                         from
                         entry
                         #'make-specialization-environment))))

(defun lookup-specialization (env from to &key (no-error nil))
  (declare (type environment env)
           (type symbol from)
           (type symbol to)
           (values (or null specialization-entry) &optional))
  (dolist (elem (immutable-listmap-lookup (environment-specialization-environment env) from :no-error no-error))
    (when (eq to (specialization-entry-to elem))
      (return-from lookup-specialization elem)))

  (unless no-error
    (error "Unable to find specialization from ~A to ~A" from to)))

(defun lookup-specialization-by-type (env from ty &key (no-error nil))
  (declare (type environment env)
           (type symbol from)
           (type ty ty)
           (values (or null specialization-entry) &optional))
  (dolist (elem (immutable-listmap-lookup (environment-specialization-environment env) from :no-error no-error))
    (handler-case
        (progn
          (match (specialization-entry-to-ty elem) ty)
          (return-from lookup-specialization-by-type elem))
      (coalton-internal-type-error (e)
        (declare (ignore e))))))

(defun lookup-fundep-environment (env class &key (no-error nil))
  (declare (type environment env)
           (type symbol class)
           (values (or null immutable-listmap) &optional))
  (let ((result (immutable-map-lookup (environment-fundep-environment env) class)))
    (when (and (not result) (not no-error))
      (util:coalton-bug "Unable to find fundep environment for class ~A" class))

    result))

(define-env-updater initialize-fundep-environment (env class)
  (declare (type environment env)
           (type symbol class))
  (let ((result (lookup-fundep-environment env class :no-error t)))
    (when result
      (return-from initialize-fundep-environment env))
    (update-environment
     env
     :fundep-environment (immutable-map-set
                          (environment-fundep-environment env)
                          class
                          (make-immutable-listmap)
                          #'make-fundep-environment))))

(defstruct fundep-entry
  (from      (util:required 'from) :type ty-list :read-only t)
  (to        (util:required 'to)   :type ty-list :read-only t))

(defmethod make-load-form ((self fundep-entry) &optional env)
  (make-load-form-saving-slots self :environment env))

(defun insert-fundep-entry% (env class fundep entry)
  (declare (type environment env)
           (type symbol class)
           (type fixnum fundep)
           (type fundep-entry entry))

  (let ((result (lookup-fundep-environment env class)))
    (update-environment
     env
     :fundep-environment
     (immutable-map-set
      (environment-fundep-environment env)
      class
      (immutable-listmap-push
       result
       fundep
       entry)
      #'make-fundep-environment))))

(defun instantiate-superclasses (class pred)
  "Instantiate CLASS's superclass context for one occurrence of PRED.
Variables absent from the class head are shared within this context,
but not with any other occurrence of the class."
  (declare (type ty-class class)
           (type ty-predicate pred)
           (values ty-predicate-list &optional))
  (when (ty-class-superclasses class)
    (destructuring-bind (head . supers)
        (fresh-preds (cons (ty-class-predicate class) (ty-class-superclasses class)))
      (let ((subs (predicate-match head pred)))
        (loop :for super :in supers
              :collect (make-ty-predicate
                        :class (ty-predicate-class super)
                        :types (apply-substitution subs (ty-predicate-types super))
                        :location (source:location pred)))))))

(defun given-superclass-expansions (env context)
  "Instantiate the fields of each dictionary reachable from CONTEXT once."
  (let ((expansions nil))
    (labels ((visit (pred)
               (unless (assoc pred expansions :test #'type-predicate=)
                 (let ((supers (instantiate-superclasses (lookup-class env (ty-predicate-class pred)) pred)))
                   (when supers
                     (push (cons pred supers) expansions)
                     (mapc #'visit supers))))))
      (mapc #'visit context))
    expansions))

(defvar *given-superclass-expansions* nil
  "Instantiated fields of the dictionaries in scope while checking or translating an instance.")

(defun superclass-evidence (pred expansions)
  (or (ty-predicate-superclass-evidence pred)
      (cdr (assoc pred expansions :test #'type-predicate=))))

(defun context-superclasses (class pred)
  "Look up the superclass fields of a given dictionary in declaration order."
  (or (superclass-evidence pred *given-superclass-expansions*)
      (apply-substitution (predicate-match (ty-class-predicate class) pred)
                          (ty-class-superclasses class))))

(defun instantiate-context-superclasses (env preds)
  "Give each hidden superclass type a witness local to its dictionary.
Improvement, entailment and dictionary selection must all see the same fields."
  (declare (type environment env) (type ty-predicate-list preds))
  (let ((plain nil))
    (labels ((visit (pred)
               (let* ((class (lookup-class env (ty-predicate-class pred)))
                      (supers (ty-class-superclasses class)))
                 (when (or (null supers) (ty-predicate-superclass-evidence pred))
                   (return-from visit pred))
                 (unless plain (setf plain (make-hash-table :test #'equalp)))
                 (let ((key (superclass-view-key pred)))
                   (when (gethash key plain) (return-from visit pred))
                   (let* ((hidden (not (subsetp (type-variables supers)
                                                (ty-predicate-types (ty-class-predicate class)) :test #'ty=)))
                          (fields (mapcar #'visit
                                          (if hidden
                                              (or (superclass-evidence pred *given-superclass-expansions*)
                                                  (instantiate-superclasses class pred))
                                              (context-superclasses class pred)))))
                     (cond
                       ((or hidden (some #'ty-predicate-superclass-evidence fields))
                        (inherit-predicate-context
                         pred (funcall (given-constructor pred)
                                       :class (ty-predicate-class pred) :types (ty-predicate-types pred)
                                       :location (source:location pred) :superclass-evidence fields)))
                       ;; Cache only a no-op. Two dictionary paths can open different
                       ;; hidden witnesses even when their heads are identical.
                       (t (setf (gethash key plain) t) pred)))))))
      (mapcar #'visit preds))))

(defun collect-fundep-vars (env preds &optional (scope (make-hash-table :test #'eq)) preserve-context)
  "Return the variable dependencies of PREDS and their superclasses, and the
expanded predicates. Each dependency is a pair of variable lists: if C's first
parameter determines its second, (C (List :a) :b) contributes ((:a) . (:b)).
Share SCOPE across calls to reuse hidden superclass variables for equal predicates."
  (declare (type environment env)
           (type ty-predicate-list preds)
           (type hash-table scope))
  (flet ((supers (class pred)
           (or (cdr (assoc pred (gethash (ty-class-name class) scope) :test #'type-predicate=))
               (let ((fields (instantiate-superclasses class pred)))
                 (when fields (push (cons pred fields) (gethash (ty-class-name class) scope)))
                 fields))))
    (let ((facts (distinct-superclass-predicates env preds #'supers :superclasses-first t :preserve-context preserve-context)))
      (values (loop :for pred :in facts
                    :for types := (ty-predicate-types pred)
                    :for class := (lookup-class env (ty-predicate-class pred))
                    :for vars := (ty-class-class-variables class)
                    :append (loop :for fd :in (ty-class-fundeps class)
                                  :collect (cons (type-variables (project-elements (fundep-from fd) vars types))
                                                 (type-variables (project-elements (fundep-to fd) vars types)))))
              facts))))

(defun close-predicate-fundeps (env facts unify-outputs &key untouchables supplied-p equations)
  (loop :for subs := nil :then new-subs
        :for new-subs := (improve-predicate-fundeps env facts subs :unify-outputs unify-outputs
                                                   :untouchables untouchables :supplied-p supplied-p :equations equations)
        :when (equalp subs new-subs) :return subs))

(defun context-fundep-substitutions (env preds &key (superclasses #'instantiate-superclasses)
                                                    (unify-outputs #'unify-list))
  "Derive equalities from PREDS and their superclasses, without selecting instances."
  (declare (type environment env)
           (type ty-predicate-list preds)
           (values substitution-list &optional))
  (close-predicate-fundeps env (distinct-superclass-predicates env preds superclasses) unify-outputs))

(defun context-has-fundeps-p (env preds)
  "Does any class reachable from PREDS through superclasses declare an FD?"
  (when preds
    (let ((seen (make-hash-table :test #'eq)))
      (labels ((visit (pred)
                 (let ((name (ty-predicate-class pred)))
                   (unless (gethash name seen)
                     (setf (gethash name seen) t)
                     (let ((class (lookup-class env name)))
                       (or (consp (ty-class-fundeps class))
                           (some #'visit (ty-class-superclasses class))))))))
        (some #'visit preds)))))

(defun refine-given-superclasses (env preds)
  "Keep the actual dictionary fields in scope for this pattern's proof lookups."
  (declare (type environment env) (type ty-predicate-list preds)
           (values ty-predicate-list &optional))
  (unless (or (some #'ty-predicate-superclass-evidence preds)
              (context-has-fundeps-p env preds))
    (return-from refine-given-superclasses preds))
  (loop :for p :in (instantiate-context-superclasses env preds)
        :collect (if (pattern-given-p p) p
                     (make-pattern-given :class (ty-predicate-class p) :types (ty-predicate-types p)
                                         :superclass-evidence (ty-predicate-superclass-evidence p)
                                         :location (source:location p)))))

(defun open-declared-givens (env preds enclosing)
  (let ((givens (instantiate-context-superclasses env preds)))
    (if (and enclosing (context-has-fundeps-p env givens))
        (loop :for p :in givens
              :collect (make-nested-given :class (ty-predicate-class p) :types (ty-predicate-types p)
                                          :superclass-evidence (ty-predicate-superclass-evidence p)
                                          :location (source:location p)))
        givens)))

(defun equate-given-outputs (subs left right)
  (loop :for l :in left :for r :in right
        :do (setf subs (unify-given subs l r ':all))
        :finally (return subs)))

(defun pattern-given-equations (env preds)
  "Equalities justified by the supplied pattern dictionaries alone."
  (let ((givens (remove-if-not #'pattern-given-p preds)))
    (when givens
      (handler-case
          (context-fundep-substitutions env givens :superclasses #'context-superclasses :unify-outputs #'equate-given-outputs)
        (context-fundep-conflict () nil)))))

(defun local-given-equations (env preds)
  "Compare pattern views together, and newly supplied dictionaries with the
enclosing givens. Two ordinary instance parameters are not a local refinement."
  (unless (some #'nested-given-p preds)
    (return-from local-given-equations (pattern-given-equations env preds)))
  (flet ((fields (ps) (distinct-superclass-predicates env ps #'context-superclasses)))
    (let* ((nested (fields (remove-if-not #'nested-given-p preds)))
           (pattern (fields (remove-if-not #'pattern-given-p preds)))
           (outer (fields (remove-if (lambda (p) (or (nested-given-p p) (pattern-given-p p))) preds)))
           (local (append nested pattern)))
      (handler-case
          (loop :for subs := nil :then next
                :for next := (compare-predicate-fundeps env local subs nil nil #'equate-given-outputs)
                :when outer :do (setf next (compare-predicate-fundeps env nested next outer nil #'equate-given-outputs))
                ;; A locally established equality may now identify the keys
                ;; of two outer fields, without granting unrelated conversions.
                :when (and next (rest outer))
                  :do (setf next (compare-predicate-fundeps env outer next nil nil #'equate-given-outputs :new-keys-only t))
                :when (equalp subs next) :return next)
        ;; Contradictory givens are not evidence of an arbitrary equality.
        (context-fundep-conflict () nil)))))

(defun given-evidence-equations (env givens &optional freeze)
  "Conversions available when comparing actual dictionary fields in this scope, never inference bindings."
  (let* ((private
           (when (and (rest givens) (some #'ty-predicate-superclass-evidence givens)
                      (not (every #'pattern-given-p givens)))
             ;; Only field-only names may move. In particular an inner given
             ;; can name an older witness without assigning it in the caller.
             (handler-case
                 (scoped-fundep-substitutions env (instantiate-context-superclasses env givens) nil nil 0 :facts-only ':given
                                              :fixed-variables (type-variables givens))
               ;; Inconsistent givens do not justify an arbitrary conversion.
               (context-fundep-conflict () nil))))
         (proof (when (some (lambda (p) (or (pattern-given-p p) (nested-given-p p))) givens)
                  (local-given-equations env (apply-substitution freeze (apply-substitution private givens)))))
         (local (if (and freeze private)
                    (loop :for s :in private
                          :collect (make-substitution :from (apply-substitution freeze (substitution-from s))
                                                      :to (apply-substitution freeze (substitution-to s))))
                    private)))
    (if (and proof local) (compose-substitution-lists proof local) (or proof local))))

(defun given-predicate= (wanted given equations)
  "Compare a request with a real field; neither predicate supplies new equations."
  (or (type-predicate= wanted given)
      (and equations
           (eq (ty-predicate-class wanted) (ty-predicate-class given))
           (= (length (ty-predicate-types wanted)) (length (ty-predicate-types given)))
           (every #'ty= (apply-substitution equations (ty-predicate-types wanted))
                        (apply-substitution equations (ty-predicate-types given))))))

(defun check-fundep-agreement (env class-vars fundep new old)
  "Check one dependency of two instances, freshened apart as (head . context)."
  (declare (type environment env)
           (type util:symbol-list class-vars)
           (type fundep fundep)
           (type ty-predicate-list new old))
  (flet ((project (keys instance)
           (project-elements keys class-vars (ty-predicate-types (car instance)))))
    (let* ((new-from (project (fundep-from fundep) new))
           (old-from (project (fundep-from fundep) old))
           (det-subs (handler-case (unify-list nil new-from old-from)
                       (coalton-internal-type-error () (return-from check-fundep-agreement))))
           (new-to (apply-substitution det-subs (project (fundep-to fundep) new)))
           (old-to (apply-substitution det-subs (project (fundep-to fundep) old))))
      (when (every #'ty= new-to old-to)
        (return-from check-fundep-agreement))
      (let* ((inputs (apply-substitution det-subs new-from))
             (new-row (append inputs new-to))
             (old-row (append inputs old-to)))
        (unless (and ;; Improvement uses these rows without their contexts. Neither
                     ;; row may promise a more specific result than the other.
                     (match-list-p new-row old-row)
                     (match-list-p old-row new-row)
                     ;; Only the prerequisites are givens. Including the heads here
                     ;; would assume the very dependency we're trying to establish.
                     (handler-case
                         (let* ((givens (apply-substitution det-subs (append (cdr new) (cdr old))))
                                (subs (context-fundep-substitutions env givens)))
                           (every #'ty= (apply-substitution subs new-to)
                                        (apply-substitution subs old-to)))
                       (context-fundep-conflict () nil)))
          (error 'fundep-conflict :new-pred (car new) :old-pred (car old) :fundep fundep))))))

(define-env-updater update-instance-fundeps (env pred context)
  ;; This function is essential for cases like the following.
  ;;
  ;;   (define-class (C :a :b (:a -> :b)))
  ;;   (define-instance (C UFix Integer))
  ;;
  ;; This function ensures that when the compile encounters the
  ;; predicate C UFix :t, it knows that :t must be the type Integer.
  (declare (type environment env)
           (type ty-predicate pred)
           (type ty-predicate-list context))

  (let* ((class (lookup-class env (ty-predicate-class pred)))
         (fundep-env
           (lookup-fundep-environment env (ty-predicate-class pred)))
         (class-variables (ty-class-class-variables class))
         (pred-tys (ty-predicate-types pred))
         (context-fundeps (collect-fundep-vars env context))
         (new (fresh-preds (cons pred context)))
         ;; The improvement index can coalesce identical rows even when the
         ;; instances have different prerequisites. Check the actual definitions.
         (others (loop :for inst :in (lookup-class-instances env (ty-class-name class) :no-error t)
                       :for head := (ty-class-instance-predicate inst)
                       :unless (same-instance-head-p pred head) ; being replaced, not a neighbor
                         :collect (fresh-preds (cons head (ty-class-instance-constraints inst))))))

    (loop :for fundep :in (ty-class-fundeps class)
          :for i :from 0
          ;; Lookup the state for the ith fundep
          :for state := (immutable-listmap-lookup fundep-env i :no-error t)
          :for from-tys := (project-elements
                            (fundep-from fundep)
                            class-variables
                            pred-tys)
          :for to-tys := (project-elements
                          (fundep-to fundep)
                          class-variables
                          pred-tys)
          ;; Coverage (Jones, §6.1) applies to the relation this instance adds.
          ;; The context supplies dependencies, including inherited ones. The
          ;; head's superclasses are checked separately by requiring dictionaries.
          :unless (subsetp (type-variables to-tys)
                           (generic-closure (type-variables from-tys) context-fundeps :test #'ty=)
                           :test #'ty=)
            :do (error 'fundep-ambiguity)
          :do (dolist (other others)
                (check-fundep-agreement env class-variables fundep new other))
          :unless (loop :with row := (append from-tys to-tys)
                        :for s :in state
                        :for fresh := (fresh-fundep-entry s)
                        :thereis (match-list-p row (append (fundep-entry-from fresh) (fundep-entry-to fresh))))
            :do (setf env (insert-fundep-entry% env (ty-class-name class) i
                                                (make-fundep-entry :from from-tys :to to-tys)))))

  env)

(defun check-instance-fundep-consistency (env pred context)
  "Signal CONTEXT-FUNDEP-CONFLICT if the head PRED and the CONTEXT of an
instance, including their superclasses, conflict with functional
dependencies.

An instance only applies when its context holds, so its head and its
context must hold together. For example, with the class

  (define-class (C :a :b (:a -> :b)))

the instance (C :a :b => C :a (List :b)) requires C :a :b whenever it
provides C :a (List :b), but :a cannot determine both :b and (List :b).
Its context covers the dependent :b, so the coverage check in
UPDATE-INSTANCE-FUNDEPS accepts it, yet improving with it never
terminates: every C :a :x determines :x to be (List :y) for some
C :a :y."
  (declare (type environment env)
           (type ty-predicate pred)
           (type ty-predicate-list context)
           (values null &optional))
  (context-fundep-substitutions env (cons pred context))
  nil)

;;; Instance-head improvement. A unique non-linear instance head, such
;;; as `Applicative (Box :r :r)`, can force equalities in a wanted
;;; predicate without implying that a lone concrete instance should
;;; become a default.

(defun type-variable-occurrences (type)
  (declare (type (or ty ty-predicate keyword-ty-entry list) type)
           (values tyvar-list &optional))
  (typecase type
    (ty-predicate
     (type-variable-occurrences (ty-predicate-types type)))
    (tyvar
     (list type))
    (tapp
     (append (type-variable-occurrences (tapp-from type))
             (type-variable-occurrences (tapp-to type))))
    (keyword-ty-entry
     (type-variable-occurrences (keyword-ty-entry-type type)))
    (function-ty
     (append
      (type-variable-occurrences (function-ty-positional-input-types type))
      (type-variable-occurrences (function-ty-keyword-input-types type))
      (type-variable-occurrences (function-ty-output-types type))))
    (result-ty
     (type-variable-occurrences (result-ty-output-types type)))
    (list
     (mapcan #'type-variable-occurrences type))
    (ty
     nil)))

(defun repeated-type-variables (type)
  (declare (type (or ty ty-predicate list) type)
           (values tyvar-list &optional))
  (let ((counts nil))
    (dolist (var (type-variable-occurrences type))
      (let ((entry (assoc var counts :test #'ty=)))
        (if entry
            (incf (cdr entry))
            (push (cons var 1) counts))))
    (loop :for (var . count) :in counts
          :when (> count 1)
            :collect var)))

;; Fundep solving repeatedly asks whether a wanted predicate can match or unify
;; with an instance head. Classes with many concrete instances, such as `Num`,
;; make a linear scan expensive for large generated predicate sets. Instance
;; indexes bucket instances by the head constructor of the first predicate
;; argument, while preserving original instance order by storing each instance's
;; original position. A concrete wanted head only needs its matching concrete
;; bucket plus variable-headed instances. Variable, function, result, and
;; unknown wanted heads conservatively fall back to the full instance list
;; whenever a first-head test would risk dropping a possible match.
(defconstant +instance-variable-head-key+ ':coalton-instance-variable-head)
(defconstant +instance-nullary-head-key+ ':coalton-instance-nullary-head)
(defconstant +instance-function-head-key+ ':coalton-instance-function-head)
(defconstant +instance-result-head-key+ ':coalton-instance-result-head)
(defconstant +instance-unknown-head-key+ ':coalton-instance-unknown-head)

(defstruct instance-index
  (instances nil :type list :read-only t)
  (buckets (util:required 'buckets) :type hash-table :read-only t)
  (nonlinear-head-p nil :type boolean :read-only t))

(defun type-head-key (type)
  (declare (type ty type)
           (values symbol &optional))
  (typecase type
    ((or tyvar tgen)
     +instance-variable-head-key+)
    (tycon
     (tycon-name type))
    (tapp
     (type-head-key (tapp-from type)))
    (function-ty
     +instance-function-head-key+)
    (result-ty
     +instance-result-head-key+)
    (t
     +instance-unknown-head-key+)))

(defun predicate-head-key (pred)
  (declare (type ty-predicate pred)
           (values symbol &optional))
  (let ((types (ty-predicate-types pred)))
    (if (endp types)
        +instance-nullary-head-key+
        (type-head-key (first types)))))

(defun broad-instance-head-key-p (key)
  (declare (type symbol key)
           (values boolean &optional))
  (or (eq key +instance-function-head-key+)
      (eq key +instance-result-head-key+)
      (eq key +instance-unknown-head-key+)))

(defun concrete-instance-head-key-p (key)
  (declare (type symbol key)
           (values boolean &optional))
  (and (not (eq key +instance-variable-head-key+))
       (not (broad-instance-head-key-p key))))

(defun disjoint-instance-heads-p (left right)
  "Different concrete constructors in any argument rule out unification.
Unlike one-way matching, variables on either side can be bound."
  (declare (type ty-predicate left right)
           (values boolean &optional))
  (loop :for a :in (ty-predicate-types left)
        :for b :in (ty-predicate-types right)
        :for key-a := (type-head-key a)
        :for key-b := (type-head-key b)
        :thereis (and (not (eq key-a key-b))
                      (concrete-instance-head-key-p key-a)
                      (concrete-instance-head-key-p key-b))))

(defun build-instance-index (instances)
  (declare (type list instances)
           (values instance-index &optional))
  (let ((buckets (make-hash-table :test #'eq))
        (nonlinear-head-p nil))
    (loop :for instance :in instances
          :for index :from 0
          :for pred := (ty-class-instance-predicate instance)
          :do
             (push (cons index instance)
                   (gethash (predicate-head-key pred) buckets))
             (when (repeated-type-variables pred)
               (setf nonlinear-head-p t)))
    (maphash (lambda (key entries)
               (setf (gethash key buckets) (nreverse entries)))
             buckets)
    (make-instance-index
     :instances instances
     :buckets buckets
     :nonlinear-head-p nonlinear-head-p)))

(defun merge-indexed-instance-lists (left right)
  (declare (type list left right)
           (values list &optional))
  (cond
    ((endp left)
     right)
    ((endp right)
     left)
    ((< (caar left) (caar right))
     (cons (car left)
           (merge-indexed-instance-lists (cdr left) right)))
    (t
     (cons (car right)
           (merge-indexed-instance-lists left (cdr right))))))

(defun indexed-instance-candidates-for-match (index pred)
  "Return instances that can match PRED with `predicate-match`.

This is an over-approximation based on the first predicate type. It preserves
instance order while avoiding impossible concrete-head matches such as
`Num UFix` against `Num #T`."
  (declare (type instance-index index)
           (type ty-predicate pred)
           (values list &optional))
  (let* ((buckets (instance-index-buckets index))
         (key (predicate-head-key pred))
         (variable-instances (gethash +instance-variable-head-key+ buckets)))
    (cond
      ((eq key +instance-variable-head-key+)
       (mapcar #'cdr variable-instances))
      ((broad-instance-head-key-p key)
       (instance-index-instances index))
      (t
       (mapcar #'cdr
               (merge-indexed-instance-lists
                (gethash key buckets)
                variable-instances))))))

(defun indexed-instance-candidates-for-unification (index pred)
  "Return instances that can unify with PRED with `predicate-mgu`.

When PRED has an unknown head, every concrete instance head may still determine
that variable, so this falls back to the full instance list."
  (declare (type instance-index index)
           (type ty-predicate pred)
           (values list &optional))
  (let* ((buckets (instance-index-buckets index))
         (key (predicate-head-key pred)))
    (if (concrete-instance-head-key-p key)
        (mapcar #'cdr
                (merge-indexed-instance-lists
                 (gethash key buckets)
                 (gethash +instance-variable-head-key+ buckets)))
        (instance-index-instances index))))

(defun linearize-type (type)
  "Replace each type variable occurrence in TYPE with a distinct fresh variable."
  (declare (type (or ty keyword-ty-entry list) type))
  (typecase type
    (tyvar
     (make-variable :kind (kind-of type)
                    :allow-result-p (tyvar-allow-result-p type)
                    :source-name (tyvar-source-name type)))
    (tapp
     (make-tapp
      :alias (mapcar #'linearize-type (ty-alias type))
      :from (linearize-type (tapp-from type))
      :to (linearize-type (tapp-to type))))
    (keyword-ty-entry
     (make-keyword-ty-entry
      :keyword (keyword-ty-entry-keyword type)
      :type (linearize-type (keyword-ty-entry-type type))))
    (function-ty
     (make-function-ty
      :alias (mapcar #'linearize-type (ty-alias type))
      :positional-input-types (linearize-type (function-ty-positional-input-types type))
      :keyword-input-types (linearize-type (function-ty-keyword-input-types type))
      :keyword-open-p (function-ty-keyword-open-p type)
      :output-types (linearize-type (function-ty-output-types type))))
    (result-ty
     (make-result-ty
      :alias (mapcar #'linearize-type (ty-alias type))
      :output-types (linearize-type (result-ty-output-types type))))
    (list
     (mapcar #'linearize-type type))
    (ty
     type)))

(defun linearize-pred (pred)
  (declare (type ty-predicate pred)
           (values ty-predicate &optional))
  (make-ty-predicate
   :class (ty-predicate-class pred)
   :types (linearize-type (ty-predicate-types pred))
   :location (source:location pred)))

(defun single-unifying-instance (pred instances)
  (declare (type ty-predicate pred)
           (type list instances)
           (values (or null ty-class-instance) boolean &optional))
  (let ((match nil))
    (dolist (instance instances)
      (handler-case
          (progn
            (predicate-mgu (fresh-pred (ty-class-instance-predicate instance)) pred)
            (when match
              (return-from single-unifying-instance (values nil nil)))
            (setf match instance))
        (predicate-unification-error () nil)))
    (values match (and match t))))

(defun improve-predicate-from-instance-head (env pred subs &key (instances nil instances-supplied-p))
  (declare (type environment env)
           (type ty-predicate pred)
           (type substitution-list subs)
           (type list instances)
           (values substitution-list boolean &optional))
  (multiple-value-bind (instance foundp)
      (single-unifying-instance
       pred
       (if instances-supplied-p
           instances
           (lookup-class-instances env (ty-predicate-class pred) :no-error t)))
    (unless (and foundp (not (ty-class-instance-overlap-p instance)))
      (return-from improve-predicate-from-instance-head (values subs nil)))
    (let* (;; Repeated variables inside a structural argument can refine that
           ;; argument. Relationships between separate class parameters require
           ;; functional dependencies: e.g. Into :a :a must not specialize a
           ;; declared Into :b String constraint merely because it is the only
           ;; instance loaded so far.
           (instance-pred
             (make-ty-predicate
              :class (ty-predicate-class pred)
              :types (loop :for type :in (ty-predicate-types (ty-class-instance-predicate instance))
                           :collect (first (ty-predicate-types
                                            (fresh-pred (make-ty-predicate
                                                         :class (ty-predicate-class pred)
                                                         :types (list type))))))))
           (instance-vars (type-variables instance-pred))
           (wanted-pred (apply-substitution subs pred))
           (wanted-vars (type-variables wanted-pred)))
      (unless (repeated-type-variables instance-pred)
        (return-from improve-predicate-from-instance-head (values subs nil)))
      (handler-case
          (let ((full-subs (predicate-mgu instance-pred wanted-pred))
                ;; The wanted type must already have the instance's shape.
                ;; Unification here would invent that shape merely because
                ;; there is currently only one applicable instance.
                (linear-subs (predicate-match (linearize-pred instance-pred) wanted-pred)))
            ;; Only keep wanted substitutions that come from repeated
            ;; instance variables. Substitutions also produced by the
            ;; linearized head are ordinary instance matching, not
            ;; instance-head improvement.
            (loop :with new-subs := subs
                  :with improvedp := nil
                  :for var :in wanted-vars
                  :for full-type := (apply-substitution full-subs var)
                  :for linear-type := (apply-substitution linear-subs var)
                  :when (and (not (ty= var full-type))
                             (not (ty= full-type linear-type))
                             (not (intersection (type-variables full-type)
                                                instance-vars
                                                :test #'ty=)))
                    :do (let ((previous-subs new-subs))
                          (setf new-subs (unify new-subs var full-type))
                          (unless (equalp previous-subs new-subs)
                            (setf improvedp t)))
                  :finally (return (values new-subs improvedp))))
        (coalton-internal-type-error ()
          (values subs nil))))))

(defun map-fundep-pairs (env preds against visit)
  (loop :for remaining :on preds :for pred := (first remaining)
        :for name := (ty-predicate-class pred) :for class := (lookup-class env name)
        :for vars := (ty-class-class-variables class) :for types := (ty-predicate-types pred)
        :when (ty-class-fundeps class)
          :do (dolist (other (or against (rest remaining)))
                (when (eq name (ty-predicate-class other))
                  (dolist (fd (ty-class-fundeps class))
                    (let* ((others (ty-predicate-types other))
                           (l (project-elements (fundep-to fd) vars types))
                           (r (project-elements (fundep-to fd) vars others)))
                      ;; Shared outputs agree regardless of how large the keys are.
                      (unless (every #'eq l r)
                        (funcall visit pred other (project-elements (fundep-from fd) vars types)
                                 (project-elements (fundep-from fd) vars others) l r))))))))

(defun compare-predicate-fundeps (env preds subs against equations unify-outputs &key new-keys-only)
  "Relate outputs with equal determinants, within PREDS or from PREDS to AGAINST."
  (flet ((normalize (types)
           (let ((types (apply-substitution subs types)))
             (if equations (apply-substitution equations types) types))))
    (map-fundep-pairs env preds against
      (lambda (pred other keys other-keys l r)
        (when (and (or (not new-keys-only) (not (every #'ty= keys other-keys)))
                   (every #'ty= (normalize keys) (normalize other-keys)))
          (handler-case (setf subs (funcall unify-outputs subs (normalize l) (normalize r)))
            (coalton-internal-type-error ()
              (error 'context-fundep-conflict :first-pred (apply-substitution subs pred)
                                              :second-pred (apply-substitution subs other))))))))
  subs)

(defun improve-independent-outputs (compare subs unify-outputs)
  "Prefer independent equations before using any protected alias. Return whether one was deferred."
  (let ((blocked nil))
    (flet ((relate (s left right)
             (multiple-value-bind (next deferred) (funcall unify-outputs s left right)
               (when deferred (setf blocked t))
               next)))
      (loop :for next := (funcall compare subs #'relate)
            :when (or (not blocked) (equalp subs next)) :return (values next blocked)
            :do (setf subs next)))))

(defun match-supplied-outputs (subs left right untouchables &optional independent remember-alias)
  (loop :with blocked := nil :for l :in left :for r :in right
        :do (cond
              ((not untouchables) (setf subs (try-unify subs l r)))
              (t (handler-case
                     (multiple-value-bind (next deferred)
                         (unify-scoped-outputs subs (list l) (list r) untouchables :independent independent)
                       (setf subs next)
                       (when deferred
                         (setf blocked t)
                         (when remember-alias (funcall remember-alias l r))))
                   ;; A different supplied output does not prove this wanted.
                   (coalton-internal-type-error () nil))))
        :finally (return (values subs blocked))))

(defun match-supplied-fundeps (env facts available subs equations untouchables remember-alias)
  (unless available (return-from match-supplied-fundeps subs))
  (flet ((compare (s unify) (compare-predicate-fundeps env facts s available equations unify))
         (full (s l r) (match-supplied-outputs s l r untouchables)))
    (if untouchables
        (improve-independent-outputs #'compare subs
                                     (lambda (s l r) (match-supplied-outputs s l r untouchables t remember-alias)))
        (compare subs #'full))))

(defun comparison-edges-to-candidates (variables dependencies comparisons)
  "Follow each changed output through intermediate keys up to the first candidates."
  (when (every (lambda (edge) (subsetp (cdr edge) variables :test #'ty=)) comparisons)
    (return-from comparison-edges-to-candidates comparisons))
  (let ((through (loop :for (from . to) :in dependencies
                       :append (loop :for v :in from :unless (member v variables :test #'ty=)
                                     :collect (cons (list v) to)))))
    (loop :for (need . changed) :in comparisons
          :for reached := (if (subsetp changed variables :test #'ty=) changed (generic-closure changed through :test #'ty=))
          :for outputs := (intersection variables reached :test #'ty=)
          :when outputs :collect (cons need outputs))))

(defun ready-dependency-variables (variables dependencies &optional comparisons default-agreements priorities deferred)
  "Return candidates with no upstream candidate outside their component.
Within a ready cycle, first respect PRIORITIES that rule out another default,
then prefer unblocked elements and informative COMPARISONS. DEFAULT-AGREEMENTS
identifies comparisons whose outputs would agree at their pending defaults."
  (let ((comparisons (comparison-edges-to-candidates variables dependencies comparisons))
        (inputs (make-hash-table :test #'eql)) (ready (make-hash-table :test #'eql))
        (upstream (make-hash-table :test #'eql)))
    (dolist (v variables)
      (let ((id (tyvar-id v)))
        (setf (gethash id inputs) nil (gethash id ready) v)))
    (loop :for (from . to) :in (append priorities comparisons dependencies)
          :for keys := (mapcar #'tyvar-id (remove-if #'tyvar-rigid-p from))
          :when keys
            :do (dolist (key keys) (unless (nth-value 1 (gethash key inputs)) (setf (gethash key inputs) nil)))
                (dolist (v to)
                  (unless (tyvar-rigid-p v)
                    (dolist (key keys) (pushnew key (gethash (tyvar-id v) inputs))))))
    (dolist (component (tarjan-scc (loop :for id :being :the :hash-keys :of inputs :using (hash-value keys)
                                         :collect (cons id keys))))
      (let ((wait (some (lambda (id) (some (lambda (key) (gethash key upstream)) (gethash id inputs))) component))
            (members (loop :for id :in component :for v := (gethash id ready) :when v :collect v)))
        (when (or wait members)
          (dolist (id component)
            (setf (gethash id upstream) t)
            (when wait (remhash id ready)))
          (when (and (not wait) (rest members) (or comparisons priorities deferred))
            (let* ((local (loop :for (need . out) :in priorities
                                :for from := (intersection need members :test #'ty=)
                                :for to := (intersection out members :test #'ty=)
                                :when (and from to) :collect (cons from to)))
                   (free (if local (ready-dependency-variables members local) members))
                   (free (or (set-difference free deferred :test #'ty=) free))
                   (selected (if (and comparisons (rest free)) (ready-comparison-keys free comparisons default-agreements) free)))
              (dolist (v (set-difference members selected :test #'ty=)) (remhash (tyvar-id v) ready)))))))
    (remove-if-not (lambda (v) (gethash (tyvar-id v) ready)) variables)))

(defun map-type-disagreements (left right normalize fn)
  "Visit differing components, comparing quantified types under the same binders."
  (labels ((visit (l r)
             (cond
               ((or (eq l r) (ty= (funcall normalize l) (funcall normalize r))) nil)
               ((or (and (tapp-p l) (tapp-p r))
                    (and (function-ty-p l) (function-ty-p r) (same-function-shape-p l r))
                    (and (result-ty-p l) (result-ty-p r)
                         (= (length (result-ty-output-types l)) (length (result-ty-output-types r)))))
                (mapc #'visit (type-children l) (type-children r)))
               ((and (forall-ty-p l) (forall-ty-p r) (call-with-aligned-forall-binders l r #'visit-qualified)))
               (t (funcall fn l r))))
           (visit-qualified (l r)
             (let ((ps (qualified-ty-predicates l)) (qs (qualified-ty-predicates r)))
               (when (and (= (length ps) (length qs))
                          (every (lambda (p q) (eq (ty-predicate-class p) (ty-predicate-class q))) ps qs))
                 (loop :for p :in ps :for q :in qs :do (mapc #'visit (ty-predicate-types p) (ty-predicate-types q)))
                 (visit (qualified-ty-type l) (qualified-ty-type r))
                 t))))
    (mapc #'visit left right)))

(defun differing-output-variables (left right normalize)
  (let ((changed nil))
    (map-type-disagreements left right normalize
      (lambda (l r) (setf changed (union-tys changed (type-variables (list l r))))))
    changed))

(defun choice-equation-variables (type)
  (append (type-variables type) (open-function-origins type)))

(defun choice-extension (choice trial)
  "Additional equations imposed by CHOICE under TRIAL, and whether the two are compatible."
  (unless trial (return-from choice-extension (values (cdr choice) t)))
  (handler-case
      (loop :with delta := nil :for s :in (cdr choice)
            :do (setf delta (unify delta (apply-substitution trial (substitution-from s))
                                         (apply-substitution trial (substitution-to s))))
            :finally (return (values delta t)))
    ((or unification-error infinite-type-unification-error kind-mismatch-error) () (values nil nil))))

(defun map-key-match-disagreements (keys patterns visit)
  "Visit wanted components that must change for one substitution of PATTERNS to match KEYS."
  (let ((bindings nil))
    (labels ((compare (key pattern)
               (cond
                 ((and (tapp-p key) (tapp-p pattern))
                  (compare (tapp-from key) (tapp-from pattern))
                  (compare (tapp-to key) (tapp-to pattern)))
                 (t
                  (handler-case
                      (dolist (s (match pattern key))
                        (let ((old (find (substitution-from s) bindings :key #'substitution-from :test #'ty=)))
                          (if old
                              (map-type-disagreements (list (substitution-to s)) (list (substitution-to old)) #'identity visit)
                              (push s bindings))))
                    (coalton-internal-type-error () (funcall visit key pattern)))))))
      (mapc #'compare keys patterns))))

(defun minimal-enabling-choices (keys others choices incidence equations
                                 &key first-only (initial-mask 0) conflicts consistent-p match-key)
  "Return (CHOICE-MASK . UNIFIER) pairs for the inclusion-minimal sets that make the keys equal.
Masks index CHOICES, not type-variable IDs. EQUATIONS are already justified in the comparison scope.
With FIRST-ONLY, stop at one witness extending INITIAL-MASK. Skip known CONFLICTS and
accept a solution only if CONSISTENT-P, when supplied, accepts its mask and unifier."
  (let ((visited (make-hash-table :test #'eql)) (solutions nil))
    (labels ((representative-index (trial)
               ;; An unused equation mentioning X now mentions the variables
               ;; in its representative, e.g. after X = Pair Y Z.
               (let ((index nil))
                 (dolist (s trial index)
                   (let ((bits (gethash (tyvar-id (substitution-from s)) incidence 0)))
                     (dolist (v (choice-equation-variables (substitution-to s)))
                       (unless index (setf index (make-hash-table :test #'eql)))
                       (let ((id (tyvar-id v))) (setf (gethash id index) (logior bits (gethash id index 0)))))))))
             (incident (vars index)
               (let ((mask 0))
                 (dolist (v vars mask)
                   (let ((id (tyvar-id v)))
                     (setf mask (logior mask (gethash id incidence 0) (if index (gethash id index 0) 0)))))))
             (next-options (left right used index origins)
               ;; Every solution must repair this disagreement. An open
               ;; function's origin can also replace its entire shape.
               (let ((best nil) (open (incident origins index)))
                 (flet ((disagreement (l r)
                          (let ((mask (logandc2 (logior open (incident (type-variables (list l r)) index)) used)))
                            (when (zerop mask) (return-from next-options 0))
                            (when (or (not best) (< (logcount mask) (logcount best))) (setf best mask)))))
                   (if match-key (map-key-match-disagreements left right #'disagreement)
                       (map-type-disagreements left right #'identity #'disagreement)))
                 (or best (logandc2 open used))))
             (walk (used trial &optional partners)
               (when (or (gethash used visited) (some (lambda (mask) (= mask (logand used mask))) conflicts)
                         (some (lambda (s) (= (logand used (car s)) (car s))) solutions))
                 (return-from walk))
               (setf (gethash used visited) t)
               (let ((left (apply-substitution trial keys)) (right (apply-substitution trial others)))
                 (when (if match-key (match-list-p left right) (every #'ty= left right))
                   (when (and consistent-p (not (funcall consistent-p used trial))) (return-from walk))
                   (when first-only (return-from minimal-enabling-choices (list (cons used trial))))
                   (setf solutions (delete-if (lambda (s) (= used (logand used (car s)))) solutions))
                   (push (cons used trial) solutions)
                   (return-from walk))
                 (let* ((terms (append left right)) (origins (open-function-origins terms))
                        (index (representative-index trial))
                        (options (next-options left right used index origins)))
                   (when (and partners (< (logcount partners) (logcount options))) (setf options partners))
                   (unless (zerop options)
                     (let ((visible (append origins (type-variables terms))))
                       (loop :for c :across choices :for i :from 0 :when (logbitp i options)
                             :do (let* ((next (logior used (ash 1 i))) (delta (choice-extension c trial))
                                        (bound (mapcar #'substitution-from delta)))
                                   (when delta
                                     ;; If the key is untouched, a minimal solution
                                     ;; must include a partner that uses this binding.
                                     (let ((partners (unless (intersection bound visible :test #'ty=)
                                                       (logandc2 (incident bound index) next))))
                                       (unless (eql partners 0)
                                         (walk next (compose-substitution-lists delta trial) partners))))))))))))
      (walk initial-mask equations))
    solutions))

(defun given-comparison-fields (env givens)
  (let ((givens (instantiate-context-superclasses env givens)))
    (values (distinct-superclass-predicates env givens #'context-superclasses)
            (given-evidence-equations env givens))))

(defun freeze-variables (vars)
  "Make a simultaneous rigid view, retaining kinds and result capabilities."
  (loop :for v :in vars :unless (tyvar-rigid-p v)
        :collect (make-substitution :from v :to (make-skolem :kind (kind-of v) :source-name (tyvar-source-name v)
                                                             :allow-result-p (tyvar-allow-result-p v)))))

(defstruct choice-row-scope
  (wanted (util:required 'wanted) :type ty-predicate :read-only t)
  (available nil :type ty-predicate-list :read-only t)
  ;; For a saved occurrence the output is not a fact here. Keep the other
  ;; columns to decide whether it can still guard this particular use.
  (inputs nil :type (or null ty-predicate) :read-only t)
  (saved nil :type list :read-only t))

(defun choice-consistency-groups (env facts available &optional caller-subs)
  "Project wanted and supplied rows for comparison, and instance patterns for
one-way matching. Saved suppliers only guard the originating occurrence's table."
  (let ((wanted (make-hash-table :test #'eq)) (given (make-hash-table :test #'eq)) (groups nil) (tables nil) (callers nil))
    (dolist (p facts) (push p (gethash (ty-predicate-class p) wanted)))
    (dolist (p available) (push p (gethash (ty-predicate-class p) given)))
    (maphash
     (lambda (name ps)
       (let* ((class (lookup-class env name)) (vars (ty-class-class-variables class))
              (state (when (ty-class-fundeps class) (lookup-fundep-environment env name)))
              (guards (when (and (ty-class-fundeps class) (some #'predicate-context ps))
                        (loop :for p :in ps :collect
                          (multiple-value-bind (saved fixed) (predicate-supplier-guards p caller-subs)
                            (let ((matching (loop :for g :in saved :when (eq name (ty-predicate-class g)) :collect g)))
                              (when fixed
                                (setf callers (union-tys callers (intersection fixed (choice-equation-variables (cons p matching))
                                                                             :test #'ty=))))
                              matching))))))
         (loop :for fd :in (ty-class-fundeps class) :for i :from 0
               :do (flet ((row (p)
                            (let ((types (ty-predicate-types p)))
                              (cons (project-elements (fundep-from fd) vars types)
                                    (project-elements (fundep-to fd) vars types))))
                          (inputs (p)
                            (make-ty-predicate :class name
                             :types (loop :for v :in vars :for ty :in (ty-predicate-types p)
                                          :when (or (member v (fundep-from fd)) (not (member v (fundep-to fd))))
                                            :collect ty))))
                     (let* ((available (gethash name given)) (rows (mapcar #'row ps)) (fields (mapcar #'row available))
                            (entries (immutable-listmap-lookup state i :no-error t))
                            (scopes (when entries
                                      (loop :for p :in ps :for gs := guards :then (cdr gs)
                                            :for saved := (loop :for g :in (car gs) :collect (list* g (inputs g) (cdr (row g))))
                                            :collect (when (or available saved)
                                                       (make-choice-row-scope :wanted p :available available
                                                                              :inputs (when saved (inputs p)) :saved saved))))))
                       (when (or fields (rest rows)) (push (cons rows fields) groups))
                       (dolist (entry entries)
                         (let* ((pattern (fresh-fundep-entry entry))
                                (private (set-difference (type-variables (fundep-entry-to pattern))
                                                         (type-variables (fundep-entry-from pattern)) :test #'ty=)))
                           (loop :for row :in rows :for scope :in scopes
                                 ;; Context-only names belong to an occurrence, not to the table.
                                 :do (push (list row (if private (fresh-fundep-entry entry) pattern) scope)
                                           tables)))))))))
     wanted)
    (values groups tables callers)))

(defun match-fundep-entry (entry keys)
  (unless (some #'match-impossible-p (fundep-entry-from entry) keys)
    (handler-case (values (apply-substitution (match-list keys (fundep-entry-from entry)) (fundep-entry-to entry)) t)
      (coalton-internal-type-error () (values nil nil)))))

(defun choice-table-refinement (row entry scope trial)
  "Return only the instance output refinement valid for every possible supplier.
An impossible static output is a conflict only if there is no supplied alternative."
  (multiple-value-bind (right matched) (match-fundep-entry entry (apply-substitution trial (car row)))
    (unless matched (return-from choice-table-refinement nil))
    (let ((left (apply-substitution trial (cdr row))) (right (apply-substitution trial right)))
      (unless scope (return-from choice-table-refinement (unify-list nil left right)))
      (let* ((goal (apply-substitution trial (choice-row-scope-wanted scope)))
             (suppliers (possible-suppliers goal (apply-substitution trial (choice-row-scope-available scope)) nil)))
        (loop :for (guard inputs . outputs) :in (choice-row-scope-saved scope)
              :for full := (possible-suppliers goal (list (apply-substitution trial guard)) nil)
              :if full :do (push (first full) suppliers)
              :else :do
                 ;; The arm's output may no longer be usable, even though its
                 ;; tag and key still match. Do not assert a different fallback.
                 (handler-case
                     (let ((m (match-supplier (apply-substitution trial (choice-row-scope-inputs scope))
                                              (apply-substitution trial inputs))))
                       (unless (every #'ty= (apply-substitution m right) (apply-substitution m (apply-substitution trial outputs)))
                         (return-from choice-table-refinement nil)))
                   (predicate-unification-error () nil)))
        (unless suppliers (return-from choice-table-refinement (unify-list nil left right)))
        (let ((delta (handler-case (unify-list nil left right)
                       ((or unification-error infinite-type-unification-error kind-mismatch-error) () nil))))
          (when delta
            (shared-fallback-bindings goal (apply-substitution delta goal) delta suppliers nil)))))))

(defun consistent-choice-trial-p (groups trial &optional choices (mask 0) tables)
  "Can TRIAL, extended by the choices in MASK, satisfy all equal-key outputs?
New equations can enable further comparisons. The private unifier is for
comparing choices only; it must not escape the scheduler."
  (labels ((relate (left right)
             (unless (every #'eq left right)
               (let ((delta (unify-list nil (apply-substitution trial left) (apply-substitution trial right))))
                 (when delta (setf trial (compose-substitution-lists delta trial))))))
           (compare-group (group before)
             (let ((buckets (make-hash-table :test #'eql)))
               (flet ((visit (row wanted-p)
                        (let* ((keys (apply-substitution before (car row)))
                               (key (first keys))
                               (bucket (cond ((tyvar-p key) (tyvar-id key)) (key (type-head-key key))))
                               (entry (assoc keys (gethash bucket buckets) :test (lambda (a b) (every #'ty= a b)))))
                          (dolist (out (cdr entry)) (relate out (cdr row)))
                          (when wanted-p
                            (if entry (push (cdr row) (cdr entry))
                                (push (list keys (cdr row)) (gethash bucket buckets)))))))
                 (dolist (p (car group)) (visit p t))
                 (dolist (p (cdr group)) (visit p nil))))))
    (handler-case
        (progn
          (loop :for i :below (integer-length mask) :when (logbitp i mask)
                :do (let ((step (cdr (aref choices i))))
                      (if trial
                          (dolist (s step) (setf trial (unify trial (substitution-from s) (substitution-to s))))
                          (setf trial step))))
          (loop :for before := trial
                :do (dolist (group groups) (compare-group group before))
                    (loop :for (row entry scope) :in tables :for delta := (choice-table-refinement row entry scope trial)
                          :when delta :do (setf trial (compose-substitution-lists delta trial)))
                :until (eq before trial)
                :finally (return (values t trial))))
      ((or unification-error infinite-type-unification-error kind-mismatch-error) () nil))))

(defun independent-choice-inputs (dependencies affected-p)
  "Determinant variables that no pending default can change, even indirectly."
  (let* ((inputs (remove-duplicates (loop :for (from) :in dependencies :append from) :test #'ty=))
         (varying (generic-closure (remove-if-not affected-p inputs)
                    (loop :for (from . to) :in dependencies
                          :append (loop :for v :in from :collect (cons (list v) to)))
                    :test #'ty=)))
    (set-difference inputs varying :test #'ty=)))

(defun dependent-choice-variables (changed keys dependencies &optional co-inputs)
  "Follow changes through whole determinants. KEYS are already known, not new
outputs to propagate around a cycle. CO-INPUTS may be supplied by other choices."
  (loop :with reached := changed :with known := (union-tys reached keys co-inputs)
        :for before := reached
        :do (loop :for (from . to) :in dependencies
                  :when (and (intersection from reached :test #'ty=) (subsetp from known :test #'ty=))
                    :do (dolist (v to)
                          (unless (or (member v from :test #'ty=) (member v keys :test #'ty=) (member v reached :test #'ty=))
                            (push v reached)
                            (pushnew v known :test #'ty=))))
        :when (eq before reached) :return reached))

(defun choice-restrictions (choice &key elements-only)
  "Return variables whose shapes are restricted and pairs whose components must agree."
  (let ((aliases nil) (groups nil))
    (loop :for s :in (cdr choice) :for from := (substitution-from s) :for to := (substitution-to s)
          :unless (or (ty= from to) (and elements-only (ty= from (car choice))))
            :do (when (or (not (tyvar-p to)) (tyvar-rigid-p to) (and (tyvar-allow-result-p from) (not (tyvar-allow-result-p to))))
                  (push (list from) groups))
                (dolist (v (remove-duplicates (choice-equation-variables to) :test #'ty=))
                  (unless (tyvar-rigid-p v)
                    (let ((others (assoc v aliases :test #'ty=)))
                      ;; FROM = Wrap V both fixes a shape and relates its field to V.
                      (push (list from v) groups)
                      (dolist (other (cdr others)) (push (list from other) groups))
                      (if others (push from (cdr others)) (push (list v from) aliases))))))
    groups))

(defun choice-restricts-variables-p (choice variables)
  (some (lambda (group) (subsetp group variables :test #'ty=)) (choice-restrictions choice)))

(defun element-predecessors (choices sources independent dependencies viable-p note-support extra-links)
  "Order an element restriction after the other choices that can determine its
endpoints. Each source is (choice mask, changed variables, already known inputs).
NOTE-SUPPORT reports whether a support actually blocks the target's default.
These edges order defaults; they are not functional dependencies of the program."
  (let* ((all (1- (ash 1 (length choices)))) (cache (make-hash-table :test #'eql)) (edges nil) (components nil)
         (deps (remove-if-not #'car dependencies))
         (direct (loop :for (head . step) :across choices :for i :from 0 :for bit := (ash 1 i)
                       :when (funcall viable-p bit)
                         :collect (cons bit (loop :for s :in step :for v := (substitution-from s)
                                                  :when (or (ty= v head) (not (tyvar-p (substitution-to s))))
                                                    :collect v))))
         (outputs (union-tys (loop :for (nil . to) :in deps :append to)
                             (loop :for (nil changed) :in sources :append changed)
                             (loop :for (nil . vs) :in direct :append vs)))
         (targets (loop :for c :across choices :for i :from 0
                        :for groups := (remove-if-not (lambda (vs) (subsetp vs outputs :test #'ty=))
                                                      (choice-restrictions c :elements-only t))
                        :when groups :collect (cons i groups))))
    (unless targets (return-from element-predecessors nil))
    (labels ((determined (mask)
               (multiple-value-bind (vs present) (gethash mask cache)
                 (when present (return-from determined vs)))
               (let* ((active (remove-if-not (lambda (s) (= (car s) (logand mask (car s)))) sources))
                      (fixed (loop :for (bit . vs) :in direct :when (logtest bit mask) :append vs))
                      (known (append fixed independent (loop :for (nil outs inputs) :in active :append (append outs inputs))))
                      (available (generic-closure known deps :test #'ty=)))
                 (setf (gethash mask cache)
                       (union-tys fixed (loop :for (nil outs inputs) :in active
                                              :append (dependent-choice-variables outs (append independent inputs) deps available))))))
             (independent-witness-p (vars allowed seen &optional incompatible)
               (when (or (gethash allowed seen) (not (subsetp vars (determined allowed) :test #'ty=)))
                 (return-from independent-witness-p nil))
               (setf (gethash allowed seen) t)
               (flet ((verified (mask)
                        (multiple-value-bind (ok trial) (funcall viable-p mask)
                          (and ok (plusp mask)
                               (every (lambda (v)
                                        (let ((rep (apply-substitution trial v)))
                                          (or (not (tyvar-p rep)) (tyvar-rigid-p rep)
                                              (and (tyvar-allow-result-p v) (not (tyvar-allow-result-p rep)))
                                              (loop :for (need outs) :in sources
                                                    :thereis (and (= need (logand mask need)) (member v outs :test #'ty=))))))
                                      vars)
                               (or (not incompatible) (not (nth-value 1 (choice-extension incompatible trial))))))))
                 (let* ((need (shrink allowed (lambda (m) (subsetp vars (determined m) :test #'ty=))))
                        (local (unless (verified need) (logand allowed (region-mask vars))))
                        ;; Reachability is only an upper bound. In particular,
                        ;; S := Seq E does not tell us what E is.
                        (conflict (cond ((not local) (return-from independent-witness-p need))
                                        ((/= local allowed) (return-from independent-witness-p (independent-witness-p vars local seen incompatible)))
                                        ((not (funcall viable-p need)) need)
                                        ((verified allowed) (return-from independent-witness-p (shrink allowed #'verified)))
                                        ((funcall viable-p allowed) (return-from independent-witness-p nil))
                                        (t (shrink allowed (complement viable-p))))))
                   (loop :for i :below (integer-length conflict)
                         :thereis (and (logbitp i conflict)
                                       (independent-witness-p vars (logandc2 allowed (ash 1 i)) seen incompatible))))))
             (shrink (mask test)
               (loop :for i :below (integer-length mask) :when (logbitp i mask)
                     :do (let ((less (logandc2 mask (ash 1 i)))) (when (funcall test less) (setf mask less))))
               mask)
             (region-mask (vars)
               ;; An unrelated incompatible pair cannot help determine these
               ;; endpoints. Drop disconnected choices before branching on conflicts.
               (unless components
                 (setf components
                       (type-variable-components
                        (append (funcall extra-links)
                                (loop :for (from . to) :in deps :collect (append from to))
                                (loop :for (nil outs inputs) :in sources :collect (append outs inputs))
                                (loop :for (head . step) :across choices
                                      :collect (cons head (loop :for s :in step :append
                                                          (cons (substitution-from s) (choice-equation-variables (substitution-to s))))))))))
               (let ((regions (mapcar (lambda (v) (gethash (tyvar-id v) components)) vars)))
                 (loop :for (head) :across choices :for i :from 0
                       :when (member (gethash (tyvar-id head) components) regions :test #'eq) :sum (ash 1 i)))))
      (loop :for (i . groups) :in targets :for c := (aref choices i) :for bit := (ash 1 i)
            :for allowed := (logandc2 all bit)
            :do (dolist (vars groups)
                  (let ((support (independent-witness-p vars allowed (make-hash-table :test #'eql))))
                    (when support
                      (unless (funcall note-support support bit)
                        ;; A compatible outer shape can still contain a field
                        ;; that a further lookup or literal fixes differently.
                        (let* ((elements (remove (car c) (cdr c) :key #'substitution-from :test #'ty=))
                               (strong (independent-witness-p vars allowed (make-hash-table :test #'eql) (cons (car c) elements))))
                          (when strong (funcall note-support strong bit))))
                      (push (cons vars (list (car c))) edges))))))
    edges))

(defun choice-comparison-dependencies (env facts choices dependencies &optional givens pending caller-subs trial-callers)
  "Order representation choices before outputs of comparisons they enable in the expanded FACTS.
Trial substitutions test entire keys and their output equations; they never supply evidence.
The second value marks comparisons that can agree at compatible defaults.
The third lists heads whose default alone would force inconsistent outputs.
The fourth orders element restrictions after their independent producers.
The last two are priorities witnessed by incompatible unifiers: current
supports, and still-viable remainders of previously started supports."
  (let ((choices (coerce choices 'vector))
        (by-variable (make-hash-table :test #'eql))
        (relevant (make-hash-table :test #'eql))
        (viability (make-hash-table :test #'eql))
        (available nil) (equations nil) (groups nil) (tables nil) (callers nil) (trials nil) (conflicts nil) (priorities nil))
    (when givens
      (multiple-value-setq (available equations) (given-comparison-fields env givens)))
    (multiple-value-setq (groups tables callers) (choice-consistency-groups env facts available caller-subs))
    (when trial-callers
      (setf callers (union-tys callers
                    (funcall trial-callers
                             (cons facts (loop :for choice :across choices :append
                                          (loop :for s :in (cdr choice) :collect (substitution-from s) :collect (substitution-to s))))
                             caller-subs))))
    ;; Apply justified conversions first. Caller identities are rigid whether
    ;; they occur in a supplied head, a wanted, or a proposed element equation.
    (when (or available callers)
      (let ((freeze (freeze-variables
                     (choice-equation-variables (apply-substitution equations (append callers (mapcar #'ty-predicate-types available)))))))
        (when freeze (setf equations (compose-substitution-lists freeze equations)))))
    (loop :for c :across choices :for i :from 0 :for bit := (ash 1 i)
          :do (dolist (s (cdr c))
                (dolist (v (cons (substitution-from s) (choice-equation-variables (substitution-to s))))
                  (let ((id (tyvar-id v))) (setf (gethash id by-variable) (logior bit (gethash id by-variable 0)))))))
    ;; A zero mask marks a relevant lookup input without attributing a
    ;; default to it. A private H = Seq A, by itself, does not constrain A.
    (flet ((mark (v mask)
             (let ((id (tyvar-id v))) (setf (gethash id relevant) (logior mask (gethash id relevant 0))))))
      (loop :for c :across choices :for i :from 0 :for bit := (ash 1 i)
            :do (dolist (s (cdr c))
                  (let ((from (substitution-from s)))
                    (mark from bit)
                    (when (or (not (ty= from (car c))) (/= bit (gethash (tyvar-id from) by-variable)))
                      (dolist (v (choice-equation-variables (substitution-to s))) (mark v bit))))))
      (loop :for (from) :in dependencies :do (dolist (v from) (mark v 0)))
      (dolist (s equations)
        (dolist (v (cons (substitution-from s) (choice-equation-variables (substitution-to s)))) (mark v 0))))
    (labels ((relevant-p (v) (gethash (tyvar-id v) relevant))
             (affected-choices (vars)
               (let ((bits 0))
                 (dolist (v vars bits) (setf bits (logior bits (gethash (tyvar-id v) relevant 0))))))
             (heads-in (mask)
               (loop :for c :across choices :for i :from 0 :when (logbitp i mask) :collect (car c)))
             (viable-p (mask &optional (trial nil trial-p))
               (multiple-value-bind (entry found) (gethash mask viability)
                 (when found (return-from viable-p (values (car entry) (cdr entry)))))
               (when (some (lambda (bad) (= bad (logand mask bad))) conflicts) (return-from viable-p nil))
               (multiple-value-bind (ok result)
                   (if trial-p (consistent-choice-trial-p groups trial nil 0 tables)
                       (consistent-choice-trial-p groups equations choices mask tables))
                 (unless ok (push mask conflicts))
                 (setf (gethash mask viability) (and ok (cons t result)))
                 (values ok result)))
             (blocking-edge (mask targets)
               (let* ((trial (nth-value 1 (viable-p mask)))
                      (blocked (loop :for c :across choices :for i :from 0
                                     :when (and (logbitp i targets) (not (logbitp i mask))
                                                (not (nth-value 1 (choice-extension c trial))))
                                       :collect (car c))))
                 (when blocked (cons (heads-in mask) blocked))))
             (note-support (mask targets)
               (let ((edge (blocking-edge mask targets)))
                 (when edge (push edge priorities))))
             (current-mask (heads &optional omit-missing)
               (let ((mask 0))
                 (dolist (h heads mask)
                   (let ((i (position h choices :key #'car :test #'ty=)))
                     (cond (i (setf mask (logior mask (ash 1 i))))
                           ((not omit-missing) (return-from current-mask nil)))))))
             (support-links ()
               (append (loop :for (ps . gs) :in groups :collect (choice-equation-variables (append ps gs)))
                       (loop :for (nil nil scope) :in tables :when scope
                             :collect (let ((fields (append (choice-row-scope-available scope)
                                                            (mapcar #'car (choice-row-scope-saved scope)))))
                                        (choice-equation-variables (mapcar #'ty-predicate-types (cons (choice-row-scope-wanted scope) fields)))))
                       (loop :for s :in equations :collect
                             (cons (substitution-from s) (choice-equation-variables (substitution-to s))))))
             (local (types) (if equations (apply-substitution equations types) types))
             (compare (p q keys others left right)
               (declare (ignore p q))
               (unless (and (not (every #'ty= (local keys) (local others)))
                            (or (some #'relevant-p (differing-output-variables left right #'identity))
                                (some #'relevant-p (open-function-origins (append left right)))))
                 (return-from compare))
               (loop :for (mask . trial) :in (minimal-enabling-choices keys others choices by-variable equations
                                                                        :conflicts conflicts :consistent-p #'viable-p)
                     :for l := (apply-substitution trial left) :for r := (apply-substitution trial right)
                     :for changed := (differing-output-variables l r #'identity)
                     :when changed :do (push (list mask trial changed keys others left right) trials))))
      (loop :for i :below (length choices) :do (viable-p (ash 1 i)))
      ;; Independent literals have fresh builder states. Comparing them
      ;; cannot order anything unless an output can feed a key or a choice.
      (when (some (lambda (edge) (some #'relevant-p (cdr edge))) dependencies)
        (map-fundep-pairs env facts nil #'compare))
      ;; A supplied field may have discharged the second occurrence already.
      ;; Compare against it without adding it to the residual requirements.
      (when available (map-fundep-pairs env facts available #'compare))
      (loop :for (row entry scope) :in tables :for (keys . left) := row :for pattern := (fundep-entry-from entry)
            :when (and (some #'relevant-p (choice-equation-variables left))
                       (not (match-list-p (local keys) pattern)))
              :do (loop :for (mask . trial) :in (minimal-enabling-choices keys pattern choices by-variable equations
                                                   :match-key t :conflicts conflicts :consistent-p #'viable-p)
                        :for inputs := (apply-substitution trial keys)
                        :for delta := (choice-table-refinement row entry scope trial)
                        :when delta
                          :do (let* ((out (apply-substitution trial left))
                                     (right (apply-substitution delta out))
                                     (vars (choice-equation-variables (append inputs out)))
                                     (changed (intersection (mapcar #'substitution-from delta)
                                                (loop :for group :in (choice-restrictions (cons nil delta))
                                                      :when (subsetp group vars :test #'ty=) :append group) :test #'ty=)))
                                (when (some #'relevant-p changed)
                                  (push (list mask trial changed keys nil left right) trials)))))
      (let ((independent (when (some (lambda (d) (rest (car d))) dependencies)
                           (independent-choice-inputs dependencies (lambda (v) (plusp (gethash (tyvar-id v) relevant 0))))))
            (edges nil) (sources nil) (default-agreements nil))
        (loop :for (mask trial changed keys others left right) :in (nreverse trials)
              :do (let* ((heads (heads-in mask))
                         ;; A downstream lookup may use the whole tuple, not its changed field.
                         (originals (loop :for s :in trial
                                          :when (intersection (choice-equation-variables (substitution-to s)) changed :test #'ty=)
                                            :collect (substitution-from s)))
                         (outputs (append originals changed))
                         (terms (append left right))
                         (agreed (set-difference (union-tys (choice-equation-variables terms)
                                                            (choice-equation-variables (apply-substitution trial terms)))
                                                 outputs :test #'ty=))
                         (known (append heads agreed (choice-equation-variables (append keys others))
                                        (choice-equation-variables (apply-substitution trial keys))))
                         (determined (dependent-choice-variables outputs (append independent known) dependencies)))
                    (push (list mask outputs known) sources)
                    (note-support mask (affected-choices determined))
                    (when (and (plusp (logandc2 (affected-choices outputs) mask))
                               (minimal-enabling-choices left right choices by-variable trial
                                 :first-only t :initial-mask mask
                                 ;; The remaining defaults may make the outputs agree and let
                                 ;; a reverse FD determine this key instead of committing it.
                                 :consistent-p (lambda (used subst)
                                                 (declare (ignore subst))
                                                 (viable-p (logandc2 used mask)))))
                      ;; Projection preserves the key list of each comparison.
                      (unless default-agreements (setf default-agreements (make-hash-table :test #'eq)))
                      (setf (gethash heads default-agreements) t))
                    (push (cons heads (union-tys outputs
                                       (loop :for c :across choices :for i :from 0
                                             :when (and (not (logbitp i mask)) (choice-restricts-variables-p c determined))
                                               :collect (car c))))
                          edges)))
        (let ((element-deps (element-predecessors choices sources independent dependencies #'viable-p #'note-support #'support-links)))
          (values edges default-agreements
                  (loop :for c :across choices :for i :from 0 :unless (viable-p (ash 1 i)) :collect (car c))
                  element-deps priorities
                  (loop :for (need . blocked) :in pending :for mask := (current-mask need)
                        :when (and mask (viable-p mask))
                          :append (let ((edge (blocking-edge mask (current-mask blocked t))))
                                    (when edge (list edge))))))))))

(defun alias-comparison-dependencies (env goals aliases available equations)
  "Which supplied names would expose an FD comparison with new output information?
Use their targets only to test keys, never as evidence or as inferred output types."
  (let* ((hints (remove-if (lambda (s)
                             (some (lambda (other)
                                     (and (ty= (substitution-from s) (substitution-from other))
                                          (not (ty= (substitution-to s) (substitution-to other)))))
                                   aliases))
                           aliases))
         (keys-with-hints (mapcar #'substitution-from hints))
         (edges nil))
    (labels ((normal (ty ss)
               (let ((ty (if ss (apply-substitution ss ty) ty)))
                 (if equations (apply-substitution equations ty) ty)))
             (same-keys (a b ss) (every (lambda (l r) (ty= (normal l ss) (normal r ss))) a b))
             (compare (p q keys others l r)
               (declare (ignore p q))
               (when (and (not (same-keys keys others nil)) (same-keys keys others hints))
                 (let ((changed (differing-output-variables l r (lambda (ty) (normal ty hints)))))
                   (when changed
                     (let ((needed (loop :for v :in (intersection keys-with-hints (type-variables (append keys others)) :test #'ty=)
                                         :unless (same-keys keys others (remove v hints :key #'substitution-from :test #'ty=))
                                           :collect v)))
                       (when needed (push (cons needed changed) edges))))))))
      (map-fundep-pairs env goals nil #'compare)
      (when available (map-fundep-pairs env goals available #'compare)))
    edges))

(defun ready-comparison-keys (members comparisons &optional default-agreements)
  "Select the keys of comparisons that can advance this ready component."
  (flet ((contributors (ready edges)
           (remove-if-not (lambda (v) (some (lambda (edge) (member v (car edge) :test #'ty=)) edges)) ready)))
    (let* ((edges (loop :for (need . outputs) :in comparisons
                        :for affected := (intersection outputs members :test #'ty=)
                        :when (and affected (intersection need members :test #'ty=)
                                   (some (lambda (v) (some (lambda (w) (not (ty= v w))) affected)) need))
                          :collect (cons need affected)))
           ;; All comparisons already ordered the outer components. Inside a
           ;; cycle, a duplicate call whose outputs agree at their defaults
           ;; must not block the key that can establish a different representation.
           (edges (or (and default-agreements (remove-if (lambda (e) (gethash (car e) default-agreements)) edges)) edges))
           ;; A smaller key can advance the solver without committing the
           ;; additional aliases in its supersets, even if both look ready.
           (minimal (remove-if (lambda (edge)
                                 (some (lambda (other)
                                         (and (< (length (car other)) (length (car edge)))
                                              (subsetp (car other) (car edge) :test #'ty=)))
                                       edges))
                               edges)))
      (loop :with fallback := nil
            :for ready := (ready-dependency-variables members minimal)
            :for whole := (remove-if-not (lambda (edge) (subsetp (car edge) ready :test #'ty=)) minimal)
            :when whole
              :return (let ((fewest (loop :for (need) :in whole :minimize (length need))))
                        (contributors ready (remove-if-not (lambda (edge) (= fewest (length (car edge)))) whole)))
            :do (let ((partial (remove-if-not (lambda (edge) (intersection (car edge) ready :test #'ty=)) minimal)))
                  (unless partial (return (or fallback ready)))
                  ;; An incomplete key cannot hold up a wholly enabled cycle.
                  (unless fallback (setf fallback (contributors ready partial)))
                  (setf minimal (set-difference minimal partial)))))))

(defun ready-alias-variables (env facts aliases &key givens available equations)
  "Release upstream supplied names first. Within a cycle, prefer the keys of
comparisons that can actually fire. Supply lexical GIVENS or their already
materialized AVAILABLE fields and comparison EQUATIONS, never hypothetical suppliers."
  (let ((vars (remove-duplicates (mapcar #'substitution-from aliases) :test #'ty=)))
    (unless (rest vars) (return-from ready-alias-variables vars))
    (when givens (multiple-value-setq (available equations) (given-comparison-fields env givens)))
    (multiple-value-bind (deps goals) (collect-fundep-vars env facts)
      (let ((comparisons (alias-comparison-dependencies env goals aliases available equations)))
        (ready-dependency-variables vars deps comparisons)))))

(defun select-supplied-aliases (env facts pairs subs untouchables select available equations)
  (let ((aliases nil))
    (dolist (pair (reverse pairs))
      (setf aliases (match-supplied-outputs aliases (list (apply-substitution subs (car pair)))
                                            (list (apply-substitution subs (cdr pair))) untouchables)))
    (flet ((retain (domains)
             (setf aliases (remove-if-not (lambda (s) (member (substitution-from s) domains :test #'ty=)) aliases))))
      (when (and aliases (or select (rest aliases)))
        (setf facts (apply-substitution subs facts))
        (when select (retain (funcall select aliases subs facts)))
        (when (rest aliases)
          (retain (ready-alias-variables env facts aliases :available (apply-substitution subs available)
                                                           :equations equations)))))
    aliases))

(defun public-supplied-substitutions (env wanted available equations untouchables select)
  (let* ((pairs nil)
         (subs (match-supplied-fundeps env wanted available nil equations untouchables
                                       (lambda (l r) (push (cons l r) pairs)))))
    (compose-substitution-lists (select-supplied-aliases env wanted pairs subs untouchables select available equations) subs)))

(defun scoped-alias-selector (select local names visible)
  (when select
    (lambda (candidates subs facts)
      (declare (ignore facts))
      ;; The outer scheduler knows public variables, not the solver's
      ;; current representatives. Purely internal aliases need not wait.
      (let* ((domains (mapcar #'substitution-from candidates))
             (owners (loop :for v :in local
                           :for reps := (intersection domains (type-variables (apply-substitution subs v)) :test #'ty=)
                           :when reps :collect (cons v reps)))
             (allowed (when owners
                        (funcall select
                          (loop :for (v) :in owners
                                :for ty := (apply-substitution names (apply-substitution candidates (apply-substitution subs v)))
                                :collect (make-substitution :from v :to (if (subsetp (type-variables ty) visible :test #'ty=) ty v))))))
             (blocked (loop :for (v . reps) :in owners :unless (member v allowed :test #'ty=) :append reps)))
        (set-difference domains blocked :test #'ty=)))))

(defun improve-predicate-fundeps (env preds subs &key (unify-outputs #'unify-list) against equations untouchables supplied-p)
  (flet ((compare (s unify) (compare-predicate-fundeps env preds s against equations unify)))
    (unless untouchables (return-from improve-predicate-fundeps (compare subs unify-outputs)))
    (multiple-value-bind (improved blocked)
        (improve-independent-outputs #'compare subs (lambda (s l r) (unify-scoped-outputs s l r untouchables :independent t)))
      (unless blocked (return-from improve-predicate-fundeps improved))
      ;; Keep the same flexible openings for the entire trial, including
      ;; result variables that a single-value occurrence makes stricter.
      (let* ((open (loop :for v :in untouchables :collect (make-substitution :from v :to (fresh-type-renamer v))))
             (trial (compose-substitution-lists open (compose-substitution-lists equations improved))))
        (loop :for next := (compare-predicate-fundeps env preds trial against nil #'unify-list)
              :until (equalp trial next) :do (setf trial next)))
      (if supplied-p
          (compare improved (lambda (s l r) (unify-scoped-outputs s l r untouchables)))
          improved))))

(defun enclosing-variable-representatives (subs watermark &optional pattern-scope declared)
  (let ((bound (car pattern-scope)) (outer (cdr pattern-scope)))
    (choice-equation-variables
     (append declared outer (loop :for s :in subs :for v := (substitution-from s)
                         :when (and (or (and watermark (< (tyvar-id v) watermark))
                                        (member v declared :test #'ty=) (member v outer :test #'ty=))
                                    (not (and bound (gethash (tyvar-id v) bound))))
                           :collect (substitution-to s))))))

(defun scoped-caller-variables (vars subs watermark pattern-scope &optional declared)
  "Find caller-chosen names and their later representatives, but not names
introduced solely by a pattern equation. A reflected operand also protects
its surrounding monotypes, whether or not they have explicit declarations."
  (when vars
    (let ((outer (enclosing-variable-representatives subs watermark pattern-scope declared)))
      (remove-if-not (lambda (v) (or (and watermark (< (tyvar-id v) watermark)) (member v outer :test #'ty=))) vars))))

(defun pattern-input-scope (watermark before after parent &optional declared)
  "Snapshot caller representatives before the pattern. Only later body equations can extend them."
  (unless (or watermark declared) (return-from pattern-input-scope parent))
  (when (eq before after)
    (return-from pattern-input-scope
      (if (and declared (not (subsetp declared (cdr parent) :test #'ty=)))
          (cons (car parent) (enclosing-variable-representatives before watermark parent declared))
          parent)))
  (let ((bound (make-hash-table :test #'eql)))
    (dolist (s after) (setf (gethash (tyvar-id (substitution-from s)) bound) t))
    (cons bound (enclosing-variable-representatives before watermark parent declared))))

(defun scoped-fundep-substitutions (env preds givens subs watermark
                                    &key private-parameters fixed-variables hidden-variables scope-watermark protected-inputs
                                      possible-fields pattern-scope declared facts-only select-aliases on-parameters)
  "Improve fresh variables in PREDS without specializing the enclosing scope.
A private instance parameter may name a dictionary's hidden field; a reflected type may not.
FACTS-ONLY compares the heads and inherited FDs without selecting instances.
With :GIVEN, improve the actual dictionaries' own fresh field types rather than opening hypothetical fields.
With :SUPPLIED, compare only the public wanted heads against fields available at this site.
DECLARED are lexical binders that cannot be opened for a hypothetical supplier match.
The second value lists frozen operand variables opened only for hypothetical supplier matches."
  (unless preds (return-from scoped-fundep-substitutions nil))
  (when (and facts-only (not (context-has-fundeps-p env preds)))
    (return-from scoped-fundep-substitutions nil))
  (let* ((wanted (if subs (apply-substitution subs preds) preds))
         (given-facts-p (eq facts-only ':given))
         (supplied-p (eq facts-only ':supplied))
         (facts (when (and facts-only (not supplied-p))
                  (distinct-superclass-predicates env wanted (if given-facts-p #'context-superclasses #'instantiate-superclasses))))
         (vars (type-variables (if given-facts-p facts wanted))))
    (when (and private-parameters (notany (lambda (v) (>= (tyvar-id v) watermark)) vars))
      (return-from scoped-fundep-substitutions nil))
    (let* ((givens (instantiate-context-superclasses env (apply-substitution subs givens)))
           (available (loop :for given :in givens :append (superclass-closure env given)))
           (possible-fields (when possible-fields (apply-substitution subs possible-fields)))
           (field-vars (type-variables available))
           (private-field-vars (set-difference field-vars (type-variables givens) :test #'ty=))
           ;; An older variable may now be represented by a fresh variable or a type containing one.
           (outer (enclosing-variable-representatives subs watermark))
           (local (remove-if (lambda (v)
                               (or (< (tyvar-id v) watermark) (tyvar-rigid-p v)
                                   (member v field-vars :test #'ty=) (member v outer :test #'ty=)
                                   (member v fixed-variables :test #'ty=)
                                   (member v protected-inputs :test #'ty=)))
                             vars))
           ;; Protect inputs during solving, not by filtering a completed
           ;; substitution: a local improvement might rely on changing an input.
           (fixed (set-difference (union-tys vars field-vars (type-variables possible-fields)) local :test #'ty=))
           (freeze (freeze-variables fixed))
           (names (loop :for s :in freeze :collect (make-substitution :from (substitution-to s) :to (substitution-from s))))
           (equations (cond
                        (given-facts-p
                         (when (some #'pattern-given-p wanted)
                           (pattern-given-equations env (apply-substitution freeze wanted))))
                        ((or supplied-p (not facts-only)) (given-evidence-equations env givens freeze))))
           ;; An input allocated inside the operand can still coincide with a
           ;; supplier after the arm. It remains rigid for the actual FD solve.
           (matchable
             (when (and (not facts-only) scope-watermark (or protected-inputs (< scope-watermark watermark)))
               (let ((captured (scoped-caller-variables vars subs scope-watermark pattern-scope declared)))
                 (loop :for s :in names :for v := (substitution-to s)
                       :when (and (member v vars :test #'ty=)
                                  (not (member v private-field-vars :test #'ty=))
                                  (not (member v captured :test #'ty=))
                                  (not (member v fixed-variables :test #'ty=)))
                         :collect s))))
           (untouchables (apply-substitution freeze fixed))
           (visible (unless private-parameters
                      (set-difference (union-tys vars (type-variables givens))
                                      hidden-variables
                                      :test #'ty=)))
           (select (scoped-alias-selector select-aliases local names visible))
           (parameters nil)
           (improved (cond
                       (supplied-p
                        (public-supplied-substitutions env (apply-substitution freeze wanted) (apply-substitution freeze available)
                                                       equations untouchables select))
                       (facts-only
                        (close-predicate-fundeps env (apply-substitution freeze facts) #'unify-list
                                                 :untouchables untouchables :supplied-p given-facts-p :equations equations))
                       (t
                        (nth-value 1 (solve-fundeps env (apply-substitution freeze wanted) nil
                                                   :available (apply-substitution freeze available)
                                                   :possible-fields (apply-substitution freeze possible-fields)
                                                   :given-equations equations
                                                   :supplier-equations (if matchable
                                                                           (compose-substitution-lists matchable equations)
                                                                           equations)
                                                   :select-aliases select :untouchables untouchables
                                                   :on-parameters (when on-parameters
                                                                    (lambda (ps) (setf parameters (revappend ps parameters)))))))))
           (hidden (unless private-parameters
                     (union-tys hidden-variables
                                (set-difference field-vars visible :test #'ty=))))
           (aliases (when (and equations hidden)
                      (loop :for v :in visible
                            :for local-type := (apply-substitution names (apply-substitution equations (apply-substitution freeze v)))
                            :when (intersection hidden (type-variables local-type) :test #'ty=)
                              :collect (cons local-type v)))))
      ;; Keep determined structure such as List b. If b is only a fresh name
      ;; for a wanted variable, use that variable rather than exporting a renaming.
      (dolist (v local)
        (let ((rep (apply-substitution improved v)))
          (when (and (tyvar-p rep) (not (tyvar-rigid-p rep)) (not (member rep vars :test #'ty=))
                     (not (find rep names :key #'substitution-from :test #'ty=)))
            (push (make-substitution :from rep :to v) names))))
      ;; Scheduling uses the caller's representatives, not this solve's temporary skolems.
      (when parameters (funcall on-parameters (apply-substitution names (apply-substitution improved parameters))))
      (let ((outputs (loop :for v :in local :collect (cons v (apply-substitution names (apply-substitution improved v))))))
        (labels ((private-p (ty) (and hidden (intersection hidden (type-variables ty) :test #'ty=)))
                 (name-for (witness)
                   (or (loop :for (v . ty) :in outputs
                             :when (and (ty= ty witness)
                                        (or (not (tyvar-allow-result-p v)) (tyvar-allow-result-p witness)))
                               :return v)
                       (fresh-type-renamer witness)))
                 (public (ty)
                   (cond
                     ((not (private-p ty)) ty)
                     ((cdr (assoc ty aliases :test #'ty=)))
                     ((tyvar-p ty)
                      ;; Keep one public parameter for this witness in the wanted
                      ;; predicates and results. It may occur only inside a constructor.
                      (let ((name (name-for ty)))
                        (push (cons ty name) aliases)
                        name))
                     (t (map-monotype-components #'public ty)))))
          (values (loop :for (v . ty) :in outputs :for out := (public ty)
                        :unless (or (ty= v out) (private-p out))
                          :collect (make-substitution :from v :to out))
                  (mapcar #'substitution-to matchable)))))))

(defun improve-instance-parameters (env parameters givens watermark)
  "Instantiate context-only variables of a selected dictionary without changing its head."
  (apply-substitution (scoped-fundep-substitutions env parameters givens nil watermark :private-parameters t)
                      parameters))

(defun match-supplier (pattern given)
  ;; A variable shared with the target denotes the same unknown on both
  ;; sides. Matching each occurrence independently can demand both p=k and p=p.
  (let* ((flexible (remove-if #'tyvar-rigid-p (type-variables given)))
         (vars (when flexible (type-variables pattern))))
    (unless (intersection vars flexible :test #'ty=)
      (return-from match-supplier (predicate-match pattern given)))
    (let* ((freeze (loop :for v :in flexible :unless (member v vars :test #'ty=)
                           :collect (make-substitution :from v :to (make-skolem :kind (kind-of v)
                                                                                :allow-result-p (tyvar-allow-result-p v)))))
           (restore (loop :for s :in freeze :collect (make-substitution :from (substitution-to s) :to (substitution-from s))))
           (match (predicate-mgu pattern (apply-substitution freeze given))))
      (if restore
          (loop :for s :in match :collect (make-substitution :from (substitution-from s)
                                                             :to (apply-substitution restore (substitution-to s))))
          match))))

(defun possible-suppliers (goal available equations)
  "Return (GIVEN . MATCH) alternatives for a still-undecided GOAL. A match is not evidence."
  (when available
    (let ((pattern (if equations (apply-substitution equations goal) goal)))
      (loop :for given :in available
            :when (eq (ty-predicate-class pattern) (ty-predicate-class given))
              :append (let ((given (if equations (apply-substitution equations given) given)))
                        (handler-case (let ((match (match-supplier pattern given)))
                                        (list (cons (apply-substitution match given) match)))
                          (predicate-unification-error () nil)))))))

(defun shared-fallback-bindings (goal improved trial suppliers equations)
  "Keep the part of TRIAL's refinement shared by the supplied alternatives, without choosing one."
  (let ((vars (type-variables goal)) (holes nil))
    (labels ((local (ty) (if equations (apply-substitution equations ty) ty))
             (images (ty)
               (let ((ty (local ty)))
                 (loop :for (nil . match) :in suppliers :collect (apply-substitution match ty))))
             (hole (ty others)
               ;; Equal disagreements share a name, including an existing wanted
               ;; variable if it already denotes this tuple of alternatives.
               (let ((cases (cons ty others)))
                 (or (cdr (assoc cases holes :test (lambda (xs ys) (every #'ty= xs ys))))
                     (let* ((pack (some (lambda (x) (or (result-ty-p x) (and (tyvar-p x) (tyvar-allow-result-p x)))) cases))
                            (name (or (find-if (lambda (v)
                                                 (and (not (tyvar-rigid-p v))
                                                      (eq (tyvar-allow-result-p v) pack)
                                                      (ty= ty (apply-substitution trial v))
                                                      (every #'ty= others (images v))))
                                               vars)
                                      (make-variable :kind (kind-of ty) :allow-result-p pack))))
                       (when (every (lambda (other) (match-list-p (list other) (list name))) cases)
                         (push (cons cases name) holes)
                         name)))))
             (component (ty others)
               (or (shared ty others) (hole ty others)))
             (slots (row rows)
               (loop :for x :in row :for columns := rows :then (mapcar #'cdr columns)
                     :for common := (component x (mapcar #'car columns))
                     :unless common :do (return (values nil nil))
                     :collect common :into types :finally (return (values types t))))
             (shared-function (ty others)
               (let ((pos (function-ty-positional-input-types ty)) (kw (function-ty-keyword-input-types ty)))
                 (flet ((inputs (f)
                          (let ((args (function-ty-positional-input-types f)) (entries (function-ty-keyword-input-types f)))
                            (unless (and (= (length args) (length pos)) (= (length entries) (length kw))
                                         (eq (function-ty-keyword-open-p f) (function-ty-keyword-open-p ty)))
                              (return-from shared-function nil))
                            (append args (loop :for k :in kw
                                               :for e := (find (keyword-ty-entry-keyword k) entries :key #'keyword-ty-entry-keyword)
                                               :unless e :do (return-from shared-function nil)
                                               :collect (keyword-ty-entry-type e)))))
                        (result (f) (output-types-result-type (function-ty-output-types f))))
                   (multiple-value-bind (args ok) (slots (inputs ty) (mapcar #'inputs others))
                     (when ok
                       (let ((out (component (result ty) (mapcar #'result others)))
                             (origins (mapcar #'function-ty-origin (cons ty others))))
                         (when out
                           (make-function-ty
                            :positional-input-types (subseq args 0 (length pos))
                            :keyword-input-types (mapcar (lambda (e x) (make-keyword-ty-entry :keyword (keyword-ty-entry-keyword e) :type x))
                                                         kw (nthcdr (length pos) args))
                            :keyword-open-p (function-ty-keyword-open-p ty)
                            ;; Never attach one alternative's private keyword extension to all.
                            :origin (cond ((every #'identity origins) (component (first origins) (rest origins)))
                                          ((some #'identity origins) (make-variable)))
                            :output-types (normalize-function-output-types (list out))))))))))
             (shared (ty others)
               (cond
                 ((and (function-ty-p ty) (every #'function-ty-p others)) (shared-function ty others))
                 ((and (result-ty-p ty)
                       (every (lambda (other) (and (result-ty-p other)
                                                  (= (length (result-ty-output-types ty)) (length (result-ty-output-types other))))) others))
                  (multiple-value-bind (types ok) (slots (result-ty-output-types ty) (mapcar #'result-ty-output-types others))
                    (when ok (make-result-ty :output-types types))))
                 ((and (tapp-p ty) (every #'tapp-p others))
                  (let ((head (shared (tapp-from ty) (mapcar #'tapp-from others))))
                    (when head
                      (let* ((arg (tapp-to ty)) (args (mapcar #'tapp-to others))
                             (common (component arg args)))
                        (cond
                          ((and (eq head (tapp-from ty)) (eq common arg)) ty)
                          (common (make-tapp :from head :to common)))))))
                 ((every #'ty= others (images ty)) ty))))
      (let* ((pattern (local improved))
             (whole-p (every (lambda (entry)
                               (handler-case (progn (predicate-match (apply-substitution (cdr entry) pattern) (car entry)) t)
                                 (predicate-unification-error () nil)))
                             suppliers)))
        (loop :for v :in vars :for ty := (apply-substitution trial v)
              :for common := (unless (ty= v ty) (if (and whole-p (not (open-function-origins ty))) ty (shared ty (images v))))
              :when common :collect (make-substitution :from v :to common))))))

(defun common-fallback-improvement (env goal suppliers available possible-fields equations supplier-equations untouchables history
                                    select-aliases)
  "Try the static alternative in isolation. Keep only a refinement of GOAL valid for every possible supplier."
  (let* ((hook *instance-selection-hook*) (selections nil)
         (*instance-selection-hook* (and hook (lambda (p inst) (push (cons p inst) selections))))
         (trial (handler-case
                    (nth-value 1 (solve-fundeps env (list goal) nil :available available :possible-fields possible-fields
                                               :given-equations equations :supplier-equations supplier-equations
                                               :untouchables untouchables :select-aliases select-aliases
                                               :fallback-trial (cons goal history)))
                  ;; Failure of this unselected path does not rule out a supplied dictionary.
                  ((or ambiguous-instance-error context-fundep-conflict fundep-nontermination) () nil)))
         (improved (and trial (apply-substitution trial goal))))
    (when (and improved (not (predicate-subsumes-p improved goal)))
      (let ((common (shared-fallback-bindings goal improved trial suppliers supplier-equations)))
        (when common
          (dolist (selection (nreverse selections)) (funcall hook (car selection) (cdr selection))))
        common))))

(defun max-predicate-height (preds equations &optional cache)
  "Greatest height of PREDS and of their spellings under the given EQUATIONS."
  (loop :for p :in (if equations (append preds (apply-substitution equations preds)) preds)
        :maximize (predicate-height p cache)))

(defun solve-fundeps (env preds subs &key given-expansions available possible-fields given-equations
                                       (supplier-equations given-equations) untouchables fallback-trial select-aliases on-parameters)
  "First, this function creates and applies substitutions to preds based
on functional dependencies that constrain them with respect to one
another, and then this function creates and applies substitutions to
preds based on functional dependencies that constrain them with
respect to defined type class instances. The values returned are the
predicates with all substitutions applied and the new substitutions.
GIVEN-EXPANSIONS, if supplied, fixes the identities of the hidden
variables in dictionaries already in scope. AVAILABLE contains supplied
dictionary fields with fixed variables: their FDs can improve a wanted
output, including one introduced by reducing an instance prerequisite.
POSSIBLE-FIELDS only constrain hypothetical fallback comparisons; they are not FD facts or proof of a goal.
GIVEN-EQUATIONS compare arguments under pattern evidence, not instance heads.
SUPPLIER-EQUATIONS may additionally open protected variables for hypothetical matches only.
UNTOUCHABLES include already rigid inputs as well as temporary skolems; a possible equality is not a binding.
SELECT-ALIASES, if supplied, receives the candidate aliases, substitution and local facts.
It returns the domains that can be released after considering the caller's wider scope.
FALLBACK-TRIAL is (GOAL . HISTORY) when probing a static alternative without nested probes.
ON-PARAMETERS observes instantiated prerequisites of selected dictionaries, not hypothetical fallback trials.

Signal FUNDEP-NONTERMINATION if improvement keeps specializing PREDS
without reaching a fixed point within +FUNDEP-MAX-DEPTH+ rounds."
  (declare (type environment env)
           (type ty-predicate-list preds)
           (type substitution-list subs)
           (values ty-predicate-list substitution-list &optional))

  (let ((candidates (append possible-fields available))
        (input-preds preds)
        (input-subs subs)
        (class-cache (make-hash-table :test #'eq))
        (instance-index-cache (make-hash-table :test #'eq)))
    (labels ((class-for (class-name)
               (multiple-value-bind (class foundp)
                   (gethash class-name class-cache)
                 (if foundp
                     class
                     (setf (gethash class-name class-cache)
                           (lookup-class env class-name)))))
             (with-superclasses (roots subs &optional expansions)
               (when (and (not (rest roots))
                          (or (null roots) (not (ty-class-superclasses (class-for (ty-predicate-class (first roots)))))))
                 (return-from with-superclasses roots))
               (loop :with seen := (make-hash-table :test #'equalp)
                     :with level := roots
                     :while level
                     :for fresh := (loop :for pred :in level :for key := (superclass-view-key pred)
                                         :unless (gethash key seen)
                                           :collect pred :and :do (setf (gethash key seen) t))
                     :append fresh
                     :do (setf level (loop :for pred :in fresh :for applied := (apply-substitution subs pred)
                                           :append (or (superclass-evidence applied expansions)
                                                       (instantiate-superclasses (class-for (ty-predicate-class pred)) applied))))))
             (instance-index-for (class-name)
               (multiple-value-bind (index foundp)
                   (gethash class-name instance-index-cache)
                 (if foundp
                     index
                     (setf (gethash class-name instance-index-cache)
                           (build-instance-index
                            (lookup-class-instances env class-name :no-error t))))))
             (improve-predicate-with-index (pred subs index)
               (if (not (instance-index-nonlinear-head-p index))
                   (values subs nil)
                   (let ((pred (apply-substitution subs pred)))
                     (multiple-value-bind (improved-subs improvedp)
                         (improve-predicate-from-instance-head
                          env
                          pred
                          subs
                          :instances (indexed-instance-candidates-for-unification
                                      index
                                      pred))
                       (if (or improvedp (null given-equations))
                           (values improved-subs improvedp)
                           (let ((rewritten (apply-substitution given-equations pred)))
                             (if (type-predicate= pred rewritten)
                                 (values subs nil)
                                 (improve-predicate-from-instance-head
                                  env
                                  rewritten
                                  subs
                                  :instances (indexed-instance-candidates-for-unification
                                              index
                                              rewritten)))))))))
             (instance-improvementp (preds)
               "Can any predicate be improved from a non-linear instance head?"
               (loop :for pred :in preds
                     :for index := (instance-index-for (ty-predicate-class pred))
                     :thereis (nth-value
                                1
                                (improve-predicate-with-index pred subs index)))))

      ;; Even a class with no FDs may have a selected dictionary whose
      ;; prerequisites determine the type of a captured field or collection.
      (unless (or on-parameters (context-has-fundeps-p env preds) (context-has-fundeps-p env candidates)
                  (instance-improvementp preds))
        (return-from solve-fundeps (values preds subs)))

      ;; This block is meant to simplify PREDS if instances exist in the
      ;; environment which constrain them by functional dependencies or by
      ;; repeated variables in an instance head.
      ;; Each generated goal carries its instance path and the superclass
      ;; fields to compare at the next round of improvement.
      (let ((origins (make-hash-table :test #'eq))
            (deferred-aliases nil)
            (seen-aliases nil))
        (cond
          (candidates
           (dolist (pred preds)
             (let ((fields (rest (with-superclasses (list pred) subs given-expansions))))
               (when (or fields fallback-trial)
                 (setf (gethash pred origins) (cons (cdr fallback-trial) fields))))))
          (t (setf preds (with-superclasses preds subs given-expansions))))
        (labels ((trial-root-p (p)
                   (and fallback-trial
                        (eq (ty-predicate-class p) (ty-predicate-class (car fallback-trial)))
                        (multiple-value-bind (origin present) (gethash p origins)
                          (and present (eq (car origin) (cdr fallback-trial))))))
                 (remember-alias (l r)
                   (unless seen-aliases (setf seen-aliases (make-hash-table :test #'equalp)))
                   (let ((pair (cons l r)))
                     (unless (gethash pair seen-aliases)
                       (setf (gethash pair seen-aliases) t)
                       (push pair deferred-aliases))))
                 (match-available (facts subs)
                   ;; A static alternative cannot get its root output from
                   ;; the very supplier it is being compared with.
                   (when fallback-trial (setf facts (remove-if #'trial-root-p facts)))
                   (match-supplied-fundeps env facts available subs given-equations untouchables #'remember-alias))
                 (relate (facts subs &optional against)
                   (improve-predicate-fundeps env facts subs :against against :equations given-equations
                                              :untouchables untouchables))
                 (improve-field (field subs)
                   ;; A saved field is a type fact, not a second instance request.
                   ;; Its table entry cannot override a possible lexical supplier.
                   (let ((goal (apply-substitution subs field)))
                     (when (some (lambda (p) (given-predicate= goal p given-equations)) available)
                       (return-from improve-field subs))
                     (let ((suppliers (possible-suppliers goal candidates supplier-equations)))
                       (unless suppliers (return-from improve-field (generate-fundep-subs% env goal subs)))
                       (let* ((trial (generate-fundep-subs% env goal nil))
                              (common (and trial (shared-fallback-bindings goal (apply-substitution trial goal)
                                                                          trial suppliers supplier-equations))))
                         (if common (compose-substitution-lists common subs) subs)))))
                 (substitute-preds (preds subs)
                   (loop :for pred :in preds
                         :for applied := (apply-substitution subs pred)
                         :do (unless (eq applied pred)
                               (setf (gethash applied origins) (gethash pred origins)))
                         :collect applied)))
          (loop :with new-subs := nil
                :with preds-generated := nil
                :with passive-fields := nil
                :with revisit-fields-p := nil
                ;; The caller's predicates under SUBS at the start of each of
                ;; the last two quarters of the rounds, most recent first.
                :with snapshots := nil
                :for i :below +fundep-max-depth+
                :for table-fields := (and revisit-fields-p passive-fields)
                :for pending := nil
                :do
                   (when (or (= i (floor +fundep-max-depth+ 2))
                             (= i (floor (* 3 +fundep-max-depth+) 4)))
                     (push (apply-substitution subs input-preds) snapshots))

                   ;; Repeat pairwise improvement after instance improvement too:
                   ;; either may expose equal determinants for the next pass.
                   (let* ((fields (loop :for p :in preds :append (cdr (gethash p origins))))
                          (facts (if (or fields revisit-fields-p) (append preds fields table-fields) preds)))
                     (setf new-subs (relate facts subs))
                     ;; Unchanged passive fields have already met each other and the givens.
                     ;; Only the current goals can expose another comparison with them.
                     (when (and passive-fields (not revisit-fields-p))
                       (setf new-subs (relate facts new-subs passive-fields)))
                     (when available
                       (setf new-subs (match-available facts new-subs))))
                   (setf preds (substitute-preds preds new-subs))

                   (loop :with applied-inputs := (append available (apply-substitution new-subs input-preds))
                         :with fixed-vars := (type-variables applied-inputs)
                         :with height-cache := (make-hash-table :test #'eq)
                         :with max-given-height := (max-predicate-height applied-inputs given-equations height-cache)
                         :for pred :in preds
                         :for applied-pred := (apply-substitution new-subs pred)
                         :for rewritten-pred := (and given-equations
                                                     (let ((rw (apply-substitution given-equations applied-pred)))
                                                       (and (not (type-predicate= applied-pred rw)) rw)))
                         :for trial-root := (trial-root-p pred)
                         :for supplied := (unless trial-root
                                            (some (lambda (p) (given-predicate= applied-pred p given-equations)) available))
                         :for class-name := (ty-predicate-class pred)
                         :for class := (class-for class-name)
                         :for origin := (gethash pred origins)
                         :for history := (car origin)
                         :for fields := (cdr origin)
                         ;; Don't enter a fallback subtree while a sibling can still make
                         ;; the supplied dictionary applicable. Its prerequisites need not hold.
                         :for suppliers := (when (and candidates (not supplied) (not trial-root)
                                                      (or (not (eq supplier-equations given-equations))
                                                          (some (complement #'tyvar-rigid-p) (type-variables applied-pred))))
                                             (possible-suppliers applied-pred candidates supplier-equations))
                         :for index := (instance-index-for class-name)
                         :for instance-candidates := (indexed-instance-candidates-for-match
                                                      index
                                                      pred)
                         ;; If there are super-predicates then add those
                         ;; predicates into the list of preds and remove
                         ;; this predicate from the list since it will give
                         ;; us no new type information. The new predicates
                         ;; are examined in the next round, so every round
                         ;; reduces each predicate that an instance matches
                         ;; and rounds measure the depth of the reductions.
                         :for effective-pred := applied-pred
                         :for instance := (unless (or supplied suppliers)
                                            (or (lookup-class-instance-in-list pred instance-candidates :no-error t)
                                                (when rewritten-pred
                                                  (let ((inst (lookup-class-instance-in-list
                                                               rewritten-pred
                                                               (indexed-instance-candidates-for-match index rewritten-pred)
                                                               :no-error t)))
                                                    (when inst
                                                      (setf effective-pred rewritten-pred)
                                                      inst)))))
                         :for substituted-history
                           := (when (and instance
                                         (find instance history :key #'car :test #'eq))
                                (loop :for (prev-inst . prev-pred) :in history
                                      :collect (cons prev-inst
                                                     (apply-substitution new-subs prev-pred))))
                         :for blocked-p := (and instance
                                                (instance-recursion-blocked-p
                                                 env
                                                 instance
                                                 effective-pred
                                                 substituted-history
                                                 fixed-vars
                                                 max-given-height
                                                 height-cache))

                         ;; Keep inherited FDs after reducing the dictionary: a sibling may
                         ;; fix a determinant later. These facts are not dictionary requests.
                         :when suppliers :do (push (list applied-pred suppliers history) pending)
                         :when (and fields (not suppliers))
                           :do (setf (gethash pred origins) (list history))
                               (cond
                                 ((and instance (not blocked-p))
                                  (dolist (field fields)
                                    (when (ty-class-fundeps (class-for (ty-predicate-class field)))
                                      (let ((p (apply-substitution subs field)))
                                        (unless (member p passive-fields :test #'type-predicate=)
                                          (push p passive-fields)
                                          (push p table-fields))))))
                                 ((not supplied)
                                  (dolist (field fields)
                                    (setf (gethash field origins) (list history))
                                    (push field preds))
                                  (setf preds-generated t)))

                         :when (and instance (not blocked-p))
                           :do (let ((next-history (acons instance effective-pred history))
                                     (parameters (instantiate-instance-context instance effective-pred)))
                                 (when (and on-parameters parameters (not fallback-trial)) (funcall on-parameters parameters))
                                 (dolist (parameter parameters)
                                   (let ((child (make-ty-predicate :class (ty-predicate-class parameter)
                                                                   :types (ty-predicate-types parameter)
                                                                   :location (source:location pred))))
                                     (setf (gethash child origins) (cons next-history (rest (with-superclasses (list child) nil))))
                                     (push child preds)))
                                 (setf preds (remove pred preds :test #'eq)
                                       preds-generated t))

                         :when (and (not supplied) (not suppliers) (or (not instance) blocked-p))
                           :do (multiple-value-bind (improved-subs improvedp)
                                   (improve-predicate-with-index pred new-subs index)
                                 (when (and (not improvedp) rewritten-pred)
                                   (multiple-value-setq (improved-subs improvedp)
                                     (improve-predicate-with-index rewritten-pred new-subs index)))
                                 (when improvedp
                                   (setf new-subs improved-subs)
                                   (return)))
                               (when (ty-class-fundeps class)
                                 (let ((before new-subs))
                                   (setf new-subs (generate-fundep-subs% env applied-pred new-subs))
                                   (when (and rewritten-pred (eq new-subs before))
                                     (setf new-subs (generate-fundep-subs% env rewritten-pred new-subs))))))
                   (dolist (field table-fields)
                     (setf new-subs (improve-field field new-subs)))
                   (when (and pending (not fallback-trial) (not preds-generated) (equalp new-subs subs))
                     (dolist (entry pending)
                       (destructuring-bind (original suppliers history) entry
                         (let ((goal (apply-substitution new-subs original)))
                           (unless (eq goal original)
                             (setf suppliers (possible-suppliers goal candidates supplier-equations)))
                           (when suppliers
                             (let ((common (common-fallback-improvement env goal suppliers available possible-fields given-equations
                                                                        supplier-equations untouchables history select-aliases)))
                               (when common (setf new-subs (compose-substitution-lists common new-subs)))))))))
                   ;; A later round can expose a determinant, even after the
                   ;; original goal has reduced to its instance prerequisites.
                   (when (and deferred-aliases (not preds-generated) (equalp new-subs subs))
                     (let ((aliases (select-supplied-aliases env (append input-preds preds passive-fields)
                                                             deferred-aliases subs untouchables select-aliases available given-equations)))
                       (when aliases (setf new-subs (compose-substitution-lists aliases subs)))))
                   (cond
                     ((equalp new-subs subs)
                      (unless preds-generated (return-from solve-fundeps (values preds subs)))
                      (setf revisit-fields-p nil))
                     (t
                      (let ((applied (apply-substitution new-subs passive-fields)))
                        (setf revisit-fields-p (not (every #'eq passive-fields applied)))
                        (when revisit-fields-p
                          (setf passive-fields (remove-duplicates applied :test #'type-predicate= :from-end t))))
                      (setf subs new-subs)))
                   (setf preds-generated nil)
                   (setf preds (substitute-preds preds subs))
                :finally
                   ;; Running out of rounds alone does not show that improvement
                   ;; diverged: reductions through instances can recur without
                   ;; improving anything, and improvement can rename variables
                   ;; without constraining them. Improvement that does not
                   ;; terminate keeps specializing the caller's predicates, which
                   ;; no finite solution allows.
                   (let ((growing
                           (loop :for input-pred :in input-preds
                                 :for earlier :in (second snapshots)
                                 :for later :in (first snapshots)
                                 :for final :in (apply-substitution subs input-preds)
                                 :unless (or (predicate-subsumes-p later earlier)
                                             (predicate-subsumes-p final later))
                                   :collect (apply-substitution input-subs input-pred))))
                     (unless growing
                       (util:coalton-bug "Fundep solving failed to fixpoint"))
                     (error 'fundep-nontermination
                            :preds (remove-duplicates growing
                                                      :test #'type-predicate=
                                                      :from-end t)))))))))


(defun generate-fundep-subs% (env pred subs)
  (declare (type environment env)
           (type ty-predicate pred)
           (type substitution-list subs))
  (let* ((class-name (ty-predicate-class pred))

         (class (lookup-class env class-name))

         (class-variables (ty-class-class-variables class))

         (fundep-env (lookup-fundep-environment env class-name)))

    (loop :for fundep :in (ty-class-fundeps class)
          :for i :from 0

          :for state := (immutable-listmap-lookup fundep-env i :no-error t)

          :when state
            :do (setf subs (generate-fundep-subs-for-pred% pred state class-variables fundep subs)))

    subs))

(defun generate-fundep-subs-for-pred% (pred state class-variables fundep subs)
  (declare (type ty-predicate pred)
           (type list state)
           (type util:symbol-list class-variables)
           (type fundep fundep)
           (type substitution-list subs)
           (values substitution-list &optional))

  (let* ((from-tys (util:project-elements
                    (fundep-from fundep)
                    class-variables
                    (ty-predicate-types pred)))
         (to-tys (util:project-elements
                    (fundep-to fundep)
                    class-variables
                    (ty-predicate-types pred))))

    (dolist (entry state)
      (handler-case
          (multiple-value-bind (right-side matched) (match-fundep-entry (fresh-fundep-entry entry) from-tys)
            ;; The dependents of an instance can contain variables that only
            ;; its context determines. Unifying them with dependents that are
            ;; already as specific merely binds the entry's fresh variables,
            ;; which would change SUBS in every round without determining
            ;; anything, so only keep entries that specialize PRED.
            (when matched
              (let ((new-subs (unify-list subs to-tys right-side)))
                (unless (predicate-subsumes-p (apply-substitution new-subs pred)
                                              (apply-substitution subs pred))
                  (return-from generate-fundep-subs-for-pred% new-subs)))))
        ;; The entry does not apply: PRED's determinant is not an instance of
        ;; the entry's, for example because it differs where the entry repeats
        ;; a variable, or PRED's dependents conflict with the entry's.
        (coalton-internal-type-error () nil))))

  subs)

(defun fresh-fundep-entry (entry)
  (let* ((from-pred (make-ty-predicate
                     :class nil
                     :types (fundep-entry-from entry)))
         (to-pred (make-ty-predicate
                   :class nil
                   :types (fundep-entry-to entry)))
         (fresh-preds (fresh-preds (list from-pred to-pred))))
    (make-fundep-entry
     :from (ty-predicate-types (first fresh-preds))
     :to (ty-predicate-types (second fresh-preds)))))
