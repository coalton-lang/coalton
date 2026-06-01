(defpackage #:coalton-impl/parser/toplevel
  (:use
   #:cl
   #:coalton-impl/parser/base
   #:coalton-impl/parser/reader
   #:coalton-impl/parser/types
   #:coalton-impl/parser/pattern
   #:coalton-impl/parser/macro
   #:coalton-impl/parser/expression)
  (:shadowing-import-from
   #:coalton-impl/parser/base
   #:parse-error)
  (:local-nicknames
   (#:cst #:concrete-syntax-tree)
   (#:cursor #:coalton-impl/parser/cursor)
   (#:source #:coalton-impl/source)
   (#:util #:coalton-impl/util))
  (:export
   #:attribute                                   ; TYPE
   #:attribute-monomorphize                      ; STRUCT
   #:make-attribute-monomorphize                 ; CONSTRUCTOR
   #:attribute-repr                              ; STRUCT
   #:make-attribute-repr                         ; CONSTRUCTOR
   #:attribute-derive                            ; STRUCT
   #:make-attribute-derive                       ; CONSTRUCTOR
   #:attribute-derive-classes                    ; ACCESSOR
   #:make-attribute-inline                       ; CONSTRUCTOR
   #:attribute-calling-convention                ; STRUCT
   #:make-attribute-calling-convention           ; CONSTRUCTOR
   #:attribute-calling-convention-type           ; ACCESSOR
   #:attribute-repr-type                         ; ACCESSOR
   #:attribute-repr-arg                          ; ACCESSOR
   #:constructor                                 ; STRUCT
   #:make-constructor                            ; CONSTRUCTOR
   #:constructor-name                            ; ACCESSOR
   #:constructor-signature                       ; ACCESSOR
   #:constructor-fields                          ; ACCESSOR
   #:constructor-list                            ; TYPE
   #:constructor-gadt-p                          ; FUNCTION
   #:toplevel-define-type                        ; STRUCT
   #:make-toplevel-define-type                   ; CONSTRUCTOR
   #:toplevel-define-type-name                   ; ACCESSOR
   #:toplevel-define-type-vars                   ; ACCESSOR
   #:toplevel-define-type-ctors                  ; ACCESSOR
   #:toplevel-define-type-repr                   ; ACCESSOR
   #:toplevel-define-type-derive                 ; ACCESSOR
   #:toplevel-define-type-head-location          ; ACCESSOR
   #:toplevel-define-type-exception-p            ; ACCESSOR
   #:toplevel-define-type-resumption-p           ; ACCESSOR
   #:toplevel-define-type-p                      ; FUNCTION
   #:toplevel-define-type-gadt-p                 ; FUNCTION
   #:toplevel-define-type-list                   ; TYPE
   #:toplevel-define-type-alias                  ; STRUCT
   #:make-toplevel-define-type-alias             ; CONSTRUCTOR
   #:toplevel-define-type-alias-name             ; ACCESSOR
   #:toplevel-define-type-alias-vars             ; ACCESSOR
   #:toplevel-define-type-alias-type             ; ACCESSOR
   #:toplevel-define-type-alias-head-location    ; ACCESSOR
   #:toplevel-define-type-alias-list             ; TYPE
   #:struct-field                                ; STRUCT
   #:make-struct-field                           ; CONSTRUCTOR
   #:struct-field-name                           ; ACCESSOR
   #:struct-field-type                           ; ACCESSOR
   #:struct-field-list                           ; TYPE
   #:toplevel-define-struct                      ; STRUCT
   #:make-toplevel-define-struct                 ; CONSTRUCTOR
   #:toplevel-define-struct-name                 ; ACCESSOR
   #:toplevel-define-struct-vars                 ; ACCESSOR
   #:toplevel-define-struct-fields               ; ACCESSOR
   #:toplevel-define-struct-repr                 ; ACCESSOR
   #:toplevel-define-struct-derive               ; ACCESSOR
   #:toplevel-define-struct-head-location        ; ACCESSOR
   #:toplevel-define-struct-list                 ; TYPE
   #:toplevel-define-type-or-struct              ; TYPE
   #:toplevel-declare                            ; STRUCT
   #:make-toplevel-declare                       ; CONSTRUCTOR
   #:toplevel-declare-name                       ; ACCESSOR
   #:toplevel-declare-type                       ; ACCESSOR
   #:toplevel-declare-list                       ; TYPE
   #:toplevel-declare-monomorphize               ; ACCESSOR
   #:toplevel-declare-inline                     ; ACCESSOR
   #:toplevel-declare-calling-convention         ; ACCESSOR
   #:toplevel-define                             ; STRUCT
   #:make-toplevel-define                        ; CONSTRUCTOR
   #:toplevel-define-name                        ; ACCESSOR
   #:toplevel-define-params                      ; ACCESSOR
   #:toplevel-define-keyword-params              ; ACCESSOR
   #:toplevel-define-function-syntax-p           ; ACCESSOR
   #:toplevel-define-orig-params                 ; ACCESSOR
   #:toplevel-define-orig-keyword-params         ; ACCESSOR
   #:toplevel-define-body                        ; ACCESSOR
   #:toplevel-define-monomorphize                ; ACCESSOR
   #:toplevel-define-list                        ; TYPE
   #:toplevel-define-inline                      ; ACCESSOR
   #:toplevel-define-calling-convention          ; ACCESSOR
   #:fundep                                      ; STRUCT
   #:make-fundep                                 ; CONSTRUCTOR
   #:fundep-left                                 ; ACCESSOR
   #:fundep-right                                ; ACCESSOR
   #:fundep-list                                 ; TYPE
   #:method-definition                           ; STRUCT
   #:make-method-definition                      ; STRUCT
   #:method-definition-name                      ; ACCESSOR
   #:method-definition-type                      ; ACCESSOR
   #:method-definition-list                      ; TYPE
   #:toplevel-define-class                       ; STRUCT
   #:make-toplevel-define-class                  ; CONSTRUCTOR
   #:toplevel-define-class-name                  ; ACCESSOR
   #:toplevel-define-class-vars                  ; ACCESSOR
   #:toplevel-define-class-preds                 ; ACCESSOR
   #:toplevel-define-class-fundeps               ; ACCESSOR
   #:toplevel-define-class-methods               ; ACCESSOR
   #:toplevel-define-class-head-location         ; ACCESSOR
   #:toplevel-define-class-list                  ; TYPE
   #:instance-method-definition                  ; STRUCT
   #:make-instance-method-definition             ; CONSTRUCTOR
   #:instance-method-definition-name             ; ACCESSOR
   #:instance-method-definition-params           ; ACCESSOR
   #:instance-method-definition-keyword-params   ; ACCESSOR
   #:instance-method-definition-function-syntax-p ; ACCESSOR
   #:instance-method-definition-body             ; ACCESSOR
   #:instance-method-definition-inline           ; ACCESSOR
   #:instance-method-definition-calling-convention ; ACCESSOR
   #:instance-method-definition-list             ; TYPE
   #:toplevel-define-instance                    ; STRUCT
   #:make-toplevel-define-instance               ; CONSTRUCTOR
   #:toplevel-define-instance-overlap-p          ; ACCESSOR
   #:toplevel-define-instance-context            ; ACCESSOR
   #:toplevel-define-instance-pred               ; ACCESSOR
   #:toplevel-define-instance-methods            ; ACCESSOR
   #:toplevel-define-instance-head-location      ; ACCESSOR
   #:toplevel-define-instance-compiler-generated ; ACCESSOR
   #:toplevel-define-instance-list               ; TYPE
   #:toplevel-package-name                       ; ACCESSOR
   #:toplevel-lisp-form                          ; STRUCT
   #:make-toplevel-lisp-form                     ; CONSTRUCTOR
   #:toplevel-lisp-form-body                     ; ACCESSOR
   #:toplevel-lisp-form-list                     ; TYPE
   #:toplevel-specialize                         ; STRUCT
   #:make-toplevel-specialize                    ; CONSTRUCTOR
   #:toplevel-specialize-from                    ; ACCESSOR
   #:toplevel-specialize-to                      ; ACCESSOR
   #:toplevel-specialize-type                    ; ACCESSOR
   #:toplevel-specialize-list                    ; TYPE
   #:program                                     ; STRUCT
   #:make-program                                ; CONSTRUCTOR
   #:program-package                             ; ACCESSOR
   #:program-lisp-forms                          ; ACCESSOR
   #:program-types                               ; ACCESSOR
   #:program-type-aliases                        ; ACCESSOR
   #:program-structs                             ; ACCESSOR
   #:program-declares                            ; ACCESSOR
   #:program-defines                             ; ACCESSOR
   #:program-classes                             ; ACCESSOR
   #:program-instances                           ; ACCESSOR
   #:program-specializations                     ; ACCESSOR
   #:program-lisp-package                        ; FUNCTION
   #:make-defpackage                             ; FUNCTION
   #:parse-toplevel-form                         ; FUNCTION
   #:read-program                                ; FUNCTION
   #:read-expression                             ; FUNCTION
   #:read-expressions                            ; FUNCTION
   ))

(in-package #:coalton-impl/parser/toplevel)

;;;; # Toplevel Form Parsing
;;;;
;;;; identifier := <a lisp symbol>
;;;;
;;;; keyword := <a lisp keyword symbol>
;;;;
;;;; ty := <defined in src/parser/types.lisp>
;;;;
;;;; ty-predicate := <defined in src/parser/types.lisp>
;;;;
;;;; qualified-ty := <defined in src/parser/types.lisp>
;;;;
;;;; node-body := <defined in src/parser/expression.lisp>
;;;;
;;;; lisp-form := <an arbitrary lisp form>
;;;;
;;;; docstring := <a lisp string>
;;;;
;;;; attribute-monomorphize := "(" "monomorphize" ")"
;;;;
;;;; attribute-inline := "(" "inline" ")"
;;;;
;;;; attribute-repr := "(" "repr" ( ":enum" | ":lisp" | ":transparent" ) ")"
;;;;                 | "(" "repr" ":native" lisp-form ")"
;;;;
;;;; toplevel := attribute-monomorphize? toplevel-declare
;;;;           | attribute-monomorphize? toplevel-define
;;;;           | attribute-repr? toplevel-define-type
;;;;           | toplevel-define-class
;;;;           | toplevel-define-instance
;;;;           | toplevel-specialize
;;;;
;;;; toplevel-declare := "(" "declare" identifier qualified-ty ")"
;;;;
;;;; toplevel-define := "(" "define" identifier node-body ")"
;;;;                  | "(" "define" "(" identifier pattern* ")" docstring? node-body ")"
;;;;
;;;; constructor := identifier docstring?
;;;;              | "(" identifier ")" docstring?
;;;;              | "(" identifier ty+ ")" docstring?
;;;;
;;;; toplevel-define-type := "(" "define-type" identifier docstring? constructor* ")"
;;;;                       | "(" "define-type" "(" identifier keyword+ ")" docstring? constructor* ")"
;;;;
;;;; toplevel-define-type-alias := "(" "define-type-alias" identifier ty docstring? ")"
;;;;                             | "(" "define-type-alias" "(" identifier keyword+ ")" ty docstring? ")"
;;;;
;;;; struct-field := "(" identifier docstring? type ")"
;;;;
;;;; toplevel-define-struct := "(" "define-struct" identifier docstring? struct-field* ")"
;;;;                         | "(" "define-struct" "(" identifier keyword+ ")" docstring? struct-field* ")"
;;;;
;;;; method-definition := "(" identifier docstring? qualified-ty ")"
;;;;
;;;; class-head := identifier keyword+
;;;;
;;;; toplevel-define-class := "(" "define-class" "(" class-head ")" docstring? method-definition* ")"
;;;;                        | "(" "define-class" "(" ty-predicate "=>" class-head ")" docstring? method-definition* ")"
;;;;                        | "(" "define-class" "(" ( "(" ty-predicate ")" )+ "=>" class-head ")" docstring? method-definition* ")"
;;;;
;;;; instance-method-definiton := "(" "define" identifier body ")"
;;;;                            | "(" "define" "(" identifier pattern* ")" body ")"
;;;;
;;;; toplevel-define-instance := "(" "define-instance" "(" ty-predicate ")" docstring? instance-method-definition* ")"
;;;;                           | "(" "define-instance" "(" ty-predicate "=>" ty-predicate ")" docstring? instance-method-definition ")"
;;;;                           | "(" "define-instance" "(" ( "(" ty-predicate ")" )+ "=>" ty-predicate ")" docstring? instance-method-definition+ ")"
;;;;
;;;; toplevel-lisp-form := "(" "lisp-toplevel" "(" ")" lisp-form* ")"
;;;;
;;;; toplevel-specialize := "(" identifier identifier ty ")"

;;
;; Attributes
;;

(defstruct (attribute
            (:constructor nil)
            (:copier nil))
  (location (util:required 'location) :type source:location :read-only t))

(defmethod source:location ((self attribute))
  (attribute-location self))

(defstruct (attribute-monomorphize
            (:include attribute)))

(defstruct (attribute-repr
            (:include attribute))
  (type (util:required 'type) :type keyword-src       :read-only t)
  (arg  (util:required 'arg)  :type (or null cst:cst) :read-only t))

(defstruct (attribute-inline
            (:include attribute)))

(defstruct (attribute-calling-convention
            (:include attribute))
  (type (util:required 'type) :type keyword-src :read-only t))

(defstruct (attribute-overlap
            (:include attribute)))

(defstruct (attribute-derive
            (:include attribute))
  (classes (util:required 'classes) :type cst:cons-cst :read-only t))

;;
;; Toplevel Structures
;;

(defstruct (constructor
            (:copier nil))
  (name      (util:required 'name)      :type identifier-src         :read-only t)
  (signature (util:required 'signature) :type (or null qualified-ty) :read-only t)
  (fields    (util:required 'fields)    :type ty-list                :read-only t)
  (docstring (util:required 'docstring) :type (or null string)       :read-only t)
  (location  (util:required 'location)  :type source:location        :read-only t))

(defun constructor-gadt-p (constr)
  (declare (type constructor constr)
           (values boolean))
  (when (constructor-signature constr)
    t))

(defmethod source:location ((self constructor))
  (constructor-location self))

(defmethod source:docstring ((self constructor))
  (constructor-docstring self))

(util:define-list-type constructor-list constructor-p)

(defstruct (toplevel-definition
            (:constructor nil))
  (location  (util:required 'location)  :type source:location  :read-only t)
  (docstring (util:required 'docstring) :type (or null string) :read-only t))

(defmethod source:location ((self toplevel-definition))
  (toplevel-definition-location self))

(defmethod source:docstring ((self toplevel-definition))
  (toplevel-definition-docstring self))

(defstruct (toplevel-define-type
            (:include toplevel-definition)
            (:copier nil))
  (name          (util:required 'name)          :type identifier-src             :read-only t)
  (vars          (util:required 'vars)          :type keyword-src-list           :read-only t)
  (ctors         (util:required 'ctors)         :type constructor-list           :read-only t)
  (repr          (util:required 'repr)          :type (or null attribute-repr)   :read-only nil)
  (derive        (util:required 'derive)        :type (or null attribute-derive) :read-only nil)
  (head-location (util:required 'head-location) :type source:location            :read-only t)
  (exception-p   (util:required 'exception-p)   :type boolean                    :read-only t)
  (resumption-p  (util:required 'resumption-p)  :type boolean                    :read-only t))

(defun toplevel-define-type-gadt-p (type)
  (declare (type toplevel-define-type type)
           (values boolean))
  (dolist (ctor (toplevel-define-type-ctors type))
    (when (constructor-gadt-p ctor)
      (return t))))

(util:define-list-type toplevel-define-type-list toplevel-define-type-p :compile-toplevel t)

(defstruct (toplevel-define-type-alias
            (:include toplevel-definition)
            (:copier nil))
  (name          (util:required 'name)          :type identifier-src           :read-only t)
  (vars          (util:required 'vars)          :type keyword-src-list         :read-only t)
  (type          (util:required 'type)          :type ty                       :read-only t)
  (head-location (util:required 'head-location) :type source:location          :read-only t))

(util:define-list-type toplevel-define-type-alias-list toplevel-define-type-alias-p :compile-toplevel t)

(defstruct (struct-field
            (:include toplevel-definition)
            (:copier nil))
  (name (util:required 'name) :type string :read-only t)
  (type (util:required 'type) :type ty     :read-only t))

(util:define-list-type struct-field-list struct-field-p :compile-toplevel t)

(defstruct (toplevel-define-struct
            (:include toplevel-definition)
            (:copier nil))
  (name          (util:required 'name)          :type identifier-src             :read-only t)
  (vars          (util:required 'vars)          :type keyword-src-list           :read-only t)
  (fields        (util:required 'fields)        :type struct-field-list          :read-only t)
  (repr          (util:required 'repr)          :type (or null attribute-repr)   :read-only nil)
  (derive        (util:required 'derive)        :type (or null attribute-derive) :read-only nil)
  (head-location (util:required 'head-location) :type source:location            :read-only t))

(util:define-list-type toplevel-define-struct-list toplevel-define-struct-p :compile-toplevel t)

(deftype toplevel-define-type-or-struct ()
  '(or toplevel-define-type toplevel-define-struct))

(defstruct (toplevel-declare
            (:copier nil))
  (name         (util:required 'name)         :type identifier-src                   :read-only t)
  (type         (util:required 'type)         :type qualified-ty                     :read-only t)
  (location     (util:required 'location)     :type source:location                  :read-only t)
  (monomorphize (util:required 'monomorphize) :type (or null attribute-monomorphize) :read-only nil)
  (inline       (util:required 'inline)       :type (or null attribute-inline)       :read-only nil)
  (calling-convention nil                     :type (or null attribute-calling-convention) :read-only nil))

(defmethod source:location ((self toplevel-declare))
  (toplevel-declare-location self))

(util:define-list-type toplevel-declare-list toplevel-declare-p :compile-toplevel t)

(defstruct (toplevel-define
            (:include toplevel-definition)
            (:copier nil))
  (name         (util:required 'name)         :type node-variable                    :read-only t)
  (params       (util:required 'params)       :type pattern-list                     :read-only t)
  (keyword-params nil                         :type keyword-param-list                :read-only t)
  (function-syntax-p (util:required 'function-syntax-p) :type boolean                :read-only t)
  (orig-params  (util:required 'orig-params)  :type pattern-list                     :read-only t)
  (orig-keyword-params nil                    :type keyword-param-list                :read-only t)
  (body         (util:required 'body)         :type node-body                        :read-only t)
  (monomorphize (util:required 'monomorphize) :type (or null attribute-monomorphize) :read-only nil)
  (inline       (util:required 'inline)       :type (or null attribute-inline)       :read-only nil)
  (calling-convention nil                     :type (or null attribute-calling-convention) :read-only nil))

(util:define-list-type toplevel-define-list toplevel-define-p :compile-toplevel t)

(defstruct (fundep
            (:copier nil))
  (left     (util:required 'left)     :type keyword-src-list :read-only t)
  (right    (util:required 'right)    :type keyword-src-list :read-only t)
  (location (util:required 'location) :type source:location  :read-only t))

(defmethod source:location ((self fundep))
  (fundep-location self))

(util:define-list-type fundep-list fundep-p)

(defstruct (method-definition
            (:include toplevel-definition)
            (:copier nil))
  (name (util:required 'name) :type identifier-src :read-only t)
  (type (util:required 'type) :type qualified-ty   :read-only t))

(defmethod make-load-form ((self method-definition) &optional env)
  (make-load-form-saving-slots self :environment env))

(util:define-list-type method-definition-list method-definition-p)

(defstruct (toplevel-define-class
            (:include toplevel-definition)
            (:copier nil))
  (name      (util:required 'name)      :type identifier-src         :read-only t)
  (vars      (util:required 'vars)      :type keyword-src-list       :read-only t)
  (preds     (util:required 'preds)     :type ty-predicate-list      :read-only t)
  (fundeps   (util:required 'fundeps)   :type fundep-list            :read-only t)
  (methods   (util:required 'methods)   :type method-definition-list :read-only t)
  ;; Source information for context, name, and vars
  (head-location (util:required 'head-location) :type source:location :read-only t))

(util:define-list-type toplevel-define-class-list toplevel-define-class-p :compile-toplevel t)

(defstruct (instance-method-definition
            (:copier nil))
  (name     (util:required 'name)     :type node-variable   :read-only t)
  (params   (util:required 'params)   :type pattern-list    :read-only t)
  (keyword-params nil                  :type keyword-param-list :read-only t)
  (function-syntax-p (util:required 'function-syntax-p) :type boolean :read-only t)
  (body     (util:required 'body)     :type node-body       :read-only t)
  (location (util:required 'location) :type source:location :read-only t)
  (inline   (util:required 'inline)   :type (or null attribute-inline) :read-only nil)
  (calling-convention nil             :type (or null attribute-calling-convention) :read-only nil))

(defmethod source:location ((self instance-method-definition))
  (instance-method-definition-location self))

(util:define-list-type instance-method-definition-list instance-method-definition-p :compile-toplevel t)

(defstruct (toplevel-define-instance
            (:include toplevel-definition)
            (:copier nil))
  (overlap-p          nil                                 :type boolean                         :read-only nil)
  (context            (util:required 'context)            :type ty-predicate-list               :read-only t)
  (pred               (util:required 'pred)               :type ty-predicate                    :read-only t)
  (methods            (util:required 'methods)            :type instance-method-definition-list :read-only t)
  ;; Source information for the context and the pred
  (head-location      (util:required 'head-location)      :type source:location                 :read-only t)
  (compiler-generated (util:required 'compiler-generated) :type boolean                         :read-only t))

(util:define-list-type toplevel-define-instance-list toplevel-define-instance-p :compile-toplevel t)

(defstruct (toplevel-lisp-form
            (:copier nil))
  (body   (util:required 'body)       :type cons            :read-only t)
  (location (util:required 'location) :type source:location :read-only t))

(defmethod source:location ((self toplevel-lisp-form))
  (toplevel-lisp-form-location self))

(util:define-list-type toplevel-lisp-form-list toplevel-lisp-form-p :compile-toplevel t)

(defstruct (toplevel-specialize
            (:copier nil))
  (from   (util:required 'from)       :type node-variable   :read-only t)
  (to     (util:required 'to)         :type node-variable   :read-only t)
  (type   (util:required 'type)       :type ty              :read-only t)
  (location (util:required 'location) :type source:location :read-only t))

(defmethod source:location ((self toplevel-specialize))
  (toplevel-specialize-location self))

(util:define-list-type toplevel-specialize-list toplevel-specialize-p :compile-toplevel t)

(defstruct (toplevel-package
            (:include toplevel-definition)
            (:copier nil))
  "A Coalton package definition, which can be used to generate either a DEFPACKAGE form or a package instance directly."
  (name        (util:required 'name)     :type string :read-only t)
  (import      nil                       :type list)
  (import-as   nil                       :type list)
  (import-from nil                       :type list)
  (shadow      nil                       :type list)
  (export      nil                       :type list))

(defstruct program
  (package         nil :type (or null toplevel-package)      :read-only t)
  (types           nil :type toplevel-define-type-list       :read-only nil)
  (type-aliases    nil :type toplevel-define-type-alias-list :read-only nil)
  (structs         nil :type toplevel-define-struct-list     :read-only nil)
  (declares        nil :type toplevel-declare-list           :read-only nil)
  (defines         nil :type toplevel-define-list            :read-only nil)
  (classes         nil :type toplevel-define-class-list      :read-only nil)
  (instances       nil :type toplevel-define-instance-list   :read-only nil)
  (lisp-forms      nil :type toplevel-lisp-form-list         :read-only nil)
  (specializations nil :type toplevel-specialize-list        :read-only nil))

(defun read-program (stream source &optional mode)
  "Read a PROGRAM from STREAM, using SOURCE for source locations.
MODE may be one of :file or :macro.

If MODE is :file, a package form is required.
If MODE is :macro, a package form is forbidden, and an explicit check is made for EOF."
  (declare (type (member :file :macro nil) mode)
           (values program))

  (let* ((eclector.readtable:*readtable*
           (eclector.readtable:copy-readtable eclector.readtable:*readtable*))

         ;; In mode :file, the value of package is a toplevel-package structure
         (package
           (when (eq mode ':file)
             (read-toplevel-package stream source)))
         (program
           (make-program :package package))
         (*package*
           (program-lisp-package program))
         (attributes
           (make-array 0 :adjustable t :fill-pointer t)))

    (install-coalton-reader-syntax eclector.readtable:*readtable*)

    (loop :do
      (multiple-value-bind (form presentp eofp)
          (maybe-read-form stream source *coalton-eclector-client*)

        (when (and eofp (eq mode ':macro))
          (let ((position (file-position stream)))
            (parse-error "Unexpected EOF"
                         (note source (source:stream-span-to-char-span
                                       stream source
                                       (cons (- position 2)
                                             (- position 1)))
                               "missing close parenthesis"))))

        (when (and (not presentp)
                   (not eofp)
                   (not (eq mode ':macro)))
          (let ((position (file-position stream)))
            (parse-error "Unmatched close parenthesis"
                         (note source (source:stream-span-to-char-span
                                       stream source
                                       (cons (- position 1)
                                             position))
                               "no form is open here"))))

        (unless presentp
          (return))

        (when (and (parse-toplevel-form form program attributes source)
                   (plusp (length attributes)))
          (util:coalton-bug "parse-toplevel-form indicated that a form was parsed but did not consume all attributes"))))

    (unless (zerop (length attributes))
      (parse-error "Orphan attribute"
                   (source:note (aref attributes 0)
                                "attribute must be attached to another form")))

    (setf (program-types program) (nreverse (program-types program)))
    (setf (program-type-aliases program) (nreverse (program-type-aliases program)))
    (setf (program-structs program) (nreverse (program-structs program)))
    (setf (program-declares program) (nreverse (program-declares program)))
    (setf (program-defines program) (nreverse (program-defines program)))
    (setf (program-classes program) (nreverse (program-classes program)))
    (setf (program-instances program) (nreverse (program-instances program)))
    (setf (program-lisp-forms program) (nreverse (program-lisp-forms program)))
    (setf (program-specializations program) (nreverse (program-specializations program)))

    program))

(defun read-expression (stream source)
  (let* (;; Setup eclector readtable
         (eclector.readtable:*readtable*
           (eclector.readtable:copy-readtable eclector.readtable:*readtable*)))

    (install-coalton-reader-syntax eclector.readtable:*readtable*)

    ;; Read the coalton form
    (multiple-value-bind (form presentp)
        (maybe-read-form stream source *coalton-eclector-client*)

      (unless presentp
        (let ((position (file-position stream)))
          (parse-error "Malformed coalton expression"
                       (note source (source:stream-span-to-char-span
                                     stream source
                                     (cons (- position 2)
                                           (- position 1)))
                             "missing expression"))))

      ;; Ensure there is only one form
      (multiple-value-bind (form presentp)
          (maybe-read-form stream source *coalton-eclector-client*)

        (when presentp
          (parse-error "Malformed coalton expression"
                       (note source form "unexpected form"))))

      (parse-expression form source))))

(defun read-expressions (stream source)
  (let* (;; Setup eclector readtable
         (eclector.readtable:*readtable*
           (eclector.readtable:copy-readtable eclector.readtable:*readtable*)))

    (install-coalton-reader-syntax eclector.readtable:*readtable*)

    ;; Read the coalton form
    (multiple-value-bind (form presentp)
        (maybe-read-form stream source *coalton-eclector-client*)

      (unless presentp
        (let ((position (file-position stream)))
          (parse-error "Malformed coalton expression"
                       (note source (source:stream-span-to-char-span
                                     stream source
                                     (cons (- position 2)
                                           (- position 1)))
                             "missing expression"))))

      (let ((additional-forms nil))
        ;; Read multiple forms if present.
        (block collect-additional-forms
          (loop (multiple-value-bind (next-form presentp)
                    (maybe-read-form stream source *coalton-eclector-client*)
                  (if presentp
                      (push next-form additional-forms)
                      (return-from collect-additional-forms)))))
        (cond
          ((consp additional-forms)
           (parse-expressions (cons form (nreverse additional-forms)) source))
          (t
           (parse-expression form source)))))))

;;; Packages

(defun parse-import-statement (package cursor)
  (typecase (cst:raw (cursor:cursor-pointer cursor))
    (list (let ((name (cursor:next-symbol cursor
                                          "package name is missing"
                                          "package name must be a symbol")))
            (cursor:discard-symbol cursor 'as)
            (let ((nick (cursor:next-symbol cursor
                                            "missing package nickname"
                                            "package nickname msut be a symbol")))
              (when (not (cursor:empty-p cursor))
                (cursor:error cursor ':next "unexpected value"))
              (pushnew (list (symbol-name nick)
                             (symbol-name name))
                       (toplevel-package-import-as package)))))
    (symbol (pushnew (symbol-name (cst:raw (cursor:cursor-value cursor)))
                     (toplevel-package-import package)))
    (t (parse-error "Malformed package declaration"
                    (note (cursor:cursor-source cursor)
                          (cursor:cursor-value cursor)
                          "expected PACKAGE or (PACKAGE as NICK)")))))

(defun parse-import-from (package cursor)
  "Parse an IMPORT-FROM clause: a package designator followed by uninterned symbols."
  (push (cursor:collect-symbols cursor)
        (toplevel-package-import-from package)))

(defun parse-import (package cursor)
  (when (cursor:empty-p cursor)
    (cursor:error cursor ':after-last "empty IMPORT form"))
  (cursor:each cursor (alexandria:curry 'parse-import-statement package)))

(defun parse-export (package cursor)
  (setf (toplevel-package-export package)
        (append (toplevel-package-export package)
                (cursor:collect-symbols cursor))))

(defun parse-shadow (package cursor)
  (setf (toplevel-package-shadow package)
        (append (toplevel-package-shadow package)
                (cursor:collect-symbols cursor))))

(defvar *package-clauses*
  '(("IMPORT" . parse-import)
    ("IMPORT-FROM" . parse-import-from)
    ("EXPORT" . parse-export)
    ("SHADOW" . parse-shadow)))

(defun package-clause-parser (name)
  (cdr (assoc name *package-clauses* :test #'string-equal)))

(defun parse-package-clause (package cursor)
  "Parse a package clause form CURSOR and add it to PACKAGE."
  (unless (cst:consp (cursor:cursor-pointer cursor))
    (cursor:error cursor ':form "malformed package clause"))
  (let* ((clause-name (cursor:next cursor :unwrap nil))
         (clause-name-location (source:make-location (cursor:cursor-source cursor)
                                                     (cst:source clause-name))))
    (unless (symbolp (cst:raw clause-name))
      (parse-error (cursor:cursor-message cursor)
                   (source:note clause-name-location
                                "not a symbol")))
    (let ((parser (package-clause-parser (cst:raw clause-name))))
      (when (null parser)
        (parse-error (cursor:cursor-message cursor)
                     (source:note clause-name-location
                                  "Unknown package clause")
                     (source:help clause-name-location
                                  #'identity
                                  "Must be one of ~{~a~^, ~}"
                                  (mapcar #'car *package-clauses*))))
      (funcall parser package cursor))))


(defun parse-package (cursor)
  "Parse a coalton package declaration."
  (cursor:discard-symbol cursor 'package
                         "package declarations must start with `package`")
  (let* ((package-name
           (cursor:next-symbol cursor
                               "missing package name"
                               "package name must be a symbol"))
         (package-doc
           (unless (cursor:empty-p cursor)
             (cursor:next cursor :pred #'stringp)))
         (package
           (make-toplevel-package :name (symbol-name package-name)
                                  :docstring package-doc
                                  :location (form-location (cursor:cursor-source cursor)
                                                           (cursor:cursor-value cursor)))))
    (cursor:each cursor (alexandria:curry #'parse-package-clause package))
    package))

;; Empty package for reading (package) forms

(defpackage #:coalton-impl/parser/%defpackage
  (:documentation "The sole purpose of this package is to provide storage for symbols that are interned while Coalton package forms are read.")
  (:use))

(defmacro with-parser-package (&body body)
  `(let ((*package* (find-package 'coalton-impl/parser/%defpackage)))
     (unwind-protect
          (progn ,@body)
       (do-symbols (symbol)
         (unintern symbol)))))

(defun read-toplevel-package (stream source)
  "Read and parse a Coalton toplevel package form."
  (with-parser-package
    (multiple-value-bind (form presentp)
        (maybe-read-form stream source *coalton-eclector-client*)
      (unless presentp
        (let ((position (file-position stream)))
          (parse-error "Malformed package declarations"
                       (source:note (source:make-location
                                     source
                                     (source:stream-span-to-char-span
                                      stream source
                                      (cons (- position 2)
                                            (- position 1))))
                                    "missing package form"))))
      (parse-package (cursor:make-cursor form source "Malformed package declaration")))))

(defun make-defpackage (package)
  "Generate a Lisp defpackage form from a Caolton toplevel-package structure."
  `(defpackage ,(toplevel-package-name package)
     (:use "COALTON" ,@(toplevel-package-import package))
     ,@(mapcar (lambda (form)
                 `(:import-from ,@form))
               (toplevel-package-import-from package))
     (:local-nicknames ,@(toplevel-package-import-as package))
     (:export ,@(toplevel-package-export package))
     (:shadow ,@(toplevel-package-shadow package))))

;; The version of uiop:define-package that ships with SBCL doesn't
;; support package local nicknames. This could be remedied by
;; depending on trivial-package-nicknames, but evalling a defpackage
;; form is good enough to get predictable behavior from supported
;; platforms. This may be worth revisiting in the future if there trun
;; out to be places where package definition behavior should diverge
;; from that of common lisp.

(defun lisp-package (package)
  "Create a Lisp package by evaluating the defpackage representation of a PACKAGE form."
  (handler-case
      (eval (make-defpackage package))
    (error ()
      (parse-error "Malformed package declaration"
                   (source:note package
                                "unable to evaluate package definition")))))

(defun program-lisp-package (program)
  "Return the Lisp package associated with PROGRAM, or current *PACKAGE* if none was specified."
  (if (program-package program)
      (lisp-package (program-package program))
      *package*))

;; end package support

(defun eval-toplevel-p (form)
  "T if form is an instance of EVAL-WHEN containing a COMPILE-TOPLEVEL symbol."
  (and (eq 'cl:eval-when (car form))
       (some (lambda (k)
               (or (string-equal 'compile k)
                   (string-equal 'compile-toplevel k)))
             (cadr form))))

(defun maybe-def-p (symbol)
  "Return T if SYMBOL's name starts with 'DEF'."
  (when (symbolp symbol)
    (let ((name (symbol-name symbol)))
      (and (<= 3 (length name))
           (string= name "DEF" :end1 3)))))

(defun parse-lisp-toplevel-form (form program source)
  "Parse lisp forms that are to be literally included in compiler output.

If the outermost form matches (eval-when (compile-toplevel) ..), evaluate the enclosed forms."
  (let* ((options-node (cst:first (cst:rest form)))
         (options (cst:raw options-node)))
    (unless (null options)
      (cond ((maybe-def-p (car options))
             (parse-error "Invalid lisp-toplevel form"
                          (note source (cst:first (cst:rest form))
                                "saw 'def' form: in lisp-toplevel, code must be preceded by an empty options list")
                          (secondary-note source form
                                          "when parsing lisp-toplevel")))
            (t
             (parse-error "Invalid lisp-toplevel form"
                          (note source (cst:first (cst:rest form))
                                "lisp-toplevel must be followed by an empty options list")
                          (secondary-note source form
                                          "when parsing lisp-toplevel"))))))

  (loop :for form :in (cst:raw (cst:rest (cst:rest form)))
        :when (eval-toplevel-p form)
          :do (dolist (form (cddr form))
                (eval form)))
  (push (make-toplevel-lisp-form :body (cddr (cst:raw form))
                                 :location (form-location source form))
        (program-lisp-forms program)))


;;; Functions for working with attributes (repr, monomorphize)

(defun consume-type-attribute (attribute attributes toplevel-form message)
  "Return the unique repr attribute in ATTRIBUTES, or NIL.
If the attribute is not unique, or a monomorphize attribute is present, signal a parse error."
  (declare (type (member :repr :derive) attribute))

  (let (repr derive)
    (loop :for attribute :across attributes
          :do (etypecase attribute
                (attribute-overlap
                 (parse-error "Invalid target for overlap attribute"
                              (source:note attribute "overlap must be attached to a define-instance form")))
                (attribute-repr
                 (when repr
                   (parse-error "Duplicate repr attribute"
                                (source:note attribute "repr attribute here")
                                (source:secondary-note repr "previous attribute here")
                                (source:secondary-note toplevel-form message)))
                 (setf repr attribute))
                (attribute-derive
                 (when derive
                   (parse-error "Duplicate derive attribute"
                                (source:note attribute "derive attribute here")
                                (source:secondary-note derive "previous attribute here")
                                (source:secondary-note toplevel-form message)))
                 (setf derive attribute))
                (attribute-monomorphize
                 (parse-error "Invalid target for monomorphize attribute"
                              (source:note attribute "monomorphize must be attached to a define or declare form")
                              (source:secondary-note toplevel-form message)))
                (attribute-inline
                 (parse-error "Invalid target for inline attribute"
                              (source:note attribute "inline must be attached to a define or declare form")
                              (source:secondary-note toplevel-form message)))
                (attribute-calling-convention
                 (parse-error "Invalid target for abi attribute"
                              (source:note attribute "abi must be attached to a define or declare form")
                              (source:secondary-note toplevel-form message)))))
    (ecase attribute
      ((:repr) repr)
      ((:derive) derive))))

(defun consume-optimize-attribute (attribute attributes toplevel-form message)
  "Return the unique monomorphize, inline, or abi attribute in ATTRIBUTES, or NIL.
If the attribute is not unique, or a repr attribute is present, signal a parse error."
  (declare (type (member :monomorphize :inline :calling-convention) attribute))

  (let (monomorphize inline calling-convention)
    (loop :for attribute :across attributes
          :do (etypecase attribute
                (attribute-overlap
                 (parse-error "Invalid target for overlap attribute"
                              (source:note attribute "overlap must be attached to a define-instance form")))
                (attribute-repr
                 (parse-error "Invalid target for repr attribute"
                              (source:note attribute "repr must be attached to a define-type")
                              (source:secondary-note toplevel-form message)))
                (attribute-derive
                 (parse-error "Invalid target for derive attribute"
                              (source:note attribute "derive must be attached to a define-type or define-struct")
                              (source:secondary-note toplevel-form message)))
                (attribute-monomorphize
                 (when monomorphize
                   (parse-error "Duplicate monomorphize attribute"
                                (source:note attribute "monomorphize attribute here")
                                (source:secondary-note monomorphize "previous attribute here")
                                (source:secondary-note toplevel-form message)))
                 (setf monomorphize attribute))
                (attribute-inline
                 (when inline
                   (parse-error "Duplicate inline attribute"
                                (source:note attribute "inline attribute here")
                                (source:secondary-note inline "previous attribute here")
                                (source:secondary-note toplevel-form message)))
                 (setf inline attribute))
                (attribute-calling-convention
                 (when calling-convention
                   (parse-error "Duplicate abi attribute"
                                (source:note attribute "abi attribute here")
                                (source:secondary-note calling-convention "previous attribute here")
                                (source:secondary-note toplevel-form message)))
                 (setf calling-convention attribute))))
    (ecase attribute
      ((:monomorphize) monomorphize)
      ((:inline) inline)
      ((:calling-convention) calling-convention))))

(defun forbid-inline-dynamic-variable (inline name)
  "Signal a parse error when INLINE targets the dynamic variable NAME."
  (when (and inline
             (util:dynamic-variable-name-p name))
    (parse-error "Invalid target for inline attribute"
                 (source:note inline
                              "dynamic variables cannot be declared inline"))))

(defun forbid-calling-convention-dynamic-variable (calling-convention name)
  "Signal a parse error when CALLING-CONVENTION targets the dynamic variable NAME."
  (when (and calling-convention
             (util:dynamic-variable-name-p name))
    (parse-error "Invalid target for abi attribute"
                 (source:note calling-convention
                              "dynamic variables cannot have an abi attribute"))))

(defun forbid-attributes (attributes form source)
  "If ATTRIBUTES is non-zero length, signal a parse error using FORM and SOURCE for location context."
  (unless (zerop (length attributes))
    (let ((toplevel-form-name (string-downcase (cst:raw (cst:first form)))))
      (parse-error (format nil "Invalid attribute for ~A" toplevel-form-name)
                   (source:note (aref attributes 0) "~A cannot have attributes" toplevel-form-name)
                   (secondary-note source form "when parsing ~A" toplevel-form-name)))))

(defun deferred-coalton-wrapper-macro-p (symbol)
  "Is SYMBOL a Coalton wrapper macro whose expansion should be parsed without
the imprecise-source-location :MACRO context?

These macros re-read their body from the original source (via compile-cst-forms
in reader.lisp), so source locations remain precise and the :MACRO warning
would be misleading."
  (and (symbolp symbol)
       (eq (symbol-package symbol) (find-package "COALTON"))
       (get symbol 'coalton-wrapper-macro-p)))

;; Register the known wrapper macros.
(dolist (sym '(coalton:coalton-toplevel
               coalton:coalton-codegen
               coalton:coalton-codegen-types
               coalton:coalton-codegen-ast
               coalton:coalton))
  (setf (get sym 'coalton-wrapper-macro-p) t))

;;; This is the parser for complete toplevel Coalton attributes,
;;; declarations and definitions. It selects a sub-parser by examining
;;; the first symbol in the form.

(defun parse-toplevel-form (form program attributes source)
  "Parse a toplevel Coalton form in FORM, recording source locations that refer to SOURCE.
If the parsed form is a program definition, add it to PROGRAM and return T.
If the parsed form is an attribute (e.g., repr or monomorphize), add it to to ATTRIBUTES and return NIL."
  (declare (type cst:cst form)
           (type program program)
           (type (vector attribute) attributes)
           (values boolean &optional))

  (when (cst:atom form)
    (parse-error "Malformed toplevel form"
                 (note source form "Unexpected atom")))

  ;; Toplevel forms must begin with an atom
  (when (cst:consp (cst:first form))
    (parse-error "Malformed toplevel form"
                 (note source (cst:first form) "unexpected list")))

  (case (cst:raw (cst:first form))
    ((coalton:overlap)
     (unless (cst:null (cst:rest form))
       (parse-error "Malformed overlap attribute"
                    (note source form "overlap takes no arguments")))
     (vector-push-extend
      (make-attribute-overlap :location (form-location source form)) attributes)
     nil)

    ((coalton:monomorphize)
     (vector-push-extend (parse-monomorphize form source) attributes)
     nil)

    ((coalton:inline)
     (vector-push-extend (parse-inline form source) attributes)
     nil)

    ((coalton:abi)
     (vector-push-extend (parse-calling-convention form source) attributes)
     nil)

    ((coalton:repr)
     (vector-push-extend (parse-repr form source) attributes)
     nil)

    ((coalton:derive)
     (vector-push-extend (parse-derive form source) attributes)
     nil)

    ((coalton:define)
     (let* ((define (parse-define form source))
            (monomorphize (consume-optimize-attribute :monomorphize attributes define "when parsing define"))
            (inline (consume-optimize-attribute :inline attributes define "when parsing define"))
            (calling-convention (consume-optimize-attribute :calling-convention attributes define "when parsing define"))
            (name (node-variable-name (toplevel-define-name define))))
       (forbid-inline-dynamic-variable inline name)
       (forbid-calling-convention-dynamic-variable calling-convention name)
       (setf (toplevel-define-monomorphize define) monomorphize)
       (setf (toplevel-define-inline define) inline)
       (setf (toplevel-define-calling-convention define) calling-convention)
       (setf (fill-pointer attributes) 0)
       (push define (program-defines program))
       t))

    ((coalton:declare)
     (let* ((declare (parse-declare form source))
            (monomorphize (consume-optimize-attribute :monomorphize attributes declare "when parsing declare"))
            (inline (consume-optimize-attribute :inline attributes declare "when parsing declare"))
            (calling-convention (consume-optimize-attribute :calling-convention attributes declare "when parsing declare"))
            (name (identifier-src-name (toplevel-declare-name declare))))
       (forbid-inline-dynamic-variable inline name)
       (forbid-calling-convention-dynamic-variable calling-convention name)
       (setf (toplevel-declare-monomorphize declare) monomorphize)
       (setf (toplevel-declare-inline declare) inline)
       (setf (toplevel-declare-calling-convention declare) calling-convention)
       (setf (fill-pointer attributes) 0)
       (push declare (program-declares program))
       t))

    ((coalton:define-type)
     (let* ((type (parse-define-type form source))
            (repr (consume-type-attribute :repr attributes type "when parsing define-type"))
            (derive (consume-type-attribute :derive attributes type "when parsing define-type")))
       (setf (toplevel-define-type-repr type) repr
             (toplevel-define-type-derive type) derive)
       (setf (fill-pointer attributes) 0)
       (push type (program-types program))
       t))

    ((coalton:define-exception)
     (let* ((type (parse-define-type form source :definition-category "exception" :exception-p t))
            (repr (consume-type-attribute :repr attributes type "when parsing define-exception"))
            (derive (consume-type-attribute :derive attributes type "when parsing define-exception")))

       (when derive
         (parse-error "Invalid attribute for define-exception"
                      (source:note derive "define-exception cannot have a derive attribute")
                      (secondary-note source form "when parsing define-exception")))

       (unless (endp (toplevel-define-type-vars type))
         (parse-error "Invalid define-exception"
                      (note source form "Exception types do not accept type variables.")))

       (when repr
         (unless (eq :native (keyword-src-name (attribute-repr-type repr)))
           (parse-error "Invalid attribute for define-exception"
                        (source:note repr "define-exception only accepts (repr :native <lisp-condition-type>)")
                        (secondary-note source form "when parsing define-exception")))

         ;; A native exception is an existing Lisp condition type, so it
         ;; has no Coalton constructors to define.
         (unless (endp (toplevel-define-type-ctors type))
           (parse-error "Invalid define-exception"
                        (source:note (first (toplevel-define-type-ctors type))
                                     "exceptions with repr :native cannot have constructors")
                        (source:secondary-note repr "repr :native declared here"))))

       (setf (toplevel-define-type-repr type) repr)
       (setf (fill-pointer attributes) 0)
       (push type (program-types program))
       t))

    ((coalton:define-resumption)
     (forbid-attributes attributes form source)
     (let* ((type (parse-define-resumption form source)))

       (push type (program-types program))
       t))

    ((coalton:define-type-alias)
     (forbid-attributes attributes form source)
     (let ((alias (parse-define-type-alias form source)))
       (push alias (program-type-aliases program))
       t))

    ((coalton:define-struct)
     (let* ((struct (parse-define-struct form source))
            (repr (consume-type-attribute :repr attributes struct "when parsing define-struct"))
            (derive (consume-type-attribute :derive attributes struct "when parsing define-struct")))
       (when (and repr
                  (not (eq :transparent (keyword-src-name (attribute-repr-type repr)))))
         (parse-error "Invalid repr attribute"
                      (source:note repr "structs can only be repr transparent")
                      (source:secondary-note struct "when parsing define-struct")))
       (setf (toplevel-define-struct-repr struct) repr
             (toplevel-define-struct-derive struct) derive)
       (setf (fill-pointer attributes) 0)
       (push struct (program-structs program))
       t))

    ((coalton:define-class)
     (forbid-attributes attributes form source)
     (let ((class (parse-define-class form source)))
       (push class (program-classes program))
       t))

    ((coalton:define-instance)
     (let ((instance (parse-define-instance form source)))
       (loop :for attribute :across attributes :do
         (unless (typep attribute 'attribute-overlap)
           (parse-error "Invalid attribute for define-instance"
                        (source:note attribute "only the optional overlap attribute is allowed")))
         (when (toplevel-define-instance-overlap-p instance)
           (parse-error "Duplicate overlap attribute"
                        (source:note attribute "overlap already specified")))
         (setf (toplevel-define-instance-overlap-p instance) t))
       (setf (fill-pointer attributes) 0)
       (push instance (program-instances program))
       t))

    ((coalton:lisp-toplevel)
     (unless (alexandria:featurep ':coalton-lisp-toplevel)
       (parse-error "Invalid lisp-toplevel form"
                    (note source form
                          "lisp-toplevel is only allowed in library source code. To enable elsewhere, (pushnew :coalton-lisp-toplevel *features*)")))
     (forbid-attributes attributes form source)
     (parse-lisp-toplevel-form form program source)
     t)

    ((coalton:specialize)
     (forbid-attributes attributes form source)
     (let ((spec (parse-specialize form source)))
       (push spec (program-specializations program))
       t))

    ((coalton:progn)
     (forbid-attributes attributes form source)
     (loop :for inner-form := (cst:rest form) :then (cst:rest inner-form)
           :while (not (cst:null inner-form)) :do
             (when (and (parse-toplevel-form (cst:first inner-form) program attributes source)
                        (plusp (length attributes)))
               (util:coalton-bug "parse-toplevel-form indicated that a form was parsed but did not
consume all attributes")))

     (unless (zerop (length attributes))
       (parse-error "Trailing attributes in progn"
                    (source:note (aref attributes 0) "progn cannot have trailing attributes")
                    (secondary-note source form "when parsing progn")))
     t)

    (t
     (cond
       ((tuple-syntax-form-p form)
        (parse-error "Invalid toplevel form"
                     (note source form "tuple syntax `#[...]` cannot appear at top level")))

       ((and (cst:atom (cst:first form))
             (symbolp (cst:raw (cst:first form)))
             (macro-function (cst:raw (cst:first form))))
        (let ((macro-name (cst:raw (cst:first form))))
          (if (deferred-coalton-wrapper-macro-p macro-name)
              (parse-toplevel-form (expand-macro form source) program attributes source)
              (source:with-context
                  (:macro "Error occurs within macro context. Source locations may be imprecise")
                (parse-toplevel-form (expand-macro form source) program attributes source)))))

       ((parse-error "Invalid toplevel form"
                     (note source (cst:first form) "unknown toplevel form")))))))


(defun forbid-tuple-syntax (form source title role &optional secondary)
  "Signal a parse error when FORM is `#[...]` tuple syntax in a non-tuple position."
  (when (tuple-syntax-form-p form)
    (apply #'parse-error
           title
           (note source form
                 "tuple syntax `#[...]` cannot be used as ~A"
                 role)
           (when secondary
             (list secondary)))))

(defun parse-define (form source)
  (declare (type cst:cst form)
           (values toplevel-define))

  (assert (cst:consp form))

  ;; (define)
  (unless (cst:consp (cst:rest form))
    (parse-error "Malformed definition"
                 (note source form "expected define body")))

  ;; (define x)
  (unless (cst:consp (cst:rest (cst:rest form)))
    (parse-error "Malformed definition"
                 (note source form "expected value")))

  (multiple-value-bind (name params keyword-params function-syntax-p)
      (parse-argument-list (cst:second form) source)

    (multiple-value-bind (docstring body)
        (parse-definition-body (cst:rest (cst:rest form)) form source)

      (make-toplevel-define
       :name name
       :params params
       :keyword-params keyword-params
       :function-syntax-p function-syntax-p
       :orig-params params
       :orig-keyword-params keyword-params
       :docstring docstring
       :body body
       :monomorphize nil
       :location (form-location source form)
       :inline nil))))

(defun parse-declare (form source)
  (declare (type cst:cst form)
           (values toplevel-declare))

  (assert (cst:consp form))

  ;; (declare)
  (unless (cst:consp (cst:rest form))
    (parse-error "Malformed declaration"
                 (note source form "expected body")))

  ;; (declare x)
  (unless (cst:consp (cst:rest (cst:rest form)))
    (parse-error "Malformed declaration"
                 (note source form "expected declared type")))

  ;; (declare x y z)
  (when (cst:consp (cst:rest (cst:rest (cst:rest form))))
    (parse-error "Malformed declaration"
                 (note source (cst:first (cst:rest (cst:rest (cst:rest form))))
                       "unexpected trailing form")))

  ;; (declare 0.5 x)
  (unless (identifierp (cst:raw (cst:second form)))
    (parse-error "Malformed declaration"
                 (note source (cst:second form)
                       "expected symbol")))

  (let ((qualified-type (parse-qualified-type (cst:third form) source)))
    ;; A declaration must declare a single-value type or a function type.
    ;; Void and multi-value types are not valid as standalone declarations.
    (when (typep (qualified-ty-type qualified-type) 'result-ty)
      (parse-error "Malformed declaration"
                   (note source (cst:third form)
                         "cannot declare a binding as ~A; declarations must have a single-value or function type"
                         (if (null (result-ty-output-types
                                    (qualified-ty-type qualified-type)))
                             "Void"
                             "a multi-value type"))))
    (make-toplevel-declare
     :name (make-identifier-src
            :name (cst:raw (cst:second form))
            :source-name (source:extract-source-text source (cst:source (cst:second form)))
            :location (form-location source (cst:second form)))
     :type qualified-type
     :monomorphize nil
     :location (form-location source form)
     :inline nil)))

(defun parse-define-type (form source &key (definition-category "type") (exception-p nil))
  (declare (type cst:cst form)
           (values toplevel-define-type))

  (assert (cst:consp form))

  (let (name
        docstring
        variables)
    (declare (type (or null identifier-src) name)
             (type keyword-src-list variables))

    ;; (define-type)
    (unless (cst:consp (cst:rest form))
      (parse-error (format nil "Malformed ~a definition" definition-category)
                   (note source form "expected body")))

    (forbid-tuple-syntax (cst:second form)
                         source
                         (format nil "Malformed ~a definition" definition-category)
                         "a type name")

    (cond
      ((cst:atom (cst:second form))
       (unless (identifierp (cst:raw (cst:second form)))
         (parse-error (format nil "Malformed ~a definition" definition-category)
                      (note source (cst:second form) "expected symbol")))

       (setf name (make-identifier-src :name (cst:raw (cst:second form))
                                       :source-name (source:extract-source-text source (cst:source (cst:second form)))
                                       :location (form-location source form))))

      (t                                ; (define-type (T ...) ...)
       ;; (define-type ((T) ...) ...)
       (unless (cst:atom (cst:first (cst:second form)))
         (parse-error (format nil "Malformed ~a definition" definition-category)
                      (note source (cst:first (cst:second form))
                            "expected symbol")
                      (help source (cst:second form)
                            (lambda (existing)
                              (subseq existing 1 (1- (length existing))))
                            "remove parentheses")))

       ;; (define-type (1 ...) ...)
       (unless (identifierp (cst:raw (cst:first (cst:second form))))
         (parse-error (format nil "Malformed ~a definition" definition-category)
                      (note source (cst:first (cst:second form))
                            "expected symbol")))

       (setf name (make-identifier-src :name (cst:raw (cst:first (cst:second form)))
                                       :source-name (source:extract-source-text source (cst:source (cst:first (cst:second form))))
                                       :location (form-location source
                                                                (cst:first (cst:second form)))))

       ;; (define-type (T) ...)
       (when (cst:atom (cst:rest (cst:second form)))
         (parse-error (format nil "Malformed ~a definition" definition-category)
                      (note source (cst:second form)
                            "nullary constructors should not have parentheses")
                      (help source (cst:second form)
                            (lambda (existing)
                              (subseq existing 1 (1- (length existing))))
                            "remove unnecessary parentheses")))

       (loop :for vars := (cst:rest (cst:second form)) :then (cst:rest vars)
             :while (cst:consp vars)
             :do (push (parse-type-variable (cst:first vars) source) variables))))

    (when (and (cst:consp (cst:rest (cst:rest form)))
               (cst:atom (cst:third form))
               (stringp (cst:raw (cst:third form))))
      (setf docstring (cst:raw (cst:third form))))

    (when (and docstring
               (cst:consp (cst:nthrest 3 form))
               (stringp (cst:raw (cst:fourth form))))
      (parse-error (format nil "Malformed ~a definition" definition-category)
                   (note source
                         (cst:source (cst:fourth form))
                         "only one docstring allowed.")
                   (help source
                         (cst:source (cst:fourth form))
                         (lambda (existing)
                           (subseq existing 1 (1- (length existing))))
                         "remove additional docstring")))

    (make-toplevel-define-type
     :name name
     :vars (reverse variables)
     :docstring docstring
     :ctors
     (let ((has-adt-ctor nil)
           (has-gadt-ctor nil))
       (loop
         :for constructors_
           := (cst:nthrest (if docstring 3 2) form)
             :then (cst:rest constructors_)
         :with ctors := nil
         :while (cst:consp constructors_)

         ;; check for duplicate docstrings
         :when (and (cst:atom (cst:first constructors_))
                    (stringp (cst:raw (cst:first constructors_)))
                    (not (cst:null (cst:rest constructors_)))
                    (cst:atom (cst:second constructors_))
                    (stringp (cst:raw (cst:second constructors_))))
           :do (parse-error (format nil "Malformed ~a definition" definition-category)
                            (note source
                                  (cst:second constructors_)
                                  "only one docstring allowed per constructor"))

         ;; collect constructors with docstrings if they follow
         :do (let ((ctor-docstring (if (and (not (cst:null (cst:rest constructors_)))
                                            (cst:atom (cst:second constructors_))
                                            (stringp (cst:raw (cst:second constructors_))))
                                       (cst:raw (cst:second constructors_))
                                       nil)))
               (unless (stringp (cst:raw (cst:first constructors_)))
                 (let ((ctor (parse-constructor (cst:first constructors_) form name ctor-docstring source)))
                   (if (constructor-gadt-p ctor)
                       (setf has-gadt-ctor t)
                       (setf has-adt-ctor t))
                   (push ctor ctors))))
         :finally (progn
                    (when (and has-adt-ctor has-gadt-ctor)
                      (parse-error (format nil "Malformed ~a definition" definition-category)
                                   (note source form " cannot define implicitly and explicitly typed constructors")))
                    (return ctors))))
     :repr nil
     :derive nil
     :location (form-location source form)
     :head-location (form-location source (cst:second form))
     :exception-p exception-p
     :resumption-p nil)))

(defun parse-define-type-alias (form source)
  (declare (type cst:cst form)
           (values toplevel-define-type-alias))

  (assert (cst:consp form))

  (let (docstring
        name
        variables)

    ;; (define-type-alias)
    (unless (cst:consp (cst:rest form))
      (parse-error "Malformed type alias definition"
                   (note source form "expected body")))

    (forbid-tuple-syntax (cst:second form)
                         source
                         "Malformed type alias definition"
                         "a type alias name")

    (cond
      ;; (define-type-alias _ ...)
      ((cst:atom (cst:second form))
       ;; (define-type-alias 0.5 ...)
       (unless (identifierp (cst:raw (cst:second form)))
         (parse-error "Malformed type alias definition"
                      (note source (cst:second form) "expected symbol")))

       ;; (define-type-alias name ...)
       (setf name (make-identifier-src :name (cst:raw (cst:second form))
                                       :source-name (source:extract-source-text source (cst:source (cst:second form)))
                                       :location (form-location source form))))

      ;; (define-type-alias (_ ...) ...)
      (t
       ;; (define-type-alias((name) ...) ...)
       (unless (cst:atom (cst:first (cst:second form)))
         (parse-error "Malformed type alias definition"
                      (note source (cst:first (cst:second form))
                            "expected symbol")
                      (help source (cst:second form)
                            (lambda (existing)
                              (subseq existing 1 (1- (length existing))))
                            "remove parentheses")))

       ;; (define-type-alias (0.5 ...) ...)
       (unless (identifierp (cst:raw (cst:first (cst:second form))))
         (parse-error "Malformed type alias definition"
                      (note source (cst:first (cst:second form))
                            "expected symbol")))

       ;; (define-type-alias (name ...) ...)
       (setf name (make-identifier-src :name (cst:raw (cst:first (cst:second form)))
                                       :source-name (source:extract-source-text source (cst:source (cst:first (cst:second form))))
                                       :location (form-location source
                                                                (cst:first (cst:second form)))))

       ;; (define-type-alias (name) ...)
       (when (cst:atom (cst:rest (cst:second form)))
         (parse-error "Malformed type alias definition"
                      (note source (cst:second form)
                            "nullary type aliases should not have parentheses")
                      (help source (cst:second form)
                            (lambda (existing)
                              (subseq existing 1 (1- (length existing))))
                            "remove unnecessary parentheses")))

       ;; (define-type-alias (name type-variables+) ...)
       (loop :for vars := (cst:rest (cst:second form)) :then (cst:rest vars)
             :while (cst:consp vars)
             :do (push (parse-type-variable (cst:first vars) source) variables))))

    ;; (define-type-alias name)
    (unless (cst:consp (cst:rest (cst:rest form)))
      (parse-error "Malformed type alias definition"
                   (note source form "expected type")))

    ;; (define-type-alias name type docstring)
    (when (and (cst:consp (cst:nthrest 3 form))
               (cst:atom (cst:fourth form))
               (stringp (cst:raw (cst:fourth form))))
      (setf docstring (cst:raw (cst:fourth form))))

    ;; (define-type-alias name type docstring ...)
    (when (and docstring
               (cst:consp (cst:nthrest 4 form)))
      (parse-error "Malformed type alias definition"
                   (note source (cst:fifth form)
                         "unexpected trailing form")))

    (make-toplevel-define-type-alias
     :name name
     :vars (reverse variables)
     :type (parse-type (cst:third form) source)
     :docstring docstring
     :location (form-location source form)
     :head-location (form-location source (cst:second form)))))

(defun parse-define-resumption (form source)
  (declare (type cst:cst form))

  (assert (cst:consp form))
  (let (docstring
        name
        ctor)

    ;; (define-resumption)
    (unless (cst:consp (cst:rest form))
      (parse-error "Malformed resumption definition"
                   (note source form "expected body")))
    (cond
      ;; (define-resumption R ...)
      ((cst:atom (cst:second form))
       (setf name (parse-identifier (cst:second form) source)))

      ;; (define-resumption (R ..) ...)
      ((and (cst:consp (cst:second form))
            (cst:atom (cst:first (cst:second form))))
       (setf name (parse-identifier (cst:first (cst:second form)) source)))

      (t
       (parse-error "Malformed resumption definition"
                    (note source form "constructor expected"))))

    (setf ctor (parse-constructor (cst:second form) form name nil source))

    ;; Optional docstring 
    (when (cst:consp (cst:rest (cst:rest form)))
      (unless (and (cst:atom (cst:third form))
                   (stringp (cst:raw (cst:third form))))
        (parse-error "Malformed resumption definition"
                     (note source form "string expected.")))
      
      (setf docstring (cst:raw (cst:third form)))

      (when (cst:consp (cst:rest (cst:rest (cst:rest form))))
        (parse-error "Malformed resumption definition"
                     (note source (cst:fourth form) "unexpected form"))))

    (make-toplevel-define-type
     :name name
     :vars nil
     :docstring docstring
     :ctors (list ctor)
     :repr nil
     :location (form-location source form)
     :head-location (form-location source (cst:second form))
     :derive nil
     :exception-p nil
     :resumption-p t)))


(defun parse-define-struct (form source)
  (declare (type cst:cst form))

  (assert (cst:consp form))

  (let (unparsed-name
        unparsed-variables
        docstring)

    ;; (define-struct)
    (unless (cst:consp (cst:rest form))
      (parse-error "Malformed struct definition"
                   (note source form "expected body")))

    (forbid-tuple-syntax (cst:second form)
                         source
                         "Malformed struct definition"
                         "a struct name")

    (if (cst:atom (cst:second form))
        ;; (define-struct S ...)
        (setf unparsed-name (cst:second form))

        ;; (define-struct (S ...) ...)
        (progn
          (setf unparsed-name (cst:first (cst:second form)))
          (setf unparsed-variables (cst:rest (cst:second form)))))

    ;; (define-struct S "docstring" ...)
    (when (and (cst:consp (cst:rest (cst:rest form)))
               (cst:atom (cst:third form))
               (stringp (cst:raw (cst:third form))))
      (setf docstring (cst:raw (cst:third form))))

    (make-toplevel-define-struct
     :name (parse-identifier unparsed-name source)
     :vars (when unparsed-variables
             (parse-list #'parse-type-variable unparsed-variables source))
     :docstring docstring
     :fields (parse-list
              #'parse-struct-field
              (cst:nthrest (if docstring 3 2) form)
              source)
     :location (form-location source form)
     :repr nil
     :derive nil
     :head-location (form-location source (cst:second form)))))

(defun parse-define-class (form source)
  (declare (type cst:cst form)
           (values toplevel-define-class))

  (assert (cst:consp form))

  (let (unparsed-name
        unparsed-variables
        name
        variables
        fundeps
        predicates
        docstring
        methods)

    ;; (define-class)
    (unless (cst:consp (cst:rest form))
      (parse-error "Malformed class definition"
                   (note source form "expected body")))

    ;; (define-class C)
    (forbid-tuple-syntax (cst:second form)
                         source
                         "Malformed class definition"
                         "a class head")

    (unless (cst:consp (cst:second form))
      (parse-error "Malformed class definition"
                   (note source (cst:second form)
                         "expected class type variable(s)")
                   (help source (cst:second form)
                         (lambda (existing)
                           (concatenate 'string "(" existing " :a)"))
                         "add class type variable `:a`")))

    (unless (cst:proper-list-p (cst:second form))
      (parse-error "Malformed class definition"
                   (note source (cst:second form) "unexpected dotted list")))

    (multiple-value-bind (left right)
        (util:take-until (lambda (cst)
                           (and (cst:atom cst)
                                (eq (cst:raw cst) 'coalton:=>)))
                         (cst:listify (cst:second form)))

      ;; (=> C ...)
      (when (and (null left) right)
        (apply #'parse-error "Malformed class definition"
               (cons (note source (cst:first (cst:second form))
                           "unnecessary `=>`")
                     (cond
                       ;; If this is the only thing in the list then don't suggest anything
                       ((cst:atom (cst:rest (cst:second form)))
                        nil)
                       ;; If there is nothing to the right of C then emit without list
                       ((cst:atom (cst:rest (cst:rest (cst:second form))))
                        (list (help source (cst:second form)
                                    (lambda (existing)
                                      (subseq existing 4 (1- (length existing))))
                                    "remove `=>`")))
                       (t
                        (list (help source (cst:second form)
                                    (lambda (existing)
                                      (concatenate 'string
                                                   (subseq existing 0 1)
                                                   (subseq existing 4)))
                                    "remove `=>`")))))))

      ;; (... =>)
      (when (and left right (null (cdr right)))
        (parse-error "Malformed class definition"
                     (note source (cst:second form) "missing class name")))

      (cond
        ;; No predicates
        ((null right)
         (setf unparsed-name (first left))
         (setf unparsed-variables (rest left)))

        ;; (... => (...) ...)
        ((and (cst:consp (second right))
              (consp (cdr (cdr right))))
         (parse-error "Malformed class definition"
                      (note source (third right) "unexpected form")))

        ;; (... => (...))
        ((cst:consp (second right))
         (setf unparsed-name (cst:first (second right)))
         (setf unparsed-variables (cst:listify (cst:rest (second right)))))

        ;; (... => C ...)
        (t
         (setf unparsed-name (second right))
         (setf unparsed-variables (nthcdr 2 right))))


      ;; (define-class ((C) ...))
      (unless (cst:atom unparsed-name)
        (parse-error "Malformed class definition"
                     (note source unparsed-name "unnecessary parentheses")
                     (help source unparsed-name
                           (lambda (existing)
                             (subseq existing 1 (1- (length existing))))
                           "remove unnecessary parentheses")))

      (unless (identifierp (cst:raw unparsed-name))
        (parse-error "Malformed class definition"
                     (note source unparsed-name "expected symbol")))

      (setf name (cst:raw unparsed-name))

      (when (null unparsed-variables)
        (parse-error "Malformed class definition"
                     (note source unparsed-name
                           "expected class type variable(s)")
                     (help source unparsed-name
                           (lambda (existing)
                             (if (cst:consp (cst:second form))
                                 (concatenate 'string existing " :a")
                                 (concatenate 'string "(" existing " :a)")))
                           "add class type variable `:a`")))


      (multiple-value-bind (left right)
          (util:take-until #'cst:consp unparsed-variables)

        (setf variables
              (loop :for var :in left
                    :collect (parse-type-variable var source)))

        (setf fundeps
              (loop :for fundep :in right
                    :collect (parse-fundep fundep source))))

      ;; (... => C ...)
      (when right
        (if (cst:atom (first left))
            ;; (C1 ... => C2 ...)
            (setf predicates
                  (list (parse-predicate left
                                         (source:make-location source
                                                               (util:cst-source-range left)))))

            ;; ((C1 ...) (C2 ...) ... => C3 ...)
            (setf predicates
                  (loop :for pred :in left
                        :collect (parse-predicate (cst:listify pred)
                                                  (form-location source pred))))))

      (when (and (cst:consp (cst:rest (cst:rest form)))
                 (cst:atom (cst:third form))
                 (stringp (cst:raw (cst:third form))))
        (setf docstring (cst:raw (cst:third form))))

      (setf methods
            (loop :for methods
                    := (cst:nthrest (if docstring 3 2) form)
                      :then (cst:rest methods)
                  :while (cst:consp methods)
                  :collect (parse-method (cst:first methods) form source)))

      (make-toplevel-define-class
       :name (make-identifier-src
              :name name
              :source-name (source:extract-source-text source (cst:source unparsed-name))
              :location (form-location source unparsed-name))
       :vars variables
       :preds predicates
       :fundeps fundeps
       :docstring docstring
       :methods methods
       :location (form-location source form)
       :head-location (form-location source (cst:second form))))))

(defun parse-define-instance (form source)
  (declare (type cst:cst form)
           (values toplevel-define-instance))

  (assert (cst:consp form))

  (let (unparsed-context
        context
        unparsed-predicate
        docstring)

    ;; (define-instance)
    (unless (cst:consp (cst:rest form))
      (parse-error "Malformed instance definition"
                   (note-end source (cst:first form) "expected an instance head")))

    ;; (define-instance 5)
    (forbid-tuple-syntax (cst:second form)
                         source
                         "Malformed instance definition"
                         "an instance head")

    (unless (cst:consp (cst:second form))
      (parse-error "Malformed instance definition"
                   (note source (cst:second form) "expected a list")))

    (unless (cst:proper-list-p (cst:second form))
      (parse-error "Malformed instance definition"
                   (note source (cst:second form) "unexpected dotted list")))

    (multiple-value-bind (left right)
        (util:take-until
         (lambda (form)
           (and (cst:atom form)
                (eq (cst:raw form) 'coalton:=>)))
         (cst:listify (cst:second form)))

      (cond
        ;; No predicates
        ((null right)
         (setf unparsed-predicate left))

        ;; (... => (...) ...)
        ((and (second right)
              (cst:consp (second right))
              (consp (cdr (cdr right))))
         (parse-error "Malformed instance definition"
                      (note source (third right) "unexpected form")))

        ;; (.... => (...))
        ((and (second right)
              (cst:consp (second right)))
         (setf unparsed-predicate (cst:listify (second right)))
         (setf unparsed-context left))

        ;; (... => C ...)
        (t
         (setf unparsed-predicate (cdr right))
         (setf unparsed-context left)))

      ;; (... =>)
      (when (and left right (null (cdr right)))
        (parse-error "Malformed instance head"
                     (note source (first right)
                           "unexpected `=>`")
                     (help source (first right)
                           (lambda (existing)
                             (declare (ignore existing))
                             "")
                           "remove the `=>`")))

      ;; (=> ...)
      (when (and (null left) right)
        (parse-error "Malformed instance head"
                     (note source (first right)
                           "unexpected `=>`")
                     (help source (first right)
                           (lambda (existing)
                             (declare (ignore existing))
                             "")
                           "remove the `=>`")))

      (when unparsed-context
        (if (cst:atom (first unparsed-context))
            (setf context
                  (list (parse-predicate unparsed-context
                                         (source:make-location
                                          source
                                          (util:cst-source-range unparsed-context)))))

            (setf context
                  (loop :for unparsed :in unparsed-context
                        :collect (parse-predicate (cst:listify unparsed)
                                                  (form-location source unparsed))))))

      (when (and (cst:consp (cst:rest (cst:rest form)))
                 (cst:atom (cst:third form))
                 (stringp (cst:raw (cst:third form))))
        (setf docstring (cst:raw (cst:third form))))

      (let ((methods (loop :with inline := nil
                           :with calling-convention := nil
                           :for forms := (cst:nthrest (if docstring 3 2) form) :then (cst:rest forms)
                           :while (cst:consp forms)
                           :for method-or-attribute := (cst:first forms)
                           :if (and (cst:consp method-or-attribute)
                                    (eq 'coalton:inline (cst:raw (cst:first method-or-attribute))))
                             :do (if inline
                                     (parse-error "Duplicate inline attribute"
                                                  (note source method-or-attribute "inline attribute here")
                                                  (source:secondary-note (attribute-inline-location inline) "previous attribute here"))
                                     (setf inline (parse-inline method-or-attribute source)))
                           :else :if (and (cst:consp method-or-attribute)
                                          (eq 'coalton:abi (cst:raw (cst:first method-or-attribute))))
                             :do (if calling-convention
                                     (parse-error "Duplicate abi attribute"
                                                  (note source method-or-attribute "abi attribute here")
                                                  (source:secondary-note (attribute-calling-convention-location calling-convention) "previous attribute here"))
                                     (setf calling-convention (parse-calling-convention method-or-attribute source)))
                           :else
                             :collect (let ((method (parse-instance-method-definition method-or-attribute (cst:second form) source)))
                                        (setf (instance-method-definition-inline method) inline
                                              (instance-method-definition-calling-convention method) calling-convention
                                              inline nil
                                              calling-convention nil)
                                        method)
                           :finally (when inline
                                      (parse-error "Inline attribute must be attached to a method definition"
                                                   (note source method-or-attribute "inline attribute here")))
                                    (when calling-convention
                                      (parse-error "abi attribute must be attached to a method definition"
                                                   (note source method-or-attribute "abi attribute here"))))))

        (make-toplevel-define-instance
         :context context
         :pred (parse-predicate unparsed-predicate
                                (source:make-location source
                                                      (util:cst-source-range unparsed-predicate)))
         :docstring docstring
         :methods methods
         :location (form-location source form)
         :head-location (form-location source (cst:second form))
         :compiler-generated nil)))))

(defun parse-specialize (form source)
  (declare (type cst:cst form)
           (values toplevel-specialize))

  (assert (cst:consp form))

  ;; (specialize)
  (unless (cst:consp (cst:rest form))
    (parse-error "Malformed specialize declaration"
                 (source:note (source:end-location (form-location source form))
                              "missing from name")))

  ;; (specialize f)
  (unless (cst:consp (cst:rest (cst:rest form)))
    (parse-error "Malformed specialize declaration"
                 (note-end source form "missing to name")))

  ;; (specialize f f2)
  (unless (cst:consp (cst:rest (cst:rest (cst:rest form))))
    (parse-error "Malformed specialize declaration"
                 (note-end source form "missing type")))

  ;; (specialize f f2 t ....)
  (when (cst:consp (cst:rest (cst:rest (cst:rest (cst:rest form)))))
    (parse-error "Malformed specialize declaration"
                 (note source (cst:first (cst:rest (cst:rest (cst:rest (cst:rest form)))))
                       "unexpected form")))

  (make-toplevel-specialize
   :from (parse-ordinary-variable (cst:second form) source)
   :to (parse-ordinary-variable (cst:third form) source)
   :type (parse-type (cst:fourth form) source)
   :location (form-location source form)))

(defun parse-method (method-form form source)
  (declare (type cst:cst method-form)
           (values method-definition))

  (let ((class-note (secondary-note source (cst:second form)
                                    "in this class definition")))
    (forbid-tuple-syntax method-form
                         source
                         "Malformed method definition"
                         "a method definition"
                         class-note)

    ;; m or (m)
    (unless (and (cst:consp method-form)
                 (cst:consp (cst:rest method-form)))
      (parse-error "Malformed method definition"
                   (note source method-form "missing method type")
                   class-note))

    ;; (m d t ...)
    (unless (or (cst:null (cst:rest (cst:rest method-form)))
                (cst:null (cst:rest (cst:rest (cst:rest method-form)))))
      (parse-error "Malformed method definition"
                   (note source (cst:first (cst:rest (cst:rest (cst:rest method-form))))
                         "unexpected trailing form")
                   class-note))

    ;; (0.5 t ...)
    (unless (and (cst:atom (cst:first method-form))
                 (identifierp (cst:raw (cst:first method-form))))
      (parse-error "Malformed method definition"
                   (note source (cst:first method-form) "expected symbol")
                   class-note))

    ;; (m "docstring")
    (when (and (cst:atom (cst:second method-form))
               (stringp (cst:raw (cst:second method-form)))
               (cst:null (cst:rest (cst:rest method-form))))
      (parse-error "Malformed method definition"
                   (note source (cst:second method-form) "missing method type")
                   class-note))

    (let (docstring)
      (when (and (cst:atom (cst:second method-form))
                 (stringp (cst:raw (cst:second method-form))))
        (setf docstring (cst:raw (cst:second method-form))))

      ;; either list of length 2 or list of length 3 with docstring
      (unless (or (cst:null (cst:rest (cst:rest method-form)))
                  (and (cst:atom (cst:second method-form))
                       (stringp (cst:raw (cst:second method-form)))))
        (parse-error "Malformed method definition"
                     (note source (if docstring
                                      (cst:fourth method-form)
                                      (cst:third method-form))
                           "unexpected trailing form")
                     class-note))

      (make-method-definition
       :name (make-identifier-src
              :name (node-variable-name (parse-ordinary-variable (cst:first method-form) source))
              :source-name (source:extract-source-text source (cst:source (cst:first method-form)))
              :location (form-location source (cst:first method-form)))
       :docstring docstring
       :type (parse-qualified-type (if docstring
                                       (cst:third method-form)
                                       (cst:second method-form))
                                   source)
       :location (form-location source method-form)))))

(defun parse-type-variable (form source)
  (declare (type cst:cst form)
           (values keyword-src &optional))

  (when (cst:consp form)
    (parse-error "Invalid type variable"
                 (note source form "expected keyword symbol")))

  (unless (keywordp (cst:raw form))
    (parse-error "Invalid type variable"
                 (note source form "expected keyword symbol")
                 (help source form
                       (lambda (existing)
                         (concatenate 'string ":" existing))
                       "add `:` to symbol")))

  (make-keyword-src
   :name (cst:raw form)
   :source-name (cst:raw form)
   :location (form-location source form)))

(defun parse-constructor (form enclosing-form enclosing-type-name docstring source)
  (declare (type cst:cst form enclosing-form)
           (type identifier-src enclosing-type-name)
           (values constructor))

  (forbid-tuple-syntax form
                       source
                       "Malformed constructor"
                       "a constructor definition"
                       (secondary-note source (cst:second enclosing-form)
                                       "in this type definition"))

  (let (unparsed-name
        unparsed-fields
        signature)

    (cond
      ((cst:atom form)
       (setf unparsed-name form))
      (t
       (let ((remaining-forms (cst:rest form)))
         (setf unparsed-name (cst:first form))
         (if (and (cst:consp remaining-forms)
                  (cst:consp (cst:first remaining-forms))
                  (eq 'coalton:Type (cst:raw (cst:first (cst:first remaining-forms)))))
             ;; GADT Constructor - (Constr (Type (:a -> Data :a)))
             (cond
               ;; (Constr Type)
               ((cst:atom (cst:rest (cst:first remaining-forms)))
                (parse-error "Malformed GADT constructor"
                             (note source remaining-forms "expected type signature")
                             (secondary-note source
                                             (cst:first remaining-forms)
                                             "in this constructor definition")))
               ;; (Constr (Type (:a -> Data :a)) String)
               ((not (cst:null (cst:rest remaining-forms)))
                (parse-error "Malformed GADT constructor"
                             (note source (cst:first (cst:rest remaining-forms))
                                   "unexpected trailing form ~S"
                                   (cst:raw (cst:rest remaining-forms)))
                             (secondary-note source
                                             (cst:first remaining-forms)
                                             "in this constructor definition")))
               ;; (Constr (Type (:a -> Data :a) String))
               ((not (cst:null (cst:nthrest 2 (cst:first remaining-forms))))
                (parse-error "Malformed GADT constructor"
                             (note source
                                   (cst:first (cst:nthrest 2 (cst:first remaining-forms)))
                                   "unexpected trailing form ~S"
                                   (cst:raw (cst:first (cst:nthrest 2 (cst:first remaining-forms)))))
                             (secondary-note source
                                             (cst:first remaining-forms)
                                             "in this constructor definition")))
               (t
                (let* ((signature_ (parse-qualified-type
                                    (cst:rest (cst:first remaining-forms))
                                    source))
                       (signature-type (qualified-ty-type signature_))
                       (result-type-head (or
                                          (and (typep signature-type 'function-ty)
                                               (function-ty-return-tycon-head
                                                signature-type))
                                          (and (typep signature-type 'ty)
                                               (ty-tycon-head signature-type)))))
                  (unless (and result-type-head
                               (eq (tycon-name result-type-head)
                                   (identifier-src-name enclosing-type-name)))
                    (parse-error "Malformed GADT constructor"
                                 (note source
                                       unparsed-name
                                       "GADT constructor must return ~S"
                                       (identifier-src-name enclosing-type-name))
                                 (secondary-note source (cst:first remaining-forms)
                                                 "in this type definition")))
                  (setf signature signature_))))
             ;; ADT  Constructor - (Constr :a)
             (setf unparsed-fields (cst:listify remaining-forms))))))

    (unless (cst:atom unparsed-name)
      (parse-error "Malformed constructor"
                   (note source unparsed-name "expected symbol")
                   (secondary-note source (cst:second enclosing-form)
                                   "in this type definition")))

    (unless (identifierp (cst:raw unparsed-name))
      (parse-error "Malformed constructor"
                   (note source unparsed-name "expected symbol")
                   (secondary-note source (cst:second enclosing-form)
                                   "in this type definition")))

    (make-constructor
     :name (make-identifier-src
            :name (cst:raw unparsed-name)
            :source-name (source:extract-source-text source (cst:source unparsed-name))
            :location (form-location source unparsed-name))
     :signature signature
     :fields (loop :for field :in unparsed-fields
                   :collect (parse-type field source))
     :location (form-location source form)
     :docstring docstring)))


(defun parse-argument-list (form source)
  (declare (type cst:cst form)
           (values node-variable pattern-list keyword-param-list boolean))

  ;; (define x 1)
  (when (cst:atom form)
    (return-from parse-argument-list (values (parse-variable form source) nil nil nil)))

  ;; (define #[a b] 1)
  (forbid-tuple-syntax form
                       source
                       "Malformed definition"
                       "a definition name")

  ;; (define (0.5 x y) ...)
  (unless (identifierp (cst:raw (cst:first form)))
    (parse-error "Malformed function definition"
                 (note source (cst:first form) "expected symbol")))

  (multiple-value-bind (params keyword-params)
      (parse-fn-argument-list (cst:rest form) source)
    (values
     (parse-ordinary-variable (cst:first form) source)
     params
     keyword-params
     t)))

(defun parse-identifier (form source)
  (declare (type cst:cst form)
           (values identifier-src))

  (unless (cst:atom form)
    (parse-error "Unexpected list"
                 (note source form "expected an identifier")))

  (unless (identifierp (cst:raw form))
    (parse-error "Unexpected form"
                 (note source form "expected an identifier")))

  (when (string= "_" (cst:raw form))
    (parse-error "Invalid identifier"
                 (note source form "invalid identifier '_'")))

  (when (char= #\. (aref (symbol-name (cst:raw form)) 0))
    (parse-error "Invalid identifier"
                 (note source form "identifiers cannot start with '.'")))

  (make-identifier-src
   :name (cst:raw form)
   :source-name (source:extract-source-text source (cst:source form))
   :location (form-location source form)))

(defun parse-definition-body (form enclosing-form source)
  (declare (type cst:cst form)
           (type cst:cst enclosing-form)
           (values (or null string) node-body))

  (let (docstring
        unparsed-body)

    (when (cst:atom (cst:rest form))
      (return-from parse-definition-body
        (values nil (parse-body form enclosing-form source))))

    (if (and (cst:atom (cst:first form))
             (stringp (cst:raw (cst:first form))))
        (progn
          (setf docstring (cst:raw (cst:first form)))
          (setf unparsed-body (cst:rest form)))

        (setf unparsed-body form))

    (values docstring (parse-body unparsed-body enclosing-form source))))

(defun parse-instance-method-definition (form parent-form source)
  (declare (type cst:cst form)
           (type cst:cst parent-form)
           (values instance-method-definition))

  (let ((context-note (secondary-note source parent-form "when parsing instance")))

    (unless (cst:consp form)
      (parse-error "Malformed method definition"
                   (note source form "expected list")
                   context-note))

    (unless (cst:proper-list-p form)
      (parse-error "Malformed method definition"
                   (note source form "unexpected dotted list")
                   context-note))

    (unless (and (cst:atom (cst:first form))
                 (eq (cst:raw (cst:first form)) 'coalton:define))
      (parse-error "Malformed method definition"
                   (note source (cst:first form) "expected method definition")
                   context-note))

    (unless (cst:consp (cst:rest form))
      (parse-error "Malformed method definition"
                   (note source form "expected definition name")
                   context-note))

    (multiple-value-bind (name params keyword-params function-syntax-p)
        (parse-argument-list (cst:second form) source)
      (when (util:dynamic-variable-name-p (node-variable-name name))
        (parse-error "Malformed method definition"
                     (note source (cst:second form)
                           "method names cannot use dynamic-variable earmuffs")
                     context-note))

      (make-instance-method-definition
       :name name
       :params params
       :keyword-params keyword-params
       :function-syntax-p function-syntax-p
       :body (parse-body (cst:rest (cst:rest form)) form source)
       :location (form-location source form)
       :inline nil))))

(defun parse-fundep (form source)
  "Parse a functional dependency in FORM, consisting of two lists of one or more type variables separated by `->`:

:a ... :n -> :a ... :n"
  (declare (type cst:cst form)
           (values fundep))
  (let ((cursor (cursor:make-cursor form source "Malformed functional dependency")))
    (labels ((parse-var (cst)
               (parse-type-variable cst source))
             (require-vars (vars)
               (when (endp vars)
                 (cursor:error cursor ':after-last "expected one or more type variables"))
               vars))
      (let ((left (require-vars (cursor:collect cursor :key #'parse-var
                                  :test (lambda (value)
                                          (not (eq value 'coalton:->)))))))
        (cursor:next cursor)       ; drop the arrow
        (let ((right (require-vars (cursor:collect cursor :key #'parse-var))))
          (make-fundep :left left
                       :right right
                       :location (form-location source form)))))))

(defun parse-monomorphize (form source)
  (declare (type cst:cst form)
           (values attribute-monomorphize))

  (assert (cst:consp form))

  (when (cst:consp (cst:rest form))
    (parse-error "Malformed monomophize attribute"
                 (note source form "unexpected form")))

  (make-attribute-monomorphize
   :location (form-location source form)))

(defun parse-inline (form source)
  (declare (type cst:cst form)
           (values attribute-inline))

  (assert (cst:consp form))

  (when (cst:consp (cst:rest form))
    (parse-error "Malformed inline attribute"
                 (note source form "unexpected form")))

  (make-attribute-inline
   :location (form-location source form)))

(defun parse-calling-convention (form source)
  (declare (type cst:cst form)
           (values attribute-calling-convention))

  (assert (cst:consp form))

  (unless (cst:consp (cst:rest form))
    (parse-error "Malformed abi attribute"
                 (note source form "expected calling convention keyword (:auto, :lisp, :unpacked, or :unboxed)")))

  (when (cst:consp (cst:rest (cst:rest form)))
    (parse-error "Malformed abi attribute"
                 (note source (cst:first (cst:rest (cst:rest form)))
                       "unexpected form")))

  (let ((type (parse-type-variable (cst:second form) source)))
    (case (keyword-src-name type)
      ((:auto :lisp :unpacked :unboxed) nil)
      (t
       (parse-error "Unknown abi attribute"
                    (note source (cst:second form)
                          "expected one of :auto, :lisp, :unpacked, or :unboxed"))))
    (make-attribute-calling-convention
     :type type
     :location (form-location source form))))

(defun parse-derive (form source)
  (declare (type cst:cst form)
           (values attribute-derive))

  (assert (cst:consp form))

  (unless (and (cst:consp (cst:rest form))
               (every #'symbolp (cst:raw (cst:rest form))))
    (parse-error "Malformed derive attribute"
                 (note source form "expected class arguments")))

  (let ((classes (cst:rest form)))
    (make-attribute-derive
     :classes classes
     :location (form-location source form))))

(defun parse-repr (form source)
  (declare (type cst:cst form)
           (values attribute-repr))

  (assert (cst:consp form))

  (unless (cst:consp (cst:rest form))
    (parse-error "Malformed repr attribute"
                 (note source form "expected keyword symbol")))

  (let ((type (parse-type-variable (cst:second form) source)))
    (if (eq (keyword-src-name type) :native)

        (progn ;; :native reprs must have an argument
          (unless (cst:consp (cst:rest (cst:rest form)))
            (parse-error "Malformed repr :native attribute"
                         (note-end source (cst:second form) "expected a lisp type")))

          (when (cst:consp (cst:rest (cst:rest (cst:rest form))))
            (parse-error "Malformed repr :native attribute"
                         (note source (cst:first (cst:rest (cst:rest (cst:rest form))))
                               "unexpected form")))

          (make-attribute-repr
           :type type
           :arg (cst:third form)
           :location (form-location source form)))

        (progn ;; other reprs do not have an argument
          (when (cst:consp (cst:rest (cst:rest form)))
            (parse-error "Malformed repr attribute"
                         (note source (cst:first (cst:rest (cst:rest form)))
                               "unexpected form")))

          (case (keyword-src-name type)
            (:lisp nil)
            (:transparent nil)
            (:enum nil)
            (t
             (parse-error "Unknown repr attribute"
                          (note source (cst:second form)
                                "expected one of :lisp, :transparent, :enum, or :native"))))

          (make-attribute-repr
           :type type
           :arg nil
           :location (form-location source form))))))

(defun parse-struct-field (form source)
  (declare (type cst:cst form)
           (values struct-field))

  (forbid-tuple-syntax form
                       source
                       "Malformed struct field"
                       "a struct field")

  (let ((cursor (cursor:make-cursor form source "Malformed struct field")))
    (when (cursor:atom-p cursor)
      (cursor:error cursor ':form "unexpected form"))
    (let ((name (cursor:next-symbol cursor
                                    "missing field name"
                                    "invalid field name (must be a symbol)"))
          (docstring nil))
      (when (stringp (cursor:peek cursor))
        (setf docstring (cursor:next cursor)))
      (unless (cursor:peek cursor)
        (cursor:error cursor ':after-last "expected field type"))
      (let ((type (cursor:next cursor :unwrap nil)))
        (when (cursor:peek cursor :unwrap nil)
          (cursor:error cursor ':next "unexpected trailing form"))

        (make-struct-field :name (symbol-name name)
                           :type (parse-type type source)
                           :docstring docstring
                           :location (form-location source form))))))
