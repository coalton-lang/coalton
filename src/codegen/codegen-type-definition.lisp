(defpackage #:coalton-impl/codegen/codegen-type-definition
  (:use
   #:cl)
  (:import-from
   #:coalton-impl/codegen/struct-or-class
   #:struct-or-class
   #:make-struct-or-class-field
   #:struct-or-class-field-name
   #:struct-or-class-field-type)
  (:import-from
   #:coalton-impl/codegen/codegen-exception
   #:codegen-exception)
  (:local-nicknames
   (#:util #:coalton-impl/util)
   (#:settings #:coalton-impl/settings)
   (#:source #:coalton-impl/source)
   (#:global-lexical #:coalton-impl/global-lexical)
   (#:tc #:coalton-impl/typechecker))
  (:export
   #:codegen-type-definition
   #:constructor-slot-name))

(in-package #:coalton-impl/codegen/codegen-type-definition)

(defun constructor-slot-name (constructor-entry i)
  (util:mksym (symbol-package (tc:constructor-entry-classname constructor-entry))
              "_" i))

(defun native-exception-p (def)
  "Is DEF an exception type represented by an existing Lisp condition type?"
  (let ((repr (tc:type-definition-explicit-repr def)))
    (and (tc:type-definition-exception-p def)
         (consp repr)
         (eq :native (first repr)))))

(defun codegen-type-definition (def env)
  (append
   (cond
     ;; The Lisp condition type already exists, and a native exception
     ;; has no constructors, so there is nothing to define.
     ((native-exception-p def)
      nil)

     ((tc:type-definition-enum-repr def)
      (loop :for constructor :in (tc:type-definition-constructors def)
            :for name := (tc:constructor-entry-name constructor)
            :for repr := (tc:constructor-entry-compressed-repr constructor)
            :append
            `(,@(if (settings:coalton-release-p)
                    `((global-lexical:define-global-constant ,name (member ,repr) ',repr))
                    `((global-lexical:define-global-lexical ,name (member ,repr))
                      (setf ,name ',repr)))
              (deftype ,(tc:constructor-entry-classname constructor) ()
                (quote (member ,repr))))))

     ((tc:type-definition-newtype def)
      (let* ((constructor (first (tc:type-definition-constructors def)))
             (constructor-name (tc:constructor-entry-name constructor))
             (underlying-lisp-type
               (tc:lisp-type (first (tc:constructor-arguments constructor-name env)) env)))
        `(,@(when settings:*emit-type-annotations*
              (list
               `(declaim (ftype (function (,underlying-lisp-type)
                                          (values ,underlying-lisp-type &optional))
                                ,constructor-name))))
          (declaim (inline ,constructor-name))
          (defun ,constructor-name (x) x)
          (global-lexical:define-global-lexical ,constructor-name function)
          (setf ,constructor-name
                #',constructor-name))))

     (t
      `(,(cond
           ((tc:type-definition-exception-p def)
            `(define-condition ,(tc:type-definition-name def) (error)
               ()
               ,@(when (source:docstring def)
                   `((:documentation ,(source:docstring def))))))
           ((settings:coalton-release-p)
            `(defstruct (,(tc:type-definition-name def)
                         (:constructor nil)
                         (:predicate nil)
                         (:copier nil))
               ,@(when (source:docstring def)
                   (list (source:docstring def)))))
           (t
            `(defclass ,(tc:type-definition-name def) ()
               ()
               ,@(when (source:docstring def)
                   `((:documentation ,(source:docstring def)))))))

        (defmethod make-load-form ((,(intern "OBJ") ,(tc:type-definition-name def)) &optional ,(intern "ENV"))
          (make-load-form-saving-slots ,(intern "OBJ") :environment ,(intern "ENV")))

        ,@(loop
            :for constructor :in (tc:type-definition-constructors def)
            :for classname := (tc:constructor-entry-classname constructor)
            :for superclass := (tc:type-definition-name def)
            :for constructor-name := (tc:constructor-entry-name constructor)
            :for qual-ty := (tc:fresh-inst (tc:lookup-value-type env constructor-name))
            :for dict-fields
              := (loop :for pred :in (tc:qualified-ty-predicates qual-ty)
                       :for class := (tc:lookup-class env (tc:ty-predicate-class pred))
                       :collect (tc:ty-class-codegen-sym class))
            :for value-fields
              := (loop :for field :in (tc:function-type-arguments (tc:qualified-ty-type qual-ty))
                       :collect (tc:lisp-type field env))
            :for fields
              := (loop :for runtime-type :in (append dict-fields value-fields)
                       :for i :from 0
                       :for name := (constructor-slot-name constructor i)
                       :collect (make-struct-or-class-field
                                 :name name
                                 :type runtime-type))

            :for field-names := (mapcar #'struct-or-class-field-name fields)
            :for visible-field-names := (nthcdr (length dict-fields) field-names)

            :unless (tc:type-definition-exception-p def)
              :append (struct-or-class
                       :classname classname
                       :constructor constructor-name
                       :superclass superclass
                       :fields fields
                       :mode (if (settings:coalton-release-p)
                                 ':struct
                                 ':class))
            :else
              :append (codegen-exception
                       :classname classname
                       :superclass superclass
                       :constructor constructor-name
                       :fields fields)

            :collect (cond
                       ((zerop (tc:constructor-entry-arity constructor))
                        `(defmethod print-object ((self ,classname) stream)
                           (declare (type stream stream)
                                    (type ,classname self))
                           ,@(when dict-fields
                               `((when *print-readably*
                                   (error 'print-not-readable :object self))))
                           (format stream "#.~s" ',(tc:constructor-entry-name constructor))
                           self))
                       (t
                        `(defmethod print-object ((self ,classname) stream)
                           (declare (type stream stream)
                                    (type ,classname self))
                           ,@(when dict-fields
                               `((when *print-readably*
                                   (error 'print-not-readable :object self))))
                           (format stream "#.(~s" ',(tc:constructor-entry-name constructor))
                           ,@(loop :for slot :in visible-field-names
                                   :collect `(cond
                                               ((and *print-readably* (not *read-eval*))
                                                (error 'print-not-readable :object self))

                                               ((and *print-readably*
                                                     (or (listp (slot-value self ',slot))
                                                         (symbolp (slot-value self ',slot))))

                                                (write-string " '" stream)
                                                (prin1 (slot-value self ',slot) stream))

                                               (t
                                                (write-string " " stream)
                                                (prin1 (slot-value self ',slot) stream))))
                           (write-string ")" stream)
                           self))))

        ,@(when (settings:coalton-release-p)
            (list
             #+sbcl
             `(declaim (sb-ext:freeze-type ,(tc:type-definition-name def))))))))

   ;; Let RESUME-TO find the restart for a resumption whose type is not
   ;; known statically.
   (when (tc:type-definition-resumption-p def)
     (let* ((name (tc:type-definition-name def))
            (constructor (first (tc:type-definition-constructors def)))
            (arity (tc:constructor-entry-arity constructor))
            (resumption (gensym "RESUMPTION")))
       (list
        `(defmethod coalton-impl/runtime:invoke-resumption ((,resumption ,name))
           (declare (ignorable ,resumption))
           ,(if (zerop arity)
                `(invoke-restart ',name)
                `(invoke-restart ',name ,resumption))))))

   (loop :for constructor :in (tc:type-definition-constructors def)
         :for name := (tc:constructor-entry-name constructor)
         :for docstring := (source:docstring constructor)
         :append (when docstring
                   (list `(setf (documentation ',name 'variable)
                                ,docstring)))
         :append (when (and docstring
                            (plusp (tc:constructor-physical-arity constructor env)))
                   (list `(setf (documentation ',name 'function)
                                ,docstring))))))
