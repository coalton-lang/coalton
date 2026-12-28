;;;; strip.lisp
;;;;
;;;; Strip Coalton's compile-time metadata (and optionally unload compiler-only
;;;; packages) prior to delivering a compiled executable.

(defpackage #:coalton-impl/strip
  (:use #:cl)
  (:local-nicknames
   (#:entry #:coalton-impl/entry)
   (#:type-string #:coalton-impl/typechecker/type-string)))

(in-package #:coalton-impl/strip)

(defmacro with-unlocked-packages (&body body)
  #+sb-package-locks `(sb-ext:without-package-locks ,@body)
  #+(and (not sb-package-locks) miser) `(miser-ext:without-package-locks ,@body)
  #-(or sb-package-locks miser) `(progn ,@body))

(defparameter *kept-coalton-impl-packages*
  '("COALTON-IMPL/RUNTIME"
    "COALTON-IMPL/RUNTIME/FUNCTION"
    "COALTON-IMPL/RUNTIME/OPTIONAL"
    "COALTON-IMPL/RUNTIME/RESUMPTION"
    "COALTON-IMPL/RUNTIME/LAZY-FIELD"
    "COALTON-IMPL/GLOBAL-LEXICAL"
    "COALTON-IMPL/CONSTANTS"
    "COALTON-IMPL/UTIL"
    "COALTON-IMPL/SETTINGS"
    "COALTON-IMPL/ENTRY"
    "COALTON-IMPL/STRIP"
    ;; Type representation and formatting needed at runtime by `type-of` / `Show TypeScheme`.
    "COALTON-IMPL/TYPECHECKER/BASE"
    "COALTON-IMPL/TYPECHECKER/KINDS"
    "COALTON-IMPL/TYPECHECKER/TYPES"
    "COALTON-IMPL/TYPECHECKER/SUBSTITUTIONS"
    "COALTON-IMPL/TYPECHECKER/PREDICATE"
    "COALTON-IMPL/TYPECHECKER/SCHEME"
    "COALTON-IMPL/TYPECHECKER/TYPE-STRING")
  "Packages under COALTON-IMPL/ required at runtime or by the delivery guardrail.")

(defparameter *kept-entry-symbol-names*
  '("*GLOBAL-ENVIRONMENT*"
    "*COMPILER-METADATA-STRIPPED*"
    "SIGNAL-COMPILER-METADATA-STRIPPED"
    "CHECK-COMPILER-METADATA-AVAILABLE"
    "ENTRY-POINT"
    "EXPRESSION-ENTRY-POINT"
    "COMPILE-COALTON-TOPLEVEL"
    "COMPILE-TO-LISP"
    "CODEGEN"
    "COMPILE")
  "Symbols in COALTON-IMPL/ENTRY retained after unloading compiler packages.")

(defparameter *guarded-coalton-macros*
  '(coalton:coalton
    coalton:coalton-toplevel
    coalton:coalton-codegen
    coalton:coalton-codegen-types
    coalton:coalton-codegen-ast
    coalton:pprint-coalton-codegen
    coalton:pprint-coalton-codegen-types
    coalton:pprint-coalton-codegen-ast
    coalton:define-expression-macro
    coalton:define-toplevel-macro
    coalton:defmacro)
  "Coalton compiler macros replaced with guardrails after stripping.")

(defparameter *guarded-coalton-functions*
  '(coalton:print-value-db
    coalton:print-type-db
    coalton:print-class-db
    coalton:print-instance-db
    coalton:print-specializations
    coalton:describe-type-of
    coalton:describe-type-alias
    coalton:kind-of
    coalton:lookup-code
    coalton:lookup-class
    coalton:lookup-type
    coalton:lookup-runtime-type
    coalton:lookup-fundeps)
  "Coalton environment-inspection functions replaced with guardrails after stripping.")

(defparameter *guarded-entry-functions*
  '(entry:entry-point
    entry:expression-entry-point
    entry:compile-coalton-toplevel
    entry:compile-to-lisp
    entry:codegen
    entry:compile)
  "Coalton compiler entry points replaced with guardrails after stripping.")

(defparameter *doc-types*
  '(variable function type structure compiler-macro setf)
  "Standard Common Lisp symbol documentation types cleared when stripping docstrings.")

;;;
;;; Defensive runtime symbol resolution
;;;

(defun safe-macro-function (sym)
  "Return (MACRO-FUNCTION SYM), or NIL if macro introspection has been stripped."
  (ignore-errors (macro-function sym)))

(defun resolve-symbol (package-name symbol-name)
  (let ((pkg (find-package package-name)))
    (when pkg
      (values (find-symbol symbol-name pkg)))))

(defun resolve-function-in-package (pkg symbol-name)
  (let ((sym (find-symbol symbol-name pkg)))
    (when (and sym
               (fboundp sym)
               (not (safe-macro-function sym))
               (not (special-operator-p sym)))
      (fdefinition sym))))

(defun resolve-function (package-name symbol-name)
  (let ((pkg (find-package package-name)))
    (when pkg
      (resolve-function-in-package pkg symbol-name))))

(defun prefix-p (prefix string)
  (and (<= (length prefix) (length string))
       (string= prefix string :end2 (length prefix))))

(defun coalton-owned-package-p (pkg)
  (let ((name (package-name pkg)))
    (and name
         (or (string= name "COALTON")
             (string= name "COALTON++")
             (prefix-p "COALTON/" name)
             (prefix-p "COALTON-IMPL" name)))))

(defun coalton-impl-package-p (pkg)
  (let ((name (package-name pkg)))
    (and name
         (prefix-p "COALTON-IMPL/" name))))

(defun compiler-only-package-p (pkg)
  (let ((name (package-name pkg)))
    (and name
         (or (and (prefix-p "COALTON-IMPL/" name)
                  (not (member name *kept-coalton-impl-packages* :test #'string=)))
             (string= name "COALTON/DERIVERS")
             (string= name "COALTON/DOC")
             (prefix-p "COALTON/DOC/" name)))))

;;;
;;; Defensive SBCL and MOP introspection helpers
;;;

(defun resolve-sbcl-info-functions ()
  "Defensively resolve SBCL's internal INFO, CLEAR-INFO, and META-INFO functions."
  #+sbcl
  (let ((pkg (find-package "SB-INT")))
    (when pkg
      (values (resolve-function-in-package pkg "INFO")
              (resolve-function-in-package pkg "CLEAR-INFO")
              (resolve-function-in-package pkg "META-INFO"))))
  #-sbcl
  (values nil nil nil))

(defun available-sbcl-function-info-types (info-fn meta-info-fn)
  "Return the subset of compiler-hint (:FUNCTION ...) info types supported by this SBCL."
  (loop :for info-type :in '(:inlining-data :inline-expansion :inlinep :type :where-from)
        :when (cond
                (meta-info-fn
                 (ignore-errors (funcall meta-info-fn ':function info-type nil)))
                (info-fn
                 (ignore-errors
                  (funcall info-fn ':function info-type 'cl:car)
                  t)))
          :collect info-type))

(defun clear-sbcl-function-info (sym info-fn clear-info-fn info-types)
  (when (and info-fn clear-info-fn info-types)
    (dolist (info-type info-types)
      (when (ignore-errors (funcall info-fn ':function info-type sym))
        (ignore-errors (funcall clear-info-fn ':function info-type sym))))))

(defun symbol-always-bound-p (sym info-fn)
  (and info-fn
       (eq ':always-bound
           (ignore-errors (funcall info-fn ':variable ':always-bound sym)))))

(defun resolve-pln-functions ()
  "Defensively resolve PACKAGE-LOCAL-NICKNAMES and REMOVE-PACKAGE-LOCAL-NICKNAME."
  (dolist (pkg-name '("SB-EXT" "MISER-EXT" "TRIVIAL-PACKAGE-LOCAL-NICKNAMES" "CCL" "EXT" "EXCL" "HCL"))
    (let ((pkg (find-package pkg-name)))
      (when pkg
        (let ((get-fn (resolve-function-in-package pkg "PACKAGE-LOCAL-NICKNAMES"))
              (rem-fn (resolve-function-in-package pkg "REMOVE-PACKAGE-LOCAL-NICKNAME")))
          (when (and get-fn rem-fn)
            (return-from resolve-pln-functions (values get-fn rem-fn)))))))
  (values nil nil))

(defun resolve-mop-functions ()
  "Defensively resolve MOP generic-function and specializer inspection functions."
  (dolist (pkg-name '("SB-MOP" "MISER-MOP" "CLOSER-MOP" "MOP" "CLOS" "CCL"))
    (let ((pkg (find-package pkg-name)))
      (when pkg
        (let ((gfm-fn (resolve-function-in-package pkg "GENERIC-FUNCTION-METHODS"))
              (ms-fn (resolve-function-in-package pkg "METHOD-SPECIALIZERS"))
              (eql-sym (find-symbol "EQL-SPECIALIZER" pkg))
              (eql-obj-fn (resolve-function-in-package pkg "EQL-SPECIALIZER-OBJECT")))
          (when (and gfm-fn ms-fn)
            (return-from resolve-mop-functions
              (values gfm-fn
                      ms-fn
                      (and eql-sym (find-class eql-sym nil))
                      eql-obj-fn)))))))
  (values nil nil nil nil))

;;;
;;; Metadata collection and stripping helpers
;;;

(defun coalton-plist-keys ()
  (let ((keys (list ':coalton-macro
                    ':coalton-macro-lambda-list
                    ':coalton-repl-context)))
    (let ((wrapper-sym (resolve-symbol "COALTON-IMPL/PARSER/TOPLEVEL" "COALTON-WRAPPER-MACRO-P")))
      (when wrapper-sym
        (push wrapper-sym keys)))
    (let ((deferred-sym (resolve-symbol "COALTON-IMPL/READER" "%DEFERRED-COALTON-EXPANSION")))
      (when deferred-sym
        (push deferred-sym keys)))
    keys))

(defun collect-faux-macro-symbols ()
  "Return symbols in COALTON and COALTON++ bound as editor-only faux macros."
  (let ((result nil))
    (dolist (pkg-name '("COALTON" "COALTON++"))
      (let ((pkg (find-package pkg-name)))
        (when pkg
          (do-symbols (sym pkg)
            (when (and (eq (symbol-package sym) pkg)
                       (safe-macro-function sym)
                       (member (get sym ':coalton-repl-context) '(:toplevel :expression) :test #'eq)
                       (not (get sym ':coalton-macro)))
              (push sym result))))))
    result))

(defun collect-coalton-plist-symbols (plist-keys target-set)
  "Add any symbol carrying a Coalton compile-time plist key into TARGET-SET."
  (dolist (pkg (list-all-packages))
    (do-symbols (sym pkg)
      (when (eq (symbol-package sym) pkg)
        (let ((plist (symbol-plist sym)))
          (when (and plist
                     (some (lambda (key)
                             (not (eq (getf plist key ':|@@absent@@|) ':|@@absent@@|)))
                           plist-keys))
            (setf (gethash sym target-set) t)))))))

(defun clear-compiler-registries ()
  (setf entry:*global-environment* nil)
  (let ((constants (resolve-symbol "COALTON-IMPL/TYPECHECKER/TYPES" "*TYPE-CONSTANTS*")))
    (when (and constants (boundp constants))
      (setf (symbol-value constants) nil)))
  (let ((dep-var (resolve-symbol "COALTON-IMPL/REDEF-DETECTION/DEPENDENCIES" "*DEPENDENCY-REGISTRY*"))
        (dep-ctor (resolve-function "COALTON-IMPL/REDEF-DETECTION/DEPENDENCIES" "MAKE-DEPENDENCY-REGISTRY")))
    (when (and dep-var (boundp dep-var))
      (setf (symbol-value dep-var)
            (if dep-ctor (funcall dep-ctor) nil))))
  (let ((cc-var (resolve-symbol "COALTON-IMPL/CODEGEN/CALLING-CONVENTION" "*CALLING-CONVENTION-REGISTRY*")))
    (when (and cc-var (boundp cc-var) (hash-table-p (symbol-value cc-var)))
      (clrhash (symbol-value cc-var))))
  (let ((rst-var (resolve-symbol "COALTON-IMPL/PARSER/READER" "*READER-SOURCE-TABLE*")))
    (when (and rst-var (boundp rst-var) (hash-table-p (symbol-value rst-var)))
      (clrhash (symbol-value rst-var))))
  (let ((stc-var (resolve-symbol "COALTON-IMPL/SOURCE" "*SOURCE-TEXT-CACHE*")))
    (when (and stc-var (boundp stc-var))
      (setf (symbol-value stc-var) nil)))
  (let ((bcc-var (resolve-symbol "COALTON-IMPL/TYPECHECKER/CONTEXT-REDUCTION" "*BUILDER-CLASS-CACHE*")))
    (when (and bcc-var (boundp bcc-var))
      (setf (symbol-value bcc-var) nil)))
  (values))

(defun neutralize-coalton-readtable (unregister-p)
  "Reset the COALTON:COALTON readtable in place to standard CL syntax so any active
*READTABLE* keeps reading Lisp forms cleanly, and optionally unregister it."
  (let ((nr-pkg (find-package "NAMED-READTABLES")))
    (when nr-pkg
      (let ((find-rt (resolve-function-in-package nr-pkg "FIND-READTABLE"))
            (ensure-rt (resolve-function-in-package nr-pkg "ENSURE-READTABLE"))
            (unreg-rt (resolve-function-in-package nr-pkg "UNREGISTER-READTABLE")))
        (when (and find-rt ensure-rt)
          (let ((coalton-rt (funcall find-rt 'coalton:coalton))
                (standard-rt (funcall ensure-rt ':standard)))
            (when (and coalton-rt standard-rt)
              (copy-readtable standard-rt coalton-rt))
            (when (and unregister-p coalton-rt unreg-rt)
              (funcall unreg-rt 'coalton:coalton)))))))
  (values))

(defun install-guardrails ()
  "Replace Coalton compiler macros, compiler entry points, and environment-lookup
functions with guardrail stubs that signal COALTON:COMPILER-METADATA-STRIPPED-ERROR."
  (with-unlocked-packages
    (dolist (sym *guarded-coalton-macros*)
      (let ((op sym))
        (ignore-errors
         (setf (macro-function sym)
               (lambda (form env)
                 (declare (ignore form env))
                 (entry:signal-compiler-metadata-stripped op))))))
    (dolist (sym *guarded-coalton-functions*)
      (let ((op sym))
        (setf (fdefinition sym)
              (lambda (&rest args)
                (declare (ignore args))
                (entry:signal-compiler-metadata-stripped op)))))
    (dolist (sym *guarded-entry-functions*)
      (let ((op sym))
        (setf (fdefinition sym)
              (lambda (&rest args)
                (declare (ignore args))
                (entry:signal-compiler-metadata-stripped op))))))
  (values))

(defun clear-symbol-docstrings (sym)
  (dolist (doc-type *doc-types*)
    (when (ignore-errors (documentation sym doc-type))
      (ignore-errors (setf (documentation sym doc-type) nil))))
  (let ((cls (find-class sym nil)))
    (when (and cls (ignore-errors (documentation cls t)))
      (ignore-errors (setf (documentation cls t) nil)))))

(defun strip-docstrings (coalton-symbols)
  (with-unlocked-packages
    (maphash (lambda (sym _)
               (declare (ignore _))
               (clear-symbol-docstrings sym))
             coalton-symbols)
    (dolist (pkg (list-all-packages))
      (when (coalton-owned-package-p pkg)
        (when (ignore-errors (documentation pkg t))
          (ignore-errors (setf (documentation pkg t) nil)))
        (do-symbols (sym pkg)
          (when (eq (symbol-package sym) pkg)
            (clear-symbol-docstrings sym))))))
  (values))

(defun strip-compiler-hints (coalton-symbols plist-keys info-fn clear-info-fn sbcl-info-types)
  (flet ((clean-sym (sym)
           (dolist (key plist-keys)
             (remprop sym key))
           (clear-sbcl-function-info sym info-fn clear-info-fn sbcl-info-types)))
    (with-unlocked-packages
      (maphash (lambda (sym _)
                 (declare (ignore _))
                 (clean-sym sym))
               coalton-symbols)
      (dolist (pkg (list-all-packages))
        (when (coalton-owned-package-p pkg)
          (do-symbols (sym pkg)
            (when (eq (symbol-package sym) pkg)
              (clean-sym sym)))))))
  (values))

(defun strip-make-load-forms (coalton-type-names gfm-fn ms-fn)
  (when (and gfm-fn ms-fn)
    (with-unlocked-packages
      (dolist (method (copy-list (funcall gfm-fn #'make-load-form)))
        (let* ((spec (first (funcall ms-fn method)))
               (cname (and (typep spec 'class) (class-name spec)))
               (pkg (and (symbolp cname) (symbol-package cname))))
          (when (and (symbolp cname)
                     (or (gethash cname coalton-type-names)
                         (and pkg (coalton-impl-package-p pkg))))
            (ignore-errors (remove-method #'make-load-form method)))))))
  (values))

(defun specializer-in-package-set-p (spec pkg-set eql-spec-class eql-obj-fn)
  (cond
    ((and eql-spec-class eql-obj-fn (typep spec eql-spec-class))
     (let ((obj (funcall eql-obj-fn spec)))
       (and (symbolp obj)
            (gethash (symbol-package obj) pkg-set))))
    ((typep spec 'class)
     (let ((cname (class-name spec)))
       (and (symbolp cname)
            (gethash (symbol-package cname) pkg-set))))
    (t
     nil)))

(defun detach-unloaded-package-methods (pkgs pkg-set gfm-fn ms-fn eql-spec-class eql-obj-fn)
  (when (and gfm-fn ms-fn)
    (flet ((prune-gf (fn &optional remove-all-p)
             (when (typep fn 'generic-function)
               (dolist (method (copy-list (funcall gfm-fn fn)))
                 (when (or remove-all-p
                           (some (lambda (spec)
                                   (specializer-in-package-set-p spec pkg-set eql-spec-class eql-obj-fn))
                                 (funcall ms-fn method)))
                   (ignore-errors (remove-method fn method)))))))
      ;; Detach all methods from generic functions defined in unloaded packages
      ;; so kept classes do not retain references to unloaded methods.
      (dolist (pkg pkgs)
        (do-symbols (sym pkg)
          (when (eq (symbol-package sym) pkg)
            (when (and (fboundp sym)
                       (not (safe-macro-function sym))
                       (not (special-operator-p sym)))
              (prune-gf (ignore-errors (fdefinition sym)) t))
            (let ((setf-name (list 'setf sym)))
              (when (fboundp setf-name)
                (prune-gf (ignore-errors (fdefinition setf-name)) t))))))
      ;; Remove methods on kept generic functions specialized on classes or
      ;; symbols from unloaded packages.
      (dolist (pkg (list-all-packages))
        (unless (gethash pkg pkg-set)
          (do-symbols (sym pkg)
            (when (eq (symbol-package sym) pkg)
              (when (and (fboundp sym)
                         (not (safe-macro-function sym))
                         (not (special-operator-p sym)))
                (prune-gf (ignore-errors (fdefinition sym))))
              (let ((setf-name (list 'setf sym)))
                (when (fboundp setf-name)
                  (prune-gf (ignore-errors (fdefinition setf-name))))))))))))

(defun unload-compiler-packages (faux-macros info-fn clear-info-fn sbcl-info-types
                                 gfm-fn ms-fn eql-spec-class eql-obj-fn)
  (let ((pkgs (remove-if-not #'compiler-only-package-p (list-all-packages)))
        (pkg-set (make-hash-table :test #'eq)))
    (dolist (pkg pkgs)
      (setf (gethash pkg pkg-set) t))
    (with-unlocked-packages
      ;; Unbind private compiler helpers in COALTON-IMPL/ENTRY while keeping
      ;; runtime state and guardrail entry points intact.
      (let ((entry-pkg (find-package "COALTON-IMPL/ENTRY")))
        (when entry-pkg
          (do-symbols (sym entry-pkg)
            (when (and (eq (symbol-package sym) entry-pkg)
                       (not (member (symbol-name sym) *kept-entry-symbol-names* :test #'string=)))
              (when (fboundp sym)
                (fmakunbound sym))
              (when (and (boundp sym)
                         (not (constantp sym))
                         (not (symbol-always-bound-p sym info-fn)))
                (ignore-errors (makunbound sym)))
              (clear-sbcl-function-info sym info-fn clear-info-fn sbcl-info-types)))))

      ;; Unbind editor-only faux macros whose expansions call into COALTON-IMPL/FAUX-MACROS.
      (dolist (sym faux-macros)
        (when (safe-macro-function sym)
          (fmakunbound sym)))

      (when pkgs
        ;; Remove package-local nicknames pointing to packages being unloaded.
        (multiple-value-bind (get-pln-fn rem-pln-fn)
            (resolve-pln-functions)
          (when (and get-pln-fn rem-pln-fn)
            (dolist (pkg (list-all-packages))
              (dolist (pair (copy-list (funcall get-pln-fn pkg)))
                (when (gethash (cdr pair) pkg-set)
                  (ignore-errors (funcall rem-pln-fn (car pair) pkg)))))))

        ;; Unuse unloaded packages from every remaining package.
        (dolist (pkg pkgs)
          (dolist (user (copy-list (package-used-by-list pkg)))
            (unuse-package pkg user)))

        ;; Detach MOP methods belonging to unloaded packages.
        (detach-unloaded-package-methods pkgs pkg-set gfm-fn ms-fn eql-spec-class eql-obj-fn)

        ;; Clear symbol bindings, plists, docstrings, and compiler info in unloaded packages.
        (dolist (pkg pkgs)
          (do-symbols (sym pkg)
            (when (eq (symbol-package sym) pkg)
              (when (fboundp sym)
                (fmakunbound sym))
              (let ((setf-name (list 'setf sym)))
                (when (fboundp setf-name)
                  (fmakunbound setf-name)))
              (when (and (boundp sym)
                         (not (constantp sym))
                         (not (symbol-always-bound-p sym info-fn)))
                (ignore-errors (makunbound sym)))
              (setf (symbol-plist sym) nil)
              (clear-symbol-docstrings sym)
              (clear-sbcl-function-info sym info-fn clear-info-fn sbcl-info-types))))

        ;; Delete the compiler-only packages.
        (dolist (pkg pkgs)
          (delete-package pkg)))))
  (values))

;;;
;;; Public entry point
;;;

(defun coalton:strip-compiler-metadata (&key (docstrings t)
                                             (compiler-hints t)
                                             (make-load-forms t)
                                             (unload-packages nil))
  "Strip Coalton's compile-time metadata from the current Lisp image prior to
delivering a compiled executable.

This clears Coalton's global typechecker environment and compiler registries
while preserving compact type and class source-name tables needed at runtime
by `coalton/show:Show` on `coalton/types:TypeScheme`. After this function runs,
attempting to compile Coalton code, load Coalton FASL environment updates, or
inspect the compiler environment signals `coalton:compiler-metadata-stripped-error`.

Keyword arguments:
  :DOCSTRINGS      - When true (default), clear docstrings on Coalton-defined
                     symbols and Coalton packages.
  :COMPILER-HINTS  - When true (default), clear Coalton compile-time symbol
                     properties and (on SBCL, when supported) saved inline
                     expansions and function type declarations on Coalton
                     symbols.
  :MAKE-LOAD-FORMS - When true (default), remove `cl:make-load-form` methods
                     specialized on Coalton types and compiler structures.
  :UNLOAD-PACKAGES - When true (default NIL), also unload and delete Coalton's
                     compiler-only packages while retaining the runtime kernel
                     and runtime type-printing support."
  (check-type docstrings boolean)
  (check-type compiler-hints boolean)
  (check-type make-load-forms boolean)
  (check-type unload-packages boolean)

  (let ((coalton-symbols (make-hash-table :test #'eq))
        (coalton-type-names (make-hash-table :test #'eq))
        (plist-keys (coalton-plist-keys))
        (faux-macros (when unload-packages
                       (collect-faux-macro-symbols))))
    ;; Snapshot source names and Coalton-defined symbols before clearing the environment.
    (when entry:*global-environment*
      (let ((extract-fn (resolve-function "COALTON-IMPL/TYPECHECKER/ENVIRONMENT"
                                          "EXTRACT-DELIVERY-METADATA")))
        (when extract-fn
          (multiple-value-bind (type-names class-names syms type-syms)
              (funcall extract-fn entry:*global-environment*)
            (type-string:set-preserved-source-names type-names class-names)
            (setf coalton-symbols syms
                  coalton-type-names type-syms)))))

    (collect-coalton-plist-symbols plist-keys coalton-symbols)

    ;; Activate the guardrail and clear compiler environments and caches.
    (setf entry:*compiler-metadata-stripped* t)
    (clear-compiler-registries)
    (neutralize-coalton-readtable unload-packages)
    (install-guardrails)

    (multiple-value-bind (info-fn clear-info-fn meta-info-fn)
        (resolve-sbcl-info-functions)
      (let ((sbcl-info-types (available-sbcl-function-info-types info-fn meta-info-fn)))
        (multiple-value-bind (gfm-fn ms-fn eql-spec-class eql-obj-fn)
            (resolve-mop-functions)
          (when docstrings
            (strip-docstrings coalton-symbols))
          (when compiler-hints
            (strip-compiler-hints coalton-symbols plist-keys info-fn clear-info-fn sbcl-info-types))
          (when make-load-forms
            (strip-make-load-forms coalton-type-names gfm-fn ms-fn))
          (when unload-packages
            (unload-compiler-packages faux-macros
                                      info-fn clear-info-fn sbcl-info-types
                                      gfm-fn ms-fn eql-spec-class eql-obj-fn))))))
  (values))

;;;
;;; Miser executable-feature registration
;;;

#+miser
(defun register-miser-executable-feature ()
  "Register Coalton compiler stripping as a Miser executable feature.

At stripping level 2 and above (unless :KEEP-COALTON-COMPILER T is passed to
MISER-EXE:SAVE-EXECUTABLE or MISER-EXE:SAVE-THE-WORLD), Miser invokes
COALTON:STRIP-COMPILER-METADATA automatically. Docstrings are left to Miser's
own :DOCUMENTATION feature so :KEEP-DOCUMENTATION T is respected."
  (let ((define-feature (resolve-function "MISER-EXE" "DEFINE-EXECUTABLE-FEATURE")))
    (when define-feature
      (funcall define-feature
               ':coalton-compiler
               :level 2
               :hook (lambda ()
                       (coalton:strip-compiler-metadata :docstrings nil
                                                        :compiler-hints t
                                                        :make-load-forms t
                                                        :unload-packages t))))))

#+miser
(register-miser-executable-feature)
