;;;; project.lisp -- Inspect ASDF definitions without loading them into the editor or REPL.

(defpackage #:mine/runtime/project
  (:use #:cl)
  (:local-nicknames (#:forms #:mine/protocol/forms)
                    (#:setup #:mine/runtime/asdf-setup))
  (:export #:inspect-project #:save-project-world))

(in-package #:mine/runtime/project)

(defun %find-all-system-names (path)
  "Read DEFSYSTEM names in the same context as ASDF:LOAD-ASD. A first pass
can fail if the file or a :DEFSYSTEM-DEPENDS-ON defines a package it uses."
  (handler-case
      (let ((truename (truename path))
            (readtable *readtable*))
        (with-open-file (s truename :external-format (uiop:encoding-external-format
                                                      (uiop:detect-encoding truename)))
          (with-standard-io-syntax
            (let ((*readtable* readtable)
                  (*package* (find-package "ASDF-USER"))
                  (*load-pathname* truename)
                  (*load-truename* truename)
                  (*default-pathname-defaults* (uiop:pathname-directory-pathname truename))
                  (eof (gensym))
                  (names nil))
              (loop :for form = (read s nil eof)
                    :until (eq form eof)
                    :when (and (consp form) (symbolp (car form)))
                      :do (cond
                            ((string-equal (symbol-name (car form)) "IN-PACKAGE")
                             (let ((package (ignore-errors (find-package (second form)))))
                               (when package (setf *package* package))))
                            ((string-equal (symbol-name (car form)) "DEFSYSTEM")
                             (let ((name (second form)))
                               (push (etypecase name
                                       (string name)
                                       (symbol (string-downcase (symbol-name name))))
                                     names))))
                    :finally (return (nreverse names)))))))
    (error () nil)))

(defun %call-with-project-systems (path function)
  "Load PATH without reusing an immutable or previously opened system of
the same name. Retain dependencies loaded along the way for the next parse."
  (let ((names (%find-all-system-names path))
        (registered asdf::*registered-systems*))
    (labels ((project-system-p (name)
               (some (lambda (primary)
                       (or (string= name primary)
                           (and (> (length name) (length primary))
                                (uiop:string-prefix-p primary name)
                                (char= #\/ (char name (length primary))))))
                     names))
             (without-project (table)
               (when table
                 (let ((copy (make-hash-table :test 'equal)))
                   (maphash (lambda (name value)
                              (unless (project-system-p name)
                                (setf (gethash name copy) value)))
                            table)
                   copy))))
      (let ((asdf::*registered-systems* (without-project registered))
            (asdf::*preloaded-systems* (without-project asdf::*preloaded-systems*))
            (asdf::*immutable-systems* (without-project asdf::*immutable-systems*)))
        (unwind-protect
             (progn
               (asdf:load-asd path)
               (setf names (or (%find-all-system-names path) names))
               (let ((systems (remove nil (mapcar #'asdf:registered-system names))))
                 (unless systems
                   (error "No system definitions found in ~A" path))
                 (funcall function systems)))
          (maphash (lambda (name system)
                     (unless (or (project-system-p name)
                                 (eq system (gethash name registered)))
                       (setf (gethash name registered) system)))
                   asdf::*registered-systems*))))))

(defun %component-data (component)
  "Return only names, paths and component kinds, never ASDF objects."
  (let ((name (asdf:component-name component)))
    (typecase component
      (asdf:module
       (list ':module name (mapcar #'%component-data (asdf:component-children component))))
      (t
       (let ((path (asdf:component-pathname component)))
         (list (if (typep component 'asdf::ct-file) ':ct-file ':file)
               name (if path (namestring path) name)))))))

(defun %dependency-name (dependency)
  (etypecase dependency
    (string dependency)
    (symbol (string-downcase (symbol-name dependency)))
    (cons (%dependency-name (second dependency)))))

(defun inspect-project (view asd-path)
  (check-type view (member :tree :system))
  (check-type asd-path string)
  (let ((path (setup:project-asd-pathname asd-path)))
    (%call-with-project-systems
     path
     (lambda (systems)
       (ecase view
         (:tree
          (list (namestring path) (mapcar #'%component-data systems)))
         (:system
          (let ((system (first systems)))
            (list (asdf:component-name system)
                  (mapcar #'%dependency-name (asdf:system-depends-on system))
                  (mapcar #'%component-data (asdf:component-children system))
                  (or (asdf:system-description system) "")
                  (enough-namestring (asdf:component-pathname system)
                                     (uiop:pathname-directory-pathname path))))))))))

(defun serve-projects (roots)
  "Read project requests until the editor closes its pipe. Keep ASDF and
project output off the reply stream, including output during reader evaluation."
  (let* ((in *standard-input*)
         (out *standard-output*)
         (*standard-input* (make-string-input-stream ""))
         (*standard-output* (make-broadcast-stream))
         (*trace-output* *standard-output*)
         (*error-output* *standard-output*))
    (loop :for request = (forms:read-protocol-form in)
          :while request
          :do (let ((response (handler-case
                                  (destructuring-bind (view path) request
                                    (when roots
                                      (setup:initialize-project-source-registry roots)
                                      (setf roots nil))
                                    (list ':ok (inspect-project view path)))
                                (error (condition)
                                  (list ':error (princ-to-string condition))))))
                (forms:write-protocol-form out response)))))

(defun project-main ()
  (setup:restore "project")
  (serve-projects (miser-sys:program-arguments)))

(defun save-project-world (path)
  (when (or (find-package "COALTON") (member ':coalton-release *features*))
    (error "The project reader must be built without Coalton."))
  (let ((version (asdf:component-version (asdf:find-system "coalton-asdf/classes"))))
    ;; PREPARE clears the unloaded compiler extension. Satisfy projects'
    ;; :DEFSYSTEM-DEPENDS-ON with just the component classes in this world.
    (setup:prepare '("asdf"))
    (asdf:register-immutable-system "coalton-asdf" :version version))
  ;; ASDF evaluates definitions and may compile their Lisp dependencies.
  (miser-exe:save-the-world path :toplevel #'project-main :level 2 :keep-compiler t :exit t))
