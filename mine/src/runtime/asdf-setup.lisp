(defpackage #:mine/runtime/asdf-setup
  (:use #:cl)
  (:export #:prepare #:restore
           #:project-directory #:project-asd-pathname #:initialize-project-source-registry))

(in-package #:mine/runtime/asdf-setup)

(defun prepare (modules)
  "Keep only the systems and modules available in this saved image."
  (when (or (member ':quicklisp *features*)
            (find-package "QUICKLISP")
            (find-package "QUICKLISP-CLIENT"))
    (error "Refusing to build mine from a session with Quicklisp loaded."))
  ;; REQUIRE may bypass ASDF.
  (dolist (name modules)
    (require name)
    (asdf:register-immutable-system name))
  (setf asdf:*central-registry* nil)
  (asdf:clear-output-translations)
  (asdf:clear-source-registry)
  ;; Sources on the build machine won't be available after restoration.
  (let ((to-remove nil))
    (asdf:map-systems
     (lambda (system)
       (cond
         ((asdf:component-loaded-p system)
          (asdf:register-immutable-system (asdf:component-name system)))
         (t (push (asdf:component-name system) to-remove)))))
    (mapc #'asdf:clear-system to-remove)))

(defun restore (cache)
  ;; Recompute the user's cache root before installing the world's translations.
  (uiop:call-image-restore-hook)
  (asdf:initialize-output-translations
   `(:output-translations (t (:user-cache "mine" ,cache)) :ignore-inherited-configuration)))

(defun project-directory (path)
  "Resolve PATH as a directory relative to the working directory, or home for ~/."
  (uiop:ensure-directory-pathname
   (if (uiop:string-prefix-p "~/" path)
       (merge-pathnames (subseq path 2) (user-homedir-pathname))
       (merge-pathnames path))))

(defun project-asd-pathname (path)
  (let ((file (truename path)))
    (unless (string-equal (pathname-type file) "asd")
      (error "Expected an .asd file, got ~A" path))
    file))

(defun initialize-project-source-registry (roots)
  (asdf:initialize-source-registry
   `(:source-registry
     ,@(loop :for root :in roots :collect `(:tree ,(project-directory root)))
     :inherit-configuration)))
