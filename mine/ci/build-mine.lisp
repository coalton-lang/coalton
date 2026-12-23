(require "asdf")

;; The driver owns the intermediate files since SAVE-EXECUTABLE exits its
;; process. None of the worker builds should ever load the editor.
(let ((args (miser-sys:program-arguments))
      (ci-directory (uiop:pathname-directory-pathname *load-truename*)))
  (cond
    ((null args)
     (load (merge-pathnames "fetch-raylib.lisp" ci-directory))
     (flet ((build (target &rest paths)
              (uiop:run-program
               (list* (namestring (miser-sys:executable-pathname))
                      (namestring *load-truename*) target (mapcar #'namestring paths))
               :output t :error-output t)))
       ;; Unwind the file scopes before Miser's batch error handler exits.
       (handler-case
           (uiop:with-temporary-file (:pathname project :directory ci-directory :type "mir")
             (build "project-reader" project)
             (uiop:with-temporary-file (:pathname development :directory ci-directory :type "mir")
               (build "development" development)
               (uiop:with-temporary-file (:pathname release :directory ci-directory :type "mir")
                 (build "release" release)
                 (build "editor" development release project))))
         ((or uiop:subprocess-error file-error) (condition)
           (format *error-output* "~&Mine build failed: ~A~%" condition)
           (miser-sys:exit :code 1)))))
    ((equal (first args) "project-reader")
     (destructuring-bind (world) (rest args)
       (asdf:initialize-output-translations
        '(:output-translations (t (:user-cache "mine" "project")) :ignore-inherited-configuration))
       (asdf:initialize-source-registry
        `(:source-registry
          (:directory ,(truename (merge-pathnames "../" ci-directory)))
          (:directory ,(truename (merge-pathnames "../../" ci-directory)))
          :ignore-inherited-configuration))
       (asdf:load-system "mine-worker/project-reader")
       (uiop:symbol-call ':mine/runtime/project ':save-project-world world)))
    (t
     (destructuring-bind (target &rest paths) args
       (unless (member target '("development" "release" "editor") :test #'string=)
         (error "Unknown Mine build target: ~A" target))
       (setf (miser-sys:getenv "COALTON_ENV") (if (string= target "editor") "release" target))
       (load (merge-pathnames "../coalton-config.lisp" ci-directory))
       (cond
         ((string= target "editor")
          (asdf:load-system "mine")
          (destructuring-bind (development release project) paths
            (uiop:symbol-call ':mine/app/executable ':build development release project)))
         (t
          (asdf:load-system "mine/runtime")
          (destructuring-bind (world) paths
            (uiop:symbol-call ':mine/runtime/image ':save-runtime-world world
                              :release (string= target "release")))))))))
