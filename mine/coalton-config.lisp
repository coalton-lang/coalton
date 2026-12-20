;;; Configure a fresh Miser process before loading Coalton for a build or test.

(require "asdf")

(let* ((mode (if (string-equal (uiop:getenv "COALTON_ENV") "release")
                 "release" "development"))
       (mine-directory (uiop:pathname-directory-pathname *load-truename*))
       (repository (truename (merge-pathnames "../" mine-directory)))
       (env-deps (or (uiop:getenvp "MINE_DEPS_DIR")
                     (uiop:getenvp "MISER_LIBRARIES_DIR")))
       (deps-directory
         (cond
           (env-deps
            (merge-pathnames (uiop:ensure-directory-pathname env-deps) (uiop:getcwd)))
           (t (uiop:directory-exists-p (merge-pathnames ".deps/" mine-directory))))))
  (setf (symbol-plist ':coalton-config)
        (list ':compiler-mode mode
              ':print-unicode t
              ':perform-specialization t
              ':emit-type-annotations t
              ':print-types t
              ':print-rewrites nil
              ':auto-continue-redefinition t))
  (asdf:initialize-output-translations
   `(:output-translations (t (:user-cache "mine" ,mode)) :ignore-inherited-configuration))
  (asdf:initialize-source-registry
   `(:source-registry
     (:tree ,repository)
     ,@(when deps-directory (list (list ':tree deps-directory)))
     :inherit-configuration)))
