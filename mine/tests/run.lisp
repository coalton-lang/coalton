;;; Run with: miser mine/tests/run.lisp
;;; Resolve all project paths from this file, independently of the working directory.
(require "asdf")

(let* ((tests-directory (uiop:pathname-directory-pathname *load-truename*))
       (mine-directory (truename (merge-pathnames "../" tests-directory)))
       (repository (truename (merge-pathnames "../" mine-directory)))
       (env-deps (or (uiop:getenvp "MINE_DEPS_DIR")
                     (uiop:getenvp "MISER_LIBRARIES_DIR")))
       (deps-directory
         (cond
           (env-deps
            (uiop:ensure-directory-pathname
             (merge-pathnames (uiop:ensure-directory-pathname (pathname env-deps))
                              (uiop:getcwd))))
           (t
            (let ((local (merge-pathnames ".deps/" mine-directory)))
              (and (uiop:directory-exists-p local) local))))))
  (load (merge-pathnames "coalton-config.lisp" mine-directory))
  (asdf:initialize-source-registry
   `(:source-registry
     (:tree ,repository)
     ,@(when deps-directory
         (list (list ':tree deps-directory)))
     :inherit-configuration))
  (asdf:load-system "mine-tests"))

(handler-case
    (unless (uiop:symbol-call ':mine-tests ':run-mine-tests)
      (uiop:quit 1))
  (error (condition)
    (format *error-output* "~&Mine test failure: ~A~%" condition)
    (uiop:quit 1)))
(format t "~&All mine tests passed.~%")
