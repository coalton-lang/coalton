;;; Optional provisioning step for builds that use a Quicklisp distribution.
(in-package #:cl-user)

(defun fetch-dependencies (&rest systems)
  "Fetch missing sources from Quicklisp while ASDF plans to load SYSTEMS."
  (flet ((fetch (name)
           (let ((system (ql-dist:find-system name)))
             (when system
               (ql-dist:ensure-installed system)
               (ql-dist:system-definition-searcher name)))))
    ;; Prefer the checkout and all already-configured ASDF sources.
    (let ((asdf:*system-definition-search-functions*
            (append asdf:*system-definition-search-functions* (list #'fetch))))
      (dolist (system systems)
        (asdf:make-plan nil 'asdf:load-op system)))))
