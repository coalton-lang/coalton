(in-package #:mine-tests)

(defun %mine-project-test-root ()
  (merge-pathnames
    (format nil "mine-project-test-~A/"
            (string-downcase (symbol-name (gensym))))
    (uiop:temporary-directory)))

(defun %read-utf8-file (pathname)
  (with-open-file (stream pathname
                          :direction ':input
                          :external-format ':utf-8)
    (let ((text (make-string (file-length stream))))
      (read-sequence text stream)
      text)))

(defun check-create-project-creates-new-project ()
  (with-test-directory (root)
    (dolist (coalton-p (list coalton:False coalton:True))
      (let* ((state (%test-state))
             (name (if coalton-p "fresh.project_2+" "fresh-project"))
             (project-dir (merge-pathnames (format nil "~A/" name) root))
             (main-path (merge-pathnames (if coalton-p "src/main.ct" "src/main.lisp") project-dir))
             (asd-path (merge-pathnames (format nil "~A.asd" name) project-dir)))
        (%call-with-app-connection
         (lambda (st connection output)
           (declare (ignore connection))
           (app::create-new-project! st name (namestring root) coalton-p)
           (%check (equal (list (list ':beam-system (%active-app-id st) name (namestring (truename asd-path))))
                          (%app-sent-messages output))
                   "New Project did not beam ~A to the REPL" name))
         state)
        (%check (and (probe-file asd-path) (probe-file main-path)
                     (%test-current-buffer state)
                     (equal (truename main-path)
                            (truename (app::%coalton-optional-value-or-nil
                                       (buf:buffer-path (%test-current-buffer state))))))
                "New Project did not create the system and open ~S" main-path)
        (%check (string= (format nil "~A::main" name)
                         (mine/app/build:guess-entry-point (namestring asd-path) name))
                "Build did not find the main function in ~S" main-path)))))

(defun check-create-project-refuses-existing-directory ()
  (let* ((root (%mine-project-test-root))
         (name "existing-project")
         (project-dir (merge-pathnames (format nil "~A/" name) root))
         (main-path (merge-pathnames "src/main.ct" project-dir))
         (asd-path (merge-pathnames (format nil "~A.asd" name) project-dir))
         (main-sentinel ";; keep this main file intact")
         (asd-sentinel ";; keep this asd file intact"))
    (unwind-protect
         (progn
           (ensure-directories-exist main-path)
           (%write-utf8-file main-path main-sentinel)
           (%write-utf8-file asd-path asd-sentinel)
           (let ((result (mine/app/mine::create-project-files!
                          name
                          (namestring root)
                          coalton:True)))
             (%check (coalton/result:err? result)
                     "Expected existing project directory to be rejected, got ~S"
                     result))
           (%check (string= main-sentinel (%read-utf8-file main-path))
                   "Expected existing main file to remain unchanged")
           (%check (string= asd-sentinel (%read-utf8-file asd-path))
                   "Expected existing ASD file to remain unchanged"))
      (ignore-errors (uiop:delete-directory-tree root :validate t)))))

(defun check-create-project-rejects-invalid-names ()
  (with-test-directory (directory)
    (let ((root (merge-pathnames "projects/" directory)))
      (dolist (name '("" "path-like-project/" "path\\like-project" "my project" "a:b" "b)" "123" ".."))
        (%check (and (coalton/result:err? (app::create-project-files! name (namestring root) coalton:True))
                     (not (probe-file root)))
                "Invalid project name ~S should be rejected before creating files" name)))))

(defun check-create-project-reports-write-errors ()
  (with-test-directory (directory)
    (let ((state (%test-state))
          (file (merge-pathnames "not-a-directory" directory)))
      (%write-utf8-file file "keep")
      (app::create-new-project! state "new-project" (namestring file) coalton:False)
      (%check (and (app::%coalton-optional-value-or-nil
                    (coalton/cell:read (get-pending-error-cell state)))
                   (null (%test-current-buffer state))
                   (string= "keep" (%read-utf8-file file)))
              "A failed project write should report the error without opening a project"))))

(defun check-buffer-manager-any-dirty-sees-non-current-buffer ()
  (let* ((root (%mine-project-test-root))
         (path-a (merge-pathnames "a.lisp" root))
         (path-b (merge-pathnames "b.lisp" root)))
    (unwind-protect
         (progn
           (ensure-directories-exist path-a)
           (%write-utf8-file path-a "(defun a () nil)")
           (%write-utf8-file path-b "(defun b () nil)")
           (let* ((bm (mine/buffer/manager:bufmgr-new))
                  (result-a (mine/buffer/manager:bufmgr-open-file!
                             bm
                             (namestring path-a)))
                  (result-b (mine/buffer/manager:bufmgr-open-file!
                             bm
                             (namestring path-b))))
             (%check (coalton/result:ok? result-a)
                     "Expected first buffer to open, got ~S"
                     result-a)
             (%check (coalton/result:ok? result-b)
                     "Expected second buffer to open, got ~S"
                     result-b)
             (let* ((fallback (mine/buffer/buffer:buffer-new
                               (mine/buffer/buffer:BufferId 999999)
                               "fallback"))
                    (buf-a (coalton/result:ok-or-def fallback result-a))
                    (buf-b (coalton/result:ok-or-def fallback result-b)))
               (%check (not (mine/buffer/manager:bufmgr-any-dirty? bm))
                       "Expected clean buffers to report no dirty state")
               (mine/buffer/manager:bufmgr-switch! bm (mine/buffer/buffer:buffer-id buf-b))
               (mine/buffer/buffer:buffer-mark-dirty! buf-a)
               (%check (mine/buffer/manager:bufmgr-any-dirty? bm)
                       "Expected a dirty non-current buffer to be detected"))))
      (ignore-errors (uiop:delete-directory-tree root :validate t)))))

(defun check-project-tree-shows-hidden-rows-after-growing ()
  (let* ((tp (mine/pane/tree:tree-pane-new))
         (files (loop :for i :below 10
                      :collect (mine/pane/tree:TreeFile (format nil "file~D.lisp" i)
                                                        (format nil "/project/file~D.lisp" i))))
         (scr (mine/term/screen:screen-new 30 30)))
    (mine/pane/tree:tree-pane-set-root! tp (mine/pane/tree:TreeDir "project" files coalton:True))
    (dotimes (i 10) (mine/pane/tree:tree-pane-move-down! tp))
    (flet ((render (height)
             (mine/pane/tree:tree-pane-render tp scr (wt:Rect 0 0 30 height) coalton:True
                                              (lambda (path) (declare (ignore path)) coalton:False)
                                              (lambda (path) (declare (ignore path)) 0)
                                              coalton:None)
             (loop :for y :below height
                   :collect (string-trim " " (coerce (loop :for x :below 29
                                                           :collect (uiop:symbol-call
                                                                     ':mine-tests/editor-layout
                                                                     ':screen-cell-character scr x y))
                                                     'string)))))
      (%check (not (find "file0.lisp" (render 8) :test #'string=))
              "The short tree unexpectedly showed its first file")
      (let ((rows (render 18)))
        (%check (and (find "file0.lisp" rows :test #'string=)
                     (find "file9.lisp" rows :test #'string=))
                "Growing the tree did not show every row again: ~S" rows)))))

(defun check-project-tree-uses-the-opened-asd-file ()
  (let ((name "mine-project-tree-identity-test")
        (roots (list (%mine-project-test-root) (%mine-project-test-root))))
    (unwind-protect
         (progn
           ;; The reader image registers its own systems as immutable.
           (asdf:register-immutable-system name)
           (dolist (root roots)
             (let ((asd (merge-pathnames (format nil "~A.asd" name) root)))
               (ensure-directories-exist root)
               (%write-utf8-file asd (format nil "(asdf:defsystem ~S :components ((:file \"main\")))"
                                             name))
               (%write-utf8-file (merge-pathnames "main.lisp" root) "")
               (let* ((tree (app::%coalton-optional-value-or-nil
                             (mine/project/asdf-parser:parse-asd-to-tree (namestring asd))))
                      (path (and tree (app::%coalton-optional-value-or-nil
                                       (app::%first-file-path tree)))))
                 (%check (and path (uiop:subpathp (pathname path) (truename root)))
                         "The project tree for ~A listed ~S instead of its own file" asd path)))))
      (remhash name asdf::*registered-systems*)
      (remhash name asdf::*preloaded-systems*)
      (when asdf::*immutable-systems*
        (remhash name asdf::*immutable-systems*))
      (dolist (root roots)
        (uiop:delete-directory-tree root :validate t :if-does-not-exist ':ignore)))))

(defun check-project-tree-lists-the-asd-file-first ()
  (let* ((root (%mine-project-test-root))
         (asd (merge-pathnames "mine-asd-entry-test.asd" root)))
    (flet ((check-tree (asd-text expected-suffixes)
             (%write-utf8-file asd asd-text)
             (let ((tree (app::%coalton-optional-value-or-nil
                          (mine/project/asdf-parser:parse-asd-to-tree (namestring asd))))
                   (tp (mine/pane/tree:tree-pane-new))
                   (scr (mine/term/screen:screen-new 40 16)))
               (%check tree "The project tree did not parse:~%~A" asd-text)
               (mine/pane/tree:tree-pane-set-root! tp tree)
               (mine/pane/tree:tree-pane-render tp scr (wt:Rect 0 0 40 16) coalton:True
                                                (lambda (path) (declare (ignore path)) coalton:False)
                                                (lambda (path) (declare (ignore path)) 0)
                                                coalton:None)
               (let* ((rows (loop :for y :below 16
                                  :collect (string-trim
                                            " "
                                            (coerce (loop :for x :below 39
                                                          :collect (uiop:symbol-call
                                                                    ':mine-tests/editor-layout
                                                                    ':screen-cell-character scr x y))
                                                    'string))))
                      (asd-row (position "mine-asd-entry-test.asd" rows :test #'string=))
                      (shown (and asd-row (subseq rows (1- asd-row)))))
                 (%check (and shown
                              (<= (length expected-suffixes) (length shown))
                              (every #'uiop:string-suffix-p shown expected-suffixes))
                         "The project tree did not list the .asd file first: ~S" rows)
                 (%check (equal (namestring (truename asd))
                                (app::%coalton-optional-value-or-nil
                                 (mine/pane/tree:tree-pane-click-at! tp asd-row 4 16)))
                         "Clicking the .asd file in the project tree did not select the file")
                 (let ((first-file (app::%coalton-optional-value-or-nil
                                    (app::%first-file-path tree))))
                   (%check (and first-file (string= "main.lisp" (file-namestring first-file)))
                           "Opening the project would open ~S rather than its first source file"
                           first-file))))))
      (unwind-protect
           (progn
             (ensure-directories-exist root)
             (%write-utf8-file (merge-pathnames "main.lisp" root) "")
             (%write-utf8-file (merge-pathnames "tests.lisp" root) "")
             (check-tree "(asdf:defsystem \"mine-asd-entry-test\" :components ((:file \"main\")))"
                         '("mine-asd-entry-test" "mine-asd-entry-test.asd" "main.lisp"))
             ;; With several systems, the root is the project rather than the file.
             (check-tree "(asdf:defsystem \"mine-asd-entry-test\" :components ((:file \"main\")))
(asdf:defsystem \"mine-asd-entry-test/tests\" :components ((:file \"tests\")))"
                         '("mine-asd-entry-test" "mine-asd-entry-test.asd"
                           "mine-asd-entry-test" "main.lisp"
                           "mine-asd-entry-test/tests" "tests.lisp")))
        (remhash "mine-asd-entry-test" asdf::*registered-systems*)
        (remhash "mine-asd-entry-test/tests" asdf::*registered-systems*)
        (uiop:delete-directory-tree root :validate t :if-does-not-exist ':ignore)))))

(defun check-project-tree-reads-asd-files-as-asdf-does ()
  ;; Each .asd file uses read-time evaluation as published libraries do.
  (let ((root (%mine-project-test-root))
        (cases
          '(("version check, as in bordeaux-threads"
             "#.(unless (or #+asdf3.1 (version<= \"3.1\" (asdf-version)))
    (error \"Requires ASDF >= 3.1\"))
(defsystem \"mine-asd-reader-test\" :components ((:file \"main\")))")
            ("description read beside the file"
             "(defsystem \"mine-asd-reader-test\"
  :long-description #.(read-file-string (subpathname *load-pathname* \"long-description.txt\"))
  :components ((:file \"main\")))")
            ("function of the file's own package"
             "(defpackage #:mine-asd-reader-test-asd (:use #:cl #:asdf))
(in-package #:mine-asd-reader-test-asd)
(defun test-description () \"A project for a test\")
(defsystem \"mine-asd-reader-test\"
  :description #.(test-description)
  :components ((:file \"main\")))"))))
    (unwind-protect
         (progn
           (ensure-directories-exist root)
           (%write-utf8-file (merge-pathnames "main.lisp" root) "")
           (%write-utf8-file (merge-pathnames "long-description.txt" root) "A project for a test")
           (loop :for (description text) :in cases
                 :for asd := (merge-pathnames "mine-asd-reader-test.asd" root)
                 :do (%write-utf8-file asd text)
                     (let* ((tree (app::%coalton-optional-value-or-nil
                                   (mine/project/asdf-parser:parse-asd-to-tree (namestring asd))))
                            (path (and tree (app::%coalton-optional-value-or-nil
                                             (app::%first-file-path tree)))))
                       (%check (and path (string= "main.lisp" (file-namestring path)))
                               "The project tree of an .asd file with a ~A listed ~S"
                               description path))
                     (%check (equal '("mine-asd-reader-test")
                                    (mine/runtime/project::%find-all-system-names asd))
                             "The systems of an .asd file with a ~A were not read"
                             description)))
      (remhash "mine-asd-reader-test" asdf::*registered-systems*)
      (when (find-package '#:mine-asd-reader-test-asd)
        (delete-package '#:mine-asd-reader-test-asd))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist ':ignore))))

(defvar *asd-helper-loads* 0)

(defun check-project-tree-loads-defsystem-dependencies-once ()
  (let* ((root (%mine-project-test-root))
         (helper-dir (merge-pathnames "helper/" root))
         (project-dir (merge-pathnames "project/" root))
         (asd (merge-pathnames "mine-asd-helper-project-test.asd" project-dir))
         (*asd-helper-loads* 0))
    (unwind-protect
         (let ((asdf:*central-registry* (cons helper-dir asdf:*central-registry*)))
           (ensure-directories-exist helper-dir)
           (ensure-directories-exist project-dir)
           (%write-utf8-file
            (merge-pathnames "mine-asd-helper-test.asd" helper-dir)
            "(defpackage #:mine-asd-helper-test (:use #:cl) (:export #:noted-file))
(in-package #:mine-asd-helper-test)
(incf mine-tests::*asd-helper-loads*)
(defclass noted-file (asdf:cl-source-file) ())
(asdf:defsystem \"mine-asd-helper-test\")
")
           ;; The secondary system can be read only once the helper is loaded.
           (%write-utf8-file
            asd
            "(asdf:defsystem \"mine-asd-helper-project-test\"
  :defsystem-depends-on (\"mine-asd-helper-test\")
  :components ((:file \"main\")))

(asdf:defsystem \"mine-asd-helper-project-test/notes\"
  :components ((mine-asd-helper-test:noted-file \"notes\")))
")
           (%write-utf8-file (merge-pathnames "main.lisp" project-dir) "")
           (%write-utf8-file (merge-pathnames "notes.lisp" project-dir) "")
           (dotimes (i 2)
             (let* ((tree (app::%coalton-optional-value-or-nil
                           (mine/project/asdf-parser:parse-asd-to-tree (namestring asd))))
                    (path (and tree (app::%coalton-optional-value-or-nil
                                     (app::%first-file-path tree)))))
               (%check (and path (string= "main.lisp" (file-namestring path)))
                       "Parse ~D of a project tree with a :defsystem-depends-on system listed ~S"
                       (1+ i) path)))
           (%check (= 1 *asd-helper-loads*)
                   "The :defsystem-depends-on system was loaded ~D times for two parses"
                   *asd-helper-loads*)
           (%check (null (asdf:registered-system "mine-asd-helper-project-test"))
                   "Parsing the project tree left the project's system registered"))
      (asdf:clear-system "mine-asd-helper-test")
      (remhash "mine-asd-helper-project-test" asdf::*registered-systems*)
      (remhash "mine-asd-helper-project-test/notes" asdf::*registered-systems*)
      (when (find-package '#:mine-asd-helper-test)
        (delete-package '#:mine-asd-helper-test))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist ':ignore))))
