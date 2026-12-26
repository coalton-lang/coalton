(defpackage #:mine-tests/completion-context
  (:use #:cl)
  (:local-nicknames (#:completion #:mine/app/completion)
                    (#:gap #:mine/buffer/gap))
  (:export #:run-completion-context-tests))

(in-package #:mine-tests/completion-context)

(defun candidates (&rest names)
  (mapcar (lambda (name) (completion:Candidate name "function" "")) names))

(defun check-path-completion (entry? text expected &rest candidates)
  "Check what TEXT completes to among names satisfying ENTRY?, and which ones fit if several do."
  (let* ((path (completion:split-path text))
         (directory (coalton-prelude:fst path))
         (names (remove-if-not entry? (completion:directory-names directory)))
         (result (mine/app/mine::%coalton-optional-value-or-nil
                  (completion:complete-name (coalton-prelude:snd path) names))))
    (assert (equal expected (if result (concatenate 'string directory (coalton-prelude:fst result)) text)))
    (assert (equal candidates (and result (coalton-prelude:snd result))))))

(defun test-path-completion ()
  (mine-tests::with-test-directory (directory)
    (let ((*default-pathname-defaults* directory))
      (ensure-directories-exist "sample/src-two/")
      (ensure-directories-exist "sample/src-one/")
      (ensure-directories-exist "sample/.hidden/")
      (dolist (name '("sample/stuff.txt" "sample/src.ASD"))
        (with-open-file (stream name :direction :output :if-exists :error)))
      (check-path-completion #'completion:directory-entry? "sample/s" "sample/src-"
                             "src-one/" "src-two/")
      (check-path-completion #'completion:project-entry? "sample/s" "sample/src"
                             "src-one/" "src-two/" "src.ASD")
      (check-path-completion (constantly coalton:True) "sample/s" "sample/s"
                             "src-one/" "src-two/" "src.ASD" "stuff.txt")
      (check-path-completion #'completion:directory-entry? "sample/st" "sample/st")
      ;; Windows separates names with backslashes too, and ignores their case.
      #+win32
      (progn
        (check-path-completion (constantly coalton:True) "SAMPLE\\ST" "SAMPLE/stuff.txt")
        (check-path-completion #'completion:project-entry? "sample\\SR" "sample/src"
                               "src-one/" "src-two/" "src.ASD"))
      #-win32
      (dolist (path '("sample/S" "sample\\s"))
        (check-path-completion (constantly coalton:True) path path))
      (check-path-completion #'completion:directory-entry? "sam" "sample/")
      (check-path-completion #'completion:project-entry? "sample/src." "sample/src.ASD")
      ;; Offer a name that starts with a dot only once the dot is typed.
      (check-path-completion #'completion:directory-entry? "sample/" "sample/src-"
                             "src-one/" "src-two/")
      (check-path-completion #'completion:directory-entry? "sample/." "sample/.hidden/")
      ;; Going up removes a name, or adds ../ where there's none to remove. A root has no parent.
      (loop :for (directory expected)
              :in `(("a/b/" "a/") ("a/" "./") ("" "../") ("../" "../../") ("./" "../") ("a/.//" "./")
                    ("~/" ,(namestring (uiop:pathname-parent-directory-pathname (user-homedir-pathname))))
                    ("/" nil) ("//server/share/a/" "//server/share/")
                    #+win32 ("X:/" nil) #+win32 ("//server/share/" nil))
            :do (assert (equal expected (mine/app/mine::%coalton-optional-value-or-nil
                                         (completion:parent-directory directory)))))
      ;; Reach the fixture through ~/ without creating anything in the user's home.
      (let ((home (user-homedir-pathname)))
        (when (equal (uiop:pathname-root home) (uiop:pathname-root directory))
          (let ((prefix (format nil "~~/~{../~*~}~A"
                                (rest (pathname-directory home))
                                (uiop:unix-namestring (uiop:relativize-pathname-directory directory)))))
            (check-path-completion #'completion:directory-entry?
                                   (concatenate 'string prefix "sam")
                                   (concatenate 'string prefix "sample/"))))))))

(defun run-completion-context-tests ()
  (test-path-completion)
  (dolist (entry mine-tests/source-context:*completion-cases*)
    (destructuring-bind (text pos expected) entry
      (assert (equal expected (completion:extract-symbol-prefix-input text pos)))
      (assert (equal expected (completion:extract-symbol-prefix (gap:gap-from-string text) pos)))))
  (assert (equal "" (completion:common-prefix nil)))
  (assert (equal "Map" (completion:common-prefix (candidates "Map"))))
  (assert (equal "map" (completion:common-prefix (candidates "map" "mapcar" "mapcan"))))
  (assert (equal "|Foo" (completion:common-prefix (candidates "|FooA|" "|FooB|"))))
  (assert (equal "" (completion:common-prefix (candidates "car" "map"))))
  (assert (equal "" (completion:common-prefix (candidates "map" ""))))
  (let ((cs (completion:completion-new)))
    (completion:completion-open! cs (candidates "|FooA|" "|FooB|" "|fooC|") 0 0)
    (completion:completion-filter! cs "|Fo")
    (completion:completion-cycle-up! cs)
    (assert (equal "|FooB|" (coalton-impl/runtime/optional:unwrap-cl-some
                            (completion:completion-selected-name cs))))
    (completion:completion-filter! cs "|fo")
    (assert (not (completion:completion-active? cs))))
  t)
