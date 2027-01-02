(in-package #:mine-tests)

(defun %check-repl-input (rp expected-text expected-cursor)
  (%check (string= expected-text (repl:repl-pane-get-input rp))
          "Expected REPL input ~S, got ~S"
          expected-text
          (repl:repl-pane-get-input rp))
  (%check (= expected-cursor (repl:repl-pane-input-cursor rp))
          "Expected REPL cursor ~D, got ~D"
          expected-cursor
          (repl:repl-pane-input-cursor rp)))

(defun %ensure-wrap-test-package (name &key use)
  (or (find-package name)
      (make-package name :use use)))

(defun %check-coalton-wrap (input package auto-coalton-p expected expected-prefix-length)
  (multiple-value-bind (wrapped prefix-length)
      (server::%wrap-coalton-input input package auto-coalton-p)
    (%check (string= expected wrapped)
            "Expected wrapper output ~S, got ~S"
            expected
            wrapped)
    (%check (= expected-prefix-length prefix-length)
            "Expected wrapper prefix length ~D, got ~D"
            expected-prefix-length
            prefix-length)))

(defun %eval-string-in-package (package string)
  (let ((*package* package)
        (*read-eval* nil))
    (eval (read-from-string string))))

(defun %string-prefix-p (prefix string)
  (and (>= (length string) (length prefix))
       (string= prefix string :end2 (length prefix))))

(defun %coalton-stdlib-package-p (pkg)
  (let ((name (package-name pkg)))
    (or (member name '("COALTON" "COALTON-PRELUDE" "COALTON-USER")
                :test #'string=)
        (%string-prefix-p "COALTON/" name)
        (some (lambda (nickname)
                (%string-prefix-p "COALTON-LIBRARY/" nickname))
              (package-nicknames pkg)))))

(defun check-runtime-coalton-stdlib-packages-classification ()
  (asdf:load-system "coalton/library")
  (let ((misses
          (loop :for pkg :in (list-all-packages)
                :when (and (%coalton-stdlib-package-p pkg)
                           (not (server::%coalton-package-p pkg)))
                  :collect (package-name pkg))))
    (%check (null misses)
            "Expected every loaded Coalton stdlib package to classify as Coalton; missed ~S"
            (sort misses #'string<))))

(defun check-runtime-coalton-auto-wrap-classification ()
  (let* ((coalton-pkg (%ensure-wrap-test-package "MINE-TEST-WRAP-COALTON"
                                                 :use '("COALTON" "COALTON-PRELUDE")))
         (lisp-pkg (%ensure-wrap-test-package "MINE-TEST-WRAP-LISP"
                                              :use '("CL")))
         (quick-pkg (%ensure-wrap-test-package "MINE-TEST-QUICKLISP"
                                               :use '("CL"))))
    (declare (ignore lisp-pkg))
    (export (intern "QUICKLOAD" quick-pkg) quick-pkg)
    (%eval-string-in-package
     coalton-pkg
     "(coalton:define-expression-macro mine-expression-macro (x) x)")
    (%eval-string-in-package
     coalton-pkg
     "(coalton:define-toplevel-macro mine-toplevel-macro (name value)
        `(coalton:define ,name ,value))")
    (%eval-string-in-package
     coalton-pkg
     "(cl:defmacro mine-lisp-wrapper-macro (name value)
        `(coalton:coalton-toplevel (coalton:define ,name ,value)))")
    (multiple-value-bind (auto-context-p _pkg)
        (server::%auto-coalton-context-p "MINE-TEST-WRAP-COALTON" nil)
      (declare (ignore _pkg))
      (%check (not auto-context-p)
              "Expected Lisp mode to disable Coalton runtime detection"))
    (%check-coalton-wrap "(mine-expression-macro 1)"
                         "MINE-TEST-WRAP-COALTON"
                         t
                         "(coalton:coalton (mine-expression-macro 1))"
                         17)
    (%check-coalton-wrap "(mine-toplevel-macro answer 42)"
                         "MINE-TEST-WRAP-COALTON"
                         t
                         "(coalton:coalton-toplevel (mine-toplevel-macro answer 42))"
                         26)
    (%check-coalton-wrap "(mine-lisp-wrapper-macro answer 42)"
                         "MINE-TEST-WRAP-COALTON"
                         t
                         "(mine-lisp-wrapper-macro answer 42)"
                         0)
    (%check-coalton-wrap "(mine-test-quicklisp:quickload \"alexandria\")"
                         "MINE-TEST-WRAP-COALTON"
                         t
                         "(mine-test-quicklisp:quickload \"alexandria\")"
                         0)
    (%check-coalton-wrap "(cl:format t \"x\")"
                         "MINE-TEST-WRAP-COALTON"
                         t
                         "(cl:format t \"x\")"
                         0)
    (%check-coalton-wrap "(in-package #:cl-user)"
                         "MINE-TEST-WRAP-COALTON"
                         t
                         "(in-package #:cl-user)"
                         0)
    (%check-coalton-wrap "(coalton/math/integral:isqrt 16)"
                         "MINE-TEST-WRAP-COALTON"
                         t
                         "(coalton:coalton (coalton/math/integral:isqrt 16))"
                         17)
    (%check-coalton-wrap "(define answer 42)"
                         "MINE-TEST-WRAP-COALTON"
                         t
                         "(coalton:coalton-toplevel (define answer 42))"
                         26)
    (%check-coalton-wrap "(declare answer Integer)"
                         "MINE-TEST-WRAP-COALTON"
                         t
                         "(coalton:coalton-toplevel (declare answer Integer))"
                         26)
    (%check-coalton-wrap "(monomorphize)"
                         "MINE-TEST-WRAP-COALTON"
                         t
                         "(coalton:coalton-toplevel (monomorphize))"
                         26)
    (%check-coalton-wrap "(coalton++:unsafe (+ 1 2))"
                         "MINE-TEST-WRAP-COALTON"
                         t
                         "(coalton:coalton (coalton++:unsafe (+ 1 2)))"
                         17)
    (%check-coalton-wrap "(coalton (+ 1 2))"
                         "MINE-TEST-WRAP-COALTON"
                         t
                         "(coalton (+ 1 2))"
                         0)
    (%check-coalton-wrap "(coalton:coalton (+ 1 2))"
                         "COALTON-PRELUDE"
                         t
                         "(coalton:coalton (+ 1 2))"
                         0)
    (dolist (form '("(coalton-codegen (define answer 42))"
                    "(coalton-codegen-types (define answer 42))"
                    "(coalton-codegen-ast (define answer 42))"
                    "(pprint-coalton-codegen (define (f x) (* x x)))"
                    "(pprint-coalton-codegen-types (define (f x) (* x x)))"
                    "(pprint-coalton-codegen-ast (define (f x) (* x x)))"))
      (%check-coalton-wrap form
                           "MINE-TEST-WRAP-COALTON"
                           t
                           form
                           0)
      (%check-coalton-wrap form
                           "MINE-TEST-WRAP-COALTON"
                           nil
                           form
                           0))
    (%check-coalton-wrap "(+ 1 2)"
                         "COALTON-PRELUDE"
                         t
                         "(coalton:coalton (+ 1 2))"
                         17)
    (%check-coalton-wrap "(+ 1 2)"
                         "COALTON/MATH"
                         t
                         "(coalton:coalton (+ 1 2))"
                         17)
    (%check-coalton-wrap "(+ 1 2)"
                         "MINE-TEST-WRAP-COALTON"
                         nil
                         "(+ 1 2)"
                         0)
    (%check-coalton-wrap "(+ 1 2)"
                         "MINE-TEST-WRAP-LISP"
                         t
                         "(+ 1 2)"
                         0)))

(defun check-reexec-program-keeps-bare-command-with-cwd-collision ()
  (let* ((root (merge-pathnames (format nil "mine-reexec-test-~A/" (gensym))
                                (uiop:temporary-directory)))
         (mine-dir (merge-pathnames "mine/" root)))
    (unwind-protect
         (progn
           (ensure-directories-exist mine-dir)
           (let ((*default-pathname-defaults* root))
             (%check (string= "mine" (proc::%resolve-reexec-program "mine"))
                     "Expected bare command name to remain PATH-searchable")))
      (ignore-errors (uiop:delete-directory-tree root :validate t)))))

(defun check-reexec-program-canonicalizes-paths ()
  (let* ((root (merge-pathnames (format nil "mine-reexec-test-~A/" (gensym))
                                (uiop:temporary-directory)))
         (bin-dir (merge-pathnames "bin/" root))
         (launcher (merge-pathnames "mine" bin-dir)))
    (unwind-protect
         (progn
           (ensure-directories-exist launcher)
           (with-open-file (stream launcher
                                   :direction ':output
                                   :if-exists ':supersede
                                   :if-does-not-exist ':create)
             (write-string "" stream))
           (let ((*default-pathname-defaults* root)
                 (expected (namestring (truename launcher))))
             (%check (string= expected (proc::%resolve-reexec-program "bin/mine"))
                     "Expected path argv0 to canonicalize to ~S"
                     expected)))
      (ignore-errors (uiop:delete-directory-tree root :validate t)))))

(defun check-repl-structural-editing-pairs-delimiters ()
  (let ((rp (repl:repl-pane-new)))
    (%check (eq wt:Consumed
                (repl:repl-pane-handle-structural-key!
                 rp (input:KeyChar #\() input:ModShift))
            "Expected structural open paren to be consumed")
    (%check-repl-input rp "()" 1)
    (%check (eq wt:Consumed
                (repl:repl-pane-handle-structural-key!
                 rp input:KeyBackspace input:ModNone))
            "Expected structural backspace to be consumed")
    (%check-repl-input rp "" 0)
    (%check (eq wt:Consumed
                (repl:repl-pane-handle-structural-key!
                 rp (input:KeyChar #\") input:ModShift))
            "Expected structural double quote to be consumed")
    (%check-repl-input rp "\"\"" 1)))

(defun check-repl-structural-close-paren-in-string-inserts ()
  (let ((rp (repl:repl-pane-new)))
    (repl:repl-pane-paste-to-input! rp "(print \"abc\")")
    (repl:repl-pane-handle-key! rp input:KeyLeft input:ModNone)
    (repl:repl-pane-handle-key! rp input:KeyLeft input:ModNone)
    (%check-repl-input rp "(print \"abc\")" 11)
    (%check (eq wt:Consumed
                (repl:repl-pane-handle-structural-key!
                 rp (input:KeyChar #\)) input:ModShift))
            "Expected structural close paren in a string to be consumed")
    (%check-repl-input rp "(print \"abc)\")" 12)))

(defun check-repl-structural-close-paren-collapses-empty-form ()
  (let ((rp (repl:repl-pane-new)))
    (repl:repl-pane-paste-to-input! rp (format nil "(~%~%)"))
    (dotimes (i 3)
      (declare (ignorable i))
      (repl:repl-pane-handle-key! rp input:KeyLeft input:ModNone))
    (%check-repl-input rp (format nil "(~%~%)") 1)
    (%check (eq wt:Consumed
                (repl:repl-pane-handle-structural-key!
                 rp (input:KeyChar #\)) input:ModShift))
            "Expected structural close paren in whitespace-only form to be consumed")
    (%check-repl-input rp "()" 2))
  (let ((rp (repl:repl-pane-new)))
    (repl:repl-pane-paste-to-input! rp (format nil "(~%~%a)"))
    (dotimes (i 4)
      (declare (ignorable i))
      (repl:repl-pane-handle-key! rp input:KeyLeft input:ModNone))
    (%check-repl-input rp (format nil "(~%~%a)") 1)
    (%check (eq wt:Consumed
                (repl:repl-pane-handle-structural-key!
                 rp (input:KeyChar #\)) input:ModShift))
            "Expected structural close paren before non-whitespace body to be consumed")
    (%check-repl-input rp (format nil "(~%~%a)") 5)))

(defun check-repl-structural-delimiters-in-string-insert-literals ()
  (flet ((check-one (key modifier expected-text)
           (let ((rp (repl:repl-pane-new)))
             (repl:repl-pane-paste-to-input! rp "(print \"abc\")")
             (repl:repl-pane-handle-key! rp input:KeyLeft input:ModNone)
             (repl:repl-pane-handle-key! rp input:KeyLeft input:ModNone)
             (%check-repl-input rp "(print \"abc\")" 11)
             (%check (eq wt:Consumed
                         (repl:repl-pane-handle-structural-key!
                          rp key modifier))
                     "Expected structural delimiter in a string to be consumed")
             (%check-repl-input rp expected-text 12))))
    (check-one (input:KeyChar #\() input:ModShift "(print \"abc(\")")
    (check-one (input:KeyChar #\[) input:ModNone "(print \"abc[\")")
    (check-one (input:KeyChar #\]) input:ModNone "(print \"abc]\")")))

(defun check-repl-structural-delimiters-in-line-comment-insert-literals ()
  (flet ((check-one (key modifier expected-text)
           (let ((rp (repl:repl-pane-new)))
             (repl:repl-pane-paste-to-input! rp "(foo) ; comment")
             (%check-repl-input rp "(foo) ; comment" 15)
             (%check (eq wt:Consumed
                         (repl:repl-pane-handle-structural-key!
                          rp key modifier))
                     "Expected structural delimiter in a line comment to be consumed")
             (%check-repl-input rp expected-text (length expected-text)))))
    (check-one (input:KeyChar #\() input:ModShift "(foo) ; comment(")
    (check-one (input:KeyChar #\)) input:ModShift "(foo) ; comment)")
    (check-one (input:KeyChar #\[) input:ModNone "(foo) ; comment[")
    (check-one (input:KeyChar #\]) input:ModNone "(foo) ; comment]")
    (check-one (input:KeyChar #\") input:ModShift "(foo) ; comment\"")))

(defun check-repl-structural-doublequote-in-string ()
  (let ((rp (repl:repl-pane-new)))
    (repl:repl-pane-paste-to-input! rp "(print \"abc\")")
    (repl:repl-pane-handle-key! rp input:KeyLeft input:ModNone)
    (repl:repl-pane-handle-key! rp input:KeyLeft input:ModNone)
    (%check-repl-input rp "(print \"abc\")" 11)
    (%check (eq wt:Consumed
                (repl:repl-pane-handle-structural-key!
                 rp (input:KeyChar #\") input:ModShift))
            "Expected structural double quote at string end to be consumed")
    (%check-repl-input rp "(print \"abc\")" 12))
  (let ((rp (repl:repl-pane-new)))
    (repl:repl-pane-paste-to-input! rp "(print \"abc\")")
    (repl:repl-pane-handle-key! rp input:KeyLeft input:ModNone)
    (repl:repl-pane-handle-key! rp input:KeyLeft input:ModNone)
    (repl:repl-pane-handle-key! rp input:KeyLeft input:ModNone)
    (%check-repl-input rp "(print \"abc\")" 10)
    (%check (eq wt:Consumed
                (repl:repl-pane-handle-structural-key!
                 rp (input:KeyChar #\") input:ModShift))
            "Expected structural double quote in string body to be consumed")
    (%check-repl-input rp "(print \"ab\\\"c\")" 12)))

(defun check-repl-structural-escaped-quote-deletes-as-unit ()
  (let ((rp (repl:repl-pane-new)))
    (repl:repl-pane-paste-to-input! rp "(print \"ab\\\"c\")")
    (repl:repl-pane-handle-key! rp input:KeyLeft input:ModNone)
    (repl:repl-pane-handle-key! rp input:KeyLeft input:ModNone)
    (repl:repl-pane-handle-key! rp input:KeyLeft input:ModNone)
    (%check-repl-input rp "(print \"ab\\\"c\")" 12)
    (%check (eq wt:Consumed
                (repl:repl-pane-handle-structural-key!
                 rp input:KeyBackspace input:ModNone))
            "Expected backspace after escaped quote to be consumed")
    (%check-repl-input rp "(print \"abc\")" 10))
  (let ((rp (repl:repl-pane-new)))
    (repl:repl-pane-paste-to-input! rp "(print \"ab\\\"c\")")
    (repl:repl-pane-handle-key! rp input:KeyLeft input:ModNone)
    (repl:repl-pane-handle-key! rp input:KeyLeft input:ModNone)
    (repl:repl-pane-handle-key! rp input:KeyLeft input:ModNone)
    (repl:repl-pane-handle-key! rp input:KeyLeft input:ModNone)
    (%check-repl-input rp "(print \"ab\\\"c\")" 11)
    (%check (eq wt:Consumed
                (repl:repl-pane-handle-structural-key!
                 rp input:KeyBackspace input:ModNone))
            "Expected backspace before escaped quote to be consumed")
    (%check-repl-input rp "(print \"abc\")" 10))
  (let ((rp (repl:repl-pane-new)))
    (repl:repl-pane-paste-to-input! rp "(print \"ab\\\"c\")")
    (repl:repl-pane-handle-key! rp input:KeyLeft input:ModNone)
    (repl:repl-pane-handle-key! rp input:KeyLeft input:ModNone)
    (repl:repl-pane-handle-key! rp input:KeyLeft input:ModNone)
    (repl:repl-pane-handle-key! rp input:KeyLeft input:ModNone)
    (repl:repl-pane-handle-key! rp input:KeyLeft input:ModNone)
    (%check-repl-input rp "(print \"ab\\\"c\")" 10)
    (%check (eq wt:Consumed
                (repl:repl-pane-handle-structural-key!
                 rp input:KeyDelete input:ModNone))
            "Expected delete at escaped quote to be consumed")
    (%check-repl-input rp "(print \"abc\")" 10))
  (let ((rp (repl:repl-pane-new)))
    (repl:repl-pane-paste-to-input! rp "(print \"ab\\\"c\")")
    (repl:repl-pane-handle-key! rp input:KeyLeft input:ModNone)
    (repl:repl-pane-handle-key! rp input:KeyLeft input:ModNone)
    (repl:repl-pane-handle-key! rp input:KeyLeft input:ModNone)
    (repl:repl-pane-handle-key! rp input:KeyLeft input:ModNone)
    (%check-repl-input rp "(print \"ab\\\"c\")" 11)
    (%check (eq wt:Consumed
                (repl:repl-pane-handle-structural-key!
                 rp input:KeyDelete input:ModNone))
            "Expected delete before escaped quote to be consumed")
    (%check-repl-input rp "(print \"abc\")" 10)))

(defun check-paredit-matching-ignores-delimiters-in-strings ()
  (let ((gb (gap:gap-from-string "(print \"abc)\")")))
    (%check (eq coalton:none (paredit:scan-matching-open-paren gb 11))
            "Expected close paren inside string to have no structural match")
    (%check (eql 0 (paredit:scan-matching-open-paren gb 13))
            "Expected code close paren to still have a structural match"))
  (let ((gb (gap:gap-from-string "[vector \"x]\"]")))
    (%check (eq coalton:none (paredit:scan-matching-open-bracket gb 10))
            "Expected close bracket inside string to have no structural match")
    (%check (eql 0 (paredit:scan-matching-open-bracket gb 12))
            "Expected code close bracket to still have a structural match"))
  (let ((gb (gap:gap-from-string "(foo) ; )")))
    (%check (eq coalton:none (paredit:scan-matching-open-paren gb 8))
            "Expected close paren inside line comment to have no structural match")
    (%check (eql 0 (paredit:scan-matching-open-paren gb 4))
            "Expected code close paren before line comment to still have a structural match"))
  (let ((gb (gap:gap-from-string "[foo] ; ]")))
    (%check (eq coalton:none (paredit:scan-matching-open-bracket gb 8))
            "Expected close bracket inside line comment to have no structural match")
    (%check (eql 0 (paredit:scan-matching-open-bracket gb 4))
            "Expected code close bracket before line comment to still have a structural match")))

(defun check-repl-structural-editing-alt-sexp-motion ()
  (let ((rp (repl:repl-pane-new)))
    (repl:repl-pane-paste-to-input! rp "(foo bar)")
    (%check-repl-input rp "(foo bar)" 9)
    (%check (eq wt:Consumed
                (repl:repl-pane-handle-structural-key!
                 rp (input:KeyChar #\b) input:ModAlt))
            "Expected Alt+b to be consumed")
    (%check-repl-input rp "(foo bar)" 0)
    (%check (eq wt:Consumed
                (repl:repl-pane-handle-structural-key!
                 rp (input:KeyChar #\f) input:ModAlt))
            "Expected Alt+f to be consumed")
    (%check-repl-input rp "(foo bar)" 9)))

(defun check-repl-hint-symbol-extraction ()
  (let* ((state (%test-state))
         (pane (get-repl-pane state))
         (cache (mine/app/state:get-requests state))
         (terminal (%test-terminal 80 24)))
    (app::%focus-repl! state)
    (%call-with-replaced-runtime-function
     'session:send-background
     (lambda (&rest args) (declare (ignore args)) t)
     (lambda ()
       (flet ((hint (text)
                (repl:repl-pane-clear-input! pane)
                (repl:repl-pane-paste-to-input! pane text)
                (app::render-app state terminal)
                (let ((context (app::%coalton-optional-value-or-nil (requests:request-hint-context cache))))
                  (when context (coalton-prelude:fst context)))))
         (%check (equal "+" (hint "(+ 1 ")) "Expected REPL hint extraction to find +")
         (%check (null (hint "plain-symbol")) "Expected no enclosing function outside a form")
         (%check (equal "map" (hint "(map")) "Expected a hint in an incomplete form")
         (requests:request-set-hint! cache (coalton:Some (mine/pane/status:SignatureHint
                                                         "map ::" (make-string 80 :initial-element #\x))))
         (app::render-app state terminal)
         (%check (coalton/optional:some? (app::%timed-redraw-delay-ms state))
                 "An overflowing REPL signature should wake the idle editor")
         (app::focus-editor! state)
         (app::render-app state terminal)
         (%check (coalton/optional:none? (app::%timed-redraw-delay-ms state))
                 "Switching to an empty editor left the REPL signature scrolling"))))))

(defun check-editor-completion-prefix-extraction ()
  (let* ((text "(alpha beta)")
         (gb (gap:gap-from-string text)))
    (%check (string= "beta"
                     (mine/app/completion:extract-symbol-prefix gb 11))
            "Expected editor completion prefix beta")
    (%check (string= ""
                     (mine/app/completion:extract-symbol-prefix gb 0))
            "Expected no editor completion prefix at buffer start")))
