(in-package #:mine-tests)

(defun %optional-ufix (value)
  (if value
      (coalton:Some value)
      coalton:None))

(defun %coalton-boolean (value)
  (if value coalton:True coalton:False))

(defun %indent-rule (head body-start lambda-index
                     &key if local-bindings defmethod bindings clauses loop tagbody)
  (indent:IndentRuleEntry
   head
   (indent:RuleKnown (%optional-ufix body-start)
                     (%optional-ufix lambda-index)
                     (%coalton-boolean if)
                     (%coalton-boolean local-bindings)
                     (%coalton-boolean defmethod)
                     (%optional-ufix bindings)
                     (%optional-ufix clauses)
                     (%coalton-boolean loop)
                     (%coalton-boolean tagbody))))

(defun %default-indent-rules ()
  (list (%indent-rule "cl:multiple-value-bind" 3 1)
        (%indent-rule "multiple-value-bind" 3 1)
        (%indent-rule "defun" 3 2)
        (%indent-rule "flet" 2 nil :local-bindings t)
        (%indent-rule "when" 2 nil)
        (%indent-rule "hunchentoot:define-easy-handler" 3 nil)))

(defun %indent-of-line (text line &optional (mode 1) (rules (%default-indent-rules)))
  (indent:compute-indent-with-rules (gap:gap-from-string text) mode line rules))

(defun %column-of (text needle &optional (start 0))
  (let ((pos (search needle text :start2 start)))
    (%check pos "Expected to find ~S in ~S" needle text)
    (let ((line-start (or (position #\Newline text :end pos :from-end t)
                          -1)))
      (- pos line-start 1))))

(defun %check-indent (text line expected &optional (description "indent"))
  (let ((actual (%indent-of-line text line)))
    (%check (= expected actual)
            "Expected ~A for line ~D to be ~D, got ~D in:~%~A"
            description line expected actual text)))

(defun check-indent-hunchentoot-style-handler-body ()
  (let ((text "(hunchentoot:define-easy-handler (say-yo :uri \"/yo\") (name)
(setf (hunchentoot:content-type*) \"text/plain\")
(format nil \"Yo, ~A\" name))"))
    (%check-indent text 1 2 "handler body indentation")
    (%check-indent text 2 2 "handler body continuation indentation")))

(defun check-indent-multiple-value-bind-special-form ()
  (let ((text "(multiple-value-bind (value presentp)
    (lookup key table)
  (when presentp
(format t \"~A\" value)))"))
    (%check-indent text 1 4 "multiple-value-bind value form indentation")
    (%check-indent text 2 2 "multiple-value-bind body indentation")
    (%check-indent text 3 4 "nested body indentation")))

(defun check-indent-lambda-list-keyword-alignment ()
  (let ((text "(defun collect-values (first second &rest rest
&key limit transform)
(declare (ignore first second rest limit transform)))"))
    (%check-indent text 1 (%column-of text "&rest")
                   "lambda-list keyword alignment")
    (%check-indent text 2 2 "defun body indentation")))

(defun check-indent-lambda-list-keyword-parameter-alignment ()
  (let ((text "(defun configure (stream &key width height
title foreground)
(list stream width height title foreground))"))
    (%check-indent text 1 (%column-of text "width")
                   "lambda-list keyword parameter alignment")
    (%check-indent text 2 2 "defun body indentation")))

(defun check-indent-keyword-call-alignment ()
  (let ((text "(make-instance 'pane :width 80
:height 24
:title \"Mine\")"))
    (%check-indent text 1 (%column-of text ":width")
                   "keyword argument alignment")
    (%check-indent text 2 (%column-of text ":width")
                   "later keyword argument alignment")))

(defun check-indent-flet-local-function-body ()
  (let ((text "(flet ((render-item (item &key width
height)
(draw item width height)))
  (render-item thing))"))
    (%check-indent text 1 (%column-of text "width")
                   "local function lambda-list keyword parameter alignment")
    (%check-indent text 2 9 "local function body indentation")
    (%check-indent text 3 2 "flet body indentation")))

(defun check-indent-cl-prefixed-multiple-value-bind ()
  (let ((text "(cl:multiple-value-bind (value presentp)
    (lookup key table)
  (when presentp
(format t \"~A\" value)))"))
    (%check-indent text 1 4 "cl-prefixed multiple-value-bind value form")
    (%check-indent text 2 2 "cl-prefixed multiple-value-bind body")
    (%check-indent text 3 4 "cl-prefixed multiple-value-bind nested body")))

(defun check-indent-non-cl-prefixed-multiple-value-bind-is-generic ()
  (let ((text "(weird-package:multiple-value-bind (value presentp)
(lookup key table)
body)"))
    (%check-indent text 1 (%column-of text "(value")
                   "non-cl-prefixed multiple-value-bind first continuation")
    (%check-indent text 2 (%column-of text "(value")
                   "non-cl-prefixed multiple-value-bind later continuation")))

(defun check-indent-plain-text-mode-never-indents ()
  (let ((text "(not-lisp
should-stay-flush-left)"))
    (%check (= 0 (%indent-of-line text 1 2))
            "Expected plain text mode to return zero indentation")))

(defun check-indent-runtime-rules-resolve-shadowed-cl-symbols ()
  (let* ((pkg-name (format nil "MINE-INDENT-TEST-~A" (string-upcase (symbol-name (gensym)))))
         (pkg (make-package pkg-name :use nil)))
    (unwind-protect
         (progn
           (intern "MULTIPLE-VALUE-BIND" pkg)
           (let ((rules (server::%indent-rule-specs-for-heads
                         '("multiple-value-bind" "cl:multiple-value-bind")
                         pkg-name)))
             (%check (equal (first rules)
                            '("multiple-value-bind" nil nil nil nil nil))
                     "Expected shadowed bare multiple-value-bind to be generic, got ~S"
                     (first rules))
             (%check (equal (second rules)
                            '("cl:multiple-value-bind" 3 1 nil nil nil))
                     "Expected cl:multiple-value-bind to resolve to CL rule, got ~S"
                     (second rules)))
           (let ((lowercase-package-rules
                   (server::%indent-rule-specs-for-heads
                    '("multiple-value-bind")
                    "cl-user")))
             (%check (equal (first lowercase-package-rules)
                            '("multiple-value-bind" 3 1 nil nil nil))
                     "Expected lowercase package names to resolve through the runtime image, got ~S"
                     (first lowercase-package-rules)))
           (let ((unknown-package-rules
                   (server::%indent-rule-specs-for-heads
                    '("multiple-value-bind")
                    "MINE-INDENT-TEST-NO-SUCH-PACKAGE")))
             (%check (equal (first unknown-package-rules)
                            '("multiple-value-bind" nil nil nil nil nil))
                     "Expected an unknown package to resolve no indentation rule, got ~S"
                     (first unknown-package-rules))))
      (delete-package pkg))))

(defun check-indent-runtime-rules-use-cl-user-for-lisp-default ()
  (let ((rules (server::%indent-rule-specs-for-heads
                '("defun" "define")
                "CL-USER")))
    (%check (equal (first rules)
                   '("defun" 3 2 nil nil nil))
            "Expected Lisp buffers without in-package to resolve defun in CL-USER, got ~S"
            (first rules))
    (%check (equal (second rules)
                   '("define" nil nil nil nil nil))
            "Expected CL-USER define to remain generic, got ~S"
            (second rules))))

(defun check-indent-let-binding-list ()
  (dolist (head '("let" "let*" "cl:let*"))
    (let ((state (%test-state))
          (buffer (buf:buffer-new-file (buf:BufferId 0) "bindings.lisp"))
          (text (format nil "(~A ((a 1)~%(b a)~%c)~%(list a b c))" head)))
      (gap:gap-insert-string! (buf:buffer-gap buffer) 0 text)
      (loop for line from 1
            for expected in (list (%column-of text "(a 1)") (%column-of text "(a 1)") 2)
            for actual = (app::%coalton-optional-value-or-nil
                          (app::%target-indent-for-line! state buffer line))
            do (%check (eql expected actual)
                       "Expected ~A line ~D to indent to ~D, got ~S"
                       head line expected actual)))))

(defun check-indent-common-lisp-branch-and-loop-forms ()
  (let* ((rules (list (%indent-rule "cond" 1 nil :clauses 1)
                      (%indent-rule "case" 2 nil :clauses 2)
                      (%indent-rule "do*" 3 nil :bindings 1 :tagbody t)
                      (%indent-rule "tagbody" 1 nil :tagbody t)))
         (text (format nil "(cond~%  (ready~%body)~%  (done~%body))")))
    (dolist (line '(1 3))
      (%check (= 2 (indent:compute-indent-with-rules (gap:gap-from-string text) 1 line rules))
              "COND clauses should align two columns inside the form"))
    (%check (= 4 (indent:compute-indent-with-rules (gap:gap-from-string text) 1 2 rules))
            "COND clause bodies should indent two columns past the clause")
    (let ((case-text (format nil "(case value~%  (:ready~%body)~%  (otherwise~%body))")))
      (%check (= 2 (indent:compute-indent-with-rules (gap:gap-from-string case-text) 1 1 rules))
              "CASE clauses should align two columns inside the form")
      (%check (= 4 (indent:compute-indent-with-rules (gap:gap-from-string case-text) 1 2 rules))
              "CASE clause bodies should indent two columns past the clause"))
    (let ((do-text (format nil "(do*~%    ((x 0)~%     (y x))~%    ((> x 3))~%  (step x))")))
      (%check (= 4 (indent:compute-indent-with-rules (gap:gap-from-string do-text) 1 1 rules))
              "DO* binding lists should be distinguished arguments")
      (%check (= (%column-of do-text "(x 0)")
                 (indent:compute-indent-with-rules (gap:gap-from-string do-text) 1 2 rules))
              "DO* variable bindings should align with the first binding")
      (%check (= 4 (indent:compute-indent-with-rules (gap:gap-from-string do-text) 1 3 rules))
              "DO* termination clauses should align with the binding list")
      (%check (= 2 (indent:compute-indent-with-rules (gap:gap-from-string do-text) 1 4 rules))
              "DO* body forms should use body indentation"))
    (let ((tagbody-text (format nil "(tagbody~%start~%(step)~%100~%(finish)")))
      (%check (= 1 (indent:compute-indent-with-rules
                    (gap:gap-from-string tagbody-text) 1 1 rules))
              "TAGBODY tags should indent one column inside the form")
      (%check (= 2 (indent:compute-indent-with-rules
                    (gap:gap-from-string tagbody-text) 1 2 rules))
              "TAGBODY executable forms should indent two columns inside the form")
      (%check (= 1 (indent:compute-indent-with-rules
                    (gap:gap-from-string tagbody-text) 1 3 rules))
              "Numeric TAGBODY labels should retain tag indentation")
      (%check (= 2 (indent:compute-indent-with-rules
                    (gap:gap-from-string tagbody-text) 1 4 rules))
              "TAGBODY executable forms following numeric labels should indent by two"))))

(defun check-indent-coalton-binding-and-labeled-loops ()
  (let* ((rules (list (%indent-rule "for" nil nil :bindings 1 :loop t)
                      (%indent-rule "rec" 3 nil :bindings 2)
                      (%indent-rule "dynamic-bind" 2 nil :bindings 1)
                      (%indent-rule "forall" 1 nil :bindings 1)))
         (for-text (format nil "(for~%((x xs))~%(consume x))"))
         (labeled-for-text (format nil "(for~%:outer~%((x xs))~%(consume x))")))
    (%check (= 4 (indent:compute-indent-with-rules (gap:gap-from-string for-text) 1 1 rules))
            "An unlabeled FOR binding list should be treated as a distinguished argument")
    (%check (= 2 (indent:compute-indent-with-rules (gap:gap-from-string for-text) 1 2 rules))
            "An unlabeled FOR body should start after its binding list")
    (%check (= 2 (indent:compute-indent-with-rules
                  (gap:gap-from-string labeled-for-text) 1 1 rules))
            "A FOR label should not be indented like the binding list")
    (%check (= 4 (indent:compute-indent-with-rules
                  (gap:gap-from-string labeled-for-text) 1 2 rules))
            "A labeled FOR binding list should remain distinguished")
    (%check (= 2 (indent:compute-indent-with-rules
                  (gap:gap-from-string labeled-for-text) 1 3 rules))
            "A labeled FOR body should begin after the label and bindings")
    (let ((rec-text (format nil "(rec name~%((value value))~%(use value))")))
      (%check (= 4 (indent:compute-indent-with-rules (gap:gap-from-string rec-text) 1 1 rules))
              "REC's binding list should be distinguished")
      (%check (= 2 (indent:compute-indent-with-rules (gap:gap-from-string rec-text) 1 2 rules))
              "REC's body should follow its binding list"))
    (let ((forall-text (format nil "(forall~%  ((:a Type)~%   (:b Type))~%  (:a -> :b))")))
      (%check (= 2 (indent:compute-indent-with-rules (gap:gap-from-string forall-text) 1 1 rules))
              "FORALL's binder list should use ordinary argument indentation")
      (%check (= (%column-of forall-text "(:a Type)")
                 (indent:compute-indent-with-rules
                  (gap:gap-from-string forall-text) 1 2 rules))
              "FORALL binders should align with the first binder")
      (%check (= 2 (indent:compute-indent-with-rules (gap:gap-from-string forall-text) 1 3 rules))
              "FORALL's type expression should use body indentation"))))

(defun check-indent-runtime-rules-cover-standard-forms ()
  (let ((rules (server::%indent-rule-specs-for-heads
                '("cond" "do*" "tagbody" "unknown-form"
                  "coalton:for" "coalton:rec" "coalton:match")
                "cl-user")))
    (%check (equal (first rules) '("cond" 1 nil nil nil nil nil 1 nil nil))
            "CL COND should expose its clause index, got ~S" (first rules))
    (%check (equal (second rules) '("do*" 3 nil nil nil nil 1 nil nil t))
            "CL DO* should expose its binding and tagbody metadata, got ~S" (second rules))
    (%check (equal (third rules) '("tagbody" 1 nil nil nil nil nil nil nil t))
            "CL TAGBODY should expose tag indentation metadata, got ~S" (third rules))
    (%check (equal (fourth rules) '("unknown-form" nil nil nil nil nil))
            "An unresolved form should remain generic, got ~S" (fourth rules))
    (%check (equal (fifth rules) '("coalton:for" nil nil nil nil nil 1 nil t nil))
            "Coalton FOR should expose dynamic loop metadata, got ~S" (fifth rules))
    (%check (equal (sixth rules) '("coalton:rec" 3 nil nil nil nil 2 nil nil nil))
            "Coalton REC should expose its binding-list metadata, got ~S" (sixth rules))
    (%check (equal (seventh rules) '("coalton:match" 2 nil nil nil nil nil 2 nil nil))
            "Coalton MATCH should expose its branch index, got ~S" (seventh rules))
    (let* ((wire-rule (first (server::%indent-rule-specs-for-heads
                              '("coalton:for") "coalton-user")))
           (rule (app::%indent-rule-from-spec wire-rule))
           (text (format nil "(coalton:for~%((x xs))~%(consume x))")))
      (%check (= 4 (indent:compute-indent-with-rules
                   (gap:gap-from-string text) 1 1 (list rule)))
              "Coalton loop metadata should survive the runtime wire format"))))

(defun check-indent-runtime-rules-fall-back-until-package-exists ()
  (let ((pkg-name (format nil "MINE-INDENT-TEST-~A" (string-upcase (symbol-name (gensym))))))
    (%check (equal '(("defun" 3 2 nil nil nil))
                   (server::%indent-rule-specs-for-heads '("defun") pkg-name "CL-USER"))
            "Expected a package that does not exist yet to resolve heads in the fallback package")
    (let ((pkg (make-package pkg-name :use nil)))
      (unwind-protect
           (%check (equal '(("defun" nil nil nil nil nil))
                          (server::%indent-rule-specs-for-heads '("defun") pkg-name "CL-USER"))
                   "Expected an existing package to ignore the fallback package")
        (delete-package pkg)))))

(defun check-offline-indent-rules-survive-macro-removal ()
  (let* ((name (symbol-name (gensym "MINE-INDENT-")))
         (package (make-package name :use nil))
         (symbol (intern "WITH-CONTEXT" package)))
    (unwind-protect
         (flet ((rule () (first (server::%indent-rule-specs-for-heads '("with-context") name))))
           (setf (macro-function symbol) (macro-function 'with-standard-io-syntax))
           (let ((live (rule))
                 (server::*indent-rule-lookup* server::*indent-rule-lookup*))
             (mine/app/executable::%freeze-indent-rules (list package))
             (fmakunbound symbol)
             (%check (and (second live) (equal live (rule)))
                     "The offline editor lost the macro's &BODY indentation rule"))
           (%check (null (second (rule))) "The live server kept the removed macro's rule"))
      (delete-package package))))

(defun check-indent-newline-before-project-package-exists ()
  (with-test-directory (directory)
    (dolist (newline (list (string #\Newline) (format nil "~C~%" #\Return)))
      (let* ((state (%test-state))
             (path (namestring (merge-pathnames "unloaded.lisp" directory)))
             (text (format nil "(in-package #:mine-indent-test-unloaded-project)~A(defun test ())" newline))
             (pos (1- (length text)))
             (cs (get-cursor-state state)))
        (%write-utf8-file path text)
        (app::open-loose-file! state path)
        (let* ((buffer (%test-current-buffer state))
               (gb (buf:buffer-gap buffer)))
          (cursor:cursor-move-to-position! cs pos)
          (app::handle-editor-key state input:KeyEnter input:ModNone)
          (%check (and (string= (format nil "~A~A  )" (subseq text 0 pos) newline)
                                (gap:gap-to-string gb))
                       (= (+ pos (length newline) 2) (cursor:cursor-position cs)))
                  "Enter did not preserve the line ending and indent the defun body: ~S"
                  (gap:gap-to-string gb))
          (%check (and (ops:undo! buffer cs) (string= text (gap:gap-to-string gb))
                       (= pos (cursor:cursor-position cs)) (not (buf:buffer-dirty? buffer)))
                  "Undo did not restore the document and cursor in one step"))))))

(defun check-indent-newline-before-close-paren-uses-blank-context ()
  (let* ((text (format nil "(f a b~%)"))
         (gb (gap:gap-from-string text))
         (pos (1+ (position #\Newline text))))
    (%check (= 0 (indent:compute-indent-with-rules
                  gb 1 1 (list (%indent-rule "f" 3 nil))))
            "Expected ordinary reindent of a close-paren line to stay at column zero")
    (%check (= 2 (indent:compute-blank-indent-at-position-with-rules
                  gb 1 pos (list (%indent-rule "f" 3 nil))))
            "Expected Enter before close paren to use body indentation")
    (%check (= 3 (indent:compute-blank-indent-at-position-with-rules
                  gb 1 pos nil))
            "Expected Enter before close paren to use generic continuation indentation without a runtime rule")))

(defun %indent-buffer-with-text (text)
  (let ((buffer (buf:buffer-new-file (buf:BufferId 0) "indent-test.lisp")))
    (gap:gap-insert-string! (buf:buffer-gap buffer) 0 text)
    buffer))

(defun check-editor-nonprinting-character-widths ()
  (let ((text (concatenate 'string "a" (string #\Return) "b"))
        (return-picture (string (code-char #x240D))))
    (%check (string= return-picture
                     (mine/text/width:editor-control-char-representation-cl
                      #\Return))
            "Expected Return to render as a control-picture marker")
    (%check (null (mine/text/width:editor-control-char-representation-cl
                   #\Tab))
            "Expected Tab to keep its indentation rendering")
    (%check (= 1 (mine/text/width:editor-char-cell-width-cl #\Return))
            "Expected Return marker to occupy one editor cell")
    (%check (= 2 (gap:visual-col text 2 4))
            "Expected visual column after a Return marker to include marker width")
    (%check (= 1 (gap:char-for-vcol text 1 4))
            "Expected vcol at Return marker to map to the Return character")
    (%check (= 2 (gap:char-for-vcol text 2 4))
            "Expected vcol after Return marker to map to following character")))

(defun check-gap-substring-on-both-sides-of-the-gap ()
  (let ((text "abcdefgh"))
    ;; The buffer keeps its gap where the last edit was, so edit at
    ;; each position in turn and read every range.
    (dotimes (position (1+ (length text)))
      (let ((gb (gap:gap-from-string text)))
        (gap:gap-insert-string! gb position "XY")
        (%check (string= "XY" (gap:gap-delete-range! gb position (+ position 2)))
                "Expected deleting the text inserted at ~D to return it" position)
        (loop :for start :from 0 :to (length text)
              :do (loop :for end :from start :to (length text)
                        :do (%check (string= (subseq text start end)
                                             (gap:gap-substring gb start end))
                                    "Expected ~S from ~D to ~D after an edit at ~D, got ~S"
                                    (subseq text start end) start end position
                                    (gap:gap-substring gb start end))))))))

(defun check-crlf-line-text-and-editor-unit-boundaries ()
  (let* ((text (concatenate 'string
                            "a"
                            (string #\Return)
                            (string #\Newline)
                            "b"
                            (string #\Return)
                            "c"))
         (gb (gap:gap-from-string text)))
    (%check (string= text (gap:gap-to-string gb))
            "Expected CRLF buffer text to remain raw, got ~S"
            (gap:gap-to-string gb))
    (%check (= 2 (gap:gap-line-count gb))
            "Expected CRLF to count as one line break")
    (%check (= 1 (gap:gap-line-end-pos gb 0))
            "Expected first line to end before CR in CRLF")
    (%check (string= "a" (gap:gap-line-text gb 0))
            "Expected CRLF terminator to be omitted from line text, got ~S"
            (gap:gap-line-text gb 0))
    (%check (string= (concatenate 'string "b" (string #\Return) "c")
                     (gap:gap-line-text gb 1))
            "Expected bare CR in line text to remain visible, got ~S"
            (gap:gap-line-text gb 1))
    (%check (= 3 (gap:gap-editor-unit-next-pos gb 1))
            "Expected editor next from CR to skip CRLF")
    (%check (= 1 (gap:gap-editor-unit-prev-pos gb 3))
            "Expected editor previous after LF to skip CRLF")
    (let ((range-from-cr (gap:gap-expand-range-to-editor-units gb 1 2))
          (range-from-lf (gap:gap-expand-range-to-editor-units gb 2 3)))
      (%check (and (= 1 (%tuple-slot range-from-cr "_0"))
                   (= 3 (%tuple-slot range-from-cr "_1")))
              "Expected range touching CR to expand to CRLF, got ~S"
              range-from-cr)
      (%check (and (= 1 (%tuple-slot range-from-lf "_0"))
                   (= 3 (%tuple-slot range-from-lf "_1")))
              "Expected range touching LF to expand to CRLF, got ~S"
              range-from-lf))))

(defun check-crlf-editor-unit-cursor-motion ()
  (let* ((text (concatenate 'string "a" (string #\Return) (string #\Newline) "b"))
         (gb (gap:gap-from-string text))
         (cs (cursor:cursor-new)))
    (cursor:cursor-move-to-position! cs 1)
    (cursor:cursor-move-right! gb cs)
    (%check (= 3 (cursor:cursor-position cs))
            "Expected cursor right at CRLF to land after LF, got ~D"
            (cursor:cursor-position cs))
    (cursor:cursor-move-left! gb cs)
    (%check (= 1 (cursor:cursor-position cs))
            "Expected cursor left after CRLF to land before CR, got ~D"
            (cursor:cursor-position cs))))

(defun check-crlf-editor-unit-delete ()
  (let* ((text (concatenate 'string "a" (string #\Return) (string #\Newline) "b"))
         (buffer (buf:buffer-new-file (buf:BufferId 0) "crlf-delete.ct"))
         (gb (buf:buffer-gap buffer))
         (cs (cursor:cursor-new)))
    (gap:gap-insert-string! gb 0 text)
    (cursor:cursor-move-to-position! cs 3)
    (ops:delete-backward! buffer (buf:buffer-undo buffer) cs)
    (%check (string= "ab" (gap:gap-to-string gb))
            "Expected backspace after CRLF to delete both characters, got ~S"
            (gap:gap-to-string gb))
    (%check (= 1 (cursor:cursor-position cs))
            "Expected backspace after CRLF to leave cursor before deleted unit, got ~D"
            (cursor:cursor-position cs)))
  (let* ((text (concatenate 'string "a" (string #\Return) (string #\Newline) "b"))
         (buffer (buf:buffer-new-file (buf:BufferId 1) "crlf-delete.ct"))
         (gb (buf:buffer-gap buffer))
         (cs (cursor:cursor-new)))
    (gap:gap-insert-string! gb 0 text)
    (cursor:cursor-move-to-position! cs 1)
    (ops:delete-forward! buffer (buf:buffer-undo buffer) cs)
    (%check (string= "ab" (gap:gap-to-string gb))
            "Expected delete before CRLF to delete both characters, got ~S"
            (gap:gap-to-string gb))
    (%check (= 1 (cursor:cursor-position cs))
            "Expected delete before CRLF to leave cursor at same position, got ~D"
            (cursor:cursor-position cs)))
  (let* ((text (concatenate 'string "a" (string #\Return) (string #\Newline) "b"))
         (buffer (buf:buffer-new-file (buf:BufferId 2) "crlf-delete.ct"))
         (gb (buf:buffer-gap buffer))
         (cs (cursor:cursor-new)))
    (gap:gap-insert-string! gb 0 text)
    (cursor:cursor-move-to-position! cs 2)
    (ops:delete-forward! buffer (buf:buffer-undo buffer) cs)
    (%check (string= "ab" (gap:gap-to-string gb))
            "Expected delete from inside CRLF to delete both characters, got ~S"
            (gap:gap-to-string gb))
    (%check (= 1 (cursor:cursor-position cs))
            "Expected delete from inside CRLF to leave cursor before deleted unit, got ~D"
            (cursor:cursor-position cs)))
  (let* ((text (concatenate 'string "a" (string #\Return) (string #\Newline) "b"))
         (buffer (buf:buffer-new-file (buf:BufferId 3) "crlf-delete.ct"))
         (gb (buf:buffer-gap buffer))
         (cs (cursor:cursor-new)))
    (gap:gap-insert-string! gb 0 text)
    (cursor:cursor-move-to-position! cs 2)
    (ops:delete-backward-word! buffer (buf:buffer-undo buffer) cs)
    (%check (string= "b" (gap:gap-to-string gb))
            "Expected word-delete from inside CRLF to keep CRLF paired, got ~S"
            (gap:gap-to-string gb))
    (%check (= 0 (cursor:cursor-position cs))
            "Expected word-delete from inside CRLF to leave cursor at start, got ~D"
            (cursor:cursor-position cs)))
  (let* ((text (concatenate 'string "a" (string #\Newline) "b"))
         (buffer (buf:buffer-new-file (buf:BufferId 4) "crlf-insert.ct"))
         (gb (buf:buffer-gap buffer))
         (cs (cursor:cursor-new)))
    (gap:gap-insert-string! gb 0 text)
    (cursor:cursor-move-to-position! cs 1)
    (ops:insert-string! buffer (buf:buffer-undo buffer) cs (string #\Return))
    (%check (string= (concatenate 'string "a" (string #\Return) (string #\Newline) "b")
                     (gap:gap-to-string gb))
            "Expected inserting CR before LF to create raw CRLF, got ~S"
            (gap:gap-to-string gb))
    (%check (= 3 (cursor:cursor-position cs))
            "Expected inserting CR before LF to leave cursor after the CRLF unit, got ~D"
            (cursor:cursor-position cs))))

(defun check-crlf-structural-editor-unit-delete ()
  (let* ((text (concatenate 'string "a" (string #\Return) (string #\Newline) "b"))
         (buffer (buf:buffer-new-file (buf:BufferId 5) "crlf-paredit.ct"))
         (gb (buf:buffer-gap buffer))
         (cs (cursor:cursor-new)))
    (gap:gap-insert-string! gb 0 text)
    (cursor:cursor-move-to-position! cs 3)
    (paredit:paredit-backspace! buffer cs)
    (%check (string= "ab" (gap:gap-to-string gb))
            "Expected structural backspace after CRLF to delete both characters, got ~S"
            (gap:gap-to-string gb))
    (%check (= 1 (cursor:cursor-position cs))
            "Expected structural backspace after CRLF to leave cursor before deleted unit, got ~D"
            (cursor:cursor-position cs)))
  (let* ((text (concatenate 'string "a" (string #\Return) (string #\Newline) "b"))
         (buffer (buf:buffer-new-file (buf:BufferId 6) "crlf-paredit.ct"))
         (gb (buf:buffer-gap buffer))
         (cs (cursor:cursor-new)))
    (gap:gap-insert-string! gb 0 text)
    (cursor:cursor-move-to-position! cs 2)
    (paredit:paredit-backspace! buffer cs)
    (%check (string= "ab" (gap:gap-to-string gb))
            "Expected structural backspace inside CRLF to delete both characters, got ~S"
            (gap:gap-to-string gb))
    (%check (= 1 (cursor:cursor-position cs))
            "Expected structural backspace inside CRLF to leave cursor before deleted unit, got ~D"
            (cursor:cursor-position cs)))
  (let* ((text (concatenate 'string "a" (string #\Return) (string #\Newline) "b"))
         (buffer (buf:buffer-new-file (buf:BufferId 7) "crlf-paredit.ct"))
         (gb (buf:buffer-gap buffer))
         (cs (cursor:cursor-new)))
    (gap:gap-insert-string! gb 0 text)
    (cursor:cursor-move-to-position! cs 1)
    (paredit:paredit-delete! buffer cs)
    (%check (string= "ab" (gap:gap-to-string gb))
            "Expected structural delete before CRLF to delete both characters, got ~S"
            (gap:gap-to-string gb))
    (%check (= 1 (cursor:cursor-position cs))
            "Expected structural delete before CRLF to leave cursor before deleted unit, got ~D"
            (cursor:cursor-position cs))))

(defun %paredit-forward-join-result (text cursor-position)
  (let* ((buffer (buf:buffer-new-file (buf:BufferId 8) "join-paredit.ct"))
         (gb (buf:buffer-gap buffer))
         (cs (cursor:cursor-new)))
    (gap:gap-insert-string! gb 0 text)
    (cursor:cursor-move-to-position! cs cursor-position)
    (paredit:paredit-forward-join! buffer cs)
    (gap:gap-to-string gb)))

(defun check-paredit-forward-join-preserves-newline-separators ()
  (let ((one-line "(a b) c d"))
    (%check (string= "(a b c) d"
                     (%paredit-forward-join-result one-line 2))
            "Expected one-line forward join to preserve compact formatting"))
  (let ((text (format nil "(a b~%) c d"))
        (expected (format nil "(a b~%c) d")))
    (%check (string= expected (%paredit-forward-join-result text 2))
            "Expected forward join to preserve newline before old close delimiter"))
  (let ((text (format nil "(a b)~%c d"))
        (expected (format nil "(a b~%c) d")))
    (%check (string= expected (%paredit-forward-join-result text 2))
            "Expected forward join to preserve newline after old close delimiter"))
  (let ((text (format nil "(a~%  b~%  ) c"))
        (expected (format nil "(a~%  b~%  c)")))
    (%check (string= expected (%paredit-forward-join-result text 2))
            "Expected forward join to keep indentation carried by the old close line")))

(defun check-paredit-forward-join-newline-range-detects-formatting ()
  (let* ((one-line "(a b) c")
         (one-gb (gap:gap-from-string one-line)))
    (%check (eq coalton:none
                (paredit:paredit-forward-join-newline-range one-gb 2))
            "Expected one-line forward join to report no newline range"))
  (let* ((text (format nil "(a b)~%c"))
         (gb (gap:gap-from-string text))
         (range (app::%coalton-optional-value-or-nil
                 (paredit:paredit-forward-join-newline-range gb 2))))
    (%check (and range
                 (= 4 (%tuple-slot range "_0"))
                 (= 7 (%tuple-slot range "_1")))
            "Expected forward join newline range to cover the old close through joined sexp, got ~S"
            range)))

(defun check-clipboard-stream-read-preserves-crlf ()
  (let ((mine/app/find-clipboard:*clipboard-paste*
          (%test-clipboard-command '(format t "alpha~C~%beta~C~%" #\Return #\Return))))
    (%check (string= (format nil "alpha~C~%beta~C~%" #\Return #\Return)
                     (coalton/result:ok-or-def "" (mine/app/clipboard:clipboard-paste)))
            "Expected clipboard read to preserve CRLF exactly")))

(defun %apply-line-indent (text cursor-pos line target-indent)
  (let* ((buffer (%indent-buffer-with-text text))
         (cs (cursor:cursor-new)))
    (cursor:cursor-move-to-position! cs cursor-pos)
    (app::%set-line-indentation! buffer (buf:buffer-undo buffer) cs line target-indent)
    (values (gap:gap-to-string (buf:buffer-gap buffer))
            (cursor:cursor-position cs))))

(defun check-indent-line-tab-hop-to-source ()
  (multiple-value-bind (text pos)
      (%apply-line-indent (format nil "(foo~%  bar)") 5 1 2)
    (%check (string= text (format nil "(foo~%  bar)"))
            "Expected already-correct indentation to leave text unchanged, got ~S"
            text)
    (%check (= pos 7)
            "Expected Tab at line start to hop to source column, got cursor position ~D"
            pos)))

(defun check-indent-line-preserves-source-position ()
  (multiple-value-bind (text pos)
      (%apply-line-indent (format nil "(foo~%bar)") 6 1 2)
    (%check (string= text (format nil "(foo~%  bar)"))
            "Expected indentation to insert two spaces, got ~S"
            text)
    (%check (= pos 8)
            "Expected reindentation to preserve cursor's source-relative position, got ~D"
            pos)))

(defun check-indent-line-start-follows-inserted-indentation ()
  (multiple-value-bind (text pos)
      (%apply-line-indent (format nil "(foo~%bar)") 5 1 2)
    (%check (string= text (format nil "(foo~%  bar)"))
            "Expected indentation to insert two spaces, got ~S"
            text)
    (%check (= pos 7)
            "Expected cursor at line start to move after inserted indentation, got ~D"
            pos)))

(defun check-editor-paste-clamps-stale-cursor-to-buffer-end ()
  (let* ((buffer (buf:buffer-new-file (buf:BufferId 0) "paste-test.ct"))
         (cs (cursor:cursor-new))
         (gb (buf:buffer-gap buffer)))
    (gap:gap-insert-string! (buf:buffer-gap buffer) 0 "abc")
    (cursor:cursor-move-to-position! cs 250)
    (ops:insert-string! buffer (buf:buffer-undo buffer) cs "XYZ")
    (%check (string= "abcXYZ" (gap:gap-to-string gb))
            "Expected paste with a stale cursor to append at EOF, got ~S"
            (gap:gap-to-string gb))
    (%check (= 6 (cursor:cursor-position cs))
            "Expected cursor after clamped paste to be 6, got ~D"
            (cursor:cursor-position cs))
    (%check (ops:undo! buffer cs) "Expected paste to record an undo entry")
    (%check (string= "abc" (gap:gap-to-string gb))
            "Expected undo after clamped paste to restore text, got ~S"
            (gap:gap-to-string gb))
    (%check (= 3 (cursor:cursor-position cs))
            "Expected undo after clamped paste to restore cursor to EOF, got ~D"
            (cursor:cursor-position cs))))

(defun check-indent-line-after-cursor-preserves-cursor ()
  (let* ((buffer (%indent-buffer-with-text (format nil "x~%y")))
         (gb (buf:buffer-gap buffer))
         (cs (cursor:cursor-new)))
    (cursor:cursor-move-to-position! cs 0)
    (app::%set-line-indentation! buffer (buf:buffer-undo buffer) cs 1 2)
    (%check (string= (format nil "x~%  y") (gap:gap-to-string gb))
            "Expected indentation to update the following line, got ~S"
            (gap:gap-to-string gb))
    (%check (= 0 (cursor:cursor-position cs))
            "Expected indenting a later line to leave cursor unchanged, got ~D"
            (cursor:cursor-position cs))))
