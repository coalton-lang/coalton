(in-package #:mine-tests)

(defpackage #:mine-tests/syntax
  (:use #:coalton #:coalton-prelude)
  (:local-nicknames
   (#:lexer #:mine/syntax/lexer)
   (#:input #:mine/term/input)
   (#:vec #:coalton/vector)
   (#:tok #:mine/syntax/token))
  (:export
   #:short-lambda-introducer-highlights-as-fn?
   #:chained-short-lambda-introducers-each-highlight?
   #:resize-sequence-emits-resize?
   #:resize-sequence-consumes-before-next-key?
   #:partial-resize-sequence-is-preserved?
   #:plain-key-code
   #:paste-then-key?
   #:legacy-escape-keys?))

(in-package #:mine-tests/syntax)

(named-readtables:in-readtable coalton:coalton)

(coalton-toplevel
  (declare token-kinds ((coalton:List tok:Token) -> (coalton:List tok:TokenKind)))
  (define (token-kinds toks)
    (map (fn (t) (.token-kind t)) toks))

  (declare short-lambda-introducer-highlights-as-fn? (Void -> Boolean))
  (define (short-lambda-introducer-highlights-as-fn?)
    (let toks = (lexer:lex-line (lexer:lexer-state-new 0) "ƒx.x" 0))
    (== (token-kinds toks)
        [ tok:TokCoaltonKeyword
          tok:TokSymbol ]))

  (declare chained-short-lambda-introducers-each-highlight? (Void -> Boolean))
  (define (chained-short-lambda-introducers-each-highlight?)
    (let toks = (lexer:lex-line (lexer:lexer-state-new 0) "ƒx.ƒy.(+ x y)" 0))
    (== (token-kinds toks)
        [ tok:TokCoaltonKeyword tok:TokSymbol
          tok:TokCoaltonKeyword tok:TokSymbol
          tok:TokOpenParen tok:TokOperator tok:TokWhitespace
          tok:TokSymbol tok:TokWhitespace tok:TokSymbol
          tok:TokCloseParen ]))

  (declare resize-sequence-emits-resize? (Void -> Boolean))
  (define (resize-sequence-emits-resize?)
    (match (input:parse-input [27 91 56 59 52 48 59 49 50 48 116])
      ((Tuple events remainder)
       (and (== (vec:length remainder) 0)
            (match events
              ((Cons (input:IEvResize cols rows) (Nil))
               (and (== cols 120) (== rows 40)))
              (_ False))))))

  (declare resize-sequence-consumes-before-next-key? (Void -> Boolean))
  (define (resize-sequence-consumes-before-next-key?)
    (match (input:parse-input [27 91 56 59 52 48 59 49 50 48 116 97])
      ((Tuple events remainder)
       (and (== (vec:length remainder) 0)
            (match events
              ((Cons (input:IEvResize cols rows)
                     (Cons (input:IEvKey (input:KeyChar ch) (input:ModNone))
                           (Nil)))
               (and (== cols 120) (and (== rows 40) (== ch #\a))))
              (_ False))))))

  (declare partial-resize-sequence-is-preserved? (Void -> Boolean))
  (define (partial-resize-sequence-is-preserved?)
    (match (input:parse-input [27 91 56 59 52])
      ((Tuple events remainder)
       (and (== (vec:length remainder) 5)
            (match events
              ((Nil) True)
              (_ False))))))

  (declare plain-key-code (input:InputEvent -> UFix))
  (define (plain-key-code event)
    (match event
      ((input:IEvKey (input:KeyChar ch) (input:ModNone)) (coalton/char:char-code ch))
      (_ (error "Expected an unmodified character"))))

  (declare paste-then-key? (List input:InputEvent * String -> Boolean))
  (define (paste-then-key? events text)
    (match events
      ((Cons (input:IEvPaste s) (Cons (input:IEvKey (input:KeyChar #\x) (input:ModNone)) (Nil)))
       (== s text))
      (_ False)))

  (declare legacy-escape-keys? (List input:InputEvent -> Boolean))
  (define (legacy-escape-keys? events)
    (match events
      ((Cons (input:IEvKey (input:KeyEscape) (input:ModNone))
             (Cons (input:IEvKey (input:KeyChar #\x) (input:ModNone))
                   (Cons (input:IEvKey (input:KeyChar #\y) (input:ModAlt))
                         (Cons (input:IEvKey (input:KeyUp) (input:ModNone)) (Nil)))))
       True)
      (_ False))))

(in-package #:mine-tests)

(defun check-symbol-input-fn-alias ()
  (let ((replacement (symbols:latex-symbol-lookup "fn")))
    (%check (and (stringp replacement)
                 (string= replacement "ƒ"))
            "Expected Ctrl+\\ fn to insert ƒ, got ~S"
            replacement)))

(defun check-short-lambda-introducer-highlights-as-fn ()
  (%check (mine-tests/syntax:short-lambda-introducer-highlights-as-fn?)
          "Expected ƒx.x to lex as a TokCoaltonKeyword introducer followed by a symbol body"))

(defun check-chained-short-lambda-introducers-each-highlight ()
  (%check (mine-tests/syntax:chained-short-lambda-introducers-each-highlight?)
          "Expected each ƒ in `ƒx.ƒy.(+ x y)` to lex as a TokCoaltonKeyword"))

(defun check-resize-sequence-emits-resize ()
  (%check (mine-tests/syntax:resize-sequence-emits-resize?)
          "Expected CSI 8;rows;cols t to emit an IEvResize event"))

(defun check-resize-sequence-consumes-before-next-key ()
  (%check (mine-tests/syntax:resize-sequence-consumes-before-next-key?)
          "Expected a resize sequence followed by a key to emit resize then key events"))

(defun check-partial-resize-sequence-is-preserved ()
  (%check (mine-tests/syntax:partial-resize-sequence-is-preserved?)
          "Expected an incomplete resize sequence to remain buffered"))

(defun check-terminal-utf8-boundaries ()
  (loop :for (bytes codes) :in '((#(#xce #xbb #xe2 #x82 #xac #xf0 #x9f #x99 #x82)
                                 (#x3bb #x20ac #x1f642))
                                (#(#xe2 #x82 97) (#xfffd 97))
                                (#(#xc0 #xaf) (#xfffd #xfffd))
                                (#(#xe0 #x80) (#xfffd #xfffd))
                                (#(#xed #xa0) (#xfffd #xfffd))
                                (#(#xf0 #x80) (#xfffd #xfffd))
                                (#(#xf4 #x90) (#xfffd #xfffd))
                                (#(#xff #xce #xbb) (#xfffd #x3bb)))
        :do (loop :for cut :from 0 :to (length bytes)
                  :for first = (input:parse-input (subseq bytes 0 cut))
                  :for second = (input:parse-input-chunk! (coalton-prelude:snd first) (subseq bytes cut))
                  :for events = (append (coalton-prelude:fst first) (coalton-prelude:fst second))
                  :do (%check (and (zerop (length (coalton-prelude:snd second)))
                                   (equal codes (mapcar #'mine-tests/syntax:plain-key-code events)))
                              "UTF-8 ~S split at ~D gave ~S" bytes cut events))))

(defun check-bracketed-paste-across-reads ()
  (let* ((text (format nil "λ~C~C~%~C[201x~C" #\Tab #\Return (code-char 27) (code-char 17)))
         (bytes (concatenate 'vector #(27 91 50 48 48 126)
                             (miser-ext:string-to-octets text :external-format ':utf-8)
                             #(#xe2 27 91 50 48 49)))
         (pending (coalton/vector:new)))
    (loop :for byte :across bytes
          :for parsed = (input:parse-input-chunk! pending (vector byte))
          :do (%check (null (coalton-prelude:fst parsed))
                      "An unfinished paste emitted an event: ~S" parsed)
              (setf pending (coalton-prelude:snd parsed)))
    (let ((parsed (input:parse-input-chunk! pending #(126 120))))
      (%check (and (zerop (length (coalton-prelude:snd parsed)))
                   (mine-tests/syntax:paste-then-key?
                    (coalton-prelude:fst parsed) (concatenate 'string text (string (code-char #xfffd)))))
              "Expected one literal paste followed by x, got ~S" parsed))))

(defun check-best-effort-escape-deadline ()
  (let ((terminal (%test-terminal 80 24))
        (previous (term:best-effort?))
        (reads (list #(27) ':timeout #(120) #(27) #(121) #(27 91) #() #(65))))
    (unwind-protect
         (progn
           (term:set-best-effort!)
           (%call-with-replaced-runtime-function
            'mine/bindings/terminal:terminal-read-bytes
            (lambda (ms)
              (let ((bytes (pop reads)))
                (cond
                  ((eq bytes ':timeout)
                   (%check (and ms (< 0 ms 100)) "No short deadline for bare Escape: ~S" ms)
                   (values nil 0))
                  (t (values bytes (length bytes))))))
            (lambda ()
              (let ((events (loop :while reads :append (term::%poll-raw-input! terminal))))
                (%check (mine-tests/syntax:legacy-escape-keys? events)
                        "Expected Escape, x, Alt+y and Up, got ~S" events)))))
      (coalton/cell:write! term::%best-effort-cell previous))))

(defun check-terminal-input-zero-timeout-is-nonblocking ()
  (let* ((runtime (term::make-%terminal-input-runtime))
         (terminal (%test-terminal 80 24 runtime))
         (mailbox (term::%terminal-input-runtime-mailbox runtime))
         (key (input:IEvKey input:KeyEnter input:ModNone))
         (events nil))
    (flet ((dispatch ()
             (term:terminal-dispatch-input! terminal (coalton:Some 0)
                                            (lambda (event) (push event events) (values)))))
      (dispatch)
      (%check (null events) "Empty poll dispatched input")
      (miser-concurrency:send-message mailbox term::*terminal-wakeup-message*)
      (miser-concurrency:send-message mailbox key)
      (dispatch)
      (%check (equal (list key) events) "Poll lost a pending key or dispatched a wakeup"))))

(defun check-terminal-input-eof-signals-terminal-eof ()
  (let* ((runtime (term::make-%terminal-input-runtime))
         (terminal (%test-terminal 80 24 runtime)))
    (unwind-protect
         (%call-with-replaced-runtime-function
          'mine/bindings/terminal:terminal-read-bytes
          (lambda (timeout-ms)
            (declare (ignore timeout-ms))
            (values #() 0 ':eof))
          (lambda ()
            (term::%terminal-input-runtime-start runtime terminal)
            (let ((dispatch-eof nil)
                  (modal-eof nil))
              (handler-case
                  (miser-thread:with-timeout 2
                    (term:terminal-dispatch-input!
                     terminal coalton:None (lambda (event) (declare (ignore event)) (values))))
                (term:terminal-eof ()
                  (setf dispatch-eof t)))
              (%check dispatch-eof "Terminal EOF did not unwind terminal-dispatch-input!")
              (handler-case
                  (miser-thread:with-timeout 2
                    (term:terminal-wait-for-key terminal))
                (term:terminal-eof ()
                  (setf modal-eof t)))
              (%check modal-eof "Terminal EOF did not unwind terminal-wait-for-key"))))
      (term::%terminal-input-runtime-stop runtime))))
