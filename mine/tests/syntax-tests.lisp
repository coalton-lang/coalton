(in-package #:mine-tests)

(defpackage #:mine-tests/syntax
  (:use #:coalton #:coalton-prelude)
  (:local-nicknames
   (#:input #:mine/term/input)
   (#:vec #:coalton/vector))
  (:export
   #:resize-sequence-emits-resize?
   #:resize-sequence-consumes-before-next-key?
   #:partial-resize-sequence-is-preserved?
   #:plain-key-code
   #:paste-then-key?
   #:legacy-escape-keys?
   #:ctrl-key?
   #:kitty-keypad-keys?
   #:ss3-keypad-keys?))

(in-package #:mine-tests/syntax)

(named-readtables:in-readtable coalton:coalton)

(coalton-toplevel
  (declare resize-sequence-emits-resize? (Void -> Boolean))
  (define (resize-sequence-emits-resize?)
    (match (input:parse-input [27 91 56 59 52 48 59 49 50 48 116])
      (#[events remainder]
       (and (== (vec:length remainder) 0)
            (match events
              ((Cons (input:IEvResize cols rows) (Nil))
               (and (== cols 120) (== rows 40)))
              (_ False))))))

  (declare resize-sequence-consumes-before-next-key? (Void -> Boolean))
  (define (resize-sequence-consumes-before-next-key?)
    (match (input:parse-input [27 91 56 59 52 48 59 49 50 48 116 97])
      (#[events remainder]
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
      (#[events remainder]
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
      (_ False)))

  (declare ctrl-key? (input:InputEvent * Char -> Boolean))
  (define (ctrl-key? event expected)
    (match event
      ((input:IEvKey (input:KeyCtrl ch) (input:ModCtrl)) (== ch expected))
      (_ False)))

  (declare kitty-keypad-keys? (List input:InputEvent -> Boolean))
  (define (kitty-keypad-keys? events)
    (match events
      ((Cons (input:IEvKey (input:KeyChar #\0) (input:ModNone))
        (Cons (input:IEvKey (input:KeyChar #\5) (input:ModNone))
         (Cons (input:IEvKey (input:KeyChar #\9) (input:ModNone))
          (Cons (input:IEvKey (input:KeyChar #\.) (input:ModNone))
           (Cons (input:IEvKey (input:KeyChar #\/) (input:ModNone))
            (Cons (input:IEvKey (input:KeyChar #\*) (input:ModNone))
             (Cons (input:IEvKey (input:KeyChar #\-) (input:ModNone))
              (Cons (input:IEvKey (input:KeyChar #\+) (input:ModNone))
               (Cons (input:IEvKey (input:KeyChar #\=) (input:ModNone))
                (Cons (input:IEvKey (input:KeyChar #\,) (input:ModNone))
                 (Cons (input:IEvKey (input:KeyChar #\1) (input:ModCtrl))
                  (Cons (input:IEvKey (input:KeyEnter) (input:ModNone))
                   (Cons (input:IEvKey (input:KeyEnter) (input:ModShift))
                    (Cons (input:IEvKey (input:KeyLeft) (input:ModNone))
                     (Cons (input:IEvKey (input:KeyRight) (input:ModShift))
                      (Cons (input:IEvKey (input:KeyUp) (input:ModNone))
                       (Cons (input:IEvKey (input:KeyDown) (input:ModNone))
                        (Cons (input:IEvKey (input:KeyPageUp) (input:ModNone))
                         (Cons (input:IEvKey (input:KeyPageDown) (input:ModNone))
                          (Cons (input:IEvKey (input:KeyHome) (input:ModNone))
                           (Cons (input:IEvKey (input:KeyEnd) (input:ModNone))
                            (Cons (input:IEvKey (input:KeyInsert) (input:ModNone))
                             (Cons (input:IEvKey (input:KeyDelete) (input:ModNone))
                                   (Nil))))))))))))))))))))))))
       True)
      (_ False)))

  (declare ss3-keypad-keys? (List input:InputEvent -> Boolean))
  (define (ss3-keypad-keys? events)
    (match events
      ((Cons (input:IEvKey (input:KeyChar #\0) (input:ModNone))
        (Cons (input:IEvKey (input:KeyChar #\9) (input:ModNone))
         (Cons (input:IEvKey (input:KeyChar #\*) (input:ModNone))
          (Cons (input:IEvKey (input:KeyChar #\+) (input:ModNone))
           (Cons (input:IEvKey (input:KeyChar #\,) (input:ModNone))
            (Cons (input:IEvKey (input:KeyChar #\-) (input:ModNone))
             (Cons (input:IEvKey (input:KeyChar #\.) (input:ModNone))
              (Cons (input:IEvKey (input:KeyChar #\/) (input:ModNone))
               (Cons (input:IEvKey (input:KeyChar #\=) (input:ModNone))
                (Cons (input:IEvKey (input:KeyEnter) (input:ModNone))
                 (Cons (input:IEvKey (input:KeyUp) (input:ModNone))
                  (Cons (input:IEvKey (input:KeyDown) (input:ModNone))
                   (Cons (input:IEvKey (input:KeyRight) (input:ModNone))
                    (Cons (input:IEvKey (input:KeyLeft) (input:ModNone))
                          (Nil)))))))))))))))
       True)
      (_ False))))

(in-package #:mine-tests)

(defun check-symbol-input-fn-alias ()
  (let ((replacement (symbols:latex-symbol-lookup "fn")))
    (%check (and (stringp replacement)
                 (string= replacement "ƒ"))
            "Expected Ctrl+\\ fn to insert ƒ, got ~S"
            replacement)))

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

(defun check-kitty-command-clipboard-shortcuts ()
  (loop :for (key modifier aliases-ctrl-p) :in '((#\x 9 t) (#\c 9 t) (#\v 9 t)
                                                (#\c 201 t) ; Caps Lock and Num Lock
                                                (#\a 9 nil) (#\v 10 nil))
        :for sequence = (format nil "~C[~D;~Du" (code-char 27) (char-code key) modifier)
        :for parsed = (input:parse-input (map 'vector #'char-code sequence))
        :for events = (coalton-prelude:fst parsed)
        :do (%check (and (zerop (length (coalton-prelude:snd parsed)))
                         (= (length events) 1)
                         (eq aliases-ctrl-p (mine-tests/syntax:ctrl-key? (first events) key)))
                    "Unexpected key for ~S with Kitty modifier ~D: ~S" key modifier parsed)))

(defun check-kitty-and-ss3-keypad-input ()
  (flet ((bytes-of (s)
           (map 'vector #'char-code s)))
    (let* ((esc (code-char 27))
           (kitty-seq (format nil
                              "~{~C[~Au~}"
                              (loop :for body :in '("57399" "57404;129" "57408"
                                                    "57409" "57410" "57411" "57412"
                                                    "57413;2" "57415" "57416"
                                                    "57400;133"
                                                    "57414" "57414;2"
                                                    "57417" "57418;2" "57419" "57420"
                                                    "57421" "57422" "57423" "57424"
                                                    "57425" "57426")
                                    :append (list esc body))))
           (kitty-parsed (input:parse-input (bytes-of kitty-seq)))
           (ss3-seq (format nil
                            "~{~CO~C~}"
                            (loop :for ch :across "pyjklmnoXMABCD"
                                  :append (list esc ch))))
           (ss3-parsed (input:parse-input (bytes-of ss3-seq))))
      (%check (and (zerop (length (coalton-prelude:snd kitty-parsed)))
                   (mine-tests/syntax:kitty-keypad-keys? (coalton-prelude:fst kitty-parsed)))
              "Expected Kitty CSI u keypad sequences to decode cleanly, got ~S"
              kitty-parsed)
      (%check (and (zerop (length (coalton-prelude:snd ss3-parsed)))
                   (mine-tests/syntax:ss3-keypad-keys? (coalton-prelude:fst ss3-parsed)))
              "Expected SS3 keypad and cursor sequences to decode cleanly, got ~S"
              ss3-parsed))))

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
              (%check modal-eof "Terminal EOF did not unwind terminal-wait-for-key")
              (term:terminal-pause-input! terminal)
              (%check (handler-case (progn (term:terminal-poll-input! terminal (coalton:Some 0)) nil)
                        (term:terminal-eof () t))
                      "Terminal EOF did not unwind direct terminal-poll-input!"))))
      (term::%terminal-input-runtime-stop runtime))))
