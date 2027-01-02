;;; Run with: COALTON_ENV=release miser mine/tests/image-smoke.lisp ./mine/mine
;;; The harness runs in Miser, not inside the delivered editor.

(require "asdf")
(load (merge-pathnames "../coalton-config.lisp" (uiop:pathname-directory-pathname *load-truename*)))
(asdf:load-system "mine")

(defpackage #:mine-image-smoke
  (:use #:cl)
  (:local-nicknames (#:client #:mine/protocol/client)
                    (#:msg #:mine/protocol/messages)
                    (#:parser #:mine/project/asdf-parser)
                    (#:server #:mine/protocol/server)
                    (#:runtime #:mine/protocol/lifecycle)))
(in-package #:mine-image-smoke)

(defun read-until (connection predicate)
  (miser-thread:with-timeout 15
    (loop :for message = (server::read-message (client::%connection-stream connection))
          :do (assert message)
          :when (funcall predicate message) :return message
          :when (eq ':debug (first message)) :do (error "Unexpected debugger: ~S" message))))

(defun read-payload (connection id)
  (let ((reply (read-until connection (lambda (m) (and (eq ':return (first m)) (eql id (second m)))))))
    (assert (eq ':ok (first (third reply))) () "Request failed: ~S" reply)
    (second (third reply))))

(defun request (connection request)
  (assert (client:connection-send-checked! connection request))
  (let* ((id (client::%connection-foreground-request-id connection))
         (payload (read-payload connection id)))
    (client:connection-finish-request! connection (msg:RequestId id))
    (server::decode-protocol-sexp payload)))

(defun check-editor-services (connection)
  (flet ((query (id constructor name)
           (assert (client:connection-send-checked!
                    connection (funcall constructor (msg:RequestId id) name "CL-USER")))
           (read-payload connection id)))
    ;; Argument hints need the saved lambda lists, not just newly compiled ones.
    (assert (plusp (length (query 11 #'msg:ReqArglist "mapcar"))))
    (request connection
             (msg:ReqCompileString (msg:RequestId 12)
              "(defun mine-image-doc (x) \"Return X.\" x)" "buffer://doc" "CL-USER" 42 0 coalton:False))
    (let ((info (query 13 #'msg:ReqTypeOf "mine-image-doc"))
          (source (first (query 14 #'msg:ReqFindDefinition "mine-image-doc"))))
      (assert (equal "Return X." (cdr (assoc ':documentation info))))
      (assert (equal "buffer://doc" (cdr (assoc ':file source))))
      (assert (eql 42 (cdr (assoc ':offset source)))))))

(defun check-jit (connection)
  ;; A signed macOS executable needs com.apple.security.cs.allow-jit for
  ;; Miser's SLJIT allocator; without it, compilation fails under Hardened Runtime.
  (assert (equal '(:values ("523776" "T"))
                 (request connection
                          (msg:ReqEval (msg:RequestId 15)
                           "(defun mine-image-jit-sum (n)
                              (let ((sum 0))
                                (dotimes (i n sum) (incf sum i))))
                            (values (mine-image-jit-sum 1024)
                                    (or (not (and (member ':miser-jit *features*)
                                                  (miser-jit:jit-enabled-p)))
                                        (and (miser-jit:compiled-p #'mine-image-jit-sum)
                                             (plusp (getf (miser-jit:debug-info) ':native-entries)))))"
                           "CL-USER" coalton:False)))))

(defun check-interruption (manager connection)
  (assert (equal '(:values ("42"))
                 (request connection (msg:ReqEval (msg:RequestId 1)
                                      "(defun mine-image-smoke-value () 42) (mine-image-smoke-value)"
                                      "CL-USER" coalton:False))))
  (assert (client:connection-send-checked!
           connection (msg:ReqEval (msg:RequestId 2)
                       "(progn (write-string \"image-loop-started\") (force-output) (loop))"
                       "CL-USER" coalton:False)))
  (read-until connection (lambda (m) (equal '(:notify (:output-chunk 2 "image-loop-started")) m)))
  (assert (runtime:runtime-interrupt! manager))
  (read-until connection (lambda (m) (and (eq ':debug (first m)) (eql 2 (second m)))))
  (assert (client:connection-send-checked! connection (msg:ReqDebugAbort (msg:RequestId 2))))
  (let ((reply (read-until connection (lambda (m) (and (eq ':return (first m)) (eql 2 (second m)))))))
    (assert (eq ':error (first (third reply)))))
  (client:connection-finish-request! connection (msg:RequestId 2))
  (assert (equal '(:values ("42"))
                 (request connection (msg:ReqEval (msg:RequestId 3)
                                      "(mine-image-smoke-value)" "CL-USER" coalton:False))))
  (assert (runtime:runtime-process-alive? manager))
  (assert (not (runtime:runtime-interrupt! manager))))

(defun check-project-reader (asd roots)
  (let ((worker nil)
        (native (merge-pathnames "mine-reader-native.asd" asd)))
    (alexandria:write-string-into-file
     "(assert (notany #'find-package
               '(#:coalton #:coalton-impl/entry #:mine/app/mine #:mine/protocol/server)))
      (assert (not (member :coalton-release *features*)))
      (asdf:defsystem \"mine-reader-native\"
        :defsystem-depends-on (\"coalton-asdf\")
        :pathname \"native sources/\"
        :components ((:coalton-file \"native\")))" native)
    (parser:call-with-project-reader
     roots
     (lambda ()
       (assert (equal "" (mine/app/build:guess-entry-point "" "")))
       (assert (null parser::*project-worker*))
       (flet ((first-source (file)
                (let ((tree (coalton/optional:from-some-or
                             nil (parser:parse-asd-to-tree (namestring file)))))
                  (assert tree)
                  (coalton/optional:from-some-or nil (mine/app/mine::%first-file-path tree)))))
         ;; No native source file exists: inspection only needs its pathname.
         (let ((source (first-source native)))
           (assert (string= "native.coal" (file-namestring source)))
           (assert (equal (namestring (uiop:pathname-directory-pathname source))
                          (coalton/optional:from-some-or
                           nil (parser:project-source-directory (namestring native))))))
         (setf worker parser::*project-worker*)
         (assert (equal (truename (first-source asd)) (truename (merge-pathnames "main.ct" asd)))))
       (assert (string= "mine-mode-smoke::main"
                        (mine/app/build:guess-entry-point (namestring asd) "mine-mode-smoke")))
       (assert (eq worker parser::*project-worker*))))
    (assert (not (miser-sys:process-alive-p worker)))
    (assert (not (find-package "MINE-MODE-PROJECT-DEFINITION")))))

(defun check-graphics-build (project output log)
  (let ((asd (merge-pathnames "mine-graphics-smoke.asd" project))
        (png (merge-pathnames "one pixel.png" project)))
    ;; An RGB (not RGBA) pixel exercises ImageFormat before delivery.
    (with-open-file (out png :direction ':output :element-type '(unsigned-byte 8))
      (write-sequence
       #(137 80 78 71 13 10 26 10 0 0 0 13 73 72 68 82 0 0 0 1 0 0 0 1 8 2 0 0 0
         144 119 83 222 0 0 0 12 73 68 65 84 120 156 99 16 84 50 6 0 0 174 0 103
         21 30 161 95 0 0 0 0 73 69 78 68 174 66 96 130)
       out))
    (alexandria:write-string-into-file
     "(asdf:defsystem \"mine-graphics-smoke\"
        :depends-on (\"coalton/graphics\") :components ((:file \"picture\")))" asd)
    ;; Open the library before saving, then use it again in a different
    ;; directory in the stripped app. No native addresses survive delivery.
    (alexandria:write-string-into-file
     (format nil
             "(defpackage #:mine-graphics-smoke
                (:use #:cl)
                (:local-nicknames (#:gfx #:coalton/graphics)))
              (in-package #:mine-graphics-smoke)
              (defparameter *picture* (gfx:load-image ~S))
              (defun main ()
                (assert (= (gfx:image-width *picture*) 1))
                (assert (= (gfx:image-height (gfx:load-image ~S)) 1))
                (let ((copy ~S))
                  (gfx:save-image! *picture* copy)
                  (assert (= (gfx:image-width (gfx:load-image copy)) 1)))
                (when (equal (miser-sys:getenv \"MINE_TEST_GRAPHICS\") \"window\")
                  (gfx:screen! 80 60)
                  (gfx:blit! *picture* 3 5)
                  (assert (= (gfx:pixel-at 3 5) (gfx:rgb 17 34 51)))
                  (gfx:animate! (lambda (dt) (assert (typep dt 'single-float)) (gfx:stop!)))
                  (assert (not (gfx:screen-open?)))))"
             (namestring png) (namestring png) (namestring (merge-pathnames "copy.png" project)))
     (merge-pathnames "picture.lisp" project))
    (let ((code (mine/app/build::%run-build
                 (namestring asd) (namestring output) (namestring log)
                 "mine-graphics-smoke::main" runtime:Release 3 nil #'identity)))
      (assert (eql 0 code) () "Graphics build failed: ~A" (uiop:read-file-string log)))
    (uiop:run-program (list (namestring output)) :error-output t)))

(defun check-builds ()
  ;; Both workers must compile the same source, not reuse the other mode's tape.
  (let* ((root (merge-pathnames
                (format nil "mine-build-~{~2,'0X~}/" (coerce (miser-sys:os-random-bytes 12) 'list))
                (uiop:temporary-directory)))
         (project (merge-pathnames "project files/" root))
         (dependency (merge-pathnames "library root/mine-mode-library.asd" root))
         (roots (list (namestring (uiop:pathname-directory-pathname dependency))))
         (asd (merge-pathnames "mine-mode-smoke.asd" project))
         (cache (miser-sys:getenv "XDG_CACHE_HOME"))
         (log (merge-pathnames "build.log" root))
         (output (merge-pathnames #+win32 "demo app.exe" #-win32 "demo app" root)))
    (ensure-directories-exist asd)
    (unwind-protect
         (progn
           (ensure-directories-exist dependency)
           (alexandria:write-string-into-file
            "(asdf:defsystem \"mine-mode-library\" :components ((:file \"helper\")))" dependency)
           ;; The reader can compile Lisp dependencies, but neither compiler
           ;; world should pick up a helper tape compiled without Coalton.
           (alexandria:write-string-into-file
            "(assert (eq #.(not (null (find-package \"COALTON\")))
                         (not (null (find-package \"COALTON\")))))"
            (merge-pathnames "helper.lisp" dependency))
           (alexandria:write-string-into-file
            "(assert (not (find-package \"MINE/APP/MINE\")))
             (defpackage #:mine-mode-project-definition)
             (write-line \"Project definition loaded\")
             (asdf:defsystem \"mine-mode-smoke\"
               :defsystem-depends-on (\"coalton-asdf\" \"mine-mode-library\")
               :description #.(file-namestring *load-truename*)
               :depends-on (\"coalton\") :components ((:ct-file \"main\")))" asd)
           (alexandria:write-string-into-file
            "(cl:defpackage #:mine-mode-smoke (:use #:coalton #:coalton-prelude))
             (cl:in-package #:mine-mode-smoke)
             (cl:assert (cl:notany #'cl:find-package
                          '(#:mine/app/mine #:mine/protocol/client #:mine/runtime/project)))
             (cl:defconstant +mode+ #+coalton-release \"Release mode\" #-coalton-release \"Dev mode\")
             (coalton-toplevel
               (declare main (Void -> Void))
               (define (main)
                 (lisp (-> Void) ()
                   (cl:write-line +mode+)
                   (cl:unless coalton-impl/entry:*compiler-metadata-stripped* (cl:write-line \"compiler\"))
                   (cl:values))))"
            (merge-pathnames "main.ct" project))
           (check-project-reader asd roots)
           ;; A user installing mine has none of the editor build's tapes.
           (setf (miser-sys:getenv "XDG_CACHE_HOME") (namestring (merge-pathnames "cache/" root)))
           (dolist (build (list (list runtime:Release 3) (list runtime:Development 3) (list runtime:Release 0)))
             (destructuring-bind (mode level) build
               (let ((code (mine/app/build::%run-build
                            (namestring asd) (namestring output) (namestring log)
                            "mine-mode-smoke::main" mode level roots #'identity)))
                 (assert (eql 0 code) () "Build failed: ~A" (uiop:read-file-string log)))
               (assert (equal (cons (runtime:compiler-mode-name mode) (when (< level 2) '("compiler")))
                              (uiop:run-program (list (namestring output)) :output ':lines)))
               (delete-file output)))
           (when (uiop:getenvp "MINE_TEST_GRAPHICS")
             (check-graphics-build project output log)))
      (setf (miser-sys:getenv "XDG_CACHE_HOME") cache)
      (uiop:delete-directory-tree root :validate t))))

(defun check-live-graphics (manager connection)
  (let ((id 20))
    (flet ((submit (code &optional coalton)
             (request connection (msg:ReqEval (msg:RequestId (incf id)) code
                                  (if coalton "COALTON-USER" "CL-USER") coalton)))
           (beam (code &optional (package "COALTON-USER"))
             (request connection (msg:ReqCompileString (msg:RequestId (incf id)) code
                                  "buffer://draw" package 0 0 coalton:True))))
      (submit "(coalton/graphics:screen! 120 90 :title \"Drawing\")" t)
      (submit "(coalton/graphics:clear! coalton/graphics:Black)
               (coalton/graphics:line! 1 2 30 2 (coalton/graphics:rgb 10 20 30))")
      (beam "(coalton-toplevel
               (declare paint (F32 -> Void))
               (define (paint _) (coalton/graphics:circle! 40 40 5 coalton/graphics:Red)))")
      (submit "(coalton/graphics:animate! paint)" t)
      (submit "(coalton/graphics:pause!) (coalton/graphics:step!)
               (assert (= (coalton/graphics:pixel-at 8 2) (coalton/graphics:rgb 10 20 30)))
               (assert (= (coalton/graphics:pixel-at 40 40) coalton/graphics:Red))")
      (beam "(coalton-toplevel
               (declare paint (F32 -> Void))
               (define (paint _)
                 (coalton/graphics:rectangle! 35 35 10 10 coalton/graphics:Blue)
                 (coalton/graphics:circle! 40 40 3 coalton/graphics:Green :outline True)))")
      (submit "(coalton/graphics:set-title! \"Repaint\") (coalton/graphics:step!)
               (assert (= (coalton/graphics:pixel-at 40 40) coalton/graphics:Blue))
               (assert (= (coalton/graphics:pixel-at 43 40) coalton/graphics:Green))
               (let ((started (miser-thread:make-semaphore)))
                 (coalton/graphics:animate!
                  (lambda (dt)
                    (declare (ignore dt))
                    (miser-thread:signal-semaphore started)
                    (coalton/graphics:clear! coalton/graphics:Yellow)
                    (error 'arithmetic-error)))
                 (assert (miser-thread:wait-on-semaphore started :timeout 5)))
               (assert (coalton/graphics:paused?))
               (assert (handler-case (coalton/graphics:step!) (arithmetic-error () t)))
               (assert (= (coalton/graphics:pixel-at 40 40) coalton/graphics:Blue))")
      ;; ANIMATE! has already returned. Interrupt the stuck frame without
      ;; restarting the worker or publishing the incomplete drawing.
      (submit "(let ((started (miser-thread:make-semaphore)))
                 (coalton/graphics:animate!
                  (lambda (dt)
                    (declare (ignore dt))
                    (coalton/graphics:clear! coalton/graphics:Yellow)
                    (miser-thread:signal-semaphore started)
                    (loop)))
                 (assert (miser-thread:wait-on-semaphore started :timeout 5)))")
      (assert (runtime:runtime-interrupt! manager))
      (submit "(assert (coalton/graphics:paused?))
               (assert (= (coalton/graphics:pixel-at 40 40) coalton/graphics:Blue))
               (coalton/graphics:stop!) (coalton/graphics:close!)
               (assert (handler-case (coalton/graphics:pixel-at 0 0) (coalton/graphics:screen-closed () t)))")
      ;; Step past the first tile. Beaming a new color function should
      ;; repaint it without another call to MAIN.
      (submit (format nil "(mine/runtime/asdf:beam-system \"fractal\" ~S)"
                      (namestring (asdf:system-source-file "fractal"))))
      (submit "(fractal:main)" t)
      (submit "(coalton/graphics:pause!) (coalton/graphics:step!)
               (coalton/graphics:pixel! 0 0 coalton/graphics:Black)")
      (beam "(coalton-toplevel
               (declare color (UFix * F64 -> gfx:Color))
               (define (color _ _) gfx:Yellow))" "FRACTAL")
      (submit "(coalton/graphics:step!)
               (assert (= (coalton/graphics:pixel-at 0 0) coalton/graphics:Yellow))
               (coalton/graphics:close!)"))))

(defun check-compiler (manager connection development-p)
  (let ((mode (request connection
                       (msg:ReqEval (msg:RequestId 4)
                        "(assert (equal (miser-sys:program-arguments) '(\"--runtime-server\")))
                         (values (coalton-impl/settings:coalton-release-p)
                                 (remove-if-not #'find-package
                                  '(#:mine/app/mine #:mine/runtime/project #:mine/pane/editor #:mine/bindings/terminal
                                    #:mine/bindings/process #:mine/protocol/client
                                    #:mine/protocol/lifecycle #:mine/protocol/messages #:mine/protocol/wire)))"
                        "CL-USER" coalton:False))))
    (assert (equal (if development-p '(:values ("NIL" "NIL")) '(:values ("T" "NIL"))) mode)))
  (flet ((beam (id text)
           (request connection (msg:ReqCompileString (msg:RequestId id) text
                                "buffer://mode" "COALTON-USER" 0 0 coalton:True)))
         (quick (id)
           (let ((reply (request connection (msg:ReqQuickResult (msg:RequestId id)
                                              "(mine-caller 41)" "COALTON-USER" coalton:True))))
             (assert (eq ':quick-result (first reply)))
             (getf (rest reply) ':values))))
    ;; Release mode can fold a scalar binding into its caller. Dev mode must
    ;; read the current binding even when only the binding is beamed again.
    (beam 5 "(coalton-toplevel
               (declare mine-offset Integer)
               (define mine-offset 1)
               (define (mine-caller x) (+ x mine-offset)))")
    (assert (equal '("42") (quick 6)))
    (when development-p
      (when (equal (uiop:getenvp "MINE_TEST_GRAPHICS") "window")
        (check-live-graphics manager connection))
      (beam 7 "(coalton-toplevel
                 (declare mine-offset Integer)
                 (define mine-offset 2))")
      (assert (equal '("43") (quick 8)))
      (check-builds)
      (assert (equal '("43") (quick 9)))
      (assert (equal '(:values ("NIL"))
                     (request connection
                              (msg:ReqEval (msg:RequestId 10)
                               "(find-package \"MINE-MODE-PROJECT-DEFINITION\")"
                               "CL-USER" coalton:False)))))))

;; REEXEC-PROGRAM normally gets the editor path from argv[0].
(let ((miser-sys:*command-line* (list (namestring (truename (first (miser-sys:program-arguments))))))
      (manager (runtime:runtime-manager-new)))
  (assert (eq runtime:Development (runtime:runtime-mode manager)))
  (dolist (mode (list runtime:Development runtime:Release))
    (runtime:runtime-set-mode! manager mode)
    (assert (runtime:runtime-start! manager))
    (let ((connection (runtime::%runtime-manager-connection manager)))
      (unwind-protect
           (progn
             (check-interruption manager connection)
             (check-compiler manager connection (eq mode runtime:Development))
             (check-editor-services connection)
             (check-jit connection))
        (runtime:runtime-stop! manager))
      (format t "~&Saved mine executable: ~A passed.~%" (runtime:compiler-mode-name mode)))))