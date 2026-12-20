;;;; executable.lisp -- Build the mine executable image.

(defpackage #:mine/app/executable
  (:use #:cl)
  (:export #:build))

(in-package #:mine/app/executable)

(defun %detect-version ()
  "Return a version string from the environment or git."
  (or (uiop:getenvp "MINE_VERSION")
      (ignore-errors
        (let ((hash (string-trim
                     '(#\Space #\Newline #\Return)
                     (with-output-to-string (s)
                       (uiop:run-program '("git" "rev-parse" "--short" "HEAD")
                                         :output s)))))
          (when (plusp (length hash))
            (format nil "[~A]" hash))))
      "[unknown-build]"))

(defun main ()
  (dolist (arg (miser-sys:program-arguments))
    (when (and (uiop:string-prefix-p "--" arg)
               (not (member arg '("--best-effort" "--setup" "--print-font-config") :test #'string=)))
      (format *error-output* "Unknown Mine option: ~A~%" arg)
      (miser-sys:exit :code 1)))
  (mine/runtime/asdf-setup:restore "release")
  (handler-bind
      ((error
         (lambda (c)
           (ignore-errors
             (with-open-file (f "mine-error.log"
                                :direction ':output
                                :if-exists ':supersede
                                :if-does-not-exist ':create)
               (format f "MINE ERROR: ~A~%~%Backtrace:~%" c)
               (miser-ext:backtrace :stream f :count 30)))
           (ignore-errors
             (mine/bindings/terminal:terminal-disable-raw-mode))
           (format t "~&MINE ERROR: ~A~%Written to mine-error.log~%" c)
           (miser-sys:exit :code 1))))
    (mine/app/mine:mine-main)))

(defconstant +block-size+ (* 1024 1024))
(defconstant +inflate-workers+ 8)

(defun %compress-world (world)
  (with-open-file (in world :element-type '(unsigned-byte 8))
    (loop :with buffer = (make-array +block-size+ :element-type '(unsigned-byte 8))
          :for n = (read-sequence buffer in)
          :while (plusp n)
          :collect (miser-deflate:deflate (if (= n +block-size+) buffer (subseq buffer 0 n))
                                          :format ':zlib))))

(defun %inflate-block (block buffer)
  (handler-case (miser-deflate:inflate block :format ':zlib :destination buffer)
    (error (condition) condition)))

(defun %inflate-world (blocks file)
  ;; Only the main thread writes the file. Join in source order and reuse
  ;; each buffer for the next block, bounding expanded data to 8 MiB.
  (let ((pending nil))
    (flet ((enqueue (buffer)
             (let ((thread (miser-thread:make-thread #'%inflate-block
                             :name "mine-inflate" :arguments (list (pop blocks) buffer))))
               (setf pending (nconc pending (list thread))))))
      (unwind-protect
           (progn
             (loop :repeat +inflate-workers+ :while blocks
                   :do (enqueue (make-array +block-size+ :element-type '(unsigned-byte 8))))
             (loop :while pending
                   :do (multiple-value-bind (buffer n) (miser-thread:join-thread (first pending))
                         (pop pending)
                         (when (typep buffer 'error)
                           (error buffer))
                         (write-sequence buffer file :end n)
                         (when blocks (enqueue buffer)))))
        (dolist (thread pending)
          (miser-thread:join-thread thread :default nil))))))

(defun %worker-launcher (world)
  "Capture a compressed world for use by a fresh child."
  (let ((blocks (%compress-world world)))
    (lambda (args)
      (with-open-stream (file (miser-sys:open-temporary-file :element-type '(unsigned-byte 8)))
        (%inflate-world blocks file)
        ;; RUN-WORLD requires the main thread alone and takes the open file.
        (miser-exe:run-world file :arguments args)))))

(defun %make-toplevel (development-world release-world)
  (let ((development (%worker-launcher development-world))
        (release (%worker-launcher release-world)))
    (lambda ()
      (let* ((args (miser-sys:program-arguments))
             (command (first args)))
        (cond
          ((equal command "--development") (funcall development (rest args)))
          ((equal command "--release") (funcall release (rest args)))
          ((equal command "--runtime-server") (funcall release args))
          (t
           ;; Children re-execute Mine; the editor needs neither payload.
           (setf development nil release nil)
           (main)))))))

(defun build (development-world release-world)
  (mine/runtime/image:prepare :release t)
  (mine/bindings/terminal:terminal-reset-for-image-save)
  (setf mine/version:*mine-version* (%detect-version))
  (miser-exe:save-executable #+win32 "mine.exe" #-win32 "mine"
                             :toplevel (%make-toplevel development-world release-world) :level 0))
