;;;; Standalone programs draw on the initial thread. An interactive host can
;;;; dispatch requests to that thread and drive the same loop one tick at a time.

(defpackage #:coalton/graphics/runtime
  (:use #:cl)
  (:local-nicknames (#:rl #:coalton/graphics/raylib))
  (:export
   #:*main-thread-p*
   #:*dispatch*
   #:*invoke-frame*
   #:tick
   #:+frame-rate+
   #:prepare-for-save
   #:on-main

   #:screen-closed
   #:open-screen
   #:set-title
   #:close-screen
   #:screen-open-p
   #:canvas
   #:read-input
   #:draw-frame
   #:present
   #:show

   #:animate
   #:pause
   #:paused-p
   #:resume
   #:step-frame
   #:stop

   #:load-image
   #:save-image))

(in-package #:coalton/graphics/runtime)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (define-condition screen-closed (error) ()
    (:documentation "Signaled when an operation requires a graphics window and none is open.")
    (:report (lambda (condition stream)
               (declare (ignore condition))
               (write-string "Open a graphics window with coalton/graphics:screen! first." stream)))))

(coalton:coalton-toplevel
  (coalton:repr :native screen-closed)
  (coalton:define-exception screen-closed
    "Signaled when an operation requires a graphics window and none is open."))

(defstruct screen
  front back dirty
  callback paused)

(defvar *screen* nil)
(defvar *drawing-frame* nil)
(defvar *main-thread-p* #+sb-thread #'sb-thread:main-thread-p #-sb-thread nil
  "Optional predicate identifying the thread that owns the graphics context.")
(defvar *dispatch* nil
  "Optional host function that runs a thunk on the window thread and returns all its values.")
(defvar *invoke-frame* #'funcall
  "Host hook for calling user drawing code, excluding frame setup, commit, and presentation.")

(defconstant +frame-rate+ 60
  "Target frames per second for presentation and the time base for STEP-FRAME.")

(defun dispatch (function)
  (let ((dispatcher *dispatch*))
    (unless dispatcher
      (error "Graphics must run on the initial thread."))
    (funcall dispatcher function)))

(defmacro on-main (form)
  "Evaluate FORM on the window thread, using the host dispatcher if necessary."
  ;; Avoid allocating a closure for each pixel inside a frame.
  `(if (or (null *main-thread-p*) (funcall *main-thread-p*))
       ,form
       (dispatch (lambda () ,form))))

(defun screen-open-p ()
  "Return true if a graphics window is open."
  (not (null *screen*)))

(defun current-screen ()
  (unless *screen*
    (error 'screen-closed))
  *screen*)

(defmacro read-input (form)
  "Evaluate FORM on the window thread, signaling SCREEN-CLOSED if there is no window."
  `(on-main (progn (current-screen) ,form)))

(defun canvas (&optional writing)
  "Return the image being drawn this frame, or the last completed image between frames.
Pass true for WRITING to mark changes made between frames for presentation."
  (let ((screen (current-screen)))
    (when (and writing (not *drawing-frame*))
      (setf (screen-dirty screen) t))
    (if *drawing-frame* (screen-back screen) (screen-front screen))))

(defun check-between-frames ()
  (when *drawing-frame*
    (error "This operation cannot be nested inside a graphics frame.")))

(defun close-screen ()
  "Stop the animation and close the window between frames. Do nothing if already closed."
  (check-between-frames)
  (when *screen*
    (setf *screen* nil)
    (rl:close-window))
  (values))

(defun prepare-for-save ()
  "Close any open window and unload raylib before saving a Lisp image."
  (close-screen)
  (rl:unload-library))

(uiop:register-image-dump-hook 'prepare-for-save)
#+sbcl
(pushnew 'prepare-for-save sb-ext:*save-hooks*)

(defun check-title (title)
  (when (find (code-char 0) title)
    (error "A window title cannot contain a null character.")))

(defun open-screen (width height title)
  "Replace any existing window with a black WIDTH by HEIGHT canvas titled TITLE."
  (check-between-frames)
  (check-title title)
  (let ((screen (make-screen :front (rl:make-image width height)
                             :back (rl:make-image width height))))
    (close-screen)
    (rl:open-window (screen-front screen) (if *dispatch* 0 +frame-rate+) title)
    (setf *screen* screen))
  (values))

(defun set-title (title)
  "Set the title of the current window without interrupting its animation."
  (current-screen)
  (check-title title)
  (rl:set-window-title title)
  (values))

(defun draw-frame (function &optional delta)
  "Call FUNCTION on a copy of the canvas, passing DELTA in seconds if supplied.
Keep the new drawing only if FUNCTION returns normally."
  (check-between-frames)
  (let* ((screen (current-screen))
         (*drawing-frame* t))
    (replace (rl:image-pixels (screen-back screen)) (rl:image-pixels (screen-front screen)))
    (if delta
        (funcall *invoke-frame* function delta)
        (funcall *invoke-frame* function))
    (rotatef (screen-front screen) (screen-back screen))
    (setf (screen-dirty screen) t))
  (values))

(defun present-frame ()
  (check-between-frames)
  (let ((screen (current-screen)))
    (rl:present (screen-front screen) (screen-dirty screen))
    (setf (screen-dirty screen) nil)
    (when (rl:window-should-close-p)
      (close-screen)))
  (values))

(defun present ()
  "Present one frame and poll events in a standalone application."
  (when *dispatch*
    (error "The graphics host already presents frames. Use coalton/graphics:animate! instead."))
  (present-frame))

(defun stop ()
  "Remove the frame callback. A standalone animation loop then exits and closes its window."
  (let ((screen (current-screen)))
    (setf (screen-callback screen) nil
          (screen-paused screen) nil))
  (values))

(defun animation ()
  (let ((callback (screen-callback (current-screen))))
    (unless callback
      (error "There is no animation. Start one with coalton/graphics:animate! first."))
    callback))

(defun paused-p ()
  "Return true if the current animation is paused."
  (and *screen* (screen-paused *screen*)))

(defun pause ()
  "Suspend the current animation without discarding its callback or canvas."
  (animation)
  (setf (screen-paused *screen*) t)
  (values))

(defun resume ()
  "Resume automatic calls to the current animation's frame callback."
  (animation)
  (when (paused-p)
    (rl:reset-frame-clock))
  (setf (screen-paused *screen*) nil)
  (values))

(defun step-frame ()
  "Advance the animation by one frame at +FRAME-RATE+ and leave it paused."
  (check-between-frames)
  (pause)
  (draw-frame (animation) (/ 1.0f0 +frame-rate+)))

(defun tick (&optional report-error)
  "Advance an active animation and present the canvas once.
If REPORT-ERROR is supplied, pause on a drawing error and call it with
the condition. Otherwise the error propagates to the caller."
  (when (and (screen-callback *screen*) (not (paused-p)))
    (let ((callback (animation))
          (delta (rl:frame-time)))
      (cond
        (report-error
         (handler-case (draw-frame callback delta)
           (serious-condition (condition)
             (setf (screen-callback *screen*) callback
                   (screen-paused *screen*) t)
             (funcall report-error condition))))
        (t (draw-frame callback delta)))))
  (present-frame))

(defun run-window (animating)
  (unless *dispatch*
    (unwind-protect
         (loop :while (and *screen* (or (not animating) (screen-callback *screen*)))
               :do (tick))
      (close-screen)))
  (values))

(defun show ()
  "Service the window until it closes, or return immediately if a host drives the loop."
  (check-between-frames)
  (current-screen)
  (run-window nil))

(defun animate (function)
  "Call FUNCTION each frame with elapsed seconds. A standalone caller runs
the loop until stopped or closed. An interactive host takes over the loop
and follows redefinitions of named functions."
  (check-between-frames)
  (check-type function function)
  (let* ((screen (current-screen))
         ;; Retain closures, but follow beamed redefinitions of named functions.
         (name (and *dispatch* (nth-value 2 (function-lambda-expression function)))))
    (rl:reset-frame-clock)
    (setf (screen-callback screen)
          (if (and name (symbolp name) (fboundp name) (eq function (fdefinition name)))
              name
              function)
          (screen-paused screen) nil))
  (run-window t))

(defun load-image (path)
  "Decode the file at PATH into a Lisp-owned image. No window is required."
  (check-type path string)
  (let* ((file (uiop:parse-native-namestring path))
         (extension (pathname-type file)))
    (unless (and (stringp extension) (plusp (length extension)))
      (error 'file-error :pathname path))
    (let ((bytes (alexandria:read-file-into-byte-vector file)))
      (on-main (rl:decode-image (concatenate 'string "." (string-downcase extension)) bytes)))))

(defun save-image (path &optional (image nil image-p))
  "Write IMAGE to the PNG file at PATH, replacing any existing file.
If IMAGE is omitted, capture the current canvas, including work in progress."
  (check-type path string)
  (let ((file (uiop:parse-native-namestring path)))
    (unless (string-equal (pathname-type file) "png")
      (error "Use a .png filename to save an image: ~S." path))
    ;; Capture the active buffer on its owner thread. Only the encoded bytes
    ;; cross back to the REPL thread for file I/O.
    (let ((bytes (on-main (rl:encode-png (if image-p image (canvas))))))
      (alexandria:write-byte-vector-into-file bytes file :if-exists ':supersede)))
  (values))
