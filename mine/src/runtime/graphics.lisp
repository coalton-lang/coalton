;;;; Host the graphics loop on the worker's initial thread while the REPL runs.

(defpackage #:mine/runtime/graphics
  (:use #:cl)
  (:local-nicknames (#:rl #:coalton/graphics/raylib)
                    (#:rt #:coalton/graphics/runtime)
                    (#:mt #:miser-thread)
                    (#:queue #:miser-concurrency))
  (:export
   #:configure
   #:interrupt-frame
   #:call-with-host))

(in-package #:mine/runtime/graphics)

(defun configure ()
  "Configure executable-relative raylib lookup, the window thread check,
and graphics cleanup before saving a Lisp image."
  ;; Delivered programs keep this closure, but not the MINE/* packages.
  ;; Resolve the path anew after moving a program to another directory.
  (let ((file #+win32 "raylib-6.2.dll"
              #+darwin "libraylib.6.2.0.dylib"
              #+linux "libraylib.so.6.2.0"
              #-(or win32 darwin linux) nil))
    (setf rl:*library-source*
          (lambda ()
            (unless file (error "Unsupported desktop platform."))
            (let ((exe (miser-sys:executable-pathname)))
              (unless exe
                (error "Cannot locate the running executable."))
              (let* ((sibling (merge-pathnames file exe))
                     (library (probe-file sibling)))
                #+darwin
                (unless library
                  (setf library (probe-file (merge-pathnames (concatenate 'string "../Frameworks/" file) exe))))
                (unless library
                  (error "Graphics needs the raylib library at ~A. Keep it beside the executable." sibling))
                library)))))
  (setf rt:*main-thread-p* #'mt:main-thread-p)
  (pushnew 'rt:prepare-for-save miser-exe:*save-hooks*))

(defvar *requests* nil)
(defvar *host-lock* (mt:make-mutex :name "Graphics host"))
(defvar *requester* nil)
(defvar *active-frame* nil)

(defun invoke-frame (function &rest arguments)
  ;; A fresh token identifies this invocation, even when consecutive frames
  ;; call the same function. Never interrupt a buffer swap or native present.
  (mt:without-interrupts
    (unwind-protect
         (progn
           (mt:with-mutex (*host-lock*)
             (setf *active-frame* (list *requester*)))
           (mt:with-local-interrupts
             (apply function arguments)))
      (mt:with-mutex (*host-lock*)
        (setf *active-frame* nil)))))

(defun interrupt-frame (&optional requester)
  "Interrupt the current drawing callback if it belongs to REQUESTER.
Without a requester, target an automatic animation frame."
  (let ((frame (mt:with-mutex (*host-lock*) *active-frame*)))
    (when (and frame (eq requester (car frame)))
      (mt:interrupt-thread
       (mt:main-thread)
       (lambda ()
         (when (eq frame *active-frame*)
           (error 'miser-sys:interactive-interrupt)))))))

(defun request (function)
  (let ((reply (queue:make-mailbox)))
    (mt:with-mutex (*host-lock*)
      (unless *requests*
        (error "The graphics host has stopped."))
      (queue:send-message *requests* (list reply mt:*current-thread* function)))
    (let ((result (queue:receive-message reply)))
      (when (typep result 'serious-condition)
        (error result))
      (values-list result))))

(defun report-animation-error (condition)
  (format *error-output* "~&;; Animation paused: ~A~%;; Use (coalton/graphics:step!) to retry or (coalton/graphics:resume!) to continue.~%"
          condition)
  (finish-output *error-output*))

(defun serve-graphics (inbox)
  ;; Wait for commands *or* the next frame. Sleeping inside PRESENT
  ;; would make a REPL loop drawing N pixels take N frames.
  (loop :with deadline := 0
        :with period := (round internal-time-units-per-second rt:+frame-rate+)
        :for remaining := (- deadline (get-internal-real-time))
        :for task := (cond
                       ((not (rt:screen-open-p)) (queue:receive-message inbox))
                       ((plusp remaining)
                        (queue:receive-message inbox :timeout (/ remaining internal-time-units-per-second)))
                       (t (queue:receive-message-no-hang inbox)))
        :until (eq task ':quit)
        :do (when task
              (destructuring-bind (reply *requester* function) task
                (queue:send-message
                 reply
                 (handler-case (multiple-value-list (funcall function))
                   (serious-condition (condition) condition)))))
            (when (and (rt:screen-open-p) (>= (get-internal-real-time) deadline))
              (setf deadline (+ (get-internal-real-time) period))
              (rt:tick #'report-animation-error))))

(defun call-with-host (serve)
  "Run SERVE on a helper thread while the initial thread handles graphics
requests and animation frames. Close the window when SERVE exits."
  (unless (mt:main-thread-p)
    (error "The graphics host must run on the initial thread."))
  (configure)
  (let ((inbox (queue:make-mailbox :name "Graphics requests"))
        (rt:*invoke-frame* #'invoke-frame))
    (mt:with-mutex (*host-lock*)
      (when *requests* (error "A graphics host is already active."))
      (setf *requests* inbox
            rt:*dispatch* #'request))
    (unwind-protect
         (let ((server (mt:make-thread
                        (lambda ()
                          (unwind-protect (funcall serve)
                            (queue:send-message inbox ':quit)))
                        :name "mine-runtime-listener")))
           (serve-graphics inbox)
           (mt:join-thread server))
      (mt:with-mutex (*host-lock*)
        (setf *requests* nil rt:*dispatch* nil))
      (dolist (task (queue:receive-pending-messages inbox))
        (unless (eq task ':quit)
          (queue:send-message (car task) (make-condition 'rt:screen-closed))))
      (rt:close-screen))))
