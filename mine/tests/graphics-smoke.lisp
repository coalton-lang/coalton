;;; Exercise the same standalone program with SBCL and Miser, without the
;;; editor, its graphics host, or any previously loaded raylib library.

(require "asdf")
(load (merge-pathnames "../coalton-config.lisp" (uiop:pathname-directory-pathname *load-truename*)))
(let ((previous (find-package "GFX")))
  (asdf:load-system "lorenz")
  (asdf:test-system "ablate")
  (assert (eq previous (find-package "GFX"))))

(defpackage #:graphics-smoke
  (:use #:cl)
  (:local-nicknames (#:gfx #:coalton/graphics)))

(in-package #:graphics-smoke)

(defun check-clipping ()
  ;; A narrow glyph used to truncate to a zero-width bitmap in ImageResizeNN.
  (gfx:text! "i" 0 0 8 gfx:White)
  (assert (loop :for y :below 8 :thereis (= gfx:White (gfx:pixel-at 0 y))))
  (gfx:line! 0 0 40000 32768 gfx:Red)
  (assert (= gfx:Red (gfx:pixel-at 50 41)))
  ;; The clipped endpoint falls halfway between two rows. Traversing the
  ;; segment backwards must cover the same pixels, including ties.
  (gfx:line! 5 29 -3 33 gfx:Red)
  (gfx:line! -3 33 5 29 gfx:Green)
  (loop :for x :from 0 :for row :in '(32 31 31 30 30 29)
        :do (assert (= gfx:Green (gfx:pixel-at x row)))
            (assert (= gfx:Black (gfx:pixel-at x (1- row)))))
  (let ((far (ash 1 80)))
    (gfx:line! far far (- far) (- far) gfx:Green)
    (assert (= gfx:Green (gfx:pixel-at 37 37)))
    (gfx:rectangle! (- far) 4 (+ far 9) 8 gfx:Blue :outline t)
    (assert (= gfx:Blue (gfx:pixel-at 8 6)))
    (assert (/= gfx:Blue (gfx:pixel-at 0 6)))
    (gfx:circle! (+ far 5) 20 far gfx:Yellow :outline t)
    (assert (= gfx:Yellow (gfx:pixel-at 5 20)))
    (assert (/= gfx:Yellow (gfx:pixel-at 6 20)))))

(defun check-opacity (path)
  (let ((clear (gfx:rgba 0 0 0 0))
        (ink (gfx:rgba 0 0 255 128)))
    (gfx:clear! ink)
    (assert (= ink (gfx:pixel-at 79 59)))
    (gfx:clear! clear)
    (assert (= clear (gfx:pixel-at 79 59)))
    (gfx:pixel! 0 0 ink)
    (assert (= ink (gfx:pixel-at 0 0)))
    (gfx:save-screen! path)
    (gfx:clear! gfx:White)
    (gfx:blit! (gfx:load-image path) 0 0)
    (gfx:rectangle! 0 0 20 20 clear)
    (assert (= gfx:White (gfx:pixel-at 1 1)))
    ;; A line, an outline corner, and a circle center each blend exactly once.
    (gfx:line! 2 2 10 10 ink)
    (gfx:rectangle! 12 12 8 8 ink :outline t)
    (gfx:circle! 30 30 6 ink)
    (let ((blended (gfx:pixel-at 0 0)))
      (assert (/= blended gfx:White ink))
      (assert (= blended (gfx:pixel-at 5 5) (gfx:pixel-at 12 12) (gfx:pixel-at 30 30))))
    (gfx:pixel! 0 0 clear)
    (assert (= clear (gfx:pixel-at 0 0)))))

#+win32
(defun check-window-keys (user32)
  (let ((window (cffi:foreign-funcall-pointer
                 (coalton/graphics/raylib::entry-point "GetWindowHandle") () :pointer))
        (post (cffi:foreign-symbol-pointer "PostMessageW" :library user32)))
    (flet ((press (key scan-code)
             ;; WM_KEYDOWN carries the physical scan code in bits 16-23.
             (assert (plusp (cffi:foreign-funcall-pointer post (:convention :stdcall)
                              :pointer window :uint #x100 :uintptr key
                              :intptr (logior 1 (ash scan-code 16)) :int)))))
      (press #x1b #x01) ; Escape
      (press #x7b #x58)) ; F12
    (gfx:present!)
    (assert (gfx:screen-open?))
    (assert (gfx:key-pressed? gfx:KeyEscape))
    (assert (gfx:key-pressed? gfx:KeyF12))))

(let* ((mine (truename (merge-pathnames "../" (uiop:pathname-directory-pathname *load-truename*))))
       (cffi:*foreign-library-directories* (cons mine cffi:*foreign-library-directories*))
       ;; Load user32 first: both libraries export CloseWindow.
       #+win32 (user32 (cffi:load-foreign-library "user32.dll"))
       (frames 0))
  (assert (not (gfx:screen-open?)))
  (assert (handler-case (progn (gfx:key-released? (gfx:key #\=)) nil)
            (gfx:screen-closed () t)))
  (assert (coalton:coalton
            (coalton:catch (gfx:key-down? gfx:KeyEscape)
              ((coalton:the gfx:screen-closed coalton:_) coalton:True))))
  (uiop:with-temporary-file (:pathname png :type "png")
    (gfx:screen! 80 60 :title "Shapes")
    (unwind-protect
         (progn
           (check-clipping)
           (check-opacity (namestring png))
           (gfx:clear! gfx:Black)
           (assert (handler-case
                       (gfx:draw! (lambda () (gfx:clear! gfx:Red) (error 'arithmetic-error)))
                     (arithmetic-error () t)))
           (assert (= gfx:Black (gfx:pixel-at 0 0)))
           (gfx:draw!
            (lambda ()
              (gfx:rectangle! 2 3 9 7 gfx:Red)
              (gfx:rectangle! 2 3 9 7 gfx:Green :outline t)
              (gfx:circle! 25 15 5 gfx:Blue :outline t)
              (gfx:rectangle! 40 20 8 1 gfx:Yellow :outline t)
              ;; A save inside a frame sees the drawing in progress.
              (gfx:save-screen! (namestring png))))
           (gfx:set-title! "Saved")
           (assert (= gfx:Red (gfx:pixel-at 6 6)))
           (gfx:clear! gfx:White)
           (gfx:blit! (gfx:load-image (namestring png)) 0 0)
           (assert (= gfx:Red (gfx:pixel-at 6 6)))
           (assert (= gfx:Green (gfx:pixel-at 10 9)))
           (assert (= gfx:Black (gfx:pixel-at 11 9)))
           (assert (= gfx:Blue (gfx:pixel-at 30 15)))
           (assert (= gfx:Black (gfx:pixel-at 25 15)))
           (assert (= gfx:Yellow (gfx:pixel-at 40 20)))
           (assert (= gfx:Black (gfx:pixel-at 40 21))))
      (gfx:close!)))
  ;; Raylib selects its screenshot directory when the window opens.
  #+win32
  (uiop:with-temporary-file (:pathname marker :type "tmp")
    (let ((dir (uiop:ensure-directory-pathname (make-pathname :type nil :defaults marker))))
      (assert (nth-value 1 (ensure-directories-exist dir)))
      (unwind-protect
           (uiop:with-current-directory (dir)
             (gfx:screen! 80 60)
             (check-window-keys user32)
             (assert (null (uiop:directory-files dir))))
        (gfx:close!)
        (uiop:delete-directory-tree dir :validate t))))
  (gfx:screen! lorenz::window-width lorenz::window-height)
  (gfx:present!)
  (gfx:animate!
   (lambda (seconds)
     (assert (if (zerop frames) (zerop seconds) (plusp seconds)))
     (lorenz::draw seconds)
     ;; Check channel order and geometry across the struct-by-value ABI.
     (let ((color (gfx:rgb 17 34 51)))
       (gfx:rectangle! 2 3 8 5 color)
       (assert (= color (gfx:pixel-at 6 4))))
     (when (= (incf frames) 3)
       (gfx:stop!))))
  (assert (not (gfx:screen-open?)))
  (assert (zerop (coalton/graphics/raylib::%ready)))
  (assert (= 3 frames)))
