;;;; The desktop backend. Only the window thread enters raylib.

(defpackage #:coalton/graphics/raylib
  (:use #:cl)
  (:local-nicknames (#:ffi #:cffi))
  (:export
   #:*library-source*
   #:unload-library

   #:image
   #:make-image
   #:image-width
   #:image-height
   #:image-pixels
   #:clear-image
   #:decode-image
   #:encode-png
   #:blit
   #:line
   #:rectangle
   #:circle
   #:text

   #:open-window
   #:set-window-title
   #:close-window
   #:window-should-close-p
   #:present
   #:frame-time
   #:reset-frame-clock

   #:key-down-p
   #:key-pressed-p
   #:key-released-p
   #:mouse-down-p
   #:mouse-pressed-p
   #:mouse-released-p
   #:mouse-x
   #:mouse-y
   #:mouse-wheel))

(in-package #:coalton/graphics/raylib)

(ffi:define-foreign-library raylib
  (:windows (:or "raylib-6.2.dll" "raylib.dll"))
  (:darwin (:or "libraylib.6.2.0.dylib" "libraylib.620.dylib" "libraylib.dylib"))
  (:unix (:or "libraylib.so.6.2.0" "libraylib.so.620" "libraylib.so")))

(defvar *library-source* (constantly 'raylib)
  "A function of no arguments that returns a CFFI library designator for raylib.")

(defvar *library* nil)
#+(and sbcl win32)
(defvar *module* nil)
(defvar *entry-points* (make-hash-table :test #'equal))
#+sbcl
(defvar *struct-calls* (make-hash-table :test #'eq))

(ffi:defcstruct (color :class packed-color)
  (red :uint8) (green :uint8) (blue :uint8) (alpha :uint8))

(defmethod ffi:translate-into-foreign-memory ((rgba integer) (type packed-color) pointer)
  (setf (ffi:mem-ref pointer ':uint32) rgba))

;; Keep the C struct ABI, but compile the transfers for our fixed layouts.
;; These private structs always travel as complete plists of scalar fields.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defmethod ffi:expand-into-foreign-memory (rgba (type packed-color) pointer)
    `(setf (ffi:mem-ref ,pointer ':uint32) ,rgba))

  (defun expand-struct-read (pointer type)
    (let ((slots (ffi:foreign-slot-names type)))
      `(ffi:with-foreign-slots (,slots ,pointer ,type)
         (list ,@(loop :for slot :in slots :append `(',slot ,slot))))))

  (defun expand-struct-write (value pointer type)
    (let ((slots (ffi:foreign-slot-names type))
          (object (gensym)))
      `(let ((,object ,value))
         (ffi:with-foreign-slots (,slots ,pointer ,type)
           (setf ,@(loop :for slot :in slots :append `(,slot (getf ,object ',slot)))))))))

(defmacro define-value-struct (name &body fields)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (ffi:defcstruct (,name :class ,name) ,@fields)
     (defmethod ffi:expand-from-foreign (pointer (type ,name))
       (expand-struct-read pointer '(:struct ,name)))
     (defmethod ffi:expand-into-foreign-memory (value (type ,name) pointer)
       (expand-struct-write value pointer '(:struct ,name)))))

(define-value-struct native-image
  (data :pointer) (width :int) (height :int) (mipmaps :int) (pixel-format :int))

(define-value-struct texture
  (id :unsigned-int) (width :int) (height :int) (mipmaps :int) (pixel-format :int))

(define-value-struct vector2
  (x :float) (y :float))

(defun position-vector (x y)
  (list 'x (float x 1.0f0) 'y (float y 1.0f0)))

(defun lookup-entry-point (name)
  ;; CFFI on SBCL searches every loaded DLL, even with :library. In
  ;; particular, user32's CloseWindow minimizes a window instead of
  ;; releasing raylib's window and graphics context.
  #+(and sbcl win32)
  (let ((address (ffi:foreign-funcall ("GetProcAddress" :convention :stdcall)
                   :pointer *module*
                   (:string :encoding :ascii) name
                   :pointer)))
    (unless (ffi:null-pointer-p address) address))
  #-(and sbcl win32)
  (ffi:foreign-symbol-pointer name :library *library*))

(defun entry-point (name)
  (let ((cached (gethash name *entry-points*)))
    (when cached
      (return-from entry-point cached)))
  (let ((address (lookup-entry-point name)))
    (unless address
      (error "Missing raylib 6.2 function ~A." name))
    (setf (gethash name *entry-points*) address)))

;; Resolve calls, including those with structs by value, in the library we
;; loaded. Do not depend on a global C symbol of the same name.
(defmacro define-call (name symbol result &rest types)
  (let* ((docstring (when (stringp (first types)) (pop types)))
         (args (loop :repeat (length types) :collect (gensym)))
         (body `(,@(when docstring (list docstring))
                 (ffi:foreign-funcall-pointer (entry-point ,symbol) ()
                   ,@(mapcan #'list types args) ,result))))
    `(progn
       #+sbcl
       ,@(when (some (lambda (type) (and (consp type) (eq (first type) ':struct)))
                     (cons result types))
           `((setf (gethash ',name *struct-calls*) '(lambda ,args ,@body))))
       (defun ,name ,args ,@body))))

(define-call %log-level "SetTraceLogLevel" :void :int)
(define-call %config-flags "SetConfigFlags" :void :unsigned-int)
(define-call %init-window "InitWindow" :void :int :int :pointer)
(define-call %set-window-title "SetWindowTitle" :void :pointer)
(define-call %ready "IsWindowReady" :uint8)
(define-call %screen-width "GetScreenWidth" :int)
(define-call %screen-height "GetScreenHeight" :int)
(define-call %close-window "CloseWindow" :void)
(define-call %should-close "WindowShouldClose" :uint8)
(define-call %set-exit-key "SetExitKey" :void :int)
(define-call %begin "BeginDrawing" :void)
(define-call %flush "rlDrawRenderBatchActive" :void)
(define-call %swap-buffers "SwapScreenBuffer" :void)
(define-call %get-time "GetTime" :double)
(define-call %wait-time "WaitTime" :void :double)
(define-call %poll-events "PollInputEvents" :void)
(define-call %clear "ClearBackground" :void (:struct color))
(define-call %texture "LoadTextureFromImage" (:struct texture) (:struct native-image))
(define-call %valid-texture "IsTextureValid" :uint8 (:struct texture))
(define-call %update "UpdateTexture" :void (:struct texture) :pointer)
(define-call %draw "DrawTextureEx" :void (:struct texture) (:struct vector2) :float :float (:struct color))
(define-call %unload-texture "UnloadTexture" :void (:struct texture))
(define-call %load-image "LoadImageFromMemory" (:struct native-image) :pointer :pointer :int)
(define-call %export-image "ExportImageToMemory" :pointer (:struct native-image) (:string :encoding :ascii) :pointer)
(define-call %mem-free "MemFree" :void :pointer)
(define-call %valid-image "IsImageValid" :uint8 (:struct native-image))
(define-call %format-image "ImageFormat" :void :pointer :int)
(define-call %unload-image "UnloadImage" :void (:struct native-image))
(define-call %blit "ImageDrawImage" :void :pointer (:struct native-image) :int :int (:struct color))
(define-call %rectangle "ImageDrawRectangle" :void :pointer :int :int :int :int (:struct color))
(define-call %circle "ImageDrawCircle" :void :pointer :int :int :int (:struct color))
(define-call %circle-lines "ImageDrawCircleLines" :void :pointer :int :int :int (:struct color))
(define-call %image-text "ImageText" (:struct native-image) :pointer :int (:struct color))
(define-call %draw-image "ImageDrawImageEx" :void :pointer (:struct native-image) (:struct vector2)
  :float :float (:struct color))
(define-call %key-down "IsKeyDown" :uint8 :int)
(define-call %key-pressed "IsKeyPressed" :uint8 :int)
(define-call %key-released "IsKeyReleased" :uint8 :int)
(define-call %mouse-down "IsMouseButtonDown" :uint8 :int)
(define-call %mouse-pressed "IsMouseButtonPressed" :uint8 :int)
(define-call %mouse-released "IsMouseButtonReleased" :uint8 :int)
(define-call %mouse-x "GetMouseX" :int)
(define-call %mouse-y "GetMouseY" :int)
(define-call mouse-wheel "GetMouseWheelMove" :float
  "Return this frame's signed scroll delta on the axis with the greater absolute movement.")

(defun unload-library ()
  "Discard cached function pointers and unload raylib after closing the window."
  (when *library*
    (clrhash *entry-points*)
    (ffi:close-foreign-library *library*)
    #+(and sbcl win32)
    (setf *module* nil)
    (setf *library* nil)
    ;; CFFI/libffi caches a malloc'd call interface at each struct-by-value
    ;; call site. Rebuild those sites cold: a fresh DLL address alone is
    ;; insufficient when the Lisp image starts in another process.
    #+sbcl
    (maphash #'compile *struct-calls*)))

(defun ensure-library ()
  (unless (and *library* (ffi:foreign-library-loaded-p *library*))
    (unless (member ':little-endian *features*)
      (error "The packed graphics canvas requires a little-endian host."))
    (unload-library)
    (setf *library* (ffi:load-foreign-library (funcall *library-source*)))
    #+(and sbcl win32)
    ;; Resolve once, while a relative library name still refers to the
    ;; directory where it was loaded. The application may change directories.
    (let ((path (uiop:native-namestring (ffi:foreign-library-pathname *library*))))
      (setf *module* (ffi:foreign-funcall ("GetModuleHandleW" :convention :stdcall)
                       (:string :encoding :utf-16le) path
                       :pointer))
      (when (ffi:null-pointer-p *module*)
        (unload-library)
        (error "Cannot locate the loaded raylib module ~A." path)))
    ;; An embedding application may use stdout as a protocol stream.
    (%log-level 7)))

(defconstant +rgba8+ 7) ; PIXELFORMAT_UNCOMPRESSED_R8G8B8A8
(defconstant +white+ #xffffffff)
(defconstant +black+ #xff000000)

(defstruct (image (:constructor %make-image (width height pixels)))
  "A Lisp-owned array of RGBA pixels with fixed dimensions."
  (width 0 :type (unsigned-byte 31) :read-only t)
  (height 0 :type (unsigned-byte 31) :read-only t)
  (pixels (make-array 0 :element-type '(unsigned-byte 32))
          :type (simple-array (unsigned-byte 32) (*)) :read-only t))

(setf (documentation 'image-width 'function) "Return the width of the image in pixels."
      (documentation 'image-height 'function) "Return the height of the image in pixels."
      (documentation 'image-pixels 'function)
      "Return the image's mutable row-major vector of 32-bit pixels, with red in the low byte.")

(defun make-image (width height)
  "Allocate a WIDTH by HEIGHT image filled with opaque black."
  (check-type width (integer 1 #x7fffffff))
  (check-type height (integer 1 #x7fffffff))
  (when (> (* width height) (floor #x7fffffff 4))
    (error "Image exceeds raylib's signed byte count."))
  (%make-image width height
               (make-array (* width height) :element-type '(unsigned-byte 32)
                                            :initial-element +black+)))

(defun clear-image (image color)
  "Replace the active pixels of IMAGE with COLOR, including its alpha."
  ;; REPLACE copies packed words in bulk even on Lisps where FILL walks
  ;; the vector one element at a time. Double the filled prefix each pass.
  (let* ((pixels (image-pixels image))
         (count (* (image-width image) (image-height image)))
         (prefix (min 64 count)))
    (fill pixels color :end prefix)
    (loop :for n := prefix :then (+ n n)
          :while (< n count)
          :do (replace pixels pixels :start1 n :end1 count :end2 n))))

;; Raylib borrows the Lisp pixels for the call. Do not unload this Image.
(defmacro with-image ((pointer image) &body body)
  (let ((pixels (gensym)) (object (gensym)))
    `(let ((,object ,image))
       (ffi:with-pointer-to-vector-data (,pixels (image-pixels ,object))
         (ffi:with-foreign-object (,pointer '(:struct native-image))
           (ffi:with-foreign-slots ((data width height mipmaps pixel-format) ,pointer (:struct native-image))
             (setf data ,pixels
                   width (image-width ,object)
                   height (image-height ,object)
                   mipmaps 1
                   pixel-format +rgba8+))
           ,@body)))))

(defun blit (image source x y)
  "Draw SOURCE onto IMAGE with the top left of SOURCE at (X, Y)."
  (when (and (< (- (image-width source)) x (image-width image))
             (< (- (image-height source)) y (image-height image)))
    (with-image (src source)
      (with-image (dst image)
        (%blit dst (ffi:mem-ref src '(:struct native-image)) x y +white+)))))

(defvar *scratch-pixels* nil)

(defun draw-shape (image color left top right bottom draw)
  ;; Raylib's image primitives replace pixels, sometimes visiting a pixel
  ;; more than once. Composite a translucent shape just once, like a blit.
  (let* ((x (max 0 left))
         (y (max 0 top))
         (width (- (min (image-width image) (1+ right)) x))
         (height (- (min (image-height image) (1+ bottom)) y))
         (alpha (ash color -24)))
    (when (and (plusp width) (plusp height) (plusp alpha))
      (cond
        ((= alpha 255) (funcall draw image 0 0))
        (t
         (let ((count (* width height)))
           (when (< (length *scratch-pixels*) count)
             (setf *scratch-pixels* (make-array count :element-type '(unsigned-byte 32))))
           (let ((layer (%make-image width height *scratch-pixels*)))
             (clear-image layer 0)
             (funcall draw layer x y)
             (blit image layer x y))))))))

(defun draw-line (image x1 y1 x2 y2 color)
  ;; Walk only the visible major-axis interval. Interpolate from the original
  ;; endpoints: raylib's 16.16 slope overflows even for modest plot zooms.
  (let ((steep (> (abs (- y2 y1)) (abs (- x2 x1))))
        (width (image-width image))
        (height (image-height image))
        (pixels (image-pixels image)))
    (when steep
      (rotatef x1 y1)
      (rotatef x2 y2))
    (when (> x1 x2)
      (rotatef x1 x2)
      (rotatef y1 y2))
    (let* ((dx (if (= x1 x2) 1 (- x2 x1)))
           (dy (- y2 y1))
           (start (if (minusp x1) 0 x1))
           (size (if steep height width))
           (end (if (< x2 size) x2 (1- size)))
           (limit (if steep width height)))
      (when (or (> start end)
                (and (minusp y1) (minusp y2))
                (and (>= y1 limit) (>= y2 limit)))
        (return-from draw-line))
      ;; Round once at the clipped start, carrying the remainder so that
      ;; clipping and reversing a line never change which way ties round.
      (multiple-value-bind (y remainder)
          (floor (+ (* (- start x1) dy) (ash dx -1)) dx)
        (incf y y1)
        (loop :for x :from start :to end
              :when (and (<= 0 y) (< y limit))
                :do (let ((index (if steep (+ y (* x width)) (+ x (* y width)))))
                      (setf (aref pixels index) color))
              :do (incf remainder dy)
                  (cond
                    ((minusp remainder) (decf y) (incf remainder dx))
                    ((>= remainder dx) (incf y) (decf remainder dx))))))))

(defun line (image x1 y1 x2 y2 color)
  "Draw a line in IMAGE from (X1, Y1) to (X2, Y2) in COLOR."
  (if (= (ash color -24) 255)
      (draw-line image x1 y1 x2 y2 color)
      (draw-shape image color (min x1 x2) (min y1 y2) (max x1 x2) (max y1 y2)
                  (lambda (target dx dy)
                    (draw-line target (- x1 dx) (- y1 dy) (- x2 dx) (- y2 dy) color)))))

(defun span (image y left right color)
  "Draw a clipped horizontal span with inclusive endpoints on row Y."
  (let* ((width (image-width image))
         (start (+ (* y width) (max 0 left)))
         (end (+ (* y width) (min width (1+ right)))))
    (when (< start end)
      (fill (image-pixels image) color :start start :end end))))

(defun rectangle (image x y width height color outline)
  "Draw a rectangle at (X, Y) in IMAGE. If OUTLINE is true, draw only the one-pixel border."
  ;; Clip the original edges separately, not the outline of the intersection.
  (flet ((box (x y w h)
           (let ((left (max 0 x)) (top (max 0 y))
                 (right (min (image-width image) (+ x w)))
                 (bottom (min (image-height image) (+ y h))))
             (draw-shape image color left top (1- right) (1- bottom)
                         (lambda (target dx dy)
                           (with-image (p target)
                             (%rectangle p (- left dx) (- top dy) (- right left) (- bottom top) color)))))))
    (cond
      ((and outline (> width 2) (> height 2))
       (box x y width 1)
       (box x (+ y height -1) width 1)
       (box x (1+ y) 1 (- height 2))
       (box (+ x width -1) (1+ y) 1 (- height 2)))
      (t (box x y width height)))))

(defun draw-large-circle (image x y radius color outline)
  ;; Raylib walks the radius. For a disk larger than the canvas, intersect
  ;; each visible row with the outer disk and, for an outline, the inner one.
  (let ((squared (* radius radius))
        (inner-squared (expt (1- radius) 2)))
    (loop :for row :from (max 0 (- y radius)) :to (min (+ y radius) (1- (image-height image)))
          :for dy2 := (expt (- row y) 2)
          :for outer := (isqrt (- squared dy2))
          :do (cond
                ((and outline (<= dy2 inner-squared))
                 (let ((inner (isqrt (- inner-squared dy2))))
                   (span image row (- x outer) (- x inner 1) color)
                   (span image row (+ x inner 1) (+ x outer) color)))
                (t (span image row (- x outer) (+ x outer) color))))))

(defun circle (image x y radius color outline)
  "Draw a circle centered at (X, Y) in IMAGE. If OUTLINE is true, draw only the circumference."
  (flet ((draw (target dx dy)
           (cond
             ((> radius (max (image-width image) (image-height image)))
              (draw-large-circle target (- x dx) (- y dy) radius color outline))
             (t
              (with-image (p target)
                (if outline
                    (%circle-lines p (- x dx) (- y dy) radius color)
                    (%circle p (- x dx) (- y dy) radius color)))))))
    (draw-shape image color (- x radius) (- y radius) (+ x radius) (+ y radius) #'draw)))

(defconstant +font-size+ 10)

(defun text (image string x y size color)
  "Draw STRING at (X, Y) in IMAGE using the default font at SIZE pixels."
  (check-type string string)
  (check-type size (integer 1 #x7fffffff))
  (when (find (code-char 0) string)
    (error "Graphics text cannot contain a null character."))
  ;; ImageDrawText resizes a temporary bitmap and can divide by zero for
  ;; narrow glyphs. Rasterize at the font's native size, then scale directly
  ;; into the destination, without allocating an enlarged image.
  (loop :for line :in (uiop:split-string string :separator '(#\Newline))
        :for top := y :then (+ top size (floor size 2))
        :while (< top (image-height image))
        :when (and (plusp (length line)) (< x (image-width image))
                   (plusp (+ top size)) (plusp (+ x (* size (length line)))))
          ;; The widest glyph, including spacing, fits in a square cell.
          ;; Leave room for the destination offset in raylib's signed bounds.
          :do (when (or (> (* +font-size+ +font-size+ 4 (length line)) #x7fffffff)
                        (> (* size (length line)) #x3fffffff))
                (error "Text exceeds raylib's raster dimensions."))
              (ffi:with-foreign-string (s line :encoding ':utf-8)
                (let ((source (%image-text s +font-size+ +white+)))
                  (unwind-protect
                       (progn
                         (when (zerop (%valid-image source))
                           (error "Raylib could not render the text."))
                         (with-image (p image)
                           (%draw-image p source (position-vector x top) 0.0f0
                                        (/ (float size 1.0f0) +font-size+) color)))
                    (%unload-image source))))))

(defun copy-from-foreign (vector source byte-count)
  (ffi:with-pointer-to-vector-data (dest vector)
    (ffi:foreign-funcall "memcpy" :pointer dest :pointer source :size byte-count :pointer))
  vector)

(defun decode-image (extension bytes)
  "Decode BYTES into a Lisp-owned RGBA image. EXTENSION includes the leading dot."
  (ensure-library)
  (let ((source (ffi:with-foreign-string (type extension :encoding ':utf-8)
                  (ffi:with-pointer-to-vector-data (data bytes)
                    (%load-image type data (length bytes))))))
    (unwind-protect
         (progn
           (when (zerop (%valid-image source))
             (error "Raylib could not decode the ~A image." extension))
           (unless (= (getf source 'pixel-format) +rgba8+)
             ;; ImageFormat may replace the allocation freed by UnloadImage.
             (ffi:with-foreign-object (p '(:struct native-image))
               (setf (ffi:mem-ref p '(:struct native-image)) source)
               (%format-image p +rgba8+)
               (setf source (ffi:mem-ref p '(:struct native-image))))
             (unless (and (plusp (%valid-image source))
                          (= (getf source 'pixel-format) +rgba8+))
               (error "Raylib could not convert the image to RGBA.")))
           (let* ((image (make-image (getf source 'width) (getf source 'height)))
                  (pixels (image-pixels image)))
             (copy-from-foreign pixels (getf source 'data) (* 4 (length pixels)))
             image))
      (%unload-image source))))

(defun encode-png (image)
  "Return a fresh byte vector containing IMAGE encoded as a PNG."
  (ensure-library)
  (ffi:with-foreign-object (size ':int)
    (let ((data (with-image (p image)
                  (%export-image (ffi:mem-ref p '(:struct native-image)) ".png" size))))
      (when (ffi:null-pointer-p data)
        (error "Raylib could not encode the image as PNG."))
      (unwind-protect
           (let ((count (ffi:mem-ref size ':int)))
             (unless (plusp count)
               (error "Raylib returned an invalid PNG size: ~D." count))
             (copy-from-foreign (make-array count :element-type '(unsigned-byte 8)) data count))
        (%mem-free data)))))

(defvar *texture* nil)
(defvar *title* nil)
(defvar *origin* (position-vector 0 0))
(defvar *scale* 1.0f0)
(defvar *frame-period* 0.0d0)
(defvar *frame-start* 0.0d0)
(defvar *frame-time* 0.0f0)

(defun fit-canvas (image)
  ;; GLFW can reduce the window to the monitor's work area. GetScreenWidth
  ;; and GetScreenHeight use the same logical units as the mouse, not DPI pixels.
  (let ((width (%screen-width))
        (height (%screen-height)))
    (when (and (plusp width) (plusp height))
      (setf *scale* (min 1.0f0
                         (/ (float width 1.0f0) (image-width image))
                         (/ (float height 1.0f0) (image-height image)))
            (getf *origin* 'x) (fround (- width (* *scale* (image-width image))) 2)
            (getf *origin* 'y) (fround (- height (* *scale* (image-height image))) 2)))))

(defun mouse-x ()
  "Return the mouse position in canvas pixels relative to the left edge."
  (values (floor (- (%mouse-x) (getf *origin* 'x)) *scale*)))

(defun mouse-y ()
  "Return the mouse position in canvas pixels relative to the top edge."
  (values (floor (- (%mouse-y) (getf *origin* 'y)) *scale*)))

(defun reset-frame-clock ()
  "Start measuring elapsed time now, with no previous frame."
  (setf *frame-start* (%get-time)
        *frame-time* 0.0f0))

;; Both InitWindow and SetWindowTitle retain the pointer until the next
;; title change or CloseWindow.
(defun set-window-title (title)
  "Replace the title of the open window without changing its contents."
  (let ((pointer (ffi:foreign-string-alloc title :encoding ':utf-8)))
    (unwind-protect
         (progn
           (%set-window-title pointer)
           (rotatef pointer *title*))
      (ffi:foreign-string-free pointer))))

(defun release-window ()
  (unwind-protect
       (when (plusp (%ready)) (%close-window))
    (ffi:foreign-string-free *title*)
    (setf *title* nil *texture* nil *scratch-pixels* nil)))

(defun open-window (image fps title)
  "Open a window titled TITLE and create its display texture from IMAGE.
Set FPS to zero when the host controls the frame rate."
  (ensure-library)
  (let ((ready nil)
        (empty (zerop (length title))))
    ;; InitWindow ignores an empty title and may reuse a previous pointer.
    (setf *title* (ffi:foreign-string-alloc (if empty " " title) :encoding ':utf-8))
    (unwind-protect
         (progn
           ;; FLAG_WINDOW_ALWAYS_RUN keeps a minimized window from blocking
           ;; the host's request queue inside PollInputEvents.
           (%config-flags #x100)
           (%init-window (image-width image) (image-height image) *title*)
           (when (zerop (%ready))
             (error "Raylib could not open a graphics window. Check the display and graphics driver."))
           ;; InitWindow resets the exit key to Escape. KEY_NULL leaves it to the program.
           (%set-exit-key 0)
           (when empty (set-window-title title))
           (with-image (p image)
             (setf *texture* (%texture (ffi:mem-ref p '(:struct native-image)))))
           (when (zerop (%valid-texture *texture*))
             (error "Raylib could not create the screen texture."))
           (fit-canvas image)
           (reset-frame-clock)
           (setf *frame-period* (if (plusp fps) (/ 1.0d0 fps) 0.0d0)
                 ready t))
      (unless ready (release-window)))))

(defun close-window ()
  "Release the display texture, window, and title without freeing the Lisp image."
  (when *texture*
    (unwind-protect
         (%unload-texture *texture*)
      (release-window))))

(defun frame-time ()
  "Return the duration of the last completed frame in seconds."
  *frame-time*)

(defun finish-frame ()
  ;; Raylib 6.2 hardcodes a screenshot on F12 in EndDrawing. Drive the
  ;; frame explicitly so the key stays available without any file I/O.
  (%flush)
  (%swap-buffers)
  (let* ((now (%get-time))
         (remaining (- (+ *frame-start* *frame-period*) now)))
    (when (plusp remaining)
      (%wait-time remaining)
      (setf now (%get-time)))
    (setf *frame-time* (coerce (- now *frame-start*) 'single-float)
          *frame-start* now))
  (%poll-events))

(defun present (image dirty)
  "Upload IMAGE if DIRTY is true, display the texture, and poll window events."
  (when dirty
    (ffi:with-pointer-to-vector-data (pixels (image-pixels image))
      (%update *texture* pixels)))
  (fit-canvas image)
  (%begin)
  (unwind-protect
       (progn
         (%clear +black+)
         (%draw *texture* *origin* 0.0f0 *scale* +white+))
    (finish-frame)))

(defun window-should-close-p ()
  "Return true if the window has received a close request."
  (plusp (%should-close)))

(defun key-down-p (key)
  "Return true while the key with raylib code KEY is held down."
  (check-type key (integer 0 511))
  (plusp (%key-down key)))

(defun key-pressed-p (key)
  "Return true if the key with raylib code KEY was first pressed this frame."
  (check-type key (integer 0 511))
  (plusp (%key-pressed key)))

(defun key-released-p (key)
  "Return true if the key with raylib code KEY was released this frame."
  (check-type key (integer 0 511))
  (plusp (%key-released key)))

(defun mouse-down-p (button)
  "Return true while mouse BUTTON is held down (0 left, 1 right, 2 middle)."
  (check-type button (integer 0 2))
  (plusp (%mouse-down button)))

(defun mouse-pressed-p (button)
  "Return true if mouse BUTTON was first pressed this frame."
  (check-type button (integer 0 2))
  (plusp (%mouse-pressed button)))

(defun mouse-released-p (button)
  "Return true if mouse BUTTON was released this frame."
  (check-type button (integer 0 2))
  (plusp (%mouse-released button)))
