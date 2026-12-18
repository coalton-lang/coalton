(defpackage #:mine/app/debugger-view
  (:use #:cl)
  (:local-nicknames
   (#:cell #:coalton/cell)
   (#:color #:mine/term/color)
   (#:msg #:mine/protocol/messages)
   (#:screen #:mine/term/screen)
   (#:state #:mine/app/state)
   (#:widget #:mine/widget/render)
   (#:wt #:mine/widget/types))
  (:export #:render))

(in-package #:mine/app/debugger-view)

(defun condition-lines (text width)
  "Wrap the condition at WIDTH, retaining empty lines and trailing newlines."
  (loop :for line :in (uiop:split-string text :separator '(#\Newline))
        :for len = (length line)
        :append (if (<= len width)
                    (list (list ':condition line))
                    (loop :for start :from 0 :below len :by width
                          :for end = (min len (+ start width))
                          :collect (list ':condition (subseq line start end))))))

(defun body-lines (snapshot width)
  "Only restart and frame rows have a selection index, independent of wrapping."
  (let ((restarts (msg:debugger-restarts snapshot)))
    (append
     (condition-lines (msg:debugger-condition snapshot) width)
     '((:blank) (:header "Restarts:"))
     (loop :for restart :in restarts
           :for i :from 0
           :collect (list ':restart (format nil "[~D] ~A" (msg:restart-index restart)
                                             (msg:restart-report restart))
                          i))
     '((:header "") (:header "Backtrace:"))
     (loop :for frame :in (msg:debugger-frames snapshot)
           :for i :from (length restarts)
           :collect (list ':frame (msg:frame-description frame) i)))))

(defun scroll-offset (offset total height selected-line)
  (let ((scroll (min (max 0 (- total height)) offset)))
    (cond
      ((or (null selected-line) (zerop height)) scroll)
      ((< selected-line scroll) selected-line)
      ((>= selected-line (+ scroll height)) (1+ (- selected-line height)))
      (t scroll))))

(defun render (st scr rect)
  "Render the debugger in the REPL pane and retain its viewport for scrolling."
  (let* ((x (wt::rect/rect-_0 rect))
         (y (wt::rect/rect-_1 rect))
         (w (wt::rect/rect-_2 rect))
         (h (wt::rect/rect-_3 rect))
         (snapshot (coalton/optional:from-some
                    "Active debugger without a snapshot" (cell:read (state:get-debugger-snapshot-cell st))))
         (selected (cell:read (state:get-debugger-selected-cell st)))
         (scroll-cell (state:get-debugger-scroll-cell st))
         (follow-cell (state:get-debugger-follow-cell st))
         (body-start (1+ y))
         (footer-row (1- (+ y h)))
         (body-h (max 0 (- h 2)))
         ;; Reserve the last column for the scrollbar and the first for padding.
         (body-w (max 1 (- w 2)))
         (lines (body-lines snapshot body-w))
         (total (length lines))
         (selected-line (when (cell:read follow-cell) (position selected lines :key #'third)))
         (scroll (scroll-offset (cell:read scroll-cell) total body-h selected-line))
         (bg (color:ColorRGB 40 42 48))
         (title-style (color:Style (color:ColorRGB 255 80 80) bg color:AttrBold))
         (text-style (color:Style color:light-grey bg color:AttrNone))
         (restart-style (color:Style (color:ColorRGB 120 220 120) bg color:AttrNone))
         (frame-style (color:Style (color:ColorRGB 100 100 100) bg color:AttrNone))
         (selected-style (color:Style color:light-grey (color:ColorRGB 50 60 90) color:AttrNone))
         (header-style (color:Style (color:ColorRGB 255 255 95) bg color:AttrBold)))
    (widget:fill-rect scr rect #\Space text-style)
    (when (plusp h)
      (screen:screen-set-string scr y (1+ x) "DEBUGGER" title-style))
    (loop :for row :from body-start :below footer-row
          :for (kind text index) :in (nthcdr scroll lines)
          :do (ecase kind
                (:condition (screen:screen-set-string scr row (1+ x) text text-style))
                (:blank)
                (:header (screen:screen-set-string scr row (1+ x) (format nil "  ~A" text) header-style))
                ((:restart :frame)
                 (let* ((selected-p (= index selected))
                        (style (cond (selected-p selected-style)
                                     ((eq kind ':restart) restart-style)
                                     (t frame-style)))
                        (prefix (if selected-p "> " "  "))
                        (end (min (length text) (max 0 (- body-w 2)))))
                   (when selected-p
                     (widget:fill-rect scr (wt:Rect x row (max 1 (1- w)) 1) #\Space selected-style))
                   (screen:screen-set-string scr row (1+ x)
                                             (concatenate 'string prefix (subseq text 0 end)) style)))))
    (when (and (plusp body-h) (> w 1) (> total body-h))
      (widget:draw-scrollbar scr (1- (+ x w)) body-start body-h total scroll
                             (color:Style (color:ColorRGB 90 90 90) bg color:AttrNone)
                             (color:Style (color:ColorRGB 180 180 180) bg color:AttrNone)))
    (when (< y footer-row)
      (screen:screen-set-string scr footer-row (1+ x)
                                "Up/Down: navigate  Enter/0-9: restart  q: abort" header-style))
    (cell:write! follow-cell nil)
    (cell:write! scroll-cell scroll)
    (cell:write! (state:get-debugger-body-h-cell st) body-h)
    (cell:write! (state:get-debugger-total-cell st) total)
    (values)))
