;;; Module:       duim-gui-test-suite
;;; Author:       Andy Armstrong, Shri Amit
;;; Synopsis:     An interactive test-suite for DUIM objects
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
; The colors and the thickness options in the radio and
; spin box in the top control area of the display.
;
(defconstant $test-graphics-color (list :|Blue| :|Black| :|Red|))
(defconstant $test-graphics-thickness (list 0 1 2 3))

; The definition for the pixmap which is the #"image" object
;
(define-pattern $pixmap-to-test
  list ($red , $green , $blue)
    2 , 1 , 1 , 1 , 1 , 1 , 1 , 1 , 1 , 1 , 2
    1 , 2 , 0 , 0 , 0 , 0 , 0 , 0 , 0 , 2 , 1
    1 , 0 , 2 , 0 , 0 , 1 , 0 , 0 , 2 , 0 , 1
    1 , 0 , 0 , 2 , 0 , 1 , 0 , 2 , 0 , 0 , 1
    1 , 0 , 0 , 0 , 2 , 1 , 2 , 0 , 0 , 0 , 1
    1 , 0 , 1 , 1 , 1 , 2 , 1 , 1 , 1 , 0 , 1
    1 , 0 , 0 , 0 , 2 , 1 , 2 , 0 , 0 , 0 , 1
    1 , 0 , 0 , 2 , 0 , 1 , 0 , 2 , 0 , 0 , 1
    1 , 0 , 2 , 0 , 0 , 1 , 0 , 0 , 2 , 0 , 1
    1 , 2 , 0 , 0 , 0 , 0 , 0 , 0 , 0 , 2 , 1
    2 , 1 , 1 , 1 , 1 , 1 , 1 , 1 , 1 , 1 , 2)

(defconstant $default-graphic-width 60)
(defconstant $default-graphic-height 60)
(defconstant $default-graphic-spacing 30)
(defconstant $default-graphic-border 10)

; The class of drawing-pane which is the drawable for the
; graphic objects
;
(defclass <graphics-drawing-pane> (<drawing-pane>) ((dylan-slot
  constant slot graphics-to-test :: <list> ,
    :init-keyword :graphics) (dylan-slot
  constant slot graphic-width :: <integer> = $default-graphic-width) (dylan-slot
  constant slot graphic-height :: <integer> = $default-graphic-height)))

(defmethod do-compose-space
    ((pane <graphics-drawing-pane>) &key width height)
 (declare (dylan-results (space-requirement <space-requirement>)))
  (ignore width height)
  (let ((width (graphic-width pane))))
  (let ((height (graphic-height pane))))
  (let ((spacing $default-graphic-spacing)))
  (let ((border $default-graphic-border)))
  (let ((no-of-items (size (graphics-to-test pane)))))
  (let ((_port (port pane))))
  (let ((text-height (font-height (get-default-text-style _port pane) _port))))
  (make <space-requirement>
       (+ (:width (* 2 (+ border width))) spacing)
       :height (+ (+ (+ (+ text-height (* (- no-of-items 1) (+ height spacing)))
                 height) 4) (* 3 border))))

(defmethod draw-test-graphics
    ((pane <graphics-drawing-pane>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (let ((frame (sheet-frame pane))))
  (local (local-method draw-it ()
          (let ((color (%color frame))))
          (let ((brush (dylan-select color by ==
                        :|Blue| => $blue
                        :|Red| => $red
                        :|Black| => $black))))
          (let ((thickness (%thickness frame))))
          (let ((pen (make <pen> :width thickness))))
          (let ((width (graphic-width pane))))
          (let ((height (graphic-height pane))))
          (let ((spacing $default-graphic-spacing)))
          (let ((border $default-graphic-border)))
          (let ((x1 border)))
          (let ((y1 border)))
          (let ((x2 (+ x1 width))))
          (let ((y2 (+ y1 height))))
          (let ((x3 (+ x2 spacing))))
          (let ((x4 (+ x3 width))))
          (with-drawing-options medium :brush brush :pen pen
            (let ((text-style (medium-merged-text-style medium))))
            (let ((_port (port pane))))
            (let ((text-height (font-height text-style _port))))
            (draw-text medium "Unfilled" x1 y1 :align-y :|top|)
            (draw-text medium "Filled" x3 y1 :align-y :|top|)
            (draw-line medium x1 (+ (+ y1 text-height) 2) x4 (+ (+ y1 text-height) 2))
            (setf y1 (+ (+ (+ y1 text-height) 4) border))
            (setf y2 (+ (+ (+ y2 text-height) 4) border))
            (loop for graphic in pane . graphics-to-test do
              (draw-graphic graphic medium nil x1 x2 y1 y2)
              (draw-graphic graphic medium t x3 x4 y1 y2)
              (setf y1 (+ (+ y1 height) spacing))
              (setf y2 (+ (+ y2 height) spacing))))))
  (cond ((%double-buffering? frame)
    (with-double-buffering medium
      (clear-box* medium $everywhere)
      (draw-it)))
  (t
    (clear-box* medium $everywhere)
    (draw-it))))

; All the draw-graphic methods for the various
; graphic objects defined in $graphics-to-test
;
(defmethod draw-graphic
    ((graphic-type (eql :|rectangle|)) (medium <medium>) (filled? <boolean>)
     (x1 <integer>) (x2 <integer>) (y1 <integer>) (y2 <integer>)) (declare (dylan-results))
   (draw-rectangle medium x1 y1 x2 y2 :filled? filled?))

(defmethod draw-graphic
    ((graphic-type (eql :|arrow|)) (medium <medium>) (filled? <boolean>)
     (x1 <integer>) (x2 <integer>) (y1 <integer>) (y2 <integer>)) (declare (dylan-results))
   (let ((xinc (round/ (- x2 x1) 5))))
   (let ((yinc (round/ (- y2 y1) 5))))
   (loop for i :: <integer> from x1 to x2 by xinc , j :: <integer> from x2 to x1 by - xinc do
     (draw-arrow medium i y1 j y2 :from-head? filled? :to-head? filled?))
   (loop for i :: <integer> from y1 to y2 by yinc , j :: <integer> from y2 to y1 by - yinc do
     (draw-arrow medium x1 i x2 j :from-head? filled? :to-head? filled?)))

(defmethod draw-graphic
    ((graphic-type (eql :|polygon|)) (medium <medium>) (filled? <boolean>)
     (x1 <integer>) (x2 <integer>) (y1 <integer>) (y2 <integer>)) (declare (dylan-results))
   (let ((xcen (+ x1 (round/ (- x2 x1) 2)))))
   (let ((ycen (+ y1 (round/ (- y2 y1) 2)))))
   (let ((x3 (+ xcen (round/ (- x2 xcen) 2)))))
   (draw-polygon medium (list xcen y2 x1 ycen xcen y1 x3 ycen)
                :closed? filled? :filled? filled?))

(defmethod draw-graphic
    ((graphic-type (eql :|regular-polygon|)) (medium <medium>) (filled? <boolean>)
     (x1 <integer>) (x2 <integer>) (y1 <integer>) (y2 <integer>)) (declare (dylan-results))
   (let ((xcen (floor/ (+ x1 x2) 2))))
   (let ((line-size (floor/ (- x2 x1) 3))))
   (let ((x3 (- xcen (floor/ line-size 2)))))
   (let ((x4 (+ xcen (floor/ line-size 2)))))
   (draw-regular-polygon medium x3 y1 x4 y1 8 :closed? filled? :filled? filled?))

(defmethod draw-graphic
    ((graphic-type (eql :|triangle|)) (medium <medium>) (filled? <boolean>)
     (x1 <integer>) (x2 <integer>) (y1 <integer>) (y2 <integer>)) (declare (dylan-results))
   (let ((xcen (+ x1 (round/ (- x2 x1) 2)))))
   (draw-triangle medium xcen y1 x1 y2 x2 y2 :filled? filled?))

(defmethod draw-graphic
    ((graphic-type (eql :|circle|)) (medium <medium>) (filled? <boolean>)
     (x1 <integer>) (x2 <integer>) (y1 <integer>) (y2 <integer>)) (declare (dylan-results))
   (let ((xcen (+ x1 (round/ (- x2 x1) 2)))))
   (let ((ycen (+ y1 (round/ (- y2 y1) 2)))))
   (draw-circle medium xcen ycen (- ycen y1) :filled? filled?))

(defmethod draw-graphic
  ((graphic-type (eql :|ellipse|)) (medium <medium>) (filled? <boolean>)
   (x1 <integer>) (x2 <integer>) (y1 <integer>) (y2 <integer>)) (declare (dylan-results))
   (let ((xcen (+ x1 (round/ (- x2 x1) 2)))))
   (let ((ycen (+ y1 (round/ (- y2 y1) 2)))))
   (let ((xrad (round/ (- xcen x1) 2))))
   (let ((yrad (- ycen y1))))
   (draw-ellipse medium xcen ycen xrad 0 0 yrad :filled? filled?))

(defmethod draw-graphic
    ((graphic-type (eql :|oval|)) (medium <medium>) (filled? <boolean>)
     (x1 <integer>) (x2 <integer>) (y1 <integer>) (y2 <integer>)) (declare (dylan-results))
   (let ((xcen (+ x1 (round/ (- x2 x1) 2)))))
   (let ((ycen (+ y1 (round/ (- y2 y1) 2)))))
   (let ((yrad (round/ (- ycen y1) 2))))
   (draw-oval medium xcen ycen (- xcen x1) yrad :filled? filled?))

(defmethod draw-graphic
    ((graphic-type (eql :|bezier-curve|)) (medium <medium>) (filled? <boolean>)
     (x1 <integer>) (x2 <integer>) (y1 <integer>) (y2 <integer>)) (declare (dylan-results))
   (let ((xcen (+ x1 (round/ (- x2 x1) 2)))))
   (let ((ycen (+ y1 (round/ (- y2 y1) 2)))))
   (draw-bezier-curve medium (list x1 ycen xcen y1 x2 y2 x2 ycen) :filled? filled?))

(defmethod draw-graphic
    ((graphic-type (eql :|image|)) (medium <medium>) (filled? <boolean>)
     (x1 <integer>) (x2 <integer>) (y1 <integer>) (y2 <integer>)) (declare (dylan-results))
   (let ((xcen (+ x1 (round/ (- x2 x1) 2)))))
   (let ((ycen (+ y1 (round/ (- y2 y1) 2)))))
   (draw-image medium $pixmap-to-test xcen ycen))


;/ The main frame definition and the layout of the various gadgets

(define-command-table *graphics-test-file-comtab* *global-command-table*
  menu-item (equal "&Direct BitBlt" frame-direct-bitblt) ,
    :documentation "Do a direct BitBlt"
  menu-item (equal "&Pixmap BitBlt" frame-pixmap-bitblt) ,
    :documentation "Do a BitBlt via a pixmap"
  separator
  menu-item (equal "&Close" exit-frame) ,
    :documentation "Close the window")

(define-command-table *graphics-test-comtab* *global-command-table*
  menu-item (equal "File" *graphics-test-file-comtab*))

(define-frame <simple-graphics-test-frame> <simple-frame>
  slot (equal %color (aref $test-graphics-color 0)) ,
    :init-keyword :color
  slot (equal %thickness (aref $test-graphics-thickness 0)) ,
    :init-keyword :thickness
  slot (equal %double-buffering? nil)
  pane (color-radio-box frame)
    (make <radio-box>
         :items $test-graphics-color
         :value (%color frame)
         :label-key (curry as <string>)
          :value-changed-callback
           (lambda (gadget)
             (let ((frame (sheet-frame gadget))))
             (setf (%color frame) (gadget-value gadget))
             (repaint-panes frame)))
  pane (thickness-list-box frame)
    (make <spin-box>
         :items $test-graphics-thickness
         :value (%thickness frame)
         :value-changed-callback
           (lambda (gadget)
             (let ((frame (sheet-frame gadget))))
             (setf (%thickness frame) (gadget-value gadget))
             (repaint-panes frame)))
  pane (double-buffering-button frame)
    (make <check-button>
         :value nil
         :value-changed-callback
           (lambda (gadget)
             (let ((frame (sheet-frame gadget))))
             (setf (%double-buffering? frame) (gadget-value gadget))
             (repaint-panes frame)))
  pane (drawable-left frame)
    (make <graphics-drawing-pane>
         :graphics (list :|rectangle| :|circle| :|arrow| :|polygon| :|regular-polygon|)
         :display-function draw-test-graphics)
  pane (drawable-right frame)
    (make <graphics-drawing-pane>
         :graphics (list :|triangle| :|ellipse| :|oval| :|bezier-curve| :|image|)
         :display-function draw-test-graphics)
  pane (main-layout frame)
    (vertically :spacing 5
      (make <separator>)
      (make <table-layout>
           :x-spacing 10 :y-spacing 2
           :x-alignment (vector :|right| :|left|)
           :contents (vector (vector (make <label> :label "Color:")
                                   (color-radio-box frame))
                            (vector (make <label> :label "Thickness:")
                                   (thickness-list-box frame))
                            (vector (make <label> :label "Buffered:")
                                   (double-buffering-button frame))))
      (make <separator>)
      (horizontally :spacing 10
        (with-border :type :|sunken|
          (drawable-left frame))
        (with-border :type :|sunken|
          (drawable-right frame))))
  (layout frame) (main-layout frame)
  (command-table frame) *graphics-test-comtab*)

; Redraw methods for new color and thickness, etc
(defmethod repaint-panes
    ((frame <simple-graphics-test-frame>)) (declare (dylan-results))
  (let ((pane (drawable-left frame))))
  (repaint-sheet pane $everywhere)
  (let ((pane (drawable-right frame))))
  (repaint-sheet pane $everywhere))

(defmethod frame-direct-bitblt
    ((frame <simple-graphics-test-frame>)) (declare (dylan-results))
  (let ((pane (drawable-left frame))))
  (let ((medium (sheet-medium pane))))
  (do-copy-area medium 0 0 100 100
               medium 50 200))

(defmethod frame-pixmap-bitblt
    ((frame <simple-graphics-test-frame>)) (declare (dylan-results))
  (let ((pane (drawable-right frame))))
  (let ((medium (sheet-medium pane))))
  (let ((pixmap (make-pixmap medium 100 100))))
  (do-copy-area medium 0 0 100 100
               pixmap 0 0)
  (do-copy-area pixmap 0 0 100 100
               medium 50 200))


;/ Drawing accuracy

(defclass <graphics-grid-pane> (<drawing-pane>) ((dylan-slot
  slot graphic-width :: <integer> = 40) (dylan-slot
  slot graphic-height :: <integer> = 40)))

(defmethod handle-repaint
    ((pane <graphics-grid-pane>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (multiple-value-bind (width height) (sheet-size pane))
  (block return
    (loop for i :: <integer> from 0 below width by 5 do
      (loop for j :: <integer> from 0 below height by 5 do
        (draw-point medium i j))))
  (multiple-value-bind (left top) (values 10 10))
  (let ((width (graphic-width pane))))
  (let ((height (graphic-height pane))))
  (let ((second-top (+ (+ top height) 10))))
  (with-drawing-options medium :brush $red
    (draw-rectangle medium left top (+ left width) (+ top height) :filled? t)
    (draw-rectangle medium left second-top (+ left width) (+ second-top height) :filled? nil)))

(define-frame <drawing-accuracy-frame> <simple-frame>
  pane (width-pane frame)
    (make <text-field>
         :value-type <integer>
         :value 40
         :width 50 :fixed-width? t
         :value-changed-callback (lambda (gadget)
                                   (note-graphic-width-changed frame (gadget-value gadget))))
  pane (copy-button frame)
    (make <push-button>
         :label "Copy rectangles"
         :activate-callback (lambda (gadget)
                              (copy-rectangles frame)))
  pane (clear-button frame)
    (make <push-button>
         :label "Clear rectangles"
         :activate-callback (lambda (gadget)
                              (clear-rectangles frame)))
  pane (animate-button frame)
    (make <push-button>
         :label "Animate"
         :activate-callback (lambda (gadget)
                              (animate-rectangles frame)))
  pane (grid-pane frame)
    (make <graphics-grid-pane> :width 300 :height 300)
  (layout frame)
    (grid-pane frame)
  (tool-bar frame)
    (make <tool-bar>
         :child (horizontally :spacing 0
                  (width-pane frame)
                  (copy-button frame)
                  (clear-button frame)
                  (animate-button frame))))

(defmethod note-graphic-width-changed
    ((frame <drawing-accuracy-frame>) (width <integer>)) (declare (dylan-results))
  (let ((pane (grid-pane frame))))
  (setf (graphic-width pane) width)
  (setf (graphic-height pane) width)
  (clear-box* pane $everywhere)
  (repaint-sheet pane $everywhere))

(defmethod copy-rectangles
    ((frame <drawing-accuracy-frame>)) (declare (dylan-results))
  (let ((pane (grid-pane frame))))
  (multiple-value-bind (left top) (values 10 10))
  (multiple-value-bind (new-left new-top) (values 200 10))
  (let ((new-border 4)))
  (let ((width (graphic-width pane))))
  (let ((height (graphic-height pane))))
  (let ((second-top (+ (+ top height) 10))))
  (let ((new-second-top (+ (+ new-top height) 10))))
  (with-drawing-options pane :brush $green
    (draw-rectangle pane (- new-left new-border) (- new-top new-border)
                   (+ (+ new-left width) new-border)
                   (+ (+ new-second-top height) new-border)))
  (copy-area pane left top width height new-left new-top)
  (copy-area pane left second-top width height new-left new-second-top))

(defmethod clear-rectangles
    ((frame <drawing-accuracy-frame>)) (declare (dylan-results))
  (let ((pane (grid-pane frame))))
  (multiple-value-bind (left top) (values 10 10))
  (let ((width (graphic-width pane))))
  (let ((height (graphic-height pane))))
  (let ((second-top (+ (+ top height) 10))))
  (clear-box pane left top (+ left width) (+ left height))
  (clear-box pane left second-top (+ left width) (+ second-top height)))

(defmethod animate-rectangles
    ((frame <drawing-accuracy-frame>)) (declare (dylan-results))
  (let ((pane (grid-pane frame))))
  (multiple-value-bind (left top) (values 10 10))
  (let ((width (graphic-width pane))))
  (let ((height (graphic-height pane))))
  (let ((second-top (+ (+ top height) 10))))
  (loop for x from left below left + 100 do
    (copy-area pane x top width height (+ x 1) top)
    (copy-area pane x second-top width height (+ x 1) second-top)
    (sleep 0.1)))


;/ Graphics frame

(defparameter $graphics-test-frame-tests (vector (vector "Simple graphics" <simple-graphics-test-frame>)
           (vector "Drawing accuracy" <drawing-accuracy-frame>)))

(define-frame <graphics-test-frame> <simple-frame>
  pane (examples frame)
    (make <list-control>
         :scroll-bars :|none|
         :documentation "Double-click on a test name to run it"
         :items $graphics-test-frame-tests
         :lines (size $graphics-test-frame-tests)
         :label-key first
         :activate-callback (lambda ((gadget <gadget>))
                              (let ((frame (sheet-frame gadget))))
                              (let ((value (gadget-value gadget))))
                              (let ((title (first value))))
                              (let ((class (second value))))
                              (let ((test-frame (make class :title title :owner frame))))
                              (start-frame test-frame)))
  pane (main-layout frame)
    (examples frame)
  (layout frame) (main-layout frame))

(install-test <graphics-test-frame> "Graphics")

