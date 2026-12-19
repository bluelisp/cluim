;;; Module:       DUIM-Recording-Internals
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Recording test harness

;---*** This is all stolen intact from duim/examples/harness.dylan

(defparameter *example-frames* (make <stretchy-vector>))

(defmethod find-example-class ((class <class>))
  (block return
    (loop for example in *example-frames* do
      (cond ((equal (aref example 0) class)
        (return example))))))

(defmethod install-example
    ((frame-class <class>) (title <string>))
  (let ((example (find-example-class frame-class))))
  (cond (example
    (setf (aref example 1) title))
  (t
    (add! *example-frames* (vector frame-class title))))
  frame-class)

(defmethod start-example-frame
    ((frame <frame>) (class <class>)
     &rest args
     &key :frame-manager framem)
 (declare (dylan-results (example-frame <frame>)))
  (let ((example-frame (with-busy-cursor frame
        (let ((example (find-example-class class))))
        (let ((frame-class (aref example 0))))
        (let ((title (aref example 1))))
        (let ((example-frame (cond (example
              (apply make frame-class :owner frame :title title args))
            (t
              (apply make class :owner frame :title "Example" args))))))
        (setf (frame-mapped? example-frame) t)
        example-frame))))
  (start-frame example-frame)
  example-frame)

(defmethod sorted-example-frames ()
  (sort *example-frames*
       :test (lambda (example1 example2)
               (< (aref example1 1) (aref example2 1)))))

(define-frame <examples-harness> <simple-frame>
  pane (update frame)
    (make <push-button>
              :label "Update"
              :activate-callback update-examples-harness)
  pane (examples frame)
    (make <list-control>
         :items (sorted-example-frames)
         :label-key second
         :value-key first
         :activate-callback (lambda ((sheet <sheet>))
                              (let ((frame (sheet-frame sheet))))
                              (let ((example (gadget-value sheet))))
                              (start-example-frame frame example)))
  pane (main-layout frame)
    (vertically :spacing 2
      (update frame)
      (examples frame))
  (layout frame) (main-layout frame))

(defmethod update-examples-harness
    ((sheet <sheet>)) (declare (dylan-results))
  (let ((frame (sheet-frame sheet))))
  (setf (gadget-items (examples frame)) (sorted-example-frames)))

(defmethod start-examples
    () (declare (dylan-results (status-code (false-or <integer>))))
  (let ((frame (make <examples-harness> :title "Recording Examples"))))
  (start-frame frame)
  nil)


;/ Simple drawing tests

;---*** This is all based on duim/tests/gui/graphics.dylan

(defconstant $default-graphic-width 60)
(defconstant $default-graphic-height 60)
(defconstant $default-graphic-spacing 30)
(defconstant $default-graphic-border 10)

(defclass <graphics-pane> (<recording-pane>) ((dylan-slot
  constant slot graphics-to-test :: <list> ,
    :init-keyword :graphics) (dylan-slot
  constant slot graphic-width :: <integer> = $default-graphic-width) (dylan-slot
  constant slot graphic-height :: <integer> = $default-graphic-height)))

(defmethod do-compose-space
    ((pane <graphics-pane>) &key width height)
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

(defmethod handle-event
    ((sheet <graphics-pane>)
     (event <pointer-motion-event>)) (declare (dylan-results))
  (let ((old (sheet-highlighted-record sheet))))
  (let ((new (child-containing-position (sheet-output-history sheet) (event-x event) (event-y event)))))
  (when (and old (not (eq old new)))
    (highlight-output-record old sheet :|unhighlight|))
  (when new
    (highlight-output-record new sheet :|highlight|))
  (setf (sheet-highlighted-record sheet) new))


(defconstant $test-graphics-color (list :|Blue| :|Black| :|Red|))
(defconstant $test-graphics-thickness (list 0 1 2 3))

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

(defmethod draw-test-graphics ((sheet <graphics-pane>)) (declare (dylan-results))
  (clear-output-history sheet)
  (let ((frame (sheet-frame sheet))))
  (let ((medium (sheet-medium sheet))))
  (let ((color (%color frame))))
  (let ((brush (dylan-select color by ==
                :|Blue| => $blue
                :|Red| => $red
                :|Black| => $black))))
  (let ((thickness (%thickness frame))))
  (let ((pen (make <pen> :width thickness))))
  (let ((width (graphic-width sheet))))
  (let ((height (graphic-height sheet))))
  (let ((spacing $default-graphic-spacing)))
  (let ((border $default-graphic-border)))
  (let ((x1 border)))
  (let ((y1 border)))
  (let ((x2 (+ x1 width))))
  (let ((y2 (+ y1 height))))
  (let ((x3 (+ x2 spacing))))
  (let ((x4 (+ x3 width))))
  (with-drawing-options sheet :brush brush :pen pen
    (let ((text-style (medium-merged-text-style medium))))
    (let ((text-height (font-height text-style (port sheet)))))
    (draw-text sheet "Unfilled" x1 y1 :align-y :|top|)
    (draw-text sheet "Filled" x3 y1 :align-y :|top|)
    (draw-line sheet x1 (+ (+ y1 text-height) 2) x4 (+ (+ y1 text-height) 2))
    (setf y1 (+ (+ (+ y1 text-height) 4) border))
    (setf y2 (+ (+ (+ y2 text-height) 4) border))
    (loop for graphic in sheet . graphics-to-test do
      (draw-graphic graphic sheet nil x1 x2 y1 y2)
      (draw-graphic graphic sheet t x3 x4 y1 y2)
      (setf y1 (+ (+ y1 height) spacing))
      (setf y2 (+ (+ y2 height) spacing)))))

(defmethod draw-graphic
    ((graphic-type (eql :|rectangle|)) (sheet <graphics-pane>) (filled? <boolean>)
     (x1 <integer>) (x2 <integer>) (y1 <integer>) (y2 <integer>)) (declare (dylan-results))
  (draw-rectangle sheet x1 y1 x2 y2 :filled? filled?))

(defmethod draw-graphic
    ((graphic-type (eql :|arrow|)) (sheet <graphics-pane>) (filled? <boolean>)
     (x1 <integer>) (x2 <integer>) (y1 <integer>) (y2 <integer>)) (declare (dylan-results))
  (let ((xinc (round/ (- x2 x1) 5))))
  (let ((yinc (round/ (- y2 y1) 5))))
  (loop for i :: <integer> from x1 to x2 by xinc , j :: <integer> from x2 to x1 by - xinc do
    (draw-arrow sheet i y1 j y2 :from-head? filled? :to-head? filled?))
  (loop for i :: <integer> from y1 to y2 by yinc , j :: <integer> from y2 to y1 by - yinc do
    (draw-arrow sheet x1 i x2 j :from-head? filled? :to-head? filled?)))

(defmethod draw-graphic
    ((graphic-type (eql :|polygon|)) (sheet <graphics-pane>) (filled? <boolean>)
     (x1 <integer>) (x2 <integer>) (y1 <integer>) (y2 <integer>)) (declare (dylan-results))
  (let ((xcen (+ x1 (round/ (- x2 x1) 2)))))
  (let ((ycen (+ y1 (round/ (- y2 y1) 2)))))
  (let ((x3 (+ xcen (round/ (- x2 xcen) 2)))))
  (draw-polygon sheet (list xcen y2 x1 ycen xcen y1 x3 ycen)
               :closed? filled? :filled? filled?))

(defmethod draw-graphic
    ((graphic-type (eql :|regular-polygon|)) (sheet <graphics-pane>) (filled? <boolean>)
     (x1 <integer>) (x2 <integer>) (y1 <integer>) (y2 <integer>)) (declare (dylan-results))
  (let ((xcen (floor/ (+ x1 x2) 2))))
  (let ((line-size (floor/ (- x2 x1) 3))))
  (let ((x3 (- xcen (floor/ line-size 2)))))
  (let ((x4 (+ xcen (floor/ line-size 2)))))
  (draw-regular-polygon sheet x3 y1 x4 y1 8 :closed? filled? :filled? filled?))

(defmethod draw-graphic
    ((graphic-type (eql :|triangle|)) (sheet <graphics-pane>) (filled? <boolean>)
     (x1 <integer>) (x2 <integer>) (y1 <integer>) (y2 <integer>)) (declare (dylan-results))
  (let ((xcen (+ x1 (round/ (- x2 x1) 2)))))
  (draw-triangle sheet xcen y1 x1 y2 x2 y2 :filled? filled?))

(defmethod draw-graphic
    ((graphic-type (eql :|circle|)) (sheet <graphics-pane>) (filled? <boolean>)
     (x1 <integer>) (x2 <integer>) (y1 <integer>) (y2 <integer>)) (declare (dylan-results))
  (let ((xcen (+ x1 (round/ (- x2 x1) 2)))))
  (let ((ycen (+ y1 (round/ (- y2 y1) 2)))))
  (draw-circle sheet xcen ycen (- ycen y1) :filled? filled?))

(defmethod draw-graphic
    ((graphic-type (eql :|ellipse|)) (sheet <graphics-pane>) (filled? <boolean>)
     (x1 <integer>) (x2 <integer>) (y1 <integer>) (y2 <integer>)) (declare (dylan-results))
  (let ((xcen (+ x1 (round/ (- x2 x1) 2)))))
   (let ((ycen (+ y1 (round/ (- y2 y1) 2)))))
   (let ((xrad (round/ (- xcen x1) 2))))
   (let ((yrad (- ycen y1))))
   (draw-ellipse sheet xcen ycen xrad 0 0 yrad :filled? filled?))

(defmethod draw-graphic
    ((graphic-type (eql :|oval|)) (sheet <graphics-pane>) (filled? <boolean>)
     (x1 <integer>) (x2 <integer>) (y1 <integer>) (y2 <integer>)) (declare (dylan-results))
  (let ((xcen (+ x1 (round/ (- x2 x1) 2)))))
  (let ((ycen (+ y1 (round/ (- y2 y1) 2)))))
  (let ((yrad (round/ (- ycen y1) 2))))
  (with-new-output-record sheet
    (draw-oval sheet xcen ycen (- xcen x1) yrad :filled? filled?)))

(defmethod draw-graphic
    ((graphic-type (eql :|bezier-curve|)) (sheet <graphics-pane>) (filled? <boolean>)
     (x1 <integer>) (x2 <integer>) (y1 <integer>) (y2 <integer>)) (declare (dylan-results))
  (let ((xcen (+ x1 (round/ (- x2 x1) 2)))))
  (let ((ycen (+ y1 (round/ (- y2 y1) 2)))))
  (draw-bezier-curve sheet (list x1 ycen xcen y1 x2 y2 x2 ycen) :filled? filled?))

(defmethod draw-graphic
    ((graphic-type (eql :|image|)) (sheet <graphics-pane>) (filled? <boolean>)
     (x1 <integer>) (x2 <integer>) (y1 <integer>) (y2 <integer>)) (declare (dylan-results))
  (let ((xcen (+ x1 (round/ (- x2 x1) 2)))))
  (let ((ycen (+ y1 (round/ (- y2 y1) 2)))))
  (draw-image sheet $pixmap-to-test xcen ycen))

(define-command-table *graphics-test-file-comtab* *global-command-table*
  menu-item (equal "E&xit" exit-frame) ,
    :documentation "Exit")

(define-command-table *graphics-test-comtab* *global-command-table*
  menu-item (equal "File" *graphics-test-file-comtab*))

(define-frame <graphics-test-frame> <simple-frame>
  slot (equal %color (aref $test-graphics-color 0)) ,
    :init-keyword :color
  slot (equal %thickness (aref $test-graphics-thickness 0)) ,
    :init-keyword :thickness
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
  pane (drawable-left frame)
    (make <graphics-pane>
         :graphics (list :|rectangle| :|circle| :|polygon| :|regular-polygon|))
  pane (drawable-right frame)
    (make <graphics-pane>
         :graphics (list :|triangle| :|ellipse| :|oval| :|bezier-curve| :|image|))
  pane (main-layout frame)
    (vertically :spacing 5
      (make <separator>)
      (make <table-layout>
           :x-spacing 10 :y-spacing 2
           :x-alignment (vector :|right| :|left|)
           :contents (vector (vector (make <label> :label "Color:")
                                   (color-radio-box frame))
                            (vector (make <label> :label "Thickness:")
                                   (thickness-list-box frame))))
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
    ((frame <graphics-test-frame>)) (declare (dylan-results))
  (draw-test-graphics (drawable-left frame))
  (draw-test-graphics (drawable-right frame)))

(install-example <graphics-test-frame> "Graphics")


;/ Simple drawing tests with scrolling

(define-frame <scrolling-graphics-test-frame> <simple-frame>
  slot (equal %color (aref $test-graphics-color 0)) ,
    :init-keyword :color
  slot (equal %thickness (aref $test-graphics-thickness 0)) ,
    :init-keyword :thickness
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
  pane (drawable-left frame)
    (make <graphics-pane>
         :graphics (list :|rectangle| :|circle| :|polygon| :|regular-polygon|)
         :height 200)
  pane (drawable-right frame)
    (make <graphics-pane>
         :graphics (list :|triangle| :|ellipse| :|oval| :|bezier-curve| :|image|)
         :height 200)
  pane (main-layout frame)
    (vertically :spacing 5
      (make <separator>)
      (make <table-layout>
           :x-spacing 10 :y-spacing 2
           :x-alignment (vector :|right| :|left|)
           :contents (vector (vector (make <label> :label "Color:")
                                   (color-radio-box frame))
                            (vector (make <label> :label "Thickness:")
                                   (thickness-list-box frame))))
      (make <separator>)
      (horizontally :spacing 10
        (with-border :type :|sunken|
          (scrolling (drawable-left frame)))
        (with-border :type :|sunken|
          (scrolling (drawable-right frame)))))
  (layout frame) (main-layout frame)
  (command-table frame) *graphics-test-comtab*)

; Redraw methods for new color and thickness, etc
(defmethod repaint-panes
    ((frame <scrolling-graphics-test-frame>)) (declare (dylan-results))
  (draw-test-graphics (drawable-left frame))
  (draw-test-graphics (drawable-right frame)))

(install-example <scrolling-graphics-test-frame> "Scrolling graphics")


;/ Simple scribble application

;---*** This is all based on duim/examples/scribble/scribble.dylan

(defclass <scribble-pane> (<recording-pane>) ((dylan-slot
  slot scribble-segment = nil) (dylan-slot
  constant slot scribble-popup-menu-callback = nil ,
    :init-keyword :popup-menu-callback)))

(defmethod handle-button-event
    ((sheet <scribble-pane>)
     (event <button-press-event>)
     (button (eql $left-button))) (declare (dylan-results))
  (setf (scribble-segment sheet) (make <stretchy-vector>))
  (add-scribble-segment sheet (event-x event) (event-y event))
  (block break
    (tracking-pointer event sheet)
      <pointer-drag-event> =>
        (add-scribble-segment sheet (event-x event) (event-y event))
      <button-release-event> =>
        (progn
          (when (scribble-segment sheet)
            (with-output-recording-options sheet :record? t
              (draw-polygon sheet (scribble-segment sheet) :closed? nil :filled? nil)))
          (setf (scribble-segment sheet) nil)
          (break))))
end (local-method handle-button-event (dylan:semicolon)

(defmethod handle-button-event
    ((sheet <scribble-pane>)
     (event <button-release-event>)
     (button (eql $right-button))) (declare (dylan-results))
  (let ((popup-menu-callback (scribble-popup-menu-callback sheet))))
  (when popup-menu-callback
    (popup-menu-callback sheet (event-x event) (event-y event))))

(defmethod add-scribble-segment
    ((sheet <scribble-pane>) x y) (declare (dylan-results))
  (let ((segment (scribble-segment sheet))))
  ; The app can generate drag and release events before it has ever
  ; seen a press event, so be careful
  (when segment
    (add! segment x)
    (add! segment y)
    (with-output-recording-options sheet :record? nil
      (draw-polygon sheet segment :closed? nil :filled? nil))))

(define-frame <scribble-frame> <simple-frame>
  pane (surface frame)
    (make <scribble-pane>
         :popup-menu-callback (lambda (sheet x y)
                                (let ((frame (sheet-frame sheet))))
                                (popup-scribble-menu frame x y))
         :width 300 :max-width $fill
         :height 200 :max-height $fill)
  pane (file-menu frame)
    (make <menu>
         :label "File"
         :children (vector (make <menu-button>
                               :label "&Clear"
                               :selection-mode :|none|
                               :activate-callback (lambda (button)
                                                    (clear-output-history (surface frame))))
                          (make <menu-button>
                               :label "E&xit"
                               :selection-mode :|none|
                               :activate-callback (lambda (button)
                                                    (exit-frame (sheet-frame button))))))
  pane (scribble-popup-menu frame)
    (make <menu>
         :owner (surface frame)
         :children (vector (make <menu-button>
                               :label "&Clear"
                               :selection-mode :|none|
                               :activate-callback (lambda (button)
                                                    (ignore button)
                                                    (clear-output-history (surface frame))))))
  (layout frame) (surface frame)
  (menu-bar frame)
    (make <menu-bar> :children (vector (file-menu frame))))

(defmethod popup-scribble-menu
    ((frame <scribble-frame>) (x <integer>) (y <integer>)) (declare (dylan-results))
  (let ((menu (scribble-popup-menu frame))))
  (display-menu menu :x x :y y))

(install-example <scribble-frame> "Scribble")


;/ 'with-room-for-graphics' test

(defclass <wrfg-pane> (<recording-pane>) ())

(defmethod handle-button-event
    ((sheet <wrfg-pane>)
     (event <button-press-event>)
     (button (eql $left-button))) (declare (dylan-results))
  (let ((medium (sheet-medium sheet))))
  (let ((x (event-x event))))
  (let ((y (event-y event))))
  (with-drawing-options medium :pen $dotted-pen
    (draw-line sheet x y (+ x 20) (+ y 20)))
  (with-drawing-options medium :pen $solid-pen
    (with-room-for-graphics sheet :x x :y y
      (draw-line sheet 0 0 20 20))))

(define-frame <wrfg-frame> <simple-frame>
  pane (surface frame)
    (make <wrfg-pane>
         :width 300 :max-width $fill
         :height 200 :max-height $fill)
  pane (file-menu frame)
    (make <menu>
         :label "File"
         :children (vector (make <menu-button>
                               :label "&Clear"
                               :selection-mode :|none|
                               :activate-callback (lambda (button)
                                                    (clear-output-history (surface frame))))
                          (make <menu-button>
                               :label "E&xit"
                               :selection-mode :|none|
                               :activate-callback (lambda (button)
                                                    (exit-frame (sheet-frame button))))))
  (layout frame) (surface frame)
  (menu-bar frame)
    (make <menu-bar> :children (vector (file-menu frame))))

(install-example <wrfg-frame> "Room...")


(funcall ;/ Initialization

start-examples))

; end
