;;; Module:       duim-gui-test-suite
;;; Author:       Andy Armstrong, Shri Amit
;;; Synopsis:     A random-rectangle generator
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(defconstant $colors (vector $red $green $blue $black))

(defconstant <coordinates> (limited <vector> :of <integer>))

; The rectangle to drawing pane class
(defclass <rectangle-drawing-pane> (<drawing-pane>) ((dylan-slot
  slot %coordinates :: false-or (<coordinates>) = nil ,
    :init-keyword :coordinates)))

(defmethod invalidate-coordinates
    ((pane <rectangle-drawing-pane>)) (declare (dylan-results))
  (setf (%coordinates pane) nil))

; When the rectangle resizes then force the coordinates to be recomputed
; so that they fill the new space.
(defmethod do-allocate-space
    ((pane <rectangle-drawing-pane>) (width <integer>) (height <integer>)) (declare (dylan-results))
  (next-method)
  (invalidate-coordinates pane))

; Returns max random coordinates based on the width and height
; of the drawing pane
(defmethod compute-random-coordinates
    ((nrects <integer>) (width <integer>) (height <integer>))
 (declare (dylan-results (coordinates <coordinates>)))
  (let ((ncoords (* nrects 4))))
  (let ((coordinates (make <coordinates> :size ncoords :fill 0))))
  (loop for i :: <integer> from 0 below ncoords by 4 do
    (setf (aref coordinates (+ i 0)) (random width))
    (setf (aref coordinates (+ i 1)) (random height))
    (setf (aref coordinates (+ i 2)) (random width))
    (setf (aref coordinates (+ i 3)) (random height)))
  coordinates)

; The main display function to draw the rectangles with various
; options
(defmethod draw-test-rectangles
    ((pane <rectangle-drawing-pane>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (let ((frame (sheet-frame pane))))
  (let ((color (%color frame))))
  (let ((pen (make <pen> :width (%thickness frame)))))
  (let ((filled? (%filled? frame))))
  (let ((buffer? (%buffer? frame))))
  (multiple-value-bind (width height) (sheet-size pane))
  (let ((nrects (%number frame))))
  (let ((coordinates (or (%coordinates pane)
        (progn
            (setf (%coordinates pane)
              (compute-random-coordinates nrects width height)))))) (declare (dylan-type coordinates <coordinates>)))
  (let ((ncoords (size coordinates))) (declare (dylan-type ncoords <integer>)))

  (local (local-method draw-rectangles () (declare (dylan-results))
          (cond ((eq color :|random|)
            (let ((no-of-colors (size $colors))))
            (loop for i :: <integer> from 0 below ncoords by 4 do
              (let ((color (aref $colors (random no-of-colors)))))
              (with-drawing-options medium :brush color :pen pen
                (draw-rectangle medium
                               (aref coordinates (+ i 0))
                               (aref coordinates (+ i 1))
                               (aref coordinates (+ i 2))
                               (aref coordinates (+ i 3))
                               :filled? filled?))))
          (t
            (with-drawing-options medium :brush color :pen pen
              (loop for i :: <integer> from 0 below ncoords by 4 do
                (draw-rectangle medium
                               (aref coordinates (+ i 0))
                               (aref coordinates (+ i 1))
                               (aref coordinates (+ i 2))
                               (aref coordinates (+ i 3))
                               :filled? filled?)))))))

  (multiple-value-bind (seconds microseconds) (timing
        (cond (buffer?
          (with-double-buffering medium
            (draw-rectangles)))
        (t
          (draw-rectangles)))))
  (let ((time (+ seconds (/ microseconds 1000000.0)))) (declare (dylan-type time <float>)))
  (let ((rate (floor/ nrects time))) (declare (dylan-type rate <integer>)))
  (setf (frame-status-message frame) (format-to-string "%d rectangles/second" rate)))

; The frame definition containing pane layouts and the
; slots for the various attributes of the rectangles
(define-frame <random-rectangles-test-frame> <simple-frame>
  slot (equal %number 10) , :init-keyword :number
  slot (equal %color $red) , :init-keyword :color
  slot (equal %thickness 1) , :init-keyword :thickness
  slot (equal %filled? nil) , :init-keyword :filled?
  slot (equal %buffer? nil) , :init-keyword :buffer?

  pane (color-radio-box frame)
    (make <radio-box>
         :items (vector (pair "Red" $red)
                       (pair "Blue" $blue)
                       (pair "Black" $black)
                       (pair "Random" :|random|))
         :value (%color frame)
         :label-key head
         :value-key tail
          :value-changed-callback redraw-color-change)

  pane (filled-radio-box frame)
    (make <radio-box>
         :items (vector (pair "Yes" t)
                       (pair "No" nil))
         :value (%filled? frame)
         :label-key head
         :value-key tail
          :value-changed-callback redraw-filled-change)

  pane (buffer-radio-box frame)
    (make <radio-box>
         :items (vector (pair "Yes" t)
                       (pair "No" nil))
         :value (%buffer? frame)
         :label-key head
         :value-key tail
          :value-changed-callback redraw-buffer-change)

  pane (thickness-list-box frame)
    (make <spin-box>
         :items (list 0 1 2 3)
         :value (%thickness frame)
         :value-changed-callback redraw-thickness-change)

  pane (number-text-field frame)
    (make <text-field>
         :label "Number"
         :value (%number frame)
         :value-type <integer>
         :value-changed-callback redraw-number-change)

  pane (rectangle-drawable frame)
    (make <rectangle-drawing-pane>
         :coordinates nil
         :display-function draw-test-rectangles)

  pane (main-layout frame)
    (vertically :spacing 5
      (make <table-layout>
             :x-spacing 10 :y-spacing 2
             :x-alignment (list :|right| :|left|) :y-alignment :|center|
           :columns 2
           :children (vector (make <label> :label "Color:")
                            (color-radio-box frame)
                            (make <label> :label "Filled?:")
                            (filled-radio-box frame)
                            (make <label> :label "Double buffering?:")
                            (buffer-radio-box frame)
                            (make <label> :label "Thickness:")
                            (thickness-list-box frame)
                            (make <label> :label "Number:")
                            (number-text-field frame)))
      (with-border :type :|sunken|
        (rectangle-drawable frame)))
  (layout frame) (main-layout frame)
  (status-bar frame) (make <status-bar>))

; Callback repaint methods for color, thickness, filling
; and number of rectangle changes
(defmethod redraw-color-change ((gadget <gadget>)) (declare (dylan-results))
  (let ((frame (sheet-frame gadget))))
  (setf (%color frame) (gadget-value gadget))
  (redraw-rectangles frame))

(defmethod redraw-thickness-change ((gadget <gadget>)) (declare (dylan-results))
  (let ((frame (sheet-frame gadget))))
  (setf (%thickness frame) (gadget-value gadget))
  (redraw-rectangles frame))

(defmethod redraw-filled-change ((gadget <gadget>)) (declare (dylan-results))
  (let ((frame (sheet-frame gadget))))
  (setf (%filled? frame) (gadget-value gadget))
  (redraw-rectangles frame))

(defmethod redraw-buffer-change ((gadget <gadget>)) (declare (dylan-results))
  (let ((frame (sheet-frame gadget))))
  (setf (%buffer? frame) (gadget-value gadget))
  (redraw-rectangles frame))

(defmethod redraw-number-change ((gadget <gadget>)) (declare (dylan-results))
  (let ((frame (sheet-frame gadget))))
  (let ((pane (rectangle-drawable frame))))
  (setf (%number frame) (gadget-value gadget))
  (invalidate-coordinates pane)
  (redraw-rectangles frame))

(defmethod redraw-rectangles
    ((frame <random-rectangles-test-frame>)) (declare (dylan-results))
  (with-busy-cursor frame
    (let ((pane (rectangle-drawable frame))))
    (unless (%buffer? frame)
      (clear-box* pane $everywhere))
    (repaint-sheet pane $everywhere)))

(install-test <random-rectangles-test-frame> "Random rectangles")

