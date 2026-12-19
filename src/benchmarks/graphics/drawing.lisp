;;; Module:    duim-graphics-benchmarks
;;; Author:    Andy Armstrong, Shri Amit
;;; Synopsis:  Benchmarking of basic drawing operations
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(defconstant $colors (vector $red $green $blue $black))

(defconstant <coordinates> (limited <simple-object-vector> :of <integer>))
(defconstant <colors> (limited <simple-object-vector> :of <color>))

(defconstant $drawing-operations (make <stretchy-vector>))

(defclass <graphics-state> (<object>) ((dylan-slot
  slot %color = $red ,
    :init-keyword :color) (dylan-slot
  slot %thickness :: <integer> = 1 ,
    :init-keyword :thickness) (dylan-slot
  slot %filled? :: <boolean> = nil ,
    :init-keyword :filled?)))

(defclass <graphics-info> (<object>) ((dylan-slot
  constant slot %state :: <graphics-state> ,
    :required-init-keyword :state) (dylan-slot
  constant slot %count :: <integer> ,
    :required-init-keyword :count) (dylan-slot
  slot %colors :: false-or (<colors>) = nil ,
    :init-keyword :colors)))

(defmethod initialize ((info <graphics-info>) &key) (declare (dylan-results))
  (next-method)
  (let ((count (%count info))))
  (setf (%colors info) (compute-random-colors count)))

(defun install-drawing-benchmark
    ((class (subclass <graphics-info>)) (title <string>)) (declare (dylan-results))
  (add! $drawing-operations (pair title class)))

(defun drawing-operation-name
    ((class (subclass <graphics-info>))) (declare (dylan-results (name <string>)))
  (block return
    (loop for pair :: <pair> in $drawing-operations do
      (cond ((eq (tail pair) class)
        (return (head pair)))))))

(defclass <graphics-drawing-pane> (<drawing-pane>) ((dylan-slot
  slot %info :: false-or (<graphics-info>) = nil)))

(defmethod invalidate-graphics-info
    ((pane <graphics-drawing-pane>)) (declare (dylan-results))
  (let ((old-info (%info pane))))
  (setf (%info pane) nil)
;  pane.%info := old-info & make(object-class(old-info), count: old-info.%count)
)

; When the rectangle resizes then force the coordinates to be recomputed
; so that they fill the new space.
(defmethod do-allocate-space
    ((pane <graphics-drawing-pane>) (width <integer>) (height <integer>))
 (declare (dylan-results))
  (next-method)
  (invalidate-graphics-info pane))

; Returns max random coordinates based on the width and height
; of the drawing pane
(defmethod compute-random-coordinates
    ((nrects <integer>) (width <integer>) (height <integer>) &key (points 2))
 (declare (dylan-results (coordinates <coordinates>)))
  (let ((size (* points 2))))
  (let ((ncoords (* nrects size))))
  (let ((coordinates (make <coordinates> :size ncoords))) (declare (dylan-type coordinates <coordinates>)))
  (loop for i :: <integer> from 0 below ncoords by size do
    (loop for j :: <integer> from 0 below size by 2 do
      (setf (aref coordinates (+ (+ i j) 0)) (random width))
      (setf (aref coordinates (+ (+ i j) 1)) (random height))))
  coordinates)

; Returns max random coordinates based on the width and height
; of the drawing pane
(defmethod compute-random-colors
    ((count <integer>)) (declare (dylan-results (colors <colors>)))
  (let ((colors (make <colors> :size count))) (declare (dylan-type colors <colors>)))
  (let ((different-colors (size $colors))))
  (loop for i :: <integer> from 0 below count do
    (setf (aref colors i) (aref $colors (random different-colors))))
  colors)

; The main display function to draw the rectangles with various
; options
(defmethod draw-benchmark-graphics
    ((pane <graphics-drawing-pane>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (ignore region)
  (let ((frame (sheet-frame pane))))
  (multiple-value-bind (width height) (sheet-size pane))
  (let ((graphics-class (%graphics-class frame))))
  (let ((info (or (%info pane)
        (progn
            (setf (%info pane) (make graphics-class
                               :count (%count frame)
                               :state (%state frame)
                               :width width :height height)))))) (declare (dylan-type info <graphics-info>)))
  (let ((count (%count info))))
  (let ((coordinates (%coordinates info))) (declare (dylan-type coordinates <coordinates>)))

  (profiling cpu-time-seconds cpu-time-microseconds allocation
    (draw-graphics pane medium info)
  results
    (let ((time (+ cpu-time-seconds (/ cpu-time-microseconds 1000000.0)))) (declare (dylan-type time <float>)))
    (let ((rate (floor/ count time))) (declare (dylan-type rate <integer>)))
    (setf (frame-status-message frame)
      (format-to-string "%d %s/second, allocated %s"
                          rate
                          (as-lowercase (drawing-operation-name graphics-class))
                          (dylan-case
                            (< allocation (* 10 1024)) =>
                              (format-to-string "%d bytes" allocation)
                            (< allocation (* (* 10 1024) 1024)) =>
                              (format-to-string "%= Kbytes" (floor/ allocation 1024))
                            otherwise =>
                              (format-to-string "%= Mbytes" (floor/ allocation (* 1024 1024))))))))


;/ drawing-benchmark-definer

(define-macro drawing-benchmark-definer
  (dylan-brace define drawing-benchmark ? (class:name ? title:expression ? points:expression)
      ? body:body
    end)
    =>
    (dylan-brace
      define class "<" ## ? class ## (funcall "-info>" <graphics-info>)
        slot %coordinates :: (equal (false-or <coordinates>) nil)
          :init-keyword :coordinates
      end class "<" ## ? class ## "-info>"

      define (local-method initialize
          ((info "<") ## ? class ## "-info>" &next next-method &key width height) (declare (dylan-results))
        (next-method)
        (setf (%coordinates info)
          (compute-random-coordinates (%count info) width height :points ? points)))

      define (local-method draw-graphics
          ((pane <graphics-drawing-pane>) ?= (medium <medium>) (info "<") ## ? class ## "-info>") (declare (dylan-results))
        (let ((?= nil))) coordinates :: (equal <coordinates> (%coordinates info))
        (let ((colors (%colors info))) (declare (dylan-type colors <colors>)))
        (let ((ncoords (size ?= coordinates))))
        (let ((points ?))) (* points 2)
        (let ((state (%state info))))
        (let ((color (%color state))))
        (let ((thickness (%thickness state))))
        (let ((?= nil))) (equal filled? (%filled? state))
        (let ((pen (make <pen> :width thickness))))
        (cond ((eq color :|random|)
          (let ((no-of-colors (size $colors))))
          (loop for ?= i :: <integer> from 0 below ncoords by points ,
               color :: <color> in colors do
            (with-drawing-options ?= medium :brush color :pen pen
              ? body)))
        (t
          (with-drawing-options ?= medium :brush color :pen pen
            (loop for ?= i :: <integer> from 0 below ncoords by points do
              ? body)))))

      (install-drawing-benchmark "<" ## ? class ## "-info>" ? title)))

(define-drawing-benchmark ellipse "Ellipse" , 2
  (draw-ellipse medium
               (aref coordinates (+ i 0))
               (aref coordinates (+ i 1))
               (aref coordinates (+ i 2)) 0
               0 (aref coordinates (+ i 3))
               :filled? filled?))

(define-drawing-benchmark line "Line" , 2
  (draw-line medium
            (aref coordinates (+ i 0))
            (aref coordinates (+ i 1))
            (aref coordinates (+ i 2))
            (aref coordinates (+ i 3))))

(define-drawing-benchmark point "Point" , 1
  (draw-point medium
             (aref coordinates (+ i 0))
             (aref coordinates (+ i 1))))

(define-drawing-benchmark rectangle "Rectangle" , 2
  (draw-rectangle medium
                 (aref coordinates (+ i 0))
                 (aref coordinates (+ i 1))
                 (aref coordinates (+ i 2))
                 (aref coordinates (+ i 3))
                 :filled? filled?))

(define-drawing-benchmark triangle "Triangle" , 3
  (draw-triangle medium
                (aref coordinates (+ i 0))
                (aref coordinates (+ i 1))
                (aref coordinates (+ i 2))
                (aref coordinates (+ i 3))
                (aref coordinates (+ i 4))
                (aref coordinates (+ i 5))
                :filled? filled?))


;/ Frame

(defconstant $default-drawing-operation <rectangle-info>)

(define-frame <basic-drawing-benchmark-frame> <simple-frame>
  constant slot %state :: (equal <graphics-state> (make <graphics-state>))
  slot %count :: (equal <integer> 10) ,
    :init-keyword :number
  slot %graphics-class :: (equal (subclass <graphics-info>) $default-drawing-operation)

  pane (drawing-operation-pane frame)
    (make <option-box>
         :items $drawing-operations
         :value $default-drawing-operation
         :label-key head
         :value-key tail
         :value-changed-callback switch-drawing-operation)

  pane (color-radio-box frame)
    (make <radio-box>
         :items (vector (pair "Red" $red)
                       (pair "Blue" $blue)
                       (pair "Black" $black)
                       (pair "Random" :|random|))
         :value (%color (%state frame))
         :label-key head
         :value-key tail
          :value-changed-callback redraw-color-change)

  pane (filled-radio-box frame)
    (make <radio-box>
         :items (vector (pair "Yes" t)
                       (pair "No" nil))
         :value (%filled? (%state frame))
         :label-key head
         :value-key tail
          :value-changed-callback redraw-filled-change)

  pane (thickness-list-box frame)
    (make <spin-box>
         :items (list 0 1 2 3)
         :value (%thickness (%state frame))
         :value-changed-callback redraw-thickness-change)

  pane (number-text-field frame)
    (make <text-field>
         :label "Number"
         :value (%count frame)
         :value-type <integer>
         :value-changed-callback redraw-number-change)

  pane (graphics-pane frame)
    (make <graphics-drawing-pane>
         :coordinates nil
         :width 500 :height 300
         :display-function draw-benchmark-graphics)

  pane (main-layout frame)
    (vertically :spacing 8
      (make <table-layout>
             :x-spacing 10 :y-spacing 2
             :x-alignment (list :|right| :|left|) :y-alignment :|center|
           :columns 2
           :children (vector (make <label> :label "Shape:")
                            (drawing-operation-pane frame)
                            (make <label> :label "Color:")
                            (color-radio-box frame)
                            (make <label> :label "Filled?:")
                            (filled-radio-box frame)
                            (make <label> :label "Thickness:")
                            (thickness-list-box frame)
                            (make <label> :label "Number:")
                            (number-text-field frame)))
      (with-border :type :|sunken|
        (graphics-pane frame)))
  (layout frame) (main-layout frame)
  (status-bar frame) (make <status-bar>))

(defmethod switch-drawing-operation
    ((gadget <gadget>)) (declare (dylan-results))
  (let ((frame (sheet-frame gadget))))
  (let ((pane (graphics-pane frame))))
  (setf (%graphics-class frame) (gadget-value gadget))
  (invalidate-graphics-info pane)
  (redraw-graphics-pane frame))

; Callback repaint methods for color, thickness, filling
; and number of rectangle changes
(defmethod redraw-color-change ((gadget <gadget>)) (declare (dylan-results))
  (let ((frame (sheet-frame gadget))))
  (let ((pane (graphics-pane frame))))
  (setf (%color (%state frame)) (gadget-value gadget))
  (redraw-graphics-pane frame))

(defmethod redraw-thickness-change ((gadget <gadget>)) (declare (dylan-results))
  (let ((frame (sheet-frame gadget))))
  (let ((pane (graphics-pane frame))))
  (setf (%thickness (%state frame)) (gadget-value gadget))
  (redraw-graphics-pane frame))

(defmethod redraw-filled-change ((gadget <gadget>)) (declare (dylan-results))
  (let ((frame (sheet-frame gadget))))
  (let ((pane (graphics-pane frame))))
  (setf (%filled? (%state frame)) (gadget-value gadget))
  (redraw-graphics-pane frame))

(defmethod redraw-number-change ((gadget <gadget>)) (declare (dylan-results))
  (let ((frame (sheet-frame gadget))))
  (let ((pane (graphics-pane frame))))
  (setf (%count frame) (gadget-value gadget))
  (invalidate-graphics-info pane)
  (redraw-graphics-pane frame))

(defmethod redraw-graphics-pane
    ((frame <basic-drawing-benchmark-frame>)) (declare (dylan-results))
  (let ((pane (graphics-pane frame))))
  (clear-box* pane $everywhere)
  (repaint-sheet pane $everywhere))

(install-benchmark <basic-drawing-benchmark-frame> "Basic Drawing")
