;;; Module:       duim-gui-test-suite
;;; Author:       Andy Armstrong
;;; Synopsis:     DUIM test code
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Ruler pane

(defclass <ruler-pane>
    (<oriented-gadget-mixin>
     <basic-gadget>
     <drawing-pane>) ((dylan-slot
  keyword :orientation = :|vertical|)) (declare (dylan-modifiers sealed)))

(defmethod handle-repaint
    ((pane <ruler-pane>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (dylan-select gadget-orientation (pane)
    :|vertical| =>
      (multiple-value-bind (left top right bottom) (box-edges pane))
      (multiple-value-bind (width height) (values (- right left) (- bottom top)))
      (let ((gradations 10)))
      (let ((right-x (- width 50))))
      (let ((half-x (floor/ right-x 2))))
      (let ((quarter-x (floor/ right-x 4))))
      (loop for y from top to bottom by gradations do
        (dylan-case
          (equal (modulo y 100) 0) =>
            (draw-line medium 0 y right-x y)
            (draw-text medium (format-to-string "%d" y)
                      right-x y
                      :align-x :|left|
                      :align-y (dylan-case
                                 (eq y top) => :|top|
                                 (> y (- bottom gradations)) => :|bottom|
                                 otherwise => :|center|))
          (equal (modulo y 50) 0) =>
            (draw-line medium 0 y half-x y)
          otherwise =>
            (draw-line medium 0 y quarter-x y)))
    :|horizontal| =>
      (multiple-value-bind (left top right bottom) (box-edges pane))
      (multiple-value-bind (width height) (values (- right left) (- bottom top)))
      (let ((gradations 10)))
      (let ((bottom-y (- height 50))))
      (let ((half-y (floor/ bottom-y 2))))
      (let ((quarter-y (floor/ bottom-y 4))))
      (loop for x from left to right by gradations do
        (dylan-case
          (equal (modulo x 100) 0) =>
            (draw-line medium x 0 x bottom-y)
            (draw-text medium (format-to-string "%d" x)
                      x bottom-y
                      :align-x (dylan-case
                                 (eq x left) => :|left|
                                 (> x (- right gradations)) => :|right|
                                 otherwise => :|center|)
                      :align-y :|top|)
          (equal (modulo x 50) 0) =>
            (draw-line medium x 0 x half-y)
          otherwise =>
            (draw-line medium x 0 x quarter-y)))))

(defmethod do-compose-space
    ((pane <ruler-pane>) &key width height)
 (declare (dylan-results (space-requirement <space-requirement>)))
  (let ((vertical? (equal (gadget-orientation pane) :|vertical|))))
  (let ((width (cond (vertical? 100) (t 401)))))
  (let ((height (cond (vertical? 401) (t 100)))))
  (let ((max-width (cond (vertical? 100) (t $fill)))))
  (let ((max-height (cond (vertical? $fill) (t 100)))))
  (make <space-requirement>
       :width width :min-width 100 :max-width max-width
       :height height :min-height 100 :max-height max-height))


;/ grid display pane

(defclass <checkboard-pane> (<drawing-pane>) () (declare (dylan-modifiers sealed)))

(defmethod handle-repaint
    ((pane <checkboard-pane>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (let ((first-filled? nil)))
  (multiple-value-bind (width height) (sheet-size pane))
  (loop for x from 0 below width by 50 do
    (let ((filled? first-filled?)))
    (loop for y from 0 below height by 50 do
      (draw-rectangle medium x y (+ x 50) (+ y 50) :filled? filled?)
      (setf filled? (not filled?)))
    (setf first-filled? (not first-filled?))))

(defmethod do-compose-space
    ((pane <checkboard-pane>) &key width height)
 (declare (dylan-results (space-requirement <space-requirement>)))
  (make <space-requirement>
       :width 800 :min-width 1 :max-width $fill
       :height 800 :min-height 1 :max-height $fill))


;/ scroll testing

(defmethod test-scrolling
    ((frame <frame>)) (declare (dylan-results))
  (contain (scrolling
            (make <ruler-pane> :height 800))
          :title "Simple Scrolling Test"
          :height 400))

(defmethod test-two-pane-scrolling
    ((frame <frame>)) (declare (dylan-results))
  (let ((scroll-bar (make <scroll-bar> :orientation :|vertical|))))
  (let ((viewport1 (make <viewport>
           :child (make <ruler-pane>)
           :min-width 100
           :min-height 100
           :height 300
           :vertical-scroll-bar scroll-bar))))
  (let ((viewport2 (make <viewport>
           :child (make <ruler-pane>)
           :min-width 100
           :min-height 100
           :height 300
           :vertical-scroll-bar scroll-bar))))
  (contain (with-border :type :|sunken|
            (horizontally
              viewport1
              viewport2
              scroll-bar))
          :title "Two Pane Scrolling Test"))

(defmethod test-three-pane-scrolling
    ((frame <frame>)) (declare (dylan-results))
  (let ((horizontal-bar (make <scroll-bar> :orientation :|horizontal|))))
  (let ((vertical-bar (make <scroll-bar> :orientation :|vertical|))))
  (let ((horizontal-ruler (make <viewport>
           :child (make <ruler-pane> :orientation :|horizontal|)
           :horizontal-scroll-bar horizontal-bar))))
  (let ((vertical-ruler (make <viewport>
           :child (make <ruler-pane> :orientation :|vertical|)
           :vertical-scroll-bar vertical-bar))))
  (let ((viewport (make <viewport>
           :child (make <checkboard-pane>)
           :min-width 300
           :min-height 300
           :horizontal-scroll-bar horizontal-bar
           :vertical-scroll-bar vertical-bar))))
  (let ((table-contents (vector (vector nil horizontal-ruler nil)
             (vector vertical-ruler viewport vertical-bar)
             (vector nil horizontal-bar nil)))))
  (contain (with-border :type :|sunken| :width 300 :height 300
            (make <table-layout> :contents table-contents))
          :title "Three Pane Scrolling Test"))

(defmethod test-gadget-scrolling
    ((frame <frame>) &key (orientation :|vertical|)) (declare (dylan-results))
  (contain (scrolling :width 100 :height 100
            (make <radio-box>
                 :items (range :from 1 :to 20)
                 :label-key (lambda (i) (format-to-string "%d" i))
                 :orientation orientation))
          :title "Gadget Scrolling Test"))


;/ Advanced scrolling

(defmethod make-spreadsheet
    ((frame <frame>)) (declare (dylan-results (table <table-layout>)))
  (with-frame-manager (frame-manager frame)
    (let ((children (make <vector> :size 100))))
    (loop for x from 0 below 10 do
      (loop for y from 0 below 10 do
        (let ((label (format-to-string "Position %d, %d" x y))))
        (setf (aref children (+ x (* y 10))) (make <push-button> :label label))))
    (make <table-layout>
         :columns 10
         :x-spacing 4
         :y-spacing 4
         :children children)))

(defmethod test-advanced-scrolling
    ((frame <frame>)) (declare (dylan-results))
  (contain (scrolling :width 300 :height 200
            (make-spreadsheet frame))
          :title "Advanced Scrolling Test"))


;/ Hand-rolled scrolling

(defclass <hand-rolled-scrolling-pane>
    (<scrolling-sheet-mixin>
     <drawing-pane>) ((dylan-slot
  slot top-line-number :: <integer> = 0) (dylan-slot
  constant slot last-line-number :: <integer> = 300)) (declare (dylan-modifiers sealed)))

(defmethod do-allocate-space
    ((pane <hand-rolled-scrolling-pane>) (width <integer>) (height <integer>)) (declare (dylan-results))
  (next-method)
  (update-scroll-bars pane))

(defun visible-lines
    ((pane <hand-rolled-scrolling-pane>)) (declare (dylan-results (lines <integer>)))
  (let ((_port (port pane))))
  (multiple-value-bind (width height) (sheet-size pane))
  (ignore width)
  (let ((text-style (get-default-text-style _port pane))))
  (let ((text-height (font-height text-style _port))))
  (let ((top-line (top-line-number pane))))
  (+ (floor/ height text-height) top-line))

(defmethod line-scroll-amount
    ((pane <hand-rolled-scrolling-pane>) (orientation (eql :|vertical|)))
 (declare (dylan-results (amount <integer>)))
  1)

(defmethod page-scroll-amount
    ((pane <hand-rolled-scrolling-pane>) (orientation (eql :|vertical|)))
 (declare (dylan-results (amount <integer>)))
  (- (visible-lines pane) 1))

(defmethod sheet-scroll-range
    ((pane <hand-rolled-scrolling-pane>))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (values 0 0 1 (last-line-number pane)))

(defmethod sheet-visible-range
    ((pane <hand-rolled-scrolling-pane>))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (let ((top-line (top-line-number pane))))
  (values 0 top-line 1 (+ top-line (visible-lines pane))))

(defmethod set-sheet-visible-range
    ((pane <hand-rolled-scrolling-pane>)
     (left <real>) (top <real>) (right <real>) (bottom <real>)) (declare (dylan-results))
  (ignore left right bottom)
  (setf (top-line-number pane) (round top))
  (clear-box* pane $everywhere)
  (repaint-sheet pane $everywhere))

(defmethod handle-repaint
    ((pane <hand-rolled-scrolling-pane>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (let ((_port (port pane))))
  (let ((text-style (get-default-text-style _port pane))))
  (let ((text-height (font-height text-style _port))))
  (let ((top-line (top-line-number pane))))
  (let ((bottom-line (visible-lines pane))))
  (loop for i from top-line to bottom-line ,
       count from 0 do
    (draw-text medium (format-to-string "%d" i) 0 (* count text-height) :align-y :|top|)))

(define-frame <hand-rolled-scrolling-test-frame> <simple-frame>
  pane (scrolling-pane frame)
    (make <hand-rolled-scrolling-pane>)
  (layout frame)
    (scrolling :scroll-bars :|vertical|
      (scrolling-pane frame)))

(defmethod test-hand-rolled-scrolling
    ((frame <frame>)) (declare (dylan-results))
  (let ((test-frame (make <hand-rolled-scrolling-test-frame>
           :owner frame
           :title "Hand Rolled Scrolling Test"))))
  (start-frame test-frame))


;/ Scrolling frame

(defparameter $scrolling-test-frame-tests (vector (vector "Simple" test-scrolling)
           (vector "Two-Pane" test-two-pane-scrolling)
           (vector "Three-Pane" test-three-pane-scrolling)
           (vector "Gadget" test-gadget-scrolling)
           (vector "Advanced" test-advanced-scrolling)
           (vector "Hand Rolled" test-hand-rolled-scrolling)))

(define-frame <scrolling-tests-frame> <simple-frame>
  pane (tests frame)
    (make <list-control>
         :items $scrolling-test-frame-tests
         :lines (size $scrolling-test-frame-tests)
         :label-key first
         :value-key second
         :activate-callback (lambda ((sheet <sheet>))
                              (funcall (gadget-value sheet) (sheet-frame sheet))))
  pane (main-layout frame)
    (tests frame)
  (layout frame) (main-layout frame))

(install-test <scrolling-tests-frame> "Scrolling")
