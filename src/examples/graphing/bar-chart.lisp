;;; Module:       duim-graphing-internals
;;; Author:       Scott McKay
;;; Synopsis:     Simple bar charts for DUIM
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Simple bar charts

; A bar chart consists of a collection gadget (i.e., the bar chart itself)
; and a set of bars that act as the collection gadget's items.  Bars are
; subclassable so that client programmers can associate application data
; with them.


;/ Bar charts

(defclass <bar-chart>
    (<scrolling-gadget-mixin>
     <action-gadget-mixin>
     <popup-menu-gadget-mixin>
     <oriented-gadget-mixin>
     <choice-gadget>) ((dylan-slot
  ; For a chart with vertical bars, the scaling determines the bar heights
  ; For a chart with horizontal bars, the scaling determines the bar widths
  slot bar-scaling :: <real> = 1.0 ,
    :init-keyword :scaling) (dylan-slot
  ; For a chart with vertical bars, the minor size gives the bar width
  ; For a chart with horizontal bars, the minor size gives the bar height
  slot bar-minor-size :: <integer> = 5 ,
    :init-keyword :minor-size) (dylan-slot
  slot bar-spacing :: <integer> = 5 ,
    :init-keyword :spacing)) (declare (dylan-modifiers open abstract)))

; This is the class that clients should subclass
(defclass <bar-chart-pane>
    (<standard-input-mixin>
     <standard-repainting-mixin>
     <permanent-medium-mixin>
     <bar-chart>
     <layout-pane>) () (declare (dylan-modifiers open abstract)))

(defclass <simple-bar-chart-pane>
    (<bar-chart-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <frame-manager>) (class (eql <bar-chart>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <simple-bar-chart-pane> nil))


(defmethod do-compose-space
    ((chart <bar-chart-pane>) &key width height)
 (declare (dylan-results (space-req <space-requirement>)))
  (default-space-requirements chart :width width :height height))

(defmethod do-allocate-space
    ((chart <bar-chart-pane>) (width <integer>) (height <integer>)) (declare (dylan-results))
  (ignore width)
  (dylan-select gadget-orientation (chart)
    :|horizontal| =>
      (let ((x (bar-spacing chart))) (declare (dylan-type x <integer>)))
      (loop for bar :: <bar-pane> in sheet-children (chart) do
        (unless (sheet-withdrawn? bar)
          (let ((space-req (compose-space bar))))
          (multiple-value-bind (w w- w+ h h- h+) (space-requirement-components bar space-req))
          (ignore w- w+ h- h+)
          (set-sheet-edges bar x (- (- height 2) h) (+ x w) (- height 2))
          (setf x (+ (+ x w) (bar-spacing bar)))))
    :|vertical| =>
      ;---*** Do this
      nil))

; The items are the bars, which are the children!
(defmethod note-gadget-items-changed
    ((chart <bar-chart-pane>)) (declare (dylan-results))
  (next-method)
  (setf (sheet-children chart) (gadget-items chart))
  (when (sheet-mapped? chart)
    (funcall ; Hack to get the screen to redisplay
    clear-box* chart (sheet-region chart))
    (funcall ; Force relayout of all items, then notify up the sheet tree
    ; if anything changed
    relayout-parent chart)
    (setf (funcall ; Ensure that all kids are mapped
    sheet-mapped? chart :do-repaint? nil) t)
    (repaint-sheet chart $everywhere)
    (force-display chart)))

(defmethod note-gadget-selection-changed
    ((box <bar-chart-pane>)) (declare (dylan-results))
  (next-method)
  (let ((items (gadget-items chart))))
  (let ((selection (gadget-selection chart))))
  (local (local-method set-selection ((bar <bar-pane>) (selection <boolean>)) (declare (dylan-results))
          (setf (bar-selected? bar) selection)
          (repaint-sheet bar $everywhere)))
  (loop for bar in items do
    (set-selection bar nil))
  (loop for index in selection do
    (set-selection (aref items index) t)))

(defparameter $chart-pen (make <standard-pen> :width 1 :dashes nil))

(defmethod handle-repaint
    ((bar <bar-chart-pane>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (with-drawing-options medium :pen $chart-pen
    (multiple-value-bind (left top right bottom) (box-edges bar))
    (funcall ;--- I bet tick marks would be nice, too
    draw-line medium left top left bottom)
    (draw-line medium left (- bottom 1) right (- bottom 1))))


;/ Bars

; Note that the gadget value of a bar must be a real number,
; which will be used to cmopute the size of the bar
(defclass <bar>
    (<value-gadget>
     <action-gadget>) () (declare (dylan-modifiers open abstract)))

; This is the class that clients should subclass
(defclass <bar-pane>
    (<bar>
     <simple-pane>) ((dylan-slot
  sealed slot bar-selected? :: <boolean> = nil)) (declare (dylan-modifiers open abstract)))

(defclass <simple-bar-pane>
    (<bar-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <frame-manager>) (class (eql <bar>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <simple-bar-pane> nil))


; By default, the scaling comes from the chart
(defmethod bar-scaling
    ((bar <bar-pane>)) (declare (dylan-results (scaling <real>)))
  (bar-scaling (sheet-parent bar)))

; By default, the minor size comes from the chart
(defmethod bar-minor-size
    ((bar <bar-pane>)) (declare (dylan-results (spacing <integer>)))
  (bar-minor-size (sheet-parent bar)))

; By default, the spacing comes from the chart
(defmethod bar-spacing
    ((bar <bar-pane>)) (declare (dylan-results (spacing <integer>)))
  (bar-spacing (sheet-parent bar)))


(defmethod do-compose-space
    ((bar <bar-pane>) &key width height)
 (declare (dylan-results (space-req <space-requirement>)))
  (ignore width height)
  (let ((chart (sheet-parent bar))) (declare (dylan-type chart <bar-chart-pane>)))
  (dylan-select gadget-orientation (chart)
    :|horizontal| =>
      (let ((bar-width (bar-minor-size bar))))
      (let ((bar-height (floor (* (gadget-value bar) (bar-scaling bar))))))
      (make <space-requirement>
           :width bar-width :height bar-height)
    :|vertical| =>
      (let ((bar-height (bar-minor-size bar))))
      (let ((bar-width (floor (* (gadget-value bar) (bar-scaling bar))))))
      (make <space-requirement>
           :width bar-width :height bar-height)))

(defparameter $bar-pen $chart-pen)
(defparameter $bar-brush (make-gray-color 0.80))

(defmethod handle-repaint
    ((bar <bar-pane>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (multiple-value-bind (left top right bottom) (box-edges bar))
  (with-drawing-options medium :brush $bar-brush
    (draw-rectangle medium left top right bottom :filled? t))
  (with-drawing-options medium :pen $bar-pen :brush (and (not (bar-selected? bar)) $bar-brush)
    (draw-rectangle medium left top right bottom :filled? nil)))

(defmethod handle-event
    ((bar <bar-pane>) (event <button-press-event>)) (declare (dylan-results))
  (when (gadget-enabled? bar)
    (let ((chart (set-bar-chart-selection bar event))) (declare (dylan-type chart <bar-chart-pane>)))
    (dylan-select event-button (event)
      $left-button => nil
      $middle-button =>
        (activate-gadget chart)
      $right-button =>
        (execute-popup-menu-callback
          chart (gadget-client chart) (gadget-id chart) bar
           :x (event-x event) :y (event-y event)))))

(defmethod handle-event
    ((bar <bar-pane>) (event <double-click-event>)) (declare (dylan-results))
  (when (and (gadget-enabled? bar)
        (eq (event-button event) $left-button))
    ; Set the selection and activate
    (let ((chart (set-bar-chart-selection bar event))) (declare (dylan-type chart <bar-chart-pane>)))
    (activate-gadget chart)))

(defmethod set-bar-chart-selection
    ((bar <bar-pane>) event) (declare (dylan-results (chart <bar-chart-pane>)))
  (let ((chart (sheet-parent bar))) (declare (dylan-type chart <bar-chart-pane>)))
  (let ((items (gadget-items chart))))
  (let ((selection (gadget-selection chart))))
  (let ((index (position items bar))))
  (local (local-method set-selection ((bar <bar-pane>) (selection <boolean>)) (declare (dylan-results))
          (setf (bar-selected? bar) selection)
          (repaint-sheet bar $everywhere)))
  (dylan-select gadget-selection-mode (chart)
    :|none| => nil
    :|single| =>
      (loop for index in selection do
        (set-selection (aref items index) nil))
      (setf (gadget-selection chart :do-callback? t) (vector index))
      (set-selection (aref items index) t)
    :|multiple| =>
      (cond ((eq (event-modifier-state event) $shift-key)
        ; Adding to or removing from selection
        (cond ((member? index selection)
          (setf (gadget-selection chart :do-callback? t) (remove selection index))
          (set-selection (aref items index) nil))
        (t
          (setf (gadget-selection chart :do-callback? t) (add selection index))
          (set-selection (aref items index) t))))
      (t
        (loop for index in selection do
          (set-selection (aref items index) nil))
        (setf (gadget-selection chart :do-callback? t) (vector index))
        (set-selection (aref items index) t))))
  chart)


#|
chart := contain(make(<bar-chart>, width: 200, height: 100));

gadget-items(chart) := vector(make(<bar>, value: 20),
                              make(<bar>, value: 10),
                              make(<bar>, value: 30));

gadget-value(chart) & gadget-value(gadget-value(chart));
|#
