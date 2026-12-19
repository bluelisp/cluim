;;; Module:       duim-graphing-internals
;;; Author:       Scott McKay
;;; Synopsis:     Simple bar charts for DUIM
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.graphing)

;/ Simple bar charts

; A bar chart consists of a collection gadget (i.e., the bar chart itself)
; and a set of bars that act as the collection gadget's items.  Bars are
; subclassable so that client programmers can associate application data
; with them.


;/ Bar charts

(defclass bar-chart (basic-choice-gadget)
  (;; For a chart with vertical bars, the scaling determines the bar heights
   ;; For a chart with horizontal bars, the scaling determines the bar widths
   (scaling :initarg :scaling :initform 1.0 :accessor bar-scaling)
   ;; For a chart with vertical bars, the minor size gives the bar width
   ;; For a chart with horizontal bars, the minor size gives the bar height
   (minor-size :initarg :minor-size :initform 5 :accessor bar-minor-size)
   (spacing :initarg :spacing :initform 5 :accessor bar-spacing)
   (orientation :initarg :orientation :initform :horizontal :reader gadget-orientation))
  (:default-initargs :height 100))

; This is the class that clients should subclass
(defclass bar-chart-pane (bar-chart) ())

(defclass simple-bar-chart-pane (bar-chart-pane) ())

(defmethod class-for-make-pane
    ((manager cluim::frame-manager) (class (eql 'bar-chart)) &rest options &key &allow-other-keys)
  (declare (ignore options))
  (values 'simple-bar-chart-pane nil))


(defmethod cluim::do-compose-space ((chart bar-chart) &key width height)
  (cluim::default-space-requirement chart :width width :height height))

(defun bar-rectangle (chart bar offset width height)
  (multiple-value-bind (w h) (compose-space bar)
    (if (eq (gadget-orientation chart) :horizontal)
        (let ((baseline (max 1 (- height 2))))
          (values offset (max 0 (- baseline h)) (min width (+ offset w)) baseline
                  (+ offset w (bar-spacing bar))))
        (values 1 offset (min width (+ 1 w)) (min height (+ offset h))
                (+ offset h (bar-spacing bar))))))

(defmethod cluim::do-allocate-space ((chart bar-chart) width height)
  (let ((offset (bar-spacing chart)))
    (loop for bar across (gadget-items chart)
          unless (cluim::sheet-withdrawn-p bar)
            do (multiple-value-bind (left top right bottom next-offset)
                   (bar-rectangle chart bar offset width height)
                 (set-sheet-edges bar left top (max left right) (max top bottom))
                 (setf offset next-offset)))))

; The items are the bars, which are the children!
(defmethod initialize-instance :after ((chart bar-chart) &key)
  (setf (sheet-children chart) (gadget-items chart)))

(defmethod cluim::note-gadget-items-changed ((chart bar-chart))
  (setf (sheet-children chart) (gadget-items chart))
  ; Force relayout of all items, then notify up the sheet tree
  ; if anything changed
  (multiple-value-bind (width height) (sheet-size chart)
    (cluim::do-allocate-space chart width height))
  (repaint chart))

(defmethod cluim::note-gadget-selection-changed ((chart bar-chart))
  (loop for bar across (gadget-items chart)
        for index from 0
        do (setf (bar-selected-p bar) (not (null (find index (gadget-selection chart))))))
  (call-next-method))

(defparameter *chart-pen* (make-pen :width 1))

(defmethod paint-sheet ((chart bar-chart) (medium medium) region)
  (multiple-value-bind (width height) (sheet-size chart)
    (with-drawing-options (medium :pen *chart-pen*)
      ;--- I bet tick marks would be nice, too
      (draw-line medium 1 0 1 height)
      (draw-line medium 0 (- height 1) width (- height 1)))
    ;; Bars share the chart canvas. Each bar can specialize PAINT-SHEET.
    (loop for bar across (gadget-items chart)
          unless (cluim::sheet-withdrawn-p bar)
            do (paint-sheet bar medium region))))


;/ Bars

; Note that the gadget value of a bar must be a real number,
; which will be used to cmopute the size of the bar
(defclass bar (cluim::basic-value-gadget simple-pane)
  ((selected :initform nil :accessor bar-selected-p))
  (:default-initargs :value 0 :accepts-focus-p nil))

; This is the class that clients should subclass
(defclass bar-pane (bar) ())

(defclass simple-bar-pane (bar-pane) ())

(defmethod class-for-make-pane
    ((manager cluim::frame-manager) (class (eql 'bar)) &rest options &key &allow-other-keys)
  (declare (ignore options))
  (values 'simple-bar-pane nil))


; By default, the scaling comes from the chart
(defmethod bar-scaling ((bar bar)) (bar-scaling (sheet-parent bar)))

; By default, the minor size comes from the chart
(defmethod bar-minor-size ((bar bar)) (bar-minor-size (sheet-parent bar)))

; By default, the spacing comes from the chart
(defmethod bar-spacing ((bar bar)) (bar-spacing (sheet-parent bar)))


(defmethod cluim::do-compose-space ((bar bar) &key width height)
  (declare (ignore width height))
  (let ((major (max 0 (floor (* (gadget-value bar) (bar-scaling bar)))))
        (minor (bar-minor-size bar)))
    (if (eq (gadget-orientation (sheet-parent bar)) :horizontal)
        (make-space-requirement :width minor :height major)
        (make-space-requirement :width major :height minor))))

(defmethod cluim::note-gadget-value-changed :after ((bar bar))
  (let ((chart (sheet-parent bar)))
    (when chart
      (multiple-value-bind (width height) (sheet-size chart)
        (cluim::do-allocate-space chart width height))
      (repaint chart))))

(defparameter *bar-pen* *chart-pen*)
(defparameter *bar-brush* (make-gray-color 0.80))

(defmethod paint-sheet ((bar bar) (medium medium) region)
  (declare (ignore region))
  (multiple-value-bind (left top right bottom) (sheet-edges bar)
    (when (and (< left right) (< top bottom))
      (draw-rectangle medium left top right bottom :filled t :color *bar-brush*)
      (with-drawing-options (medium :pen *bar-pen*)
        (draw-rectangle medium left top right bottom :filled nil
                        :color (if (bar-selected-p bar) +black+ *bar-brush*))))))

(defmethod handle-event ((bar bar) (event button-press-event))
  (when (and (gadget-enabled-p bar) (gadget-enabled-p (sheet-parent bar)))
    (let ((chart (set-bar-chart-selection bar event)))
      (case (cluim::button-mask (event-button event))
        (#.+middle-button+ (activate-gadget chart))
        (#.+right-button+
         (multiple-value-bind (x y) (sheet-to-window bar (event-x event) (event-y event))
           (multiple-value-bind (local-x local-y) (window-to-sheet chart x y)
             (cluim::execute-popup-menu-callback chart (gadget-client chart) (cluim::gadget-id chart)
                                                bar :x local-x :y local-y))))))
    t))

(defmethod handle-event ((bar bar) (event double-click-event))
  (when (and (gadget-enabled-p bar) (gadget-enabled-p (sheet-parent bar))
             (= (cluim::button-mask (event-button event)) +left-button+))
    ; Set the selection and activate
    (activate-gadget (set-bar-chart-selection bar event))
    t))

(defmethod handle-event ((chart bar-chart) (event button-press-event))
  ;; Only the bars select values. The inherited list hit regions are unused.
  (declare (ignore event))
  nil)

(defmethod handle-event ((chart bar-chart) (event double-click-event))
  (declare (ignore event))
  nil)

(defun set-bar-chart-selection (bar event)
  (let* ((chart (sheet-parent bar))
         (index (position bar (gadget-items chart)))
         (selection (gadget-selection chart)))
    (unless (eq (gadget-selection-mode chart) :none)
      (gadget-selection-setter
       (if (and (eq (gadget-selection-mode chart) :multiple)
                (logtest +shift-key+ (event-modifier-state event)))
           ; Adding to or removing from selection
           (if (find index selection)
               (remove index selection)
               (concatenate 'vector selection (vector index)))
           (vector index))
       chart :do-callback-p t))
    chart))


;; The original CONTAIN example used values 20, 10 and 30 and inspected
;; the gadget value of the selected bar.
(defun run-bar-chart (&key port)
  (let* ((status (make-instance 'label :label "Select a bar"))
         (chart (make-instance 'simple-bar-chart-pane :width 200 :height 100
                               :scaling 2 :minor-size 32 :spacing 12 :value nil
                               :items (map 'vector (lambda (value)
                                                     (make-instance 'simple-bar-pane :value value))
                                           #(20 10 30))
                               :value-changed-callback
                               (lambda (chart)
                                 (let ((bar (gadget-value chart)))
                                   (setf (gadget-label status)
                                         (if bar (format nil "Value ~D" (gadget-value bar))
                                             "Select a bar"))))))
         (frame (make-instance 'simple-frame :title "Bar Chart"
                               :layout (make-instance 'column-layout :children (list chart status)))))
    (if port (start-frame frame :port port) (start-frame frame))
    frame))
