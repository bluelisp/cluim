;;; Module:       duim-gadget-panes-internals
;;; Synopsis:     DUIM concrete gadget panes
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Generic implementation of progress note panes

(defclass <progress-bar-pane>
    (<simple-pane> <progress-bar>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <frame-manager>) (class (eql <progress-bar>)) &key) (declare (dylan-modifiers sideways))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <progress-bar-pane> nil))

(define-domain make sealed singleton (<progress-bar-pane>))
(define-domain initialize sealed <progress-bar-pane>)

(defmethod do-compose-space
    ((pane <progress-bar-pane>) &key width height)
 (declare (dylan-results (space-req <space-requirement>)))
  (ignore height)
  (let ((min-width 100)))
  (let ((height 12)))
  (make <space-requirement>
       :min-width min-width :width (max (or width 0) min-width) :max-width $fill
       :min-height height :height height :max-height height))

(defconstant $progress-note-brush (make-gray-color 0.7))

(defmethod handle-repaint
    ((pane <progress-bar-pane>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (let ((value (gadget-value pane))))
  (multiple-value-bind (left top right bottom) (box-edges pane))
  (let ((range (gadget-value-range pane))))
  (let ((start-value (aref range 0))))
  (let ((total-range (- (aref range (- (size range) 1)) start-value))))
  (let ((width (- right left))))
  (let ((filled-width (floor/ (* (- value start-value) width) total-range))))
  (with-drawing-options pane :brush $progress-note-brush
    (draw-rectangle medium left top (+ left filled-width) bottom))
  (with-drawing-options pane :brush $background
    (draw-rectangle medium (+ left filled-width) top right bottom))
  (draw-rectangle medium left top (- right 1) (- bottom 1) :filled? nil))

(defmethod note-gadget-value-changed
    ((pane <progress-bar-pane>)) (declare (dylan-results))
  (when (sheet-mapped? pane)
    (repaint-sheet pane $everywhere)
    (force-display pane)))
