;;; Module:       duim-gadget-panes-internals
;;; Synopsis:     DUIM concrete gadget panes
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Simple implementation of carets

(defclass <simple-caret> (<basic-caret>) ((dylan-slot
  sealed slot %visible? = nil)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<simple-caret>))
(define-domain initialize sealed <simple-caret>)

(defmethod make-caret
    ((_port <basic-port>) (sheet <sheet>) &key x y width height) (declare (dylan-modifiers sideways))
 (declare (dylan-results (caret <simple-caret>)))
  (with-sheet-medium (equal medium sheet)
    (multiple-value-bind (w h) (text-size medium " "))
    (make <simple-caret>
         :port _port :sheet sheet
         :x (or x 0) :y (or y 0)
         :width (or width (ceiling w)) :height (or height (ceiling h)))))


(defmethod do-set-caret-position
    ((caret <simple-caret>) (x <integer>) (y <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (when (%visible? caret)
    (multiple-value-bind (old-x old-y) (caret-position caret))
    (multiple-value-bind (width height) (caret-size caret))
    (draw-caret caret old-x old-y width height nil)
    (draw-caret caret x y width height t)))

(defmethod do-set-caret-size
    ((caret <simple-caret>) (width <integer>) (height <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (when (%visible? caret)
    (multiple-value-bind (x y) (caret-position caret))
    (multiple-value-bind (old-width old-height) (caret-size caret))
    (draw-caret caret x y old-width old-height nil)
    (draw-caret caret x y width height t)))

(defmethod do-show-caret
    ((caret <simple-caret>) &key tooltip?) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore tooltip?)
  (unless (%visible? caret)
    (multiple-value-bind (x y) (caret-position caret))
    (multiple-value-bind (width height) (caret-size caret))
    (draw-caret caret x y width height t)))

(defmethod do-hide-caret
    ((caret <simple-caret>) &key tooltip?) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore tooltip?)
  (when (%visible? caret)
    (multiple-value-bind (x y) (caret-position caret))
    (multiple-value-bind (width height) (caret-size caret))
    (draw-caret caret x y width height nil)))


(defmethod draw-caret
    ((caret <simple-caret>) x y width height on?) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((sheet (caret-sheet caret))))
  (let ((_port (port sheet))))
  (let ((focus? (and _port (eq (port-input-focus _port) sheet)))))
  (with-sheet-medium (equal medium sheet)
    (with-drawing-options medium :brush $xor-brush
      (draw-rectangle medium x y (+ x width) (+ y height) :filled? focus?))
    (force-display medium))
  (setf (%visible? caret) on?))
