;;; Module:    duim-gui-test-suite
;;; author:    Andy Armstrong
;;; Synopsis:  An interactive test-suite for DUIM objects
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Test input sheet
(defclass <test-input-sheet> (<drawing-pane>) ((dylan-slot
  keyword :height = 50) (dylan-slot
  keyword :fixed-height? = t)))

(defmethod handle-repaint
    ((sheet <test-input-sheet>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (let ((color (cond ((eq sheet (frame-input-focus (sheet-frame sheet)))
        $red)
      (t
        $blue)))))
  (with-drawing-options medium :brush color
    (multiple-value-bind (left top right bottom) (box-edges region))
    (draw-rectangle medium left top right bottom)))

(defmethod handle-event
    ((sheet <test-input-sheet>) (event <input-focus-in-event>)) (declare (dylan-results))
  (repaint-sheet sheet $everywhere))

(defmethod handle-event
    ((sheet <test-input-sheet>) (event <input-focus-out-event>)) (declare (dylan-results))
  (repaint-sheet sheet $everywhere))

(defmethod sheet-handles-keyboard?
    ((sheet <test-input-sheet>)) (declare (dylan-results (handles-keyboard? <boolean>)))
  nil)


;/ Input focus frame
(define-frame <input-focus-frame> <simple-frame>
  pane (text-pane frame)
    (make <text-field>)
  pane (button frame)
    (make <push-button> :label "Press me!")
  pane (test-sheet frame)
    (make <test-input-sheet>)
  (layout frame)
    (vertically :spacing 2
      (horizontally :spacing 2
        (make <label> :label "Text:")
        (text-pane frame))
      (test-sheet frame)
      (button frame))
  (status-bar frame)
    (make <status-bar>))

(defmethod handle-event
    ((frame <input-focus-frame>) (event <frame-input-focus-changed-event>))
 (declare (dylan-results))
  (setf (frame-status-message frame)
    (format-to-string "Focus now in %=" (event-new-focus event))))

(install-test <input-focus-frame> "Input focus")
