;;; Module:       duim-examples
;;; Author:       Andy Armstrong, Scott McKay
;;; Synopsis:     DUIM example code
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Smooth graphics

(defclass <graphics-area> (<simple-pane>) ((dylan-slot
  slot %pixmap = nil)))

(defmethod graphics-area-pixmap ((sheet <graphics-area>))
  (or (%pixmap sheet)
    (setf (%pixmap sheet)
         (with-sheet-medium (equal medium sheet)
           (make-pixmap medium 200 200)))))

(defmethod handle-repaint
    ((sheet <graphics-area>) (medium <medium>) (region <region>))
 (declare (dylan-results))
  (with-double-buffering medium :pixmap (graphics-area-pixmap sheet)
    (test-repaint medium region)))

(defmethod test-repaint ((medium <medium>) (region <region>))
  (clear-box* medium region)
  (loop for i from 0 below 150 do
    (clear-box medium i i (+ i 50) (+ i 50))
    (draw-rectangle medium i i (+ i 50) (+ i 50))))

(define-frame <smooth-graphics-frame> <simple-frame>
  pane (graphics-area frame)
    (make <graphics-area> :width 300 :height 300)
  pane (main-layout frame)
    (vertically
      (graphics-area frame))
  (layout frame) (main-layout frame))

(install-example <smooth-graphics-frame> "Smooth Graphics")

