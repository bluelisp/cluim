;;; Module:       duim-examples
;;; Author:       Andy Armstrong, Scott McKay
;;; Synopsis:     DUIM example code
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.examples)

;/ Smooth graphics

(defclass graphics-area (drawing-pane)
  ((%pixmap :initform nil :accessor %pixmap)))

(defmethod graphics-area-pixmap ((sheet graphics-area))
  (%pixmap sheet))

(defmethod handle-repaint ((sheet graphics-area) (medium medium) (region region))
  (let ((pixmap (or (%pixmap sheet)
                    (setf (%pixmap sheet) (make-pixmap medium 200 200)))))
    (with-double-buffering (buffer medium :pixmap pixmap :width 200 :height 200)
      (test-repaint buffer region)))
  (values))

(defmethod paint-sheet ((sheet graphics-area) (medium medium) region)
  (handle-repaint sheet medium region))

(defmethod cluim::do-note-sheet-detached :before ((sheet graphics-area))
  (when (%pixmap sheet)
    (destroy-pixmap (%pixmap sheet))
    (setf (%pixmap sheet) nil)))

(defmethod test-repaint ((medium medium) (region region))
  (clear-box* medium region)
  (loop for i from 0 below 150 do
    (clear-box medium i i (+ i 50) (+ i 50))
    (draw-rectangle medium i i (+ i 50) (+ i 50))))

(define-frame smooth-graphics-frame (simple-frame)
  (:pane (graphics-area frame)
    (make-instance 'graphics-area :width 300 :height 300))
  (:pane (main-layout frame)
    (vertically ()
      (graphics-area frame)))
  (:layout (frame) (main-layout frame)))

(install-example 'smooth-graphics-frame "Smooth Graphics")

