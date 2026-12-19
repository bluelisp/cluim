;;; Module:       win32-scribble
;;; Author:       Scott McKay
;;; Synopsis:     Win32 version of the DUIM scribble application
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Simple scribble application

(defclass <scribble-pane> (<drawing-pane>) ((dylan-slot
  slot scribble-segment = nil) (dylan-slot
  constant slot scribble-segments = make (<stretchy-vector>)) (dylan-slot
  constant slot scribble-popup-menu-callback = nil ,
    :init-keyword :popup-menu-callback)))

(defmethod draw-segment
    ((medium <medium>) (segment <sequence>)) (declare (dylan-results))
  (draw-polygon medium segment :closed? nil :filled? nil))

; Draw the scribble as several unconnected polylines
(defmethod handle-repaint
    ((sheet <scribble-pane>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (ignore region)
  (loop for segment in sheet . scribble-segments do
    (draw-segment medium segment)))

(defmethod handle-button-event
    ((sheet <scribble-pane>)
     (event <button-press-event>)
     (button (eql $left-button))) (declare (dylan-results))
  (setf (scribble-segment sheet) (make <stretchy-vector>))
  (add-scribble-segment sheet (event-x event) (event-y event)))

(defmethod handle-button-event
    ((sheet <scribble-pane>)
     (event <pointer-drag-event>)
     (button (eql $left-button))) (declare (dylan-results))
  (add-scribble-segment sheet (event-x event) (event-y event)))

(defmethod handle-button-event
    ((sheet <scribble-pane>)
     (event <button-release-event>)
     (button (eql $left-button))) (declare (dylan-results))
  (when (add-scribble-segment sheet (event-x event) (event-y event))
    (add! (scribble-segments sheet) (scribble-segment sheet)))
  (setf (scribble-segment sheet) nil))

(defmethod handle-button-event
    ((sheet <scribble-pane>)
     (event <button-release-event>)
     (button (eql $right-button))) (declare (dylan-results))
  (let ((popup-menu-callback (scribble-popup-menu-callback sheet))))
  (when popup-menu-callback
    (popup-menu-callback sheet (event-x event) (event-y event))))

(defmethod add-scribble-segment
    ((sheet <scribble-pane>) x y) (declare (dylan-results (did-it? <boolean>)))
  (let ((segment (scribble-segment sheet))))
  ; The app can generate drag and release events before it has ever
  ; seen a press event, so be careful
  (when segment
    (add! segment x)
    (add! segment y)
    (draw-segment (sheet-medium sheet) segment)
    t))

(defmethod clear-surface ((sheet <scribble-pane>)) (declare (dylan-results))
  (setf (size (scribble-segments sheet)) 0)
  (clear-box* sheet (sheet-region sheet)))


;/ A top-level frame
(define-frame <scribble-frame> <simple-frame>
  pane (surface frame)
    (make <scribble-pane>
         :popup-menu-callback (lambda (sheet x y)
                                (let ((frame (sheet-frame sheet))))
                                (popup-scribble-menu frame x y))
         :width 300 :max-width $fill
         :height 200 :max-height $fill)
  pane (print-menu-box frame)
    (make <menu-box>
         :children (vector (make <menu-button>
                               :label "Page Setup..."
                               :activate-callback (lambda (button)
                                                    (scribble-page-setup frame)))
                          (make <menu-button>
                               :label "Print..."
                               :activate-callback (lambda (button)
                                                    (scribble-print frame)))))
  pane (file-menu frame)
    (make <menu>
         :label "File"
         :children (vector (make <menu-button>
                               :label "Clear"
                               :activate-callback (lambda (button)
                                                    (clear-surface (surface frame))))
                          (print-menu-box frame)
                          (make <menu-button>
                               :label "Exit"
                               :activate-callback (lambda (button)
                                                    (exit-frame (sheet-frame button))))))
  pane (scribble-popup-menu frame)
    (make <menu>
         :owner (surface frame)
         :children (vector (make <menu-button>
                               :label "&Clear"
                               :activate-callback (lambda (button)
                                                    (ignore button)
                                                    (clear-surface (surface frame))))))
  (layout frame) (surface frame)
  (menu-bar frame)
    (make <menu-bar> :children (vector (file-menu frame))))

(defmethod popup-scribble-menu
    ((frame <scribble-frame>) (x <integer>) (y <integer>)) (declare (dylan-results))
  (let ((menu (scribble-popup-menu frame))))
  (display-menu menu :x x :y y))
