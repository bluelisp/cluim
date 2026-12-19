;;; Module:       scribble
;;; Author:       Scott McKay
;;; Synopsis:     Simple scribble application
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.scribble)

;/ Simple scribble application

(defclass scribble-pane (drawing-pane)
  ((scribble-segment :initform nil :accessor scribble-segment)
   (scribble-segments :initform (make-array 0 :adjustable t :fill-pointer 0)
                     :reader scribble-segments)
   (scribble-popup-menu-callback :initarg :popup-menu-callback :initform nil
                                :reader scribble-popup-menu-callback)))

(defmethod draw-segment ((medium medium) (segment sequence))
  (if (= (length segment) 2)
      (draw-point medium (elt segment 0) (elt segment 1))
      (draw-polygon medium segment :closed nil :filled nil)))

; Draw the scribble as several unconnected polylines
(defmethod paint-sheet ((sheet scribble-pane) (medium medium) region)
  (declare (ignore region))
  (loop for segment across (scribble-segments sheet)
        do (draw-segment medium segment))
  ;; Barium repaints the canvas, including a stroke in progress.
  (when (scribble-segment sheet)
    (draw-segment medium (scribble-segment sheet))))

(defmethod handle-event ((sheet scribble-pane) (event button-press-event))
  (when (= (cluim::button-mask (event-button event)) +left-button+)
    (setf (scribble-segment sheet) (make-array 0 :adjustable t :fill-pointer 0))
    (add-scribble-segment sheet (event-x event) (event-y event))))

(defmethod handle-event ((sheet scribble-pane) (event pointer-drag-event))
  (add-scribble-segment sheet (event-x event) (event-y event)))

(defmethod handle-event ((sheet scribble-pane) (event button-release-event))
  (case (cluim::button-mask (event-button event))
    (#.+left-button+
     (when (add-scribble-segment sheet (event-x event) (event-y event))
       (vector-push-extend (scribble-segment sheet) (scribble-segments sheet))
       (setf (scribble-segment sheet) nil)
       t))
    (#.+right-button+
     (let ((callback (scribble-popup-menu-callback sheet)))
       (when callback
         (funcall callback sheet (event-x event) (event-y event))
         t)))))

(defmethod add-scribble-segment ((sheet scribble-pane) x y)
  (let ((segment (scribble-segment sheet)))
    ; The app can generate drag and release events before it has ever
    ; seen a press event, so be careful
    (when segment
      (unless (and (>= (length segment) 2)
                   (= x (aref segment (- (length segment) 2)))
                   (= y (aref segment (1- (length segment)))))
        (vector-push-extend x segment)
        (vector-push-extend y segment)
        (repaint sheet))
      t)))

(defmethod clear-surface ((sheet scribble-pane))
  (setf (fill-pointer (scribble-segments sheet)) 0
        (scribble-segment sheet) nil)
  (repaint sheet))


;/ A top-level frame
(define-frame scribble-frame (simple-frame)
  (:pane (surface frame)
    (make-instance 'scribble-pane
                   :popup-menu-callback (lambda (sheet x y)
                                          (popup-scribble-menu (sheet-frame sheet) x y))
                   :width 300 :height 200))
  (:pane (file-menu frame)
    (make-instance 'menu :label "&File"
                   :children
                   (vector (make-instance 'menu-button :label "&Clear" :selection-mode :none
                                          :activate-callback
                                          (lambda (button)
                                            (declare (ignore button))
                                            (clear-surface (surface frame))))
                           (make-instance 'menu-button :label "E&xit" :selection-mode :none
                                          :activate-callback
                                          (lambda (button)
                                            (declare (ignore button))
                                            (exit-frame frame))))))
  (:pane (scribble-popup-menu frame)
    (make-instance 'menu :owner (surface frame)
                   :children
                   (vector (make-instance 'menu-button :label "&Clear" :selection-mode :none
                                          :activate-callback
                                          (lambda (button)
                                            (declare (ignore button))
                                            (clear-surface (surface frame)))))))
  (:layout (frame) (surface frame))
  (:menu-bar (frame)
    (make-instance 'menu-bar :children (vector (file-menu frame)))))

(defmethod popup-scribble-menu ((frame scribble-frame) x y)
  (display-menu (scribble-popup-menu frame) :x x :y y))
