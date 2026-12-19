;;; Module:       duim-examples
;;; Author:       Andy Armstrong, Scott McKay
;;; Synopsis:     DUIM example code
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.examples)

;/ Scribble example, three ways


;/ Scribble, storing the drawn points manually

(defclass scribble-pane (drawing-pane)
  ((scribble-segment :initform nil :accessor scribble-segment)
   (scribble-segments :initform (make-array 0 :adjustable t :fill-pointer 0)
                      :reader scribble-segments)))

(defmethod draw-segment ((medium medium) (segment sequence))
  (if (= (length segment) 2)
      (draw-point medium (elt segment 0) (elt segment 1))
      (draw-polygon medium segment :closed nil :filled nil))
  (values))

(defmethod handle-repaint ((sheet scribble-pane) (medium medium) (region region))
  (declare (ignore region))
  (loop for segment across (scribble-segments sheet) do
    (draw-segment medium segment))
  (when (scribble-segment sheet)
    (draw-segment medium (scribble-segment sheet)))
  (values))

(defmethod paint-sheet ((sheet scribble-pane) (medium medium) region)
  (handle-repaint sheet medium region))

(defmethod handle-event ((sheet scribble-pane) (event button-press-event))
  (setf (scribble-segment sheet) (make-array 0 :adjustable t :fill-pointer 0))
  (add-scribble-segment sheet (event-x event) (event-y event))
  (values))

(defmethod handle-event ((sheet scribble-pane) (event pointer-drag-event))
  (add-scribble-segment sheet (event-x event) (event-y event))
  (values))

(defmethod handle-event ((sheet scribble-pane) (event button-release-event))
  (when (add-scribble-segment sheet (event-x event) (event-y event))
    (vector-push-extend (scribble-segment sheet) (scribble-segments sheet)))
  (setf (scribble-segment sheet) nil)
  (values))

(defmethod add-scribble-segment ((sheet scribble-pane) x y)
  (let ((segment (scribble-segment sheet)))
    ; The app can generate drag and release events before it has ever
    ; seen a press event, so be careful
    (when segment
      (let ((end (length segment)))
        (unless (and (>= end 2)
                     (= x (aref segment (- end 2)))
                     (= y (aref segment (1- end))))
          (vector-push-extend x segment)
          (vector-push-extend y segment)
          (repaint sheet)))
      t)))

(defmethod clear-surface ((sheet scribble-pane))
  (setf (fill-pointer (scribble-segments sheet)) 0
        (scribble-segment sheet) nil)
  (repaint sheet)
  (values))


;/ A wrapping frame
(define-frame scribble-frame (simple-frame)
  (:pane (surface frame)
    (make-instance 'scribble-pane :width 300 :height 200))
  (:pane (clear-button frame)
    (make-instance 'menu-button
                   :label "&Clear"
                   :selection-mode :none
                   :activate-callback (lambda (button)
                                        (declare (ignore button))
                                        (clear-surface (surface frame)))))
  (:pane (window-menu frame)
    (make-instance 'menu
                   :label "&Scribble"
                   :children (vector (clear-button frame))))
  (:layout (frame) (surface frame))
  (:menu-bar (frame)
    (make-instance 'menu-bar :children (vector (window-menu frame)))))

(install-example 'scribble-frame "Scribble")

(defun scribble (frame &rest args)
  ;; CL: make the owner required by START-EXAMPLE-FRAME explicit.
  (apply #'start-example-frame frame 'scribble-frame args))


#|
/// Scribble, using some sort of window system backing store
//--- Well, if we had a way to make a window with a backing store...

define class <scribble-pane> (<drawing-pane>)
end class <scribble-pane>;

define method handle-event
    (sheet :: <scribble-pane>, event :: <button-press-event>) => ()
  draw-point(sheet, event-x(event), event-y(event))
end method handle-event;

define method handle-event
    (sheet :: <scribble-pane>, event :: <pointer-drag-event>) => ()
  draw-point(sheet, event-x(event), event-y(event))
end method handle-event;

define frame <scribble-frame> (<simple-frame>)
  pane surface (frame) make-pane(<scribble-pane>, backing-store?: #t);
  layout (frame) frame.surface;
end frame <gadget-enabling-frame>;

|#


#|
/// Scribble, using 'contain'

define class <scribble-pane> (<drawing-pane>)
end class <scribble-pane>;

define method handle-event
    (sheet :: <scribble-pane>, event :: <button-press-event>) => ()
  draw-point(sheet, event-x(event), event-y(event))
end method handle-event;

define method handle-event
    (sheet :: <scribble-pane>, event :: <pointer-drag-event>) => ()
  draw-point(sheet, event-x(event), event-y(event))
end method handle-event;

contain(make-pane(<scribble-pane>));
|#


#|
/// Scribble, using output recording

define class <scribble-pane> (<recording-pane>)
end class <scribble-pane>;

define method handle-event
    (sheet :: <scribble-pane>, event :: <button-press-event>) => ()
  draw-point(sheet, event-x(event), event-y(event))
end method handle-event;

define method handle-event
    (sheet :: <scribble-pane>, event :: <pointer-drag-event>) => ()
  draw-point(sheet, event-x(event), event-y(event))
end method handle-event;

define frame <scribble-frame> (<simple-frame>)
  pane surface (frame) make-pane(<scribble-pane>);
  layout (frame) frame.surface;
end frame <gadget-enabling-frame>;

|#

