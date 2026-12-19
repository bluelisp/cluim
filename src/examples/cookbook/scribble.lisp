;;; Module:       duim-examples
;;; Author:       Andy Armstrong, Scott McKay
;;; Synopsis:     DUIM example code
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Scribble example, three ways


;/ Scribble, storing the drawn points manually

(defclass <scribble-pane> (<drawing-pane>) ((dylan-slot
  slot scribble-segment = nil) (dylan-slot
  slot scribble-segments = make (<stretchy-vector>))))

(defmethod draw-segment
    ((medium <medium>) (segment <sequence>)) (declare (dylan-results))
  (draw-polygon medium segment :closed? nil :filled? nil))

(defmethod handle-repaint
    ((sheet <scribble-pane>) (medium <medium>) (region <region>))
 (declare (dylan-results))
  (ignore region)
  (loop for segment in sheet . scribble-segments do
    (draw-segment medium segment)))

(defmethod handle-event
    ((sheet <scribble-pane>) (event <button-press-event>)) (declare (dylan-results))
  (setf (scribble-segment sheet) (make <stretchy-vector>))
  (add-scribble-segment sheet (event-x event) (event-y event)))

(defmethod handle-event
    ((sheet <scribble-pane>) (event <pointer-drag-event>)) (declare (dylan-results))
  (add-scribble-segment sheet (event-x event) (event-y event)))

(defmethod handle-event
    ((sheet <scribble-pane>) (event <button-release-event>)) (declare (dylan-results))
  (cond ((add-scribble-segment sheet (event-x event) (event-y event))
    (add! (scribble-segments sheet) (scribble-segment sheet))))
  (setf (scribble-segment sheet) nil))

(defmethod add-scribble-segment
    ((sheet <scribble-pane>) x y) (declare (dylan-results (did-it? <boolean>)))
  (let ((segment (scribble-segment sheet))))
  ; The app can generate drag and release events before it has ever
  ; seen a press event, so be careful
  (cond (segment
    (add! segment x)
    (add! segment y)
    (draw-segment (sheet-medium sheet) segment)
    t)))

(defmethod clear-surface ((sheet <scribble-pane>)) (declare (dylan-results))
  (setf (size (scribble-segments sheet)) 0)
  (clear-box* sheet (sheet-region sheet)))


;/ A wrapping frame
(define-frame <scribble-frame> <simple-frame>
  pane (surface frame)
    (make-pane <scribble-pane> :width 300 :height 200)
  pane (clear-button frame)
    (make-pane <menu-button>
              :label "&Clear"
              :selection-mode :|none|
              :activate-callback (lambda (button)
                                   (ignore button)
                                   (clear-surface (surface frame))))
  pane (window-menu frame)
    (make-pane <menu>
              :label "&Scribble"
              :children (vector (clear-button frame)))
  (layout frame) (surface frame)
  (menu-bar frame)
    (make-pane <menu-bar> :children (vector (window-menu frame))))

(install-example <scribble-frame> "Scribble")

(defmethod scribble (&rest args)
  (apply start-example-frame <scribble-frame> args))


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

