;;; Module:       duim-examples
;;; Author:       Andy Armstrong, Scott McKay
;;; Synopsis:     DUIM example code
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Event tracing pane

(defclass <event-tracing-pane> (<drawing-pane>) ((dylan-slot
  slot event-report-function :: <function> = format-out ,
    :init-keyword :report-function)))

(defmethod handle-event
    ((sheet <event-tracing-pane>) (event <event>)) (declare (dylan-results))
  (event-report-function sheet "  Handled event: %=
" event))

(defmethod handle-repaint
    ((sheet <event-tracing-pane>) (medium <medium>) (region <region>)) (declare (dylan-results))
  nil)

(defmethod dispatch-event
    ((sheet <event-tracing-pane>) (event <event>)) (declare (dylan-results))
  (block
    (next-method)
  (dylan-afterwards
    (event-report-function sheet "  Dispatched event: %=
" event))))

;/ Event recording pane

(define-pane <event-recording-pane>
  pane (event-column pane)
    (make <column-layout>)
  (layout frame)
    (scrolling
      (event-column frame)))

(defmethod record-event
    ((sheet <event-recording-pane>) (message <string>)) (declare (dylan-results))
  (let ((column (event-column sheet))))
  (let ((new-child (make <label-pane> :label message))))
  (add-child column new-child)
  (relayout-parent new-child)
  (setf (funcall ;---*** Why do I need to do this?
  sheet-mapped? new-child) t)
  (funcall ; let (x, y) = scroll-position(column);
  ; let (left, top, right, bottom) = sheet-viewport-region(column);
  ; set-scroll-position(column, x, bottom);
  repaint-sheet column $everywhere))


;/ Event tracing

(define-frame <event-tracer> <simple-frame>
  pane (event-pane frame)
    (make <event-tracing-pane>
              :background $red
              :report-function (lambda (string &rest args)
                                 (record-event (event-recorder-pane frame)
                                              (apply format-to-string string args)))
              :width 500 :height 300)
  pane (event-recorder-pane frame)
    (make <event-recording-pane>
              :width 500 :height 300)
  pane (main-layout frame)
    (vertically
      (event-pane frame)
      (event-recorder-pane frame))
  (layout frame) (main-layout frame))

(install-example <event-tracer> "Event Tracer")
