;;; Module:       duim-examples
;;; Author:       Andy Armstrong, Scott McKay
;;; Synopsis:     DUIM example code
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.examples)

;/ Event tracing pane

(defclass event-tracing-pane (drawing-pane)
  ((event-report-function
    :initform (lambda (string &rest args)
                (apply #'format *standard-output* string args))
    :initarg :report-function
    :reader event-report-function)))

(defmethod handle-event ((sheet event-tracing-pane) (event event))
  (funcall (event-report-function sheet) "  Handled event: ~S~%" event)
  (values))

(defmethod handle-repaint ((sheet event-tracing-pane) (medium medium) (region region))
  (declare (ignore sheet medium region))
  nil)

(defmethod dispatch-event ((sheet event-tracing-pane) (event event))
  (unwind-protect (call-next-method)
    (funcall (event-report-function sheet) "  Dispatched event: ~S~%" event)))

;/ Event recording pane

(define-pane event-recording-pane ()
  (:pane event-column (pane)
    (make-instance 'column-layout))
  (:layout (frame)
    (scrolling ()
      (event-column frame))))

(defmethod record-event ((sheet event-recording-pane) (message string))
  (let* ((column (event-column sheet))
         (new-child (make-instance 'label-pane :label message)))
    (add-child column new-child)
    (relayout-parent new-child)
    ;---*** Why do I need to do this?
    (setf (sheet-mapped-p new-child) t)
    ; let (x, y) = scroll-position(column);
    ; let (left, top, right, bottom) = sheet-viewport-region(column);
    ; set-scroll-position(column, x, bottom);
    (repaint column))
  (values))


;/ Event tracing

(define-frame event-tracer (simple-frame)
  (:pane (event-pane frame)
    (make-instance 'event-tracing-pane
                   :background +red+
                   :report-function
                   (lambda (string &rest args)
                     (record-event (event-recorder-pane frame)
                                   (apply #'format nil string args)))
                   :width 500 :height 300))
  (:pane (event-recorder-pane frame)
    (make-instance 'event-recording-pane
                   :width 500 :height 300))
  (:pane (main-layout frame)
    (vertically ()
      (event-pane frame)
      (event-recorder-pane frame)))
  (:layout (frame) (main-layout frame)))

(install-example 'event-tracer "Event Tracer")
