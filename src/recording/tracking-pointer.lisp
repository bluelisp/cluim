;;; Module:       DUIM-Recording-Internals
;;; Synopsis:     DUIM output recording
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim)

(export '(tracking-pointer do-tracking-pointer tracking-event-handler))

;/ 'tracking-pointer'

;---*** Perhaps this belongs in the sheets layer?
;;
;; Clauses have the CL shape (EVENT-CLASS (EVENT) BODY...).  The lexically
;; visible TRACKING-POINTER block permits (RETURN-FROM TRACKING-POINTER VALUE)
;; from a clause, replacing Dylan's BREAK from the event loop.
(defmacro tracking-pointer ((sheet &rest options) &body clauses)
  (let ((event (gensym "EVENT")))
    `(block tracking-pointer
       (do-tracking-pointer
        ,sheet
        (lambda (,event)
          (typecase ,event
            ,@(mapcar (lambda (clause)
                        (destructuring-bind (class (variable) &body body) clause
                          `(,class (let ((,variable ,event)) ,@body))))
                      clauses)))
        ,@options))))


;/ The pointer-tracking event handler

(defclass tracking-event-handler (event-handler)
  ((function :initarg :function :reader tracking-event-function)))

; Pass unhandled events to the original event handler
(defmethod handle-event ((handler tracking-event-handler) (event event))
  (let ((client (event-client event)))
    (when client (handle-event client event))))

(defmethod handle-event ((handler tracking-event-handler) (event pointer-motion-event))
  (funcall (tracking-event-function handler) event))

(defmethod handle-event ((handler tracking-event-handler) (event pointer-button-event))
  (funcall (tracking-event-function handler) event))

(defmethod handle-event ((handler tracking-event-handler) (event keyboard-event))
  (funcall (tracking-event-function handler) event))


;/ The guts of 'tracking-pointer'

(defgeneric do-tracking-pointer
    (sheet clauses &rest options &key multiple-windows &allow-other-keys))

;---*** Implement 'multiple-windows?'
;---*** Support presentations, highlighting...
(defmethod do-tracking-pointer
    ((sheet basic-sheet) (clauses function) &rest options &key (multiple-windows t)
     &allow-other-keys)
  (declare (ignore options multiple-windows))
  (let* ((old-handler (event-handler sheet))
         (new-handler (make-instance 'tracking-event-handler :function clauses))
         (top-sheet (or (top-level-sheet sheet) sheet)))
    (unwind-protect
         (progn
           ;---*** This should probably do 'with-pointed-grabbed', right?
           (setf (event-handler sheet) new-handler)
           (loop (handle-event new-handler (read-event top-sheet))))
      (setf (event-handler sheet) old-handler))))


;/ 'dragging-output'

;---*** Do this
