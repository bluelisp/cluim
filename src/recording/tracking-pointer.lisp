;;; Module:       DUIM-Recording-Internals
;;; Synopsis:     DUIM output recording
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ 'tracking-pointer'

;---*** Perhaps this belongs in the sheets layer?
(define-macro tracking-pointer
  (dylan-brace (tracking-pointer ? event:name ? sheet:expression &rest ? options:expression) ? clauses:* end)
    => (dylan-brace (progn
           (local (local-method tracking-pointer-clauses (? event)
             (dylan-select ? event by instance?
               ? clauses
               otherwise => nil)))
           (do-tracking-pointer ? sheet tracking-pointer-clauses ? options)))
  (dylan-brace (tracking-pointer ? sheet:expression &rest ? options:expression) ? clauses:* end)
    => (dylan-brace (progn
           (local (local-method tracking-pointer-clauses (_event)
             (dylan-select _event by instance?
               ? clauses
               otherwise => nil)))
           (do-tracking-pointer ? sheet tracking-pointer-clauses ? options)))
 :clauses
  (dylan-brace) => (dylan-brace)
  (dylan-brace ? clause:* ...)
    => (dylan-brace ? clause ...)
 :clause
  (dylan-brace ? (=> event-class:name ?) body:*)
    => (dylan-brace ? (=> event-class ?) body))


;/ The pointer-tracking event handler

(defclass <tracking-event-handler> (<event-handler>) ((dylan-slot
  sealed constant slot %function :: <function> ,
    :required-init-keyword :function)) (declare (dylan-modifiers sealed)))

; Pass unhandled events to the original event handler
(defmethod handle-event
    ((handler <tracking-event-handler>) (event <event>)) (declare (dylan-results))
  (handle-event (event-client event) event))

(defmethod handle-event
    ((handler <tracking-event-handler>) (event <pointer-motion-event>)) (declare (dylan-results))
  (%function handler event))

(defmethod handle-event
    ((handler <tracking-event-handler>) (event <pointer-button-event>)) (declare (dylan-results))
  (%function handler event))

(defmethod handle-event
    ((handler <tracking-event-handler>) (event <keyboard-event>)) (declare (dylan-results))
  (%function handler event))


;/ The guts of 'tracking-pointer'

(defgeneric do-tracking-pointer
    ((sheet <abstract-sheet>) (clauses <function>)
     &rest options
     &key multiple-windows? &allow-other-keys) (declare (dylan-modifiers open)))
 (=> &rest values)

;---*** Implement 'multiple-windows?'
;---*** Support presentations, highlighting...
(defmethod do-tracking-pointer
    ((sheet <basic-sheet>) (clauses <function>)
     &key (multiple-windows? t)) (declare (dylan-modifiers sealed))
 (declare (dylan-results &rest values))
  (let ((old-handler (event-handler sheet))))
  (let ((new-handler (make <tracking-event-handler> :function clauses))))
  (block
    (setf (funcall ;---*** This should probably do 'with-pointed-grabbed', right?
    event-handler sheet) new-handler)
    (let ((top-sheet (top-level-sheet (sheet-frame sheet)))))
    (loop while t do
      (let ((event (read-event top-sheet))))
      (handle-event new-handler event))
  (dylan-cleanup
    (setf (event-handler sheet) old-handler))))


;/ 'dragging-output'

;---*** Do this
