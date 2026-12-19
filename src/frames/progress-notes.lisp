;;; Module:       duim-frames-internals
;;; Synopsis:     DUIM frames
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Progress notes

; The current progress note
(defparameter *progress-note* nil (declare (dylan-modifiers thread)))

(defgeneric clear-progress-note
    ((framem <abstract-frame-manager>) note) (declare (dylan-modifiers open))) (=>)
(defgeneric display-progress-note
    ((framem <abstract-frame-manager>) note) (declare (dylan-modifiers open))) (=>)
(defgeneric raise-progress-note
    ((framem <abstract-frame-manager>) (frame <abstract-frame>)) (declare (dylan-modifiers open)))
 (=> sheet :: (false-or <sheet>))
(defgeneric lower-progress-note
    ((framem <abstract-frame-manager>) (frame <abstract-frame>) sheet) (declare (dylan-modifiers open))) (=>)


(defclass <progress-note> (<object>) ((dylan-slot
  sealed slot progress-note-sheet = nil ,
    :init-keyword :sheet) (dylan-slot
  sealed slot progress-note-frame = nil ,
    :init-keyword :frame) (dylan-slot
  sealed slot progress-note-label = nil ,
    :init-keyword :label ,
    :setter %label-setter) (dylan-slot
  sealed slot %numerator = 0) (dylan-slot
  sealed slot %denominator = 1)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<progress-note>))
(define-domain initialize sealed <progress-note>)

(defmethod progress-note-label-setter (label (note <progress-note>)) (declare (dylan-results label))
  (setf (%label note) label)
  (let ((frame (progress-note-frame note))))
  (when frame
    (display-progress-note (frame-manager frame) note))
  label)


(define-macro noting-progress
  (dylan-brace (noting-progress ? label:expression) ? : body end)
    => (dylan-brace (progn
           (let ((noting-progress-body (lambda () ? body))))
           (do-noting-progress nil ? label noting-progress-body)))
  (dylan-brace (noting-progress ? sheet:expression ? label:expression) ? : body end)
    => (dylan-brace (progn
           (let ((noting-progress-body (lambda () ? body))))
           (do-noting-progress ? sheet ? label noting-progress-body))))

(defmethod do-noting-progress
    ((sheet <sheet>) label (continuation <function>)
     &key (frame (sheet-frame sheet)) cursor)
 (declare (dylan-results &rest values))
  (let ((old-note *progress-note*)))
  (let ((new-note (make <progress-note>
                      :label label
                      :sheet sheet
                      :frame frame))))
  (let ((pointer (and (port sheet) (port-pointer (port frame))))))
  (let ((old-cursor (frame-cursor-override frame))))
  (let ((framem (frame-manager frame))))
  (local
    (local-method initialize-progress
        () (declare (dylan-results))
      (when cursor
        (setf (frame-cursor-override frame) cursor))
      (display-progress-note framem new-note))

    (local-method finish-progress
        () (declare (dylan-results))
      ; If there was an old note, restore it, otherwise get rid
      ; of the progress note display
      (when cursor
        (setf (frame-cursor-override frame) old-cursor))
      (cond (old-note
        (display-progress-note framem old-note))
      (t
        (lower-progress-note framem frame sheet)))))

  (dynamic-bind (equal *progress-note* new-note)
    (block
      (call-in-frame frame initialize-progress)
      (continuation)
    (dylan-cleanup
      (call-in-frame frame finish-progress)))))

(defmethod do-noting-progress
    ((sheet (eql nil)) label (continuation <function>)
     &key (frame (current-frame)) cursor)
 (declare (dylan-results &rest values))
  (let ((sheet (raise-progress-note (frame-manager frame) frame))))
  (cond (sheet
    (do-noting-progress sheet label continuation
                       :frame frame :cursor cursor))
  (t
    (continuation))))

(defmethod do-noting-progress
    ((frame <frame>) label (continuation <function>)
     &key :frame (_frame frame) cursor) (declare (dylan-results &rest values))
  (ignore _frame)
  (do-noting-progress nil label continuation
                     :frame frame :cursor cursor))


(defmethod note-progress
    (numerator denominator
     &key (note *progress-note*) label cursor) (declare (dylan-results))
  (when note
    (let ((frame (progress-note-frame note))))
    (let ((framem (frame-manager frame))))
    (let ((pointer (port-pointer (port frame)))))
    (when (and pointer cursor)
      (setf (funcall ;--- This won't 'stick', should we use frame-override-cursor?
      pointer-cursor pointer) cursor))
    (when label
      (setf (%label note) label))
    (setf (%numerator note) numerator)
    (setf (%denominator note) denominator)
    (call-in-frame frame display-progress-note framem note)))

(defmethod note-progress-in-phases
    (numerator denominator
     &key (note *progress-note*) label (phase-number 0) (n-phases 1)) (declare (dylan-results))
  (when note
    (note-progress (+ (* denominator phase-number) numerator)
                  (* denominator n-phases)
                  :note note :label label)))


;/ Default implementation of progress notes, using the status bar

(defmethod raise-progress-note
    ((framem <basic-frame-manager>) (frame <frame>))
 (declare (dylan-results (sheet (false-or <sheet>))))
  (frame-status-bar frame))

(defmethod clear-progress-note
    ((framem <basic-frame-manager>) (note <progress-note>)) (declare (dylan-results))
  (let ((sheet (progress-note-sheet note))))
  (when sheet
    (setf (gadget-value sheet) nil)))

(defmethod display-progress-note
    ((framem <basic-frame-manager>) (note <progress-note>)) (declare (dylan-results))
  (let ((sheet (progress-note-sheet note))))
  (let ((denominator (%denominator note))))
  (when (> denominator 0)
    (setf (gadget-value-range sheet) (range :from 0 :to denominator)))
  (setf (gadget-label sheet) (progress-note-label note))
  (setf (gadget-value sheet) (%numerator note)))

(defmethod lower-progress-note
    ((framem <basic-frame-manager>) (frame <frame>)
     (gadget <status-bar>))
 (declare (dylan-results))
  (setf (funcall ; Switch off the progress control, but leave the last message
  gadget-value gadget) nil))
