;;; Module:       duim-frames-internals
;;; Synopsis:     DUIM frames
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(export '(progress-note *progress-note* progress-note-sheet progress-note-frame
          progress-note-label clear-progress-note display-progress-note
          raise-progress-note lower-progress-note noting-progress do-noting-progress
          note-progress note-progress-in-phases))

;/ Progress notes

; The current progress note
(defvar *progress-note* nil)

(defgeneric clear-progress-note (framem note))
(defgeneric display-progress-note (framem note))
(defgeneric raise-progress-note (framem frame))
(defgeneric lower-progress-note (framem frame sheet))

(defclass progress-note ()
  ((sheet :initarg :sheet :initform nil :accessor progress-note-sheet)
   (frame :initarg :frame :initform nil :reader progress-note-frame)
   (label :initarg :label :initform nil :reader progress-note-label)
   (numerator :initform 0 :accessor %numerator)
   (denominator :initform 1 :accessor %denominator)))

(defmethod (setf progress-note-label) (label (note progress-note))
  (setf (slot-value note 'label) label)
  (let ((frame (progress-note-frame note)))
    (when frame (display-progress-note (frame-manager frame) note)))
  label)

(defmacro noting-progress ((sheet label &key cursor) &body body)
  `(do-noting-progress ,sheet ,label (lambda () ,@body) :cursor ,cursor))

(defgeneric do-noting-progress (object label continuation &key frame cursor))
(defmethod do-noting-progress
    ((sheet sheet) label continuation &key frame cursor)
  (let ((frame (or frame (sheet-frame sheet))))
    (if frame
      (let* ((old-note *progress-note*)
             (new-note (make-instance 'progress-note :label label :sheet sheet :frame frame))
             (old-cursor (frame-cursor-override frame))
             (framem (frame-manager frame)))
        (flet ((initialize-progress ()
                 (when cursor (setf (frame-cursor-override frame) cursor))
                 (display-progress-note framem new-note))
               (finish-progress ()
                 ; If there was an old note, restore it, otherwise get rid
                 ; of the progress note display
                 (when cursor (setf (frame-cursor-override frame) old-cursor))
                 (if old-note
                     (display-progress-note framem old-note)
                     (lower-progress-note framem frame sheet))))
          (let ((*progress-note* new-note))
            (unwind-protect
                 (progn (call-in-frame frame #'initialize-progress) (funcall continuation))
              (call-in-frame frame #'finish-progress)))))
        (funcall continuation))))

(defmethod do-noting-progress
    ((sheet null) label continuation &key ((:frame frame) (current-frame)) cursor)
  (if (and frame (frame-manager frame))
      (let ((sheet (raise-progress-note (frame-manager frame) frame)))
        (if sheet
            (do-noting-progress sheet label continuation :frame frame :cursor cursor)
            (funcall continuation)))
      (funcall continuation)))

(defmethod do-noting-progress
    ((frame frame) label continuation &key ((:frame ignored-frame) frame) cursor)
  (declare (ignore ignored-frame))
  (do-noting-progress nil label continuation :frame frame :cursor cursor))

(defun note-progress
    (numerator denominator &key (note *progress-note*) label cursor)
  (when note
    (let* ((frame (progress-note-frame note))
           (framem (frame-manager frame)))
      (let ((pointer (and (port frame) (port-pointer (port frame)))))
        (when (and pointer cursor)
          ;--- This won't 'stick', should we use frame-override-cursor?
          (setf (pointer-cursor pointer) cursor)))
      (when label (setf (slot-value note 'label) label))
      (setf (%numerator note) numerator (%denominator note) denominator)
      (call-in-frame frame #'display-progress-note framem note)))
  (values))

(defun note-progress-in-phases
    (numerator denominator &key (note *progress-note*) label (phase-number 0) (n-phases 1))
  (when note
    (note-progress (+ (* denominator phase-number) numerator)
                   (* denominator n-phases) :note note :label label))
  (values))


;/ Default implementation of progress notes, using the status bar

(defmethod raise-progress-note ((framem basic-frame-manager) (frame frame))
  (declare (ignore framem))
  (frame-status-bar frame))

(defmethod clear-progress-note (framem (note progress-note))
  (declare (ignore framem))
  (let ((sheet (progress-note-sheet note)))
    (when sheet (setf (gadget-value sheet) nil)))
  (values))

(defmethod display-progress-note (framem (note progress-note))
  (declare (ignore framem))
  (let ((sheet (progress-note-sheet note))
        (denominator (%denominator note)))
    (when sheet
      (when (> denominator 0)
        (setf (gadget-value-range sheet) (list 0 denominator)))
      (setf (gadget-label sheet) (progress-note-label note))
      (setf (gadget-value sheet) (%numerator note))))
  (values))

(defmethod lower-progress-note (framem (frame frame) (gadget status-bar))
  (declare (ignore framem frame))
  ; Switch off the progress control, but leave the last message
  (setf (gadget-value gadget) nil)
  (values))
