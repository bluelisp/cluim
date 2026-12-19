;;; Module:       DUIM-formatting-internals
;;; Synopsis:     DUIM formatted output
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
; A bummed version of 'set-sheet-position' that doesn't propagate
; geometry cache clearing
(defun %set-sheet-position
    ((record <output-record-element-mixin>) (x <integer>) (y <integer>)) (declare (dylan-results))
  (multiple-value-bind (old-x old-y) (box-position (sheet-region record)))
  (let ((transform (sheet-transform record))))
  (transform-coordinates! transform old-x old-y)
  (let ((dx (- x old-x))) (declare (dylan-type dx <integer>)))
  (let ((dy (- y old-y))) (declare (dylan-type dy <integer>)))
  (setf (sheet-transform record) (compose-translation-into! dx dy transform)))


(defgeneric process-spacing-arg
    (sheet spacing axis &key form) (declare (dylan-modifiers open))) (=> spacing :: (false-or <integer>))

(defmethod process-spacing-arg
    ((sheet <sheet>) (spacing (eql nil)) axis &key form)
 (declare (dylan-results (spacing (singleton nil))))
  (ignore sheet axis form)
  nil)

(defmethod process-spacing-arg
    ((sheet <sheet>) (spacing <integer>) axis &key form)
 (declare (dylan-results (spacing <integer>)))
  (ignore sheet axis form)
  spacing)

(defmethod process-spacing-arg
    ((sheet <sheet>) (spacing <string>) axis &key form)
 (declare (dylan-results (spacing <integer>)))
  (ignore form)
  (multiple-value-bind (width height) (text-size sheet spacing))
  (cond ((eq axis :|horizontal|) (floor width)) (t (floor height))))

(defmethod process-spacing-arg
    ((sheet <sheet>) (spacing <character>) axis &key form)
 (declare (dylan-results (spacing <integer>)))
  (ignore form)
  (multiple-value-bind (width height) (text-size sheet spacing))
  (cond ((eq axis :|horizontal|) (floor width)) (t (floor height))))

(defmethod process-spacing-arg
    ((sheet <sheet>) (spacing <function>) axis &key form)
 (declare (dylan-results (spacing <integer>)))
  (ignore form)
  (spacing sheet axis))

(defmethod process-spacing-arg
    ((sheet <sheet>) (spacing <sequence>) axis &key form)
 (declare (dylan-results (spacing <integer>)))
  (ignore form)
  (let ((units (aref spacing 1))))
  (let ((spacing (aref spacing 0))))
  (let ((display (display sheet))))
  (dylan-select units
    :|point| => (floor (* spacing (display-pixels-per-point display)))
    :|pixel| => spacing
    :|device| => spacing
    :|mm| => (cond ((eq axis :|horizontal|)
                   (* spacing (floor/ (display-pixel-width display) (display-mm-width display))))
                 (t
                   (* spacing (floor/ (display-pixel-height display) (display-mm-height display)))))
    :|character| => (progn
                      (multiple-value-bind (width height) (text-size sheet #\Space))
                      (cond ((eq axis :|horizontal|) (floor (* spacing width)))
                      (t (floor (* spacing height)))))
    :|line| => (+ (* spacing (sheet-line-height sheet))
               (* (- spacing 1) (sheet-line-spacing sheet)))))

(defmethod process-spacing-arg
    ((sheet <sheet>) spacing axis &key form)
 (declare (dylan-results (spacing <integer>)))
  (ignore axis)
  (error "The spacing specification %= to %= was invalid" spacing form))
