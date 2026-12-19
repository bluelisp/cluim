;;; Module:       DUIM-formatting-internals
;;; Synopsis:     DUIM formatted output
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim)

(export '(process-spacing-arg %set-sheet-position))

; A bummed version of 'set-sheet-position' that doesn't propagate
; geometry cache clearing
; Record transform notifications still invalidate geometry and refresh parents.
(defun %set-sheet-position (record x y)
  (multiple-value-bind (old-x old-y) (sheet-position record)
    (setf (sheet-transform record)
          (compose-transforms (make-translation-transform (- x old-x) (- y old-y))
                              (sheet-transform record))))
  (values))

(defgeneric process-spacing-arg (sheet spacing axis &key form))

(defmethod process-spacing-arg (sheet (spacing (eql nil)) axis &key form)
  (declare (ignore sheet axis form))
  nil)

(defmethod process-spacing-arg (sheet (spacing integer) axis &key form)
  (declare (ignore sheet axis form))
  spacing)

(defmethod process-spacing-arg (sheet (spacing string) axis &key form)
  (declare (ignore form))
  (multiple-value-bind (width height) (text-size sheet spacing)
    (if (eq axis :horizontal) (floor width) (floor height))))

(defmethod process-spacing-arg (sheet (spacing character) axis &key form)
  (declare (ignore form))
  (multiple-value-bind (width height) (text-size sheet (string spacing))
    (if (eq axis :horizontal) (floor width) (floor height))))

(defmethod process-spacing-arg (sheet (spacing function) axis &key form)
  (declare (ignore form))
  (funcall spacing sheet axis))

(defmethod process-spacing-arg (sheet (spacing sequence) axis &key form)
  (declare (ignore form))
  (let ((units (elt spacing 1))
        (amount (elt spacing 0))
        (display (display sheet)))
    (ecase units
      (:point (if display
                  (floor (* amount (display-pixels-per-point display)))
                  amount))
      ((:pixel :device) amount)
      (:mm (if display
               (floor (if (eq axis :horizontal)
                          (* amount (/ (display-pixel-width display) (display-mm-width display)))
                          (* amount (/ (display-pixel-height display) (display-mm-height display)))))
               amount))
      (:character
       (multiple-value-bind (width height) (text-size sheet " ")
         (floor (if (eq axis :horizontal) (* amount width) (* amount height)))))
      (:line (+ (* amount (sheet-line-height sheet))
                (* (- amount 1) (sheet-line-spacing sheet)))))))

(defmethod process-spacing-arg (sheet spacing axis &key form)
  (declare (ignore sheet axis))
  (error "The spacing specification ~S to ~S was invalid" spacing form))
