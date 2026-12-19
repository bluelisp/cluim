;;; Module:       win32-scribble
;;; Author:       Andy Armstrong
;;; Synopsis:     Printer support for scribble
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(define-macro with-printing
  (dylan-brace (with-printing ? dc:name ? name:expression
      ? body:body))
 => (dylan-brace (do-with-printing ? dc ? name (lambda (? dc) ? body))))

(defmethod scribble-page-setup
    ((frame <scribble-frame>)) (declare (dylan-results))
  (notify-user "Not yet implemented!"
              :style :|warning| :exit-style :|ok|))

(defmethod scribble-print
    ((frame <scribble-frame>)) (declare (dylan-results))
  (let ((dc (choose-printer-options frame))))
  (cond (dc
    (with-printing dc "scribble"
      (let ((sheet (surface frame))))
      (multiple-value-bind (x-scale y-scale) (sheet-printer-scaling sheet dc))
      (repaint-in-dc-recursive sheet dc x-scale y-scale 0 0)))))


;/ Win32 code

(defun ensure-no-dialog-error ((name <string>)) (declare (dylan-results))
  (let ((error (commdlgextendederror))))
  (unless (equal error $no-error)
    (report-error name :error error)))

(defmethod choose-printer-options
    ((frame <scribble-frame>))
 (declare (dylan-results (dc (false-or <hdc>))))
  (let ((sheet (top-level-sheet frame))))
  (let ((handle (window-handle sheet))))
  (with-stack-structure print :: <lpprintdlg>
    (setf (lstructsize-value print) (size-of <printdlg>))
    (setf (hwndowner-value print) handle)
    (setf (hinstance-value print) (application-instance-handle))
    (setf (hdevmode-value print) (null-pointer <lpdevmode>))
    (setf (hdevnames-value print) (null-pointer <lpdevnames>))
    (setf (flags-value print) (%logior $pd-usedevmodecopiesandcollate
                                        $pd-returndc))
    (setf (ncopies-value print) 1)
    (setf (nfrompage-value print) 1)
    (setf (ntopage-value print) 1)
    (setf (nminpage-value print) 1)
    (setf (nmaxpage-value print) 1)
    (cond ((printdlg print)
      (hdc-value print))
    (t
      (ensure-no-dialog-error "PrintDlg")
      nil))))

(defmethod do-with-printing
    ((dc <hdc>) (name <string>) (function <function>)) (declare (dylan-results))
  (let ((started? nil)) (declare (dylan-type started? <boolean>)))
  (block
    (with-stack-structure docinfo :: <lpdocinfo>
      (with-c-string (equal c-string name)
        (setf (cbsize-value docinfo) (size-of <docinfo>))
        (setf (lpszdocname-value docinfo) c-string)
        (setf (lpszoutput-value docinfo) $null-string)
        (setf (lpszdatatype-value docinfo) $null-string)
        (setf (fwtype-value docinfo) 0)
        (startdoc dc docinfo)
        (setf started? t)))
    (function dc)
  (dylan-cleanup
    (cond (started?
      (enddoc dc)))
    (deletedc dc))))

(defmethod sheet-printer-scaling
    ((sheet <sheet>) (printer-dc <hdc>))
 (declare (dylan-results (x-scale <single-float>) (y-scale <single-float>)))
  (let ((mirror (sheet-mirror sheet))))
  (let ((sheet-dc (get-dc mirror))))
  (local (local-method scale
            ((value1 <integer>) (value2 <integer>))
         (declare (dylan-results (scale <single-float>)))
          (/ (as <single-float> value1) (as <single-float> value2))))
  (values (scale (getdevicecaps printer-dc $logpixelsx)
               (getdevicecaps sheet-dc $logpixelsx))
         (scale (getdevicecaps printer-dc $logpixelsy)
               (getdevicecaps sheet-dc $logpixelsy))))
