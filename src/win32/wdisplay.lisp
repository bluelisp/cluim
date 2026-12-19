;;; Module:    win32-duim
;;; Synopsis:  Win32 display implementation
;;; Author:    David Gray, Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Win32 displays, i.e., the screen

; Mirror the display, set its region, and set its characteristics
(defmethod initialize-display
    ((_port <win32-port>) (_display <standard-display>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (multiple-value-bind (display-width display-height) (display-size _display))
  (setf (funcall ;---*** Not sure what to do for this one:
  ;--- sheet-direct-mirror(_display) := --screen--;
  ;--- fill in _port.%display, too
  ;---*** Need to do the equivalent of 'w::init-screen-device'
  display-pixel-width _display) display-width)
  (setf (display-pixel-height _display) display-height)
  (let ((hdc (%memory-hdc _port))) (declare (dylan-type hdc <hdc>)))
  (let ((mm-width (getdevicecaps hdc $horzsize))))
  (let ((mm-height (getdevicecaps hdc $vertsize))))
  (let ((pixel-width (getsystemmetrics $sm-cxscreen))))
  (let ((pixel-height (getsystemmetrics $sm-cyscreen))))
  (setf (display-mm-width _display)
    (floor/ (* mm-width display-width) pixel-width))
  (setf (display-mm-height _display)
    (floor/ (* mm-height display-height) pixel-height))
  (let ((piy (getdevicecaps hdc $logpixelsy))) (declare (dylan-type piy <integer>)))
  (let ((metrics (port-metrics _port))))
  (setf (win32-pixels-per-inch metrics) piy)
  (setf (display-pixels-per-point _display)
    (floor/ (+ (getdevicecaps hdc $logpixelsx) piy) 144)))

; Compute the display size dynamically, since Windows can change the
; values when the taskbar moves around
;---*** We should really make the display's region update dynamically
(defmethod display-size
    ((_display <standard-display>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (width <integer>) (height <integer>)))
  (let ((display-width (getsystemmetrics $sm-cxfullscreen))))
  (let ((display-height (getsystemmetrics $sm-cyfullscreen))))
  (setf (sheet-region _display)
    (set-box-edges (sheet-region _display)
                  0 0 display-width display-height))
  (values display-width display-height))
