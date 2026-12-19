;;; Module:    win32-duim
;;; Synopsis:  Win32 color and palette implementation
;;; Author:    David Gray, Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Palettes

;---*** Palettes need to be fleshed out
(defclass <win32-palette> (<basic-palette>) ((dylan-slot
  sealed slot port :: false-or (<port>) ,
    :required-init-keyword :port ,
    :setter %port-setter) (dylan-slot
  sealed slot %dc :: <hdc> = $null-hdc ,
    :init-keyword :dc) (dylan-slot
  sealed slot %logical-palette = nil ,
    :init-keyword :logical-palette)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<win32-palette>))
(define-domain initialize sealed <win32-palette>)

(defmethod make-palette
    ((_port <win32-port>) &key color? dynamic? dc logical-palette &allow-other-keys) (declare (dylan-modifiers sealed))
 (declare (dylan-results (palette <win32-palette>)))
  (make <win32-palette>
       :port _port :color? color? :dynamic? dynamic?
       :dc dc :logical-palette logical-palette))

(defmethod install-default-palette
    ((_port <win32-port>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  ;---*** Do this (see clim/win32/port.lisp)
)


;/ Win32 color management

(defconstant $max-int-color #xFF (declare (dylan-type $max-int-color <integer>)))
(defconstant $max-float-color (as <single-float> $max-int-color) (declare (dylan-type $max-float-color <single-float>)))

(defconstant $native-black (rgb #x00 #x00 #x00) (declare (dylan-type $native-black <native-color>)))
(defconstant $native-white (rgb #xFF #xFF #xFF) (declare (dylan-type $native-white <native-color>)))


; Given a DUIM color, returns a native pixel value and caches the result
(defun color->native-color
    ((color <rgb-color>) (medium <win32-medium>))
 (declare (dylan-results (native-color <native-color>)))
  ;--- Note:  Need to think some more about this cache stuff -- it may
  ;--- make more sense to be caching brush handles instead of colors.
  ;--- Also, the cache probably ought to be for the display instead of
  ;--- for each medium.
  (let ((cache (%ink-cache medium))))
  (or (gethash cache color)
  (progn
      (let ((value (%color->native-color color))))
      (setf (gethash cache color) value)
      value)))

(defun %color->native-color
    ((color <rgb-color>)) (declare (dylan-modifiers inline)) (declare (dylan-results (native-color <native-color>)))
  (multiple-value-bind (red green blue) (color-rgb color))
  (rgb (truncate (* red $max-int-color))
      (truncate (* green $max-int-color))
      (truncate (* blue $max-int-color))))


; Given a native color, returns a DUIM color and caches the result
(defun native-color->color
    ((native-color <native-color>) (medium <win32-medium>))
 (declare (dylan-results (color <rgb-color>)))
  (let ((cache (%ink-cache medium))))
  (or (gethash cache native-color)
  (progn
      (let ((value (%native-color->color native-color))))
      (setf (gethash cache native-color) value)
      value)))

(defun %native-color->color
    ((native-color <native-color>)) (declare (dylan-modifiers inline)) (declare (dylan-results (color <rgb-color>)))
  (make-rgb-color (/ (getrvalue native-color) $max-float-color)
                 (/ (getgvalue native-color) $max-float-color)
                 (/ (getbvalue native-color) $max-float-color)))


; Return DUIM color corresponding to a Windows brush handle (assumed solid)
(defun native-brush->color
    ((hbrush <hbrush>) (medium <win32-medium>)) (declare (dylan-results (color <ink>)))
  (with-stack-structure logbrush :: <lplogbrush>
    (let ((struct-size (safe-size-of <logbrush>))))
    (cond ((not (equal (getobject hbrush struct-size logbrush) struct-size))
      (report-error "GetObject for LOGBRUSH"))
    (t
      (native-color->color (lbcolor-value logbrush) medium)))))


;/ Some very useful color constants

(defparameter $default-face-color (%native-color->color (getsyscolor $color-3dface)) (declare (dylan-type $default-face-color <rgb-color>)))
(defparameter $default-shadow-color (%native-color->color (getsyscolor $color-3dshadow)) (declare (dylan-type $default-shadow-color <rgb-color>)))
(defparameter $default-highlight-color (%native-color->color (getsyscolor $color-3dhighlight)) (declare (dylan-type $default-highlight-color <rgb-color>)))
