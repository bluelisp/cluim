;;; Module:       gtk-duim
;;; Synopsis:     GTK display implementation
;;; Author:       Andy Armstrong, Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ GTK displays, i.e., the screen

(defconstant $points-per-mm (/ 72.0 25.4))

(defclass <display-mirror> (<gtk-mirror>) () (declare (dylan-modifiers sealed)))

; Mirror the display, set its region, and set its characteristics
(defmethod initialize-display
    ((_port <gtk-port>) (_display <standard-display>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((mirror (make <display-mirror>
           :sheet _display))))
  (with-gdk-lock
    (let ((mm-width (gdk-screen-width-mm))))
    (let ((mm-height (gdk-screen-height-mm))))
    (let ((pixel-width (gdk-screen-width))))
    (let ((pixel-height (gdk-screen-height))))
    (setf (display-pixel-width _display) pixel-width)
    (setf (display-pixel-height _display) pixel-height)
    (setf (display-mm-width _display) mm-width)
    (setf (display-mm-height _display) mm-height)
    (setf (display-pixels-per-point _display)
      (sqrt (* (/ pixel-width (* mm-width $points-per-mm))
              (/ pixel-height (* mm-height $points-per-mm)))))
    (setf (sheet-region _display)
      (set-box-edges (sheet-region _display)
                       0 0 pixel-width pixel-height))
    (setf (sheet-direct-mirror _display) mirror))
#|---*** Not doing palettes yet...
  let palette  = port-default-palette(_port);
  let drawable = xt/XtWindow(top-shell);
  palette.%default-drawable := drawable;
  palette.%gcontext         := x/XCreateGC(_port.%display, drawable)
|#
)

(defmethod set-mirror-parent
    ((child <top-level-mirror>) (parent <display-mirror>))
 (declare (dylan-results))
  (ignoring "set-mirror-parent for <top-level-mirror>"))

(defmethod move-mirror
    ((parent <display-mirror>) (child <top-level-mirror>)
     (x <integer>) (y <integer>))
 (declare (dylan-results))
  (let ((widget (mirror-widget child))))
  ;---*** This causes problems!
  ; gtk-widget-set-uposition(widget, x, y)
)

(defmethod size-mirror
    ((parent <display-mirror>) (child <top-level-mirror>)
     (width <integer>) (height <integer>))
 (declare (dylan-results))
  (let ((widget (mirror-widget child))))
  ;--- This may not work after the sheet is mapped...
  ;---*** This causes the window to grow and grow...
  (with-gdk-lock
    (gtk-window-set-default-size widget width height)))
