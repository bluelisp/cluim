;;; Module:    win32-duim-regression-test-suite
;;; Author:    Andy Armstrong, Scott McKay
;;; Synopsis:  An interactive test-suite for Win32 DUIM
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Some useful callbacks

(defmethod test-command
    ((frame <frame>)) (declare (dylan-results))
  (notify-user "Command executed!" :owner frame))

(defmethod test-activate-callback
    ((gadget <gadget>)) (declare (dylan-results))
  (let ((frame (sheet-frame gadget))))
  (let ((message (format-to-string "Activated %="
                       (or (gadget-label gadget) gadget)))))
  (setf (frame-status-message frame) message))

(defmethod test-value-changed-callback
    ((gadget <value-gadget>)) (declare (dylan-results))
  (let ((frame (sheet-frame gadget))))
  (let ((message (format-to-string "Value now %=" (gadget-value gadget)))))
  (setf (frame-status-message frame) message))

#|---*** not used yet...
define method test-value-changing-callback
    (gadget :: <value-gadget>) => ()
  let frame = sheet-frame(gadget);
  let message = format-to-string("Value changing to %=", gadget-value(gadget));
  frame-status-message(frame) := message
end method test-value-changing-callback;
|#

(defmethod test-popup-menu-callback
    ((gadget <value-gadget>) (target <object>) &key x y &allow-other-keys) (declare (dylan-results))
  (display-menu (make-test-menu :owner (sheet-frame gadget)) :x x :y y))


;/ Some useful test gadgets

(defmethod make-test-menu
    (&key owner) (declare (dylan-results (menu <menu>)))
  (make <menu>
       :label "Test"
       :owner owner
       :children (vector (make <menu-box> :items (list 1 2 3 4 5)))
       :activate-callback test-activate-callback))


;/ A useful graphic class

(defclass <ellipse-pane> (<drawing-pane>) ((dylan-slot
  constant slot ellipse-foreground :: <color> = $red ,
    :init-keyword :foreground)))

(defmethod handle-repaint
    ((sheet <ellipse-pane>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (ignore region)
  (multiple-value-bind (left top right bottom) (box-edges sheet))
  (let ((center-x (floor/ (- (+ right left) 1) 2))))
  (let ((center-y (floor/ (- (+ top bottom) 1) 2))))
  (let ((x-radius (- center-x left))))
  (let ((y-radius (- center-y top))))
  (with-drawing-options medium :brush (ellipse-foreground sheet)
    (draw-ellipse medium center-x center-y x-radius 0 0 y-radius)))


;/ A useful text class

(defclass <text-pane> (<drawing-pane>) ((dylan-slot
  constant slot pane-text-style :: <text-style> = $default-text-style ,
    :init-keyword :text-style) (dylan-slot
  keyword :min-width = 200) (dylan-slot
  keyword :min-height = 50) (dylan-slot
  keyword :max-height = 50)))

(defmethod handle-repaint
    ((pane <text-pane>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (ignore region)
  (with-drawing-options medium :text-style (pane-text-style pane)
    (draw-text medium "abcdefgABCDEFG" 0 0 :align-y :|top|)))
