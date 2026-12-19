;;; Module:       gtk-duim
;;; Synopsis:     GTK keyboard mapping implementation
;;; Author:       Andy Armstrong, Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ GTK keyboard handling

(defmethod handle-gtk-key-event
    ((sheet <sheet>) (event <gdkeventkey>))
 (declare (dylan-results (handled? <boolean>)))
  (let ((_port (port sheet))))
  (when _port
    (let ((char-codepoint (gdk-keyval-to-unicode (gdk-event-key-keyval event)))))
    (let ((char (when (> char-codepoint 0) (as <character> char-codepoint)))))
    (let ((class (cond ((eq (gdk-event-key-type event) $gdk-key-press)
                  <key-press-event>)
                (t
                  <key-release-event>)))))
    (let ((keysym (keyval->keysym (gdk-event-key-keyval event)))))
    (let ((modifiers (map-modifiers (gdk-event-key-state event)))))
    (distribute-event _port
                     (make class
                          :sheet sheet
                          :key-name keysym
                          :character char
                          :modifier-state modifiers))
    t))

(defconstant $modifier-map
    (vector (vector $gdk-shift-mask $shift-key)
           (vector $gdk-lock-mask $capslock-key)
           (vector $gdk-control-mask $control-key)
           (vector $gdk-mod1-mask $alt-key)
           (vector $gdk-super-mask $super-key)
           (vector $gdk-hyper-mask $hyper-key)
           (vector $gdk-meta-mask $meta-key)))

(defun map-modifiers (modifiers) (declare (dylan-modifiers inline))
  (let ((result 0)))
  (loop for row in $modifier-map do
    (cond ((> (logand modifiers (aref row 0)) 0)
      (setf result (logior result (aref row 1))))))
  result)

(defun keyval->keysym (keyval) (declare (dylan-modifiers inline))
  (let ((sym (as <symbol> (gdk-keyval-name keyval)))))
  (element $keysym-table sym :default sym))

(define-table $keysym-table (dylan-brace
    (=> :|Linefeed| :|newline|)
    (=> :|Scroll_Lock| :|scroll|)
    (=> :|Page_Up| :|prior|)
    (=> :|Page_Down| :|next|)
    (=> :|Num_Lock| :|numlock|)
    (=> :|KP_Multiply| :|multiply|)
    (=> :|KP_Add| :|add|)
    (=> :|KP_Subtract| :|subtract|)
    (=> :|KP_Divide| :|divide|)
    (=> :|KP_Separator| :|separator|)
    (=> :|KP_0| :|numpad0|)
    (=> :|KP_1| :|numpad1|)
    (=> :|KP_2| :|numpad2|)
    (=> :|KP_3| :|numpad3|)
    (=> :|KP_4| :|numpad4|)
    (=> :|KP_5| :|numpad5|)
    (=> :|KP_6| :|numpad6|)
    (=> :|KP_7| :|numpad7|)
    (=> :|KP_8| :|numpad8|)
    (=> :|KP_9| :|numpad9|)
    (=> :|Shift_L| :|shift|)
    (=> :|Shift_R| :|shift|)
    (=> :|Control_L| :|control|)
    (=> :|Control_R| :|control|)
    (=> :|Caps_Lock| :|capital|) (=> ; sic!
    :|Meta_L| :|meta|)
    (=> :|Meta_R| :|meta|)
    (=> :|Alt_L| :|alt|)
    (=> :|Alt_R| :|alt|)
    (=> :|Super_L| :|super|)
    (=> :|Super_R| :|super|)
    (=> :|Hyper_L| :|hyper|)
    (=> :|Hyper_R| :|hyper|)))

