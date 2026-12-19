;;; Module:       duim-gui-test-suite
;;; Author:       Andy Armstrong
;;; Synopsis:     DUIM example code
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Keyboard handling

(defclass <keyboard-pane> (<drawing-pane>) ())

(defmethod handle-event
    ((pane <keyboard-pane>) (event <key-press-event>)) (declare (dylan-results))
  (let ((frame (sheet-frame pane))))
  (cond ((equal (pending-key-presses frame) 0)
    (clear-events frame)))
  (setf (pending-key-presses frame) (+ (pending-key-presses frame) 1))
  (let ((character (event-character event))))
  (record-event frame
               (format-to-string "Pressed key %= %s, %s"
                                (event-key-name event)
                                (cond (character
                                  (format-to-string "(char %=)" character))
                                (t
                                  (format-to-string "(no char)" character)))
                                (modifier-names (event-modifier-state event)))))

(defmethod handle-event
    ((pane <keyboard-pane>) (event <key-release-event>)) (declare (dylan-results))
  (let ((frame (sheet-frame pane))))
  (setf (pending-key-presses frame) (- (pending-key-presses frame) 1))
  (record-event frame
               (format-to-string "Released key %=, %s"
                                (event-key-name event)
                                (modifier-names (event-modifier-state event)))))

(defmethod modifier-names
    ((modifier <integer>)) (declare (dylan-results (names <string>)))
  (let ((shift? (not (zero? (logand modifier $shift-key))))))
  (let ((control? (not (zero? (logand modifier $control-key))))))
  (let ((alt? (not (zero? (logand modifier $alt-key))))))
  (cond ((or (or shift? control?) alt?)
    (format-to-string "modifiers are: %s%s%s"
                     (cond (alt? "alt ") (t ""))
                     (cond (shift? "shift ") (t ""))
                     (cond (control? "control ") (t ""))))
  (t
    "no modifiers")))

(defmethod handle-event
    ((pane <keyboard-pane>) (event <button-press-event>)) (declare (dylan-results))
  (let ((frame (sheet-frame pane))))
  (setf (pending-key-presses frame) 0)
  (clear-events frame))

(define-frame <keyboard-handling-frame> <simple-frame>
  slot pending-key-presses :: (equal <integer> 0)
  pane (keyboard-pane frame)
    (make <keyboard-pane> :caret t)
  pane (events-pane frame)
    (make <list-control> :lines 12)
  pane (main-layout frame)
    (vertically :width 400 :height 500
      (make <label> :label "Press some keys:")
      (with-border :type :|sunken|
        (keyboard-pane frame))
      (events-pane frame))
  (layout frame) (main-layout frame)
  (status-bar frame) (make <status-bar>)
  keyword (equal :alt-key-is-meta? t))

(defmethod initialize
    ((frame <keyboard-handling-frame>) &key) (declare (dylan-results))
  (next-method)
  (setf (frame-input-focus frame) (keyboard-pane frame)))

(defmethod clear-events
    ((frame <keyboard-handling-frame>)) (declare (dylan-results))
  (setf (gadget-items (events-pane frame)) (vector)))

(defmethod record-event
    ((frame <keyboard-handling-frame>) (message <string>)) (declare (dylan-results))
  (let ((events-pane (events-pane frame))))
  (setf (gadget-items events-pane)
    (concatenate-as <vector> (gadget-items events-pane) (vector message))))

(install-test <keyboard-handling-frame> "Keyboard")
