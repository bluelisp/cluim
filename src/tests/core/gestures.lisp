;;; Module:       duim-test-suite
;;; Synopsis:     DUIM test suite
;;; Author:       Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Gesture tests

(defmethod test-mouse-gesture
    ((button <symbol>) &key (modifiers (vector))) (declare (dylan-results))
  (let ((gesture nil)))
  (let ((pointer (find-test-pointer))))
  (check-true "make(<gesture>) returns instance of <gesture>"
             (progn
               (setf gesture (make <gesture> :button button :modifiers modifiers))
               (instance? gesture <gesture>)))
  (check-true "event matches gesture"
             (event-matches-gesture? (make <button-release-event>
                                         :sheet (make-test-pane <null-pane>)
                                         :pointer pointer
                                         :button (dylan-select button
                                                   :|left| => $left-button
                                                   :|right| => $right-button
                                                   :|middle| => $middle-button)
                                         :modifier-state (apply make-modifier-state modifiers))
                                    gesture)))

(define-test mouse-gestures-test
  (do (lambda (modifiers)
       (test-mouse-gesture :|left| :modifiers modifiers)
       (test-mouse-gesture :|middle| :modifiers modifiers)
       (test-mouse-gesture :|right| :modifiers modifiers))
     (vector (vector)
            (vector :|shift|)
            (vector :|control|)
            (vector :|alt|))))

(define-test keyboard-gestures-test)


;/ Define the gestures test suite

(define-suite duim-gestures-suite
  test mouse-gestures-test
  test keyboard-gestures-test)
