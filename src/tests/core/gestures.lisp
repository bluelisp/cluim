;;; Module:       duim-test-suite
;;; Synopsis:     DUIM test suite
;;; Author:       Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.reference-tests)

(export 'run-gesture-tests)

;/ Gesture tests

(defun test-mouse-gesture (button &key (modifiers #()))
  (let ((pointer (find-test-pointer))
        (gesture (make-gesture :button button :modifiers modifiers)))
    (check-true "make(<gesture>) returns instance of <gesture>"
                (typep gesture 'gesture))
    (check-true "event matches gesture"
                (event-matches-gesture-p
                 (make-instance 'button-release-event
                                :sheet (make-instance 'null-pane)
                                :pointer pointer
                                :button (ecase button
                                          (:left +left-button+)
                                          (:right +right-button+)
                                          (:middle +middle-button+))
                                :modifier-state (apply #'make-modifier-state
                                                       (coerce modifiers 'list)))
                 gesture))))

(defun mouse-gestures-test ()
  (dolist (modifiers (list #() #(:shift) #(:control) #(:alt)))
    (test-mouse-gesture :left :modifiers modifiers)
    (test-mouse-gesture :middle :modifiers modifiers)
    (test-mouse-gesture :right :modifiers modifiers)))

(defun keyboard-gestures-test ()
  ;; Intentionally empty in the upstream suite.
  nil)


;/ Define the gestures test suite

(defun duim-gestures-suite ()
  (mouse-gestures-test)
  (keyboard-gestures-test))

(defun run-gesture-tests ()
  (duim-gestures-suite)
  t)
