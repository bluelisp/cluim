;;; Module:       duim-test-suite
;;; Synopsis:     DUIM test suite
;;; Author:       Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.reference-tests)

(export 'run-upstream-dialog-tests)

;/ Dialog class tests

(defun test-<dialog-frame> ()
  ;---*** Fill this in...
  (check-true "dialog-frame is a frame" (subtypep 'dialog-frame 'frame)))

(defun test-<property-frame> ()
  ;---*** Fill this in...
  (check-true "property-frame is a dialog-frame" (subtypep 'property-frame 'dialog-frame)))

;; Upstream has no assertions for TEST-<PROPERTY-PAGE>.
;---*** Fill this in...

(defun test-<wizard-frame> ()
  ;; Upstream records an expected failure for issue 1295.
  (test-wizards))

;; Upstream has no assertions for TEST-<WIZARD-PAGE>.
;---*** Fill this in...


;/ Dialog test suites

;; NOTIFY-USER-TEST
;---*** Fill this in!
;; CHOOSE-FILE-TEST
;---*** Fill this in!
;; CHOOSE-DIRECTORY-TEST
;---*** Fill this in!
;; CHOOSE-COLOR-TEST
;---*** Fill this in!
;; CHOOSE-TEXT-STYLE-TEST
;---*** Fill this in!
;; CHOOSE-FROM-DIALOG-TEST
;---*** Fill this in!
;; CHOOSE-FROM-MENU-TEST
;---*** Fill this in!


;/ Wizard tests

(define-frame test-wizard (wizard-frame)
  (:pane (first-button frame) (make-instance 'push-button :label "One"))
  (:pane (second-button frame) (make-instance 'push-button :label "Two"))
  (:pane (first-page frame) (make-instance 'column-layout :children (list (first-button frame))))
  (:pane (second-page frame) (make-instance 'column-layout :children (list (second-button frame)))))

(defmethod initialize-instance :before ((wizard test-wizard) &key frame-manager)
  (with-frame-manager (frame-manager)
    (setf (dialog-pages wizard) (vector (first-page wizard) (second-page wizard)))))

(defun test-wizards ()
  (let ((wizard (make-test-frame 'test-wizard)))
    (unwind-protect
         (let ((back (dialog-back-button wizard))
               (next (dialog-next-button wizard))
               (exit (dialog-exit-button wizard))
               (cancel (dialog-cancel-button wizard)))
           (check-equal "wizard-frame first page is default"
                        (dialog-current-page wizard) (first-page wizard))
           (check-false "wizard-frame back button is disabled" (gadget-enabled-p back))
           (check-true "wizard-frame next button is enabled and mapped"
                       (and (gadget-enabled-p next) (sheet-mapped-p next)))
           (check-true "wizard-frame exit button is enabled and unmapped"
                       (and (gadget-enabled-p exit) (not (sheet-mapped-p exit))))
           (check-true "wizard-frame cancel button is enabled and mapped"
                       (and (gadget-enabled-p cancel) (sheet-mapped-p cancel))))
      (destroy-frame wizard))))


;/ Define the menus test suite

(defun run-upstream-dialog-tests ()
  (test-<dialog-frame>)
  (test-<property-frame>)
  (test-<wizard-frame>))
