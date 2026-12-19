;;; Module:       duim-test-suite
;;; Synopsis:     DUIM test suite
;;; Author:       Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Dialog class tests

(define-test test-<dialog-frame>
  ;---*** Fill this in...
)

(define-test test-<property-frame>
  ;---*** Fill this in...
)

(define-test test-<property-page>
  ;---*** Fill this in...
)

(define-test test-<wizard-frame>
    :expected-to-fail-reason "https://github.com/dylan-lang/opendylan/issues/1295"
  (test-wizards))

(define-test test-<wizard-page>
  ;---*** Fill this in...
)


;/ Dialog test suites

(define-test notify-user-test
  ;---*** Fill this in!
  nil)

(define-test choose-file-test
  ;---*** Fill this in!
  nil)

(define-test choose-directory-test
  ;---*** Fill this in!
  nil)

(define-test choose-color-test
  ;---*** Fill this in!
  nil)

(define-test choose-text-style-test
  ;---*** Fill this in!
  nil)

(define-test choose-from-dialog-test
  ;---*** Fill this in!
  nil)

(define-test choose-from-menu-test
  ;---*** Fill this in!
  nil)


;/ Wizard tests

(define-frame <test-wizard> <wizard-frame>
  pane (first-button frame)
    (make <button> :label "One")
  pane (second-button frame)
    (make <button> :label "Two")
  pane (first-page frame)
    (vertically
      (first-button frame))
  pane (second-page frame)
    (vertically
      (second-button frame)))

(defmethod initialize
    ((wizard <test-wizard>) &key :frame-manager framem &allow-other-keys) (declare (dylan-results))
  (setf (dialog-pages wizard)
    (with-frame-manager framem
         (vector (first-page wizard) (second-page wizard))))
  (next-method))

(defmethod test-wizards
    () (declare (dylan-results))
  (let ((framem (find-test-frame-manager))))
  (let ((wizard nil)))
  (check-true "wizard-frame first page is default"
             (progn
               (setf wizard (make-test-frame <test-wizard>))
               (setf (dialog-current-page wizard) (first-page wizard))))
  (when wizard
    (check-false "wizard-frame back button is disabled and mapped"
               (progn
                 (let ((back-button (dialog-back-button wizard))))
                 (and (not (gadget-enabled? back-button)) (sheet-mapped? back-button))))
    (check-true "wizard-frame next button is enabled and mapped"
               (progn
                 (let ((next-button (dialog-next-button wizard))))
                 (and (gadget-enabled? next-button) (sheet-mapped? next-button))))
    (check-true "wizard-frame exit button is enabled and unmapped"
               (progn
                 (let ((exit-button (dialog-exit-button wizard))))
                 (and (gadget-enabled? exit-button) (not (sheet-mapped? exit-button)))))
    (check-true "wizard-frame cancel button is enabled and mapped"
               (progn
                 (let ((cancel-button (dialog-cancel-button wizard))))
                 (and (gadget-enabled? cancel-button) (sheet-mapped? cancel-button))))))


;/ Define the menus test suite

(define-suite duim-dialogs-suite
  test notify-user-test
  test choose-file-test
  test choose-directory-test
  test choose-color-test
  test choose-text-style-test
  test choose-from-dialog-test
  test choose-from-menu-test)
