;;; Module:       duim-test-suite
;;; Synopsis:     DUIM test suite
;;; Author:       Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.reference-tests)

(export 'run-upstream-menu-tests)

;/----------------------------------------------------------------------------
;/ Menu tests
;/----------------------------------------------------------------------------

(defun frame-menu-bar-test ()
  (let* ((works-component (make-menu-box-pane :items '("update" "clone")))
         (works-menu (make-test-pane 'menu :label "works"
                                     :children (vector works-component
                                                       (make-menu-button :label "quit"))))
         (help-menu (make-test-pane 'menu :label "help"
                                    :children (list (make-menu-button :label "about dylanworks"))))
         (menu-bar (make-test-pane 'menu-bar)))
    (add-child menu-bar works-menu)
    (add-child menu-bar help-menu)
    (let ((frame (make-test-frame 'test-frame :menu-bar menu-bar)))
      (unwind-protect
           (check-equal "Explicit menu bar installed" (frame-menu-bar frame) menu-bar)
        (destroy-frame frame)))))

(defun menu-parents-test ()
  (let* ((button (make-menu-button :label "test" :selection-mode :single))
         (component (make-menu-box-pane :selection-mode :single :children (vector button))))
    (check-equal "Initial menu button parent" (sheet-parent button) component)
    (let ((menu (make-test-pane 'menu :children (vector component))))
      (check-equal "Initial menu component parent" (sheet-parent component) menu)
      (let ((menu-bar (make-test-pane 'menu-bar :children (vector menu))))
        (check-equal "Initial menu parent" (sheet-parent menu) menu-bar)
        (let ((frame (make-test-frame 'test-frame :menu-bar menu-bar)))
          (unwind-protect
               (check-true "Initial menu bar parent"
                           (sheet-ancestor-p menu-bar (top-level-sheet frame)))
            (destroy-frame frame)))))))


;/ Menu box pane testing

(defun test-menu-box-panes-buttons ()
  (test-gadget-box-pane-buttons 'push-menu-box-pane)
  (test-gadget-box-pane-buttons 'radio-menu-box-pane)
  (test-gadget-box-pane-buttons 'check-menu-box-pane))

(defun test-menu-box-panes-button-selections ()
  (let ((rbp (make-collection-gadget 'radio-menu-box-pane)))
    (verify-gadget-box-pane-button-selection rbp))
  (let ((cbp (make-collection-gadget 'check-menu-box-pane :selection (list 0 2))))
    (verify-gadget-box-pane-button-selection cbp)
    cbp))

(defun menu-box-panes-test ()
  (test-menu-box-panes-buttons)
  (test-menu-box-panes-button-selections))


;/ Define the menus test suite

(defun run-upstream-menu-tests ()
  (frame-menu-bar-test)
  (menu-parents-test)
  (menu-box-panes-test))
