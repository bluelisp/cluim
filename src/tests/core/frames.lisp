;;; Module:       duim-test-suite
;;; Synopsis:     DUIM test suite
;;; Author:       Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim.reference-tests)

(export 'run-frame-tests)

;/ Frame class tests

(defmethod make-test-instance ((class (eql 'simple-frame)))
  ;--- Be careful, since <frame> isn't instantiable!
  (make-instance class :frame-manager (find-test-frame-manager)))

(defun test-<frame> ()
  ;---*** Fill this in...
  (check-true "simple-frame is a frame" (subtypep 'simple-frame 'frame)))

(defun test-<frame-manager> ()
  ;---*** Fill this in...
  (check-true "test-frame-manager is a frame-manager"
              (typep (find-test-frame-manager) 'frame-manager)))

(defun test-<simple-frame> ()
  ;---*** Fill this in...
  (check-true "test simple frame" (typep (make-test-instance 'simple-frame) 'simple-frame)))


;/ Frame layout tests

(defmethod expected-named-size
    ((frame frame) name &rest args &key width height &allow-other-keys)
  (declare (ignore width height))
  (apply #'expected-named-size (top-level-sheet frame) name args))

(defun sheet-alternative-size (sheet)
  (multiple-value-bind (old-width old-height) (box-size sheet)
    (multiple-value-bind (width height)
        (expected-constrained-size sheet (+ old-width 100) (+ old-height 100))
      (unless (and (= width old-width) (= height old-height))
        (values width height)))))

(defun check-frame-resize (frame name)
  (let ((top-sheet (top-level-sheet frame)))
    (multiple-value-bind (width height) (sheet-alternative-size top-sheet)
      (when (and width height)
        (let ((region (make-bounding-box 0 0 width height)))
          (setf (top-level-sheet-region top-sheet) region)
          (distribute-event (port frame)
                            (make-instance 'window-configuration-event
                                           :sheet top-sheet :region region))
          (check-layout-pane-layout top-sheet (concatenate 'string "resized " name)
                                    :allocate-space? nil :width width :height height))))))

(defun check-frame-layout (frame layout name &key width height)
  (let ((top-sheet (top-level-sheet frame)))
    (check-equal (concatenate 'string name " layout") (frame-layout frame) layout)
    (if layout
        (progn
          (check-true (concatenate 'string name " has top-level-sheet")
                      (typep top-sheet 'top-level-sheet))
          (check-layout-pane-layout top-sheet name :allocate-space? nil
                                    :width (or width (expected-width top-sheet))
                                    :height (or height (expected-height top-sheet)))
          (check-frame-resize frame name))
        (check-false (concatenate 'string name " has no top-level-sheet") top-sheet)))
  frame)

(defun test-frame-layout (name layout &key width height)
  (let ((frame (make-test-frame 'test-frame :layout layout :width width :height height))
        (name (concatenate 'string name " " (gadget-class-name 'simple-frame))))
    (unwind-protect
         (check-frame-layout frame layout name :width width :height height)
      (destroy-frame frame))))

(defun frame-layouts-test ()
  ;; Upstream records an expected failure for issue 1295.
  (test-frame-layout "empty" nil)
  (test-frame-layout "fixed layout"
                     (make-test-pane 'spacing :child (make-test-pane 'test-push-button-pane)))
  (test-frame-layout "non-fixed layout"
                     (make-test-pane 'spacing :child (make-test-pane 'test-list-box)))
  (test-frame-layout "explicit width"
                     (make-test-pane 'spacing :child (make-test-pane 'test-list-box))
                     :width 500)
  (test-frame-layout "explicit height"
                     (make-test-pane 'spacing :child (make-test-pane 'test-list-box))
                     :height 600)
  (test-frame-layout "explicit size"
                     (make-test-pane 'spacing :child (make-test-pane 'test-list-box))
                     :width 400 :height 500))


;/ Frame wrapper tests

(defun frame-wrappers-test ()
  ;; Upstream records an expected failure for issue 1295.
  (let* ((layout (make-test-pane 'border-pane :child (make-test-pane 'test-push-button-pane)))
         (tool-bar (make-test-port-pane 'tool-bar))
         (menu-bar (make-test-pane 'menu-bar))
         (status-bar (make-test-port-pane 'status-bar))
         (frame (make-test-frame 'test-frame :layout layout :tool-bar tool-bar
                                 :menu-bar menu-bar :status-bar status-bar)))
    (unwind-protect
         (progn
           (check-equal "Frame menu bar installed" (frame-menu-bar frame) menu-bar)
           (check-equal "Frame tool bar installed" (frame-tool-bar frame) tool-bar)
           (check-equal "Frame layout installed" (frame-layout frame) layout)
           (check-equal "Frame status bar installed" (frame-status-bar frame) status-bar))
      (destroy-frame frame))))


;/ Define the frames test suite

(defun frame-utilities-test ()
  (let* ((pane (make-instance 'test-list-box))
         (frame (make-test-frame 'basic-embedded-frame :layout pane)))
    (unwind-protect
         (progn
           (check-true "Embedded top-level sheet"
                       (typep (top-level-sheet frame) 'embedded-top-level-sheet))
           (check-equal "Embedded frame ownership" (sheet-frame pane) frame)
           (check-true "Frame tree diagnostics"
                       (search "mapped" (with-output-to-string (*standard-output*)
                                          (print-sheet-layout frame)))))
      (destroy-frame frame)))
  (let* ((pane (make-instance 'test-list-box))
         (container (make-container pane :title "Contained"))
         (layout (frame-layout container)))
    (check-equal "Pane in container" (sheet-children layout) (list pane))
    (check-equal "Unattached progress still runs body"
                 (noting-progress ((make-instance 'test-list-box) "Work") :ran) :ran))
  (let* ((bar (make-instance 'status-bar-pane :progress-bar-p t))
         (frame (make-test-frame 'test-frame :status-bar bar :width 300)))
    (unwind-protect
         (progn
           (setf (frame-thread frame) (cluim::%current-thread))
           (noting-progress (bar "Working")
             (note-progress 2 4)
             (check-equal "Progress label" (gadget-label bar) "Working")
             (check-equal "Progress value" (gadget-value bar) 2))
           (check-false "Progress cleared" (gadget-value bar)))
      (destroy-frame frame))))

(defun frame-help-test ()
  (let* ((pane (make-instance 'test-push-button-pane))
         (frame (make-test-frame 'test-frame :layout pane))
         (command (make-instance 'help-on-context :server frame :pane :by-focus)))
    (unwind-protect
         (progn
           (setf (frame-input-focus frame) pane)
           (initialize-help-pane command frame)
           (check-equal "Context help uses the focused pane" (help-pane command) pane))
      (destroy-frame frame))))

(defun run-frame-tests ()
  (test-<frame>)
  (test-<frame-manager>)
  (test-<simple-frame>)
  (frame-layouts-test)
  (frame-wrappers-test)
  (frame-utilities-test)
  (frame-help-test))
