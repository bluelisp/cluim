;;; Module:       duim-test-suite
;;; Synopsis:     DUIM test suite
;;; Author:       Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Frame class tests

(defmethod make-test-instance
    ((class (subclass <frame>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (frame <frame>)))
  ;--- Be careful, since <frame> isn't instantiable!
  (cond ((eq class <frame>)
    (next-method))
  (t
    (make class :frame-manager (find-test-frame-manager)))))

(define-test test-<frame>
  ;---*** Fill this in...
)

(define-test test-<frame-manager>
  ;---*** Fill this in...
)

(define-test test-<simple-frame>
  ;---*** Fill this in...
)


;/ Frame layout tests

(defmethod expected-named-size
    ((frame <frame>) name &rest args &key width height)
 (declare (dylan-results (size <integer>)))
  (ignore width height)
  (apply expected-named-size (top-level-sheet frame) name args))

(defmethod sheet-alternative-size
    (sheet) (declare (dylan-results (width (false-or <integer>)) (height (false-or <integer>))))
  (multiple-value-bind (old-width old-height) (box-size sheet))
  (multiple-value-bind (width height) (expected-constrained-size sheet
                                                  (+ old-width 100)
                                                  (+ old-height 100)))
  (unless (and (equal width old-width) (equal height old-height))
    (values width height)))

(defmethod check-frame-resize (frame name) (declare (dylan-results))
  (let ((top-sheet (top-level-sheet frame))))
  (multiple-value-bind (width height) (sheet-alternative-size top-sheet))
  (cond ((and width height)
    (let ((new-region (make-bounding-box 0 0 width height))))
    (setf (top-level-sheet-region top-sheet) new-region)
    (distribute-event (port frame)
                     (make <window-configuration-event>
                          :sheet top-sheet
                          :region new-region))
    (check-layout-pane-layout top-sheet (concatenate "resized " name)
                             :allocate-space? nil
                             :width width
                             :height height))))

(defmethod check-frame-layout
    (frame layout name &key width height) (declare (dylan-results))
  (let ((top-sheet (top-level-sheet frame))))
  (check-equal (concatenate name " layout") (frame-layout frame) layout)
  (cond (layout
    (check-true (concatenate name " has top-level-sheet")
               (instance? top-sheet <top-level-sheet>))
    (check-layout-pane-layout top-sheet name
                             :width (or width (expected-width top-sheet))
                             :height (or height (expected-height top-sheet))
                             :allocate-space? nil)
    (check-frame-resize frame name))
  (t
    (check-false (concatenate name " has no top-level-sheet") top-sheet)))
  frame)

(defmethod test-frame-layout
    (name layout &key width height) (declare (dylan-results (frame <frame>)))
  (let ((frame (make-test-frame <test-frame>
                      :layout layout :width width :height height))))
  (let ((name (concatenate name " " (gadget-class-name <simple-frame>)))))
  (check-frame-layout frame layout name
                     :width width :height height)
  frame)

(define-test frame-layouts-test
    :expected-to-fail-reason "https://github.com/dylan-lang/opendylan/issues/1295"
  (test-frame-layout "empty" nil)
  (test-frame-layout "fixed layout"
                    (make-test-pane <spacing> :child (make-test-pane <button>)))
  (test-frame-layout "non-fixed layout"
                    (make-test-pane <spacing> :child (make-test-pane <list-box>)))
  (test-frame-layout "explicit width"
                    (make-test-pane <spacing> :child (make-test-pane <list-box>))
                    :width 500)
  (test-frame-layout "explicit height"
                    (make-test-pane <spacing> :child (make-test-pane <list-box>))
                    :height 600)
  (test-frame-layout "explicit size"
                    (make-test-pane <spacing> :child (make-test-pane <list-box>))
                    :width 400
                    :height 500))


;/ Frame wrapper tests

(define-test frame-wrappers-test
    :expected-to-fail-reason "https://github.com/dylan-lang/opendylan/issues/1295"
  (let ((layout (make-test-pane <border-pane> :child (make-test-pane <button>)))))
  (let ((tool-bar (make-test-pane <tool-bar>))))
  (let ((menu-bar (make-test-pane <menu-bar>))))
  (let ((status-bar (make-test-pane <status-bar>))))
  (let ((frame (make-test-frame <test-frame>
                      :layout layout
                      :tool-bar tool-bar
                      :menu-bar menu-bar
                      :status-bar status-bar))))
  (check-equal "Frame menu bar installed"
              (frame-menu-bar frame) menu-bar)
  (check-equal "Frame tool bar installed"
              (frame-tool-bar frame) tool-bar)
  (check-equal "Frame layout installed"
              (frame-layout frame) layout)
  (check-equal "Frame status bar installed"
              (frame-status-bar frame) status-bar))


;/ Define the frames test suite

(define-suite duim-frames-suite
  test frame-layouts-test
  test frame-wrappers-test)
