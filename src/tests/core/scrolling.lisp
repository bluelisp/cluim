;;; Module:       duim-test-suite
;;; Synopsis:     DUIM test suite
;;; Author:       Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

;/ Viewport tests

; Viewports don't need to keep their children within their bounds
(defmethod enforce-fully-within-parent?
    ((pane <viewport>)) (declare (dylan-results (enforce? <boolean>)))
  nil)

(defmethod horizontal-scroll-only?
    ((pane <test-viewport>)) (declare (dylan-results (horizontal-only? <boolean>)))
  (let ((horizontal? (horizontal-scroll-bar pane))))
  (let ((vertical? (vertical-scroll-bar pane))))
  (and horizontal? (not vertical?)))

(defmethod vertical-scroll-only?
    ((pane <test-viewport>)) (declare (dylan-results (horizontal-only? <boolean>)))
  (let ((horizontal? (horizontal-scroll-bar pane))))
  (let ((vertical? (vertical-scroll-bar pane))))
  (and vertical? (not horizontal?)))

(defmethod expected-width
    ((pane <viewport>) &key width) (declare (dylan-results (width <integer>)))
  (let ((child (sheet-child pane))))
  (cond (child
    (cond ((vertical-scroll-only? pane)
      (cond (width
        (expected-constrained-width child width))
      (t
        (expected-width child))))
    (t
      (or width (expected-width child)))))
  (t
    (expected-default-size :|width| :width width))))

(defmethod expected-height
    ((pane <viewport>) &key height) (declare (dylan-results (height <integer>)))
  (let ((child (sheet-child pane))))
  (cond (child
    (cond ((horizontal-scroll-only? pane)
      (cond (height
        (expected-constrained-height pane height))
      (t
        (expected-height child))))
    (t
      (or height (expected-height child)))))
  (t
    (expected-default-size :|height| :height height))))

(defmethod expected-min-width
    ((pane <viewport>) &key) (declare (dylan-results (min-width <integer>)))
  (let ((child (sheet-child pane))))
  (cond ((and child (vertical-scroll-only? pane))
    (expected-min-width child))
  (t
    (expected-default-size :|min-width|))))

(defmethod expected-min-height
    ((pane <viewport>) &key) (declare (dylan-results (min-height <integer>)))
  (let ((child (sheet-child pane))))
  (cond ((and child (horizontal-scroll-only? pane))
    (expected-min-height child))
  (t
    (expected-default-size :|min-height|))))

(defmethod expected-max-width
    ((pane <viewport>) &key) (declare (dylan-results (max-width <integer>)))
  (cond ((vertical-scroll-only? pane)
    (next-method))
  (t
    $fill)))

(defmethod expected-max-height
    ((pane <viewport>) &key) (declare (dylan-results (max-height <integer>)))
  (cond ((horizontal-scroll-only? pane)
    (next-method))
  (t
    $fill)))

(defmethod expected-space-allocation
    ((pane <viewport>) &key width height)
 (declare (dylan-results (space <sequence>)))
  (let ((child (sheet-child pane))))
  (cond (child
    ;---*** This should really take account of stretchable children
    ;---*** which grow to fill the viewport
    (let ((child-width (expected-width child))))
    (let ((child-height (expected-height child))))
    (vector (vector 0 0 child-width child-height)))
  (t
    (list))))


(defmethod test-viewport-layout
    (name class horizontal? vertical?
     &rest args
     &key width height &allow-other-keys)
  (let ((test-name (concatenate name " " (gadget-class-name <viewport>)))))
  (let ((child (and class (apply make-test-pane class args)))))
  (let ((viewport (make-test-pane <viewport>
                     :horizontal-scroll-bar (cond (horizontal? (make-test-pane <scroll-bar>)))
                     :vertical-scroll-bar (cond (vertical? (make-test-pane <scroll-bar>)))
                     :child child))))
  (check-layout-pane-layout viewport test-name)
  (multiple-value-bind (new-width new-height) (expected-constrained-size viewport 500 500))
  (set-sheet-size viewport new-width new-height)
  (check-layout-pane-layout viewport (concatenate "resized " test-name))
  viewport)

(defmethod test-viewport-layouts (name class &rest args)
  (apply test-viewport-layout (concatenate "no-bar " name)
        class nil nil args)
  (apply test-viewport-layout (concatenate "vertical " name)
        class nil t args)
  (apply test-viewport-layout (concatenate "horizontal " name)
        class t nil args)
  (apply test-viewport-layout (concatenate "two-bar " name)
        class t t args))

(define-test test-<viewport>
    :expected-to-fail-reason "https://github.com/dylan-lang/opendylan/issues/1295"
  (test-viewport-layouts "empty" nil)
  (test-viewport-layouts "fixed" <push-button>)
  (test-viewport-layouts "non-fixed" <list-box>)
  (test-viewport-layouts "large child" <list-box> :width 600 :height 800))


;/ Scroller tests

(defun border-thickness*2
    ((border <border>)) (declare (dylan-modifiers inline)) (declare (dylan-results (thickness <integer>)))
  ;---*** Why does this not work
  ; border-thickness(border) * 2
  4)

(defmethod expected-width
    ((pane <scroller>) &key width) (declare (dylan-results (width <integer>)))
  (let ((child (sheet-child pane))))
  (cond ((instance? child <border>)
    (+ (next-method) (border-thickness*2 child)))
  (t
    (next-method))))

(defmethod expected-height
    ((pane <scroller>) &key height) (declare (dylan-results (height <integer>)))
  (let ((child (sheet-child pane))))
  (cond ((instance? child <border>)
    (+ (next-method) (border-thickness*2 child)))
  (t
    (next-method))))

(defmethod expected-min-width
    ((pane <scroller>) &key) (declare (dylan-results (min-width <integer>)))
  (let ((child (sheet-child pane))))
  (cond ((instance? child <border>)
    (+ (next-method) (border-thickness*2 child)))
  (t
    (next-method))))

(defmethod expected-min-height
    ((pane <scroller>) &key) (declare (dylan-results (min-height <integer>)))
  (let ((child (sheet-child pane))))
  (cond ((instance? child <border>)
    (+ (next-method) (border-thickness*2 child)))
  (t
    (next-method))))

(defmethod expected-max-width
    ((pane <scroller>) &key) (declare (dylan-results (max-width <integer>)))
  (let ((child (sheet-child pane))))
  (cond ((instance? child <border>)
    (+ (next-method) (border-thickness*2 child)))
  (t
    (next-method))))

(defmethod expected-max-height
    ((pane <scroller>) &key) (declare (dylan-results (max-height <integer>)))
  (let ((child (sheet-child pane))))
  (cond ((instance? child <border>)
    (+ (next-method) (border-thickness*2 child)))
  (t
    (next-method))))

(defmethod expected-space-allocation
    ((pane <scroller>) &key width height)
 (declare (dylan-results (space <sequence>)))
  (next-method))


(defmethod test-scroller
    ((name <string>) (class (false-or <class>))
     (scroll-bars (one-of :|none| :|horizontal| :|vertical| :|both|))
     (borders <boolean>)) (declare (dylan-results))
  (let ((child (and class (make-test-pane class)))))
  (let ((scroller (make-test-pane <scroller>
                      :contents child
                      :scroll-bars scroll-bars
                      :border-type (and borders :|sunken|)))))
  (check-layout-pane-layout scroller name)
  (multiple-value-bind (new-width new-height) (expected-constrained-size scroller 1000 1000))
  (set-sheet-size scroller new-width new-height)
  (check-layout-pane-layout scroller (concatenate "resized " name)))

(defmethod test-scroller-layout
    ((name <string>) (class (false-or <class>)))
  (let ((gadget-name (gadget-class-name <scroller>))))
  (funcall ; Borders
  test-scroller (concatenate name " no-bar " gadget-name)
                class :|none| t)
  (test-scroller (concatenate name " horizontal " gadget-name)
                class :|horizontal| t)
  (test-scroller (concatenate name " vertical " gadget-name)
                class :|vertical| t)
  (test-scroller (concatenate name " two-bar " gadget-name)
                class :|both| t)
  (funcall ; No borders
  test-scroller (concatenate name " no-bar borderless " gadget-name)
                class :|none| nil)
  (test-scroller (concatenate name " horizontal borderless " gadget-name)
                class :|horizontal| nil)
  (test-scroller (concatenate name " vertical borderless " gadget-name)
                class :|vertical| nil)
  (test-scroller (concatenate name " two-bar borderless " gadget-name)
                class :|both| nil))

(define-test test-<scroller>
    :expected-to-fail-reason "https://github.com/dylan-lang/opendylan/issues/1295"
  (test-scroller-layout "empty" nil)
  (test-scroller-layout "fixed" <push-button>)
  (test-scroller-layout "non-fixed" <list-box>))
