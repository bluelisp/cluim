;;; Module:       duim-test-suite
;;; Synopsis:     DUIM test suite
;;; Author:       Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.reference-tests)

(export 'run-scrolling-tests)

;/ Viewport tests

; Viewports don't need to keep their children within their bounds
(defmethod enforce-fully-within-parent? ((pane viewport))
  nil)

(defmethod horizontal-scroll-only? ((pane test-viewport))
  (let ((horizontal? (sheet-horizontal-scroll-bar pane))
        (vertical? (sheet-vertical-scroll-bar pane)))
    (and horizontal? (not vertical?))))

(defmethod vertical-scroll-only? ((pane test-viewport))
  (let ((horizontal? (sheet-horizontal-scroll-bar pane))
        (vertical? (sheet-vertical-scroll-bar pane)))
    (and vertical? (not horizontal?))))

(defmethod expected-width ((pane test-viewport) &key width &allow-other-keys)
  (let ((child (sheet-child pane)))
    (cond (child
           (cond ((vertical-scroll-only? pane)
                  (cond (width
                         (expected-constrained-width child width))
                        (t
                         (expected-width child))))
                 (t
                  (or width (expected-width child)))))
          (t
           (expected-default-size :width :width width)))))

(defmethod expected-height ((pane test-viewport) &key height &allow-other-keys)
  (let ((child (sheet-child pane)))
    (cond (child
           (cond ((horizontal-scroll-only? pane)
                  (cond (height
                         (expected-constrained-height pane height))
                        (t
                         (expected-height child))))
                 (t
                  (or height (expected-height child)))))
          (t
           (expected-default-size :height :height height)))))

(defmethod expected-min-width ((pane test-viewport) &key &allow-other-keys)
  (let ((child (sheet-child pane)))
    (cond ((and child (vertical-scroll-only? pane))
           (expected-min-width child))
          (t
           (expected-default-size :min-width)))))

(defmethod expected-min-height ((pane test-viewport) &key &allow-other-keys)
  (let ((child (sheet-child pane)))
    (cond ((and child (horizontal-scroll-only? pane))
           (expected-min-height child))
          (t
           (expected-default-size :min-height)))))

(defmethod expected-max-width ((pane test-viewport) &key &allow-other-keys)
  (cond ((vertical-scroll-only? pane)
         (call-next-method))
        (t
         +fill+)))

(defmethod expected-max-height ((pane test-viewport) &key &allow-other-keys)
  (cond ((horizontal-scroll-only? pane)
         (call-next-method))
        (t
         +fill+)))

(defmethod expected-space-allocation
    ((pane test-viewport) &key width height &allow-other-keys)
  (let ((child (sheet-child pane)))
    (cond (child
           ;---*** This should really take account of stretchable children
           ;---*** which grow to fill the viewport
           ;; The CL viewport now implements that growth on each axis for
           ;; which the child is not being scrolled.
           (let* ((child-width (expected-width child))
                  (child-height (expected-height child))
                  (allocated-width
                    (expected-constrained-width
                     child (if (sheet-scrolls-horizontally-p child)
                               (max (or width 0) child-width)
                               (or width child-width))))
                  (allocated-height
                    (expected-constrained-height
                     child (if (sheet-scrolls-vertically-p child)
                               (max (or height 0) child-height)
                               (or height child-height)))))
             (vector (vector 0 0 allocated-width allocated-height))))
          (t
           #()))))

(defun test-viewport-layout
    (name class horizontal? vertical?
     &rest args &key width height &allow-other-keys)
  (declare (ignore width height))
  (let* ((test-name (concatenate 'string name " " (gadget-class-name 'viewport)))
         (child (and class (apply #'make-test-pane class args)))
         ;; T is the portable viewport API's enabled-bar value. These layout
         ;; cases do not require the later SCROLL-BAR gadget implementation.
         (viewport (make-test-pane 'test-viewport
                                   :horizontal-scroll-bar horizontal?
                                   :vertical-scroll-bar vertical?
                                   :child child)))
    (check-layout-pane-layout viewport test-name)
    (multiple-value-bind (new-width new-height)
        (expected-constrained-size viewport 500 500)
      (set-sheet-size viewport new-width new-height)
      (check-layout-pane-layout viewport (concatenate 'string "resized " test-name)))
    viewport))

(defun test-viewport-layouts (name class &rest args)
  (apply #'test-viewport-layout (concatenate 'string "no-bar " name)
         class nil nil args)
  (apply #'test-viewport-layout (concatenate 'string "vertical " name)
         class nil t args)
  (apply #'test-viewport-layout (concatenate 'string "horizontal " name)
         class t nil args)
  (apply #'test-viewport-layout (concatenate 'string "two-bar " name)
         class t t args))

(defun test-<viewport> ()
  ;; Upstream :expected-to-fail-reason "https://github.com/dylan-lang/opendylan/issues/1295"
  (test-viewport-layouts "empty" nil)
  (test-viewport-layouts "fixed" 'test-push-button-pane)
  (test-viewport-layouts "non-fixed" 'test-list-box)
  (test-viewport-layouts "large child" 'test-list-box :width 600 :height 800))


;/ Scroller tests

;; Milestone III boundary: SCROLLER, BORDER and SCROLL-BAR still have only
;; Dylan implementations in src/gadgets/. The complete cases below are valid
;; CL, but remain conditional until those classes and their layout protocol
;; exist. Enable CLUIM-SCROLLER-TESTS only together with that implementation;
;; do not replace these cases with stand-in gadgets.
#+cluim-scroller-tests
(progn

(defmethod border-thickness*2 ((border border))
  (declare (ignorable border))
  ;---*** Why does this not work
  ; border-thickness(border) * 2
  4)

(defmethod expected-width ((pane scroller) &key width &allow-other-keys)
  (let ((child (sheet-child pane)))
    (cond ((typep child 'border)
           (+ (call-next-method) (border-thickness*2 child)))
          (t
           (call-next-method)))))

(defmethod expected-height ((pane scroller) &key height &allow-other-keys)
  (let ((child (sheet-child pane)))
    (cond ((typep child 'border)
           (+ (call-next-method) (border-thickness*2 child)))
          (t
           (call-next-method)))))

(defmethod expected-min-width ((pane scroller) &key &allow-other-keys)
  (let ((child (sheet-child pane)))
    (cond ((typep child 'border)
           (+ (call-next-method) (border-thickness*2 child)))
          (t
           (call-next-method)))))

(defmethod expected-min-height ((pane scroller) &key &allow-other-keys)
  (let ((child (sheet-child pane)))
    (cond ((typep child 'border)
           (+ (call-next-method) (border-thickness*2 child)))
          (t
           (call-next-method)))))

(defmethod expected-max-width ((pane scroller) &key &allow-other-keys)
  (let ((child (sheet-child pane)))
    (cond ((typep child 'border)
           (+ (call-next-method) (border-thickness*2 child)))
          (t
           (call-next-method)))))

(defmethod expected-max-height ((pane scroller) &key &allow-other-keys)
  (let ((child (sheet-child pane)))
    (cond ((typep child 'border)
           (+ (call-next-method) (border-thickness*2 child)))
          (t
           (call-next-method)))))

(defmethod expected-space-allocation
    ((pane scroller) &key width height &allow-other-keys)
  (declare (ignore width height))
  (call-next-method))


(defun test-scroller (name class scroll-bars borders)
  (check-type name string)
  (check-type scroll-bars (member :none :horizontal :vertical :both))
  (check-type borders boolean)
  (let* ((child (and class (make-test-pane class)))
         (scroller (make-test-pane 'scroller
                                   :contents child
                                   :scroll-bars scroll-bars
                                   :border-type (and borders :sunken))))
    (check-layout-pane-layout scroller name)
    (multiple-value-bind (new-width new-height)
        (expected-constrained-size scroller 1000 1000)
      (set-sheet-size scroller new-width new-height)
      (check-layout-pane-layout scroller (concatenate 'string "resized " name)))))

(defun test-scroller-layout (name class)
  (let ((gadget-name (gadget-class-name 'scroller)))
    ; Borders
    (test-scroller (concatenate 'string name " no-bar " gadget-name)
                   class :none t)
    (test-scroller (concatenate 'string name " horizontal " gadget-name)
                   class :horizontal t)
    (test-scroller (concatenate 'string name " vertical " gadget-name)
                   class :vertical t)
    (test-scroller (concatenate 'string name " two-bar " gadget-name)
                   class :both t)
    ; No borders
    (test-scroller (concatenate 'string name " no-bar borderless " gadget-name)
                   class :none nil)
    (test-scroller (concatenate 'string name " horizontal borderless " gadget-name)
                   class :horizontal nil)
    (test-scroller (concatenate 'string name " vertical borderless " gadget-name)
                   class :vertical nil)
    (test-scroller (concatenate 'string name " two-bar borderless " gadget-name)
                   class :both nil)))

(defun test-<scroller> ()
  ;; Upstream :expected-to-fail-reason "https://github.com/dylan-lang/opendylan/issues/1295"
  (test-scroller-layout "empty" nil)
  (test-scroller-layout "fixed" 'test-push-button-pane)
  (test-scroller-layout "non-fixed" 'test-list-box))

)                                       ; #+cluim-scroller-tests


(defun run-scrolling-tests ()
  (test-<viewport>)
  #+cluim-scroller-tests (test-<scroller>)
  t)
