;;; Module:       duim-test-suite
;;; Synopsis:     DUIM test suite
;;; Author:       Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.reference-tests)

(export 'run-specification-tests)

;/ Geometry

(defun check-geometry-generic (name required &rest keys)
  (let ((function (fdefinition name)))
    (check-true (format nil "~A is generic" name) (typep function 'generic-function))
    #+(or sbcl ccl)
    (let* ((args (#+sbcl sb-mop:generic-function-lambda-list
                  #+ccl ccl:generic-function-lambda-list function))
           (tail (member-if (lambda (arg) (member arg lambda-list-keywords)) args)))
      (check-true (format nil "~A lambda list ~S: expected ~D required arguments and keys ~S"
                          name args required keys)
                  (and (= required (- (length args) (length tail)))
                       (if keys
                           (and (eq (first tail) '&key)
                                (not (mismatch (rest tail) keys :test #'string=)))
                           (null tail)))))))

;; Supply only the two primitives. Position, size and copying must work
;; without depending on the storage of either built-in box class.
(defclass specification-box (bounding-box)
  ((edges :accessor specification-edges)))

(defmethod box-edges ((box specification-box))
  (values-list (specification-edges box)))

(defmethod set-box-edges ((box specification-box) left top right bottom)
  (setf (specification-edges box) (list left top right bottom))
  box)

(defun check-box-protocol (box)
  (check-true "bounding-box?" (equal (multiple-value-list (bounding-box-p box)) '(t)))
  (check-true "set-box-edges result" (equal (multiple-value-list (set-box-edges box -3 2 8 9)) (list box)))
  (check-true "set-box-position result" (equal (multiple-value-list (set-box-position box 4 -5)) (list box)))
  (check-true "position preserves size" (equal (multiple-value-list (box-size box)) '(11 7)))
  (check-true "set-box-size result" (equal (multiple-value-list (set-box-size box 9 6)) (list box)))
  (check-true "size preserves position" (equal (multiple-value-list (box-position box)) '(4 -5)))
  (check-true "box edges" (equal (multiple-value-list (box-edges box)) '(4 -5 13 1)))
  (loop for reader in '(box-left box-top box-right box-bottom box-width box-height)
        for expected in '(4 -5 13 1 9 6) do
    (check-true reader (equal (multiple-value-list (funcall reader box)) (list expected))))
  (let ((copy (multiple-value-list (bounding-box box))))
    (check-true "one fresh bounding box" (and (= (length copy) 1) (typep (first copy) 'bounding-box)
                                              (not (eq (first copy) box))))
    (check-true "copied edges" (equal (multiple-value-list (box-edges (first copy))) '(4 -5 13 1))))
  (check-true "bounding-box :into returns destination"
              (equal (multiple-value-list (bounding-box (make-point 5 7) :into box)) (list box)))
  (check-true "destination updated" (equal (multiple-value-list (box-edges box)) '(5 7 6 8))))

(defun duim-geometry-specification-suite ()
  ; Coordinates
  (check-true "$largest-coordinate" (and (constantp '+largest-coordinate+) (integerp +largest-coordinate+)))
  (check-true "$smallest-coordinate" (and (constantp '+smallest-coordinate+) (integerp +smallest-coordinate+)))
  ; TODO(cgay):
  ;function do-coordinates (<function>, limited(<sequence>, of: <integer>)) => ();
  ;function do-endpoint-coordinates (<function>, limited(<sequence>, of: <integer>)) => ();
  (check-geometry-generic 'do-coordinates 2)
  (check-geometry-generic 'do-endpoint-coordinates 2)
  (test-do-coordinates)
  (test-do-endpoint-coordinates)
  (test-fix-coordinate)

  ; Bounding boxes
  (check-geometry-instance 'bounding-box 'region)
  (check-geometry-generic 'bounding-box 1 :into)
  (check-true "not a box" (equal (multiple-value-list (bounding-box-p 42)) '(nil)))
  ; TODO(cgay): https://github.com/dylan-lang/opendylan/issues/1295
  ; open generic function box-edges
  ;      (<bounding-box>)
  ;   => (<integer>, <integer>, <integer>, <integer>);
  ; open generic function set-box-edges
  ;      (<bounding-box>, <integer>, <integer>, <integer>, <integer>)
  ;   => (<bounding-box>);
  ; open generic function box-position
  ;      (<bounding-box>) => (<integer>, <integer>);
  ; open generic function set-box-position
  ;      (<bounding-box>, <integer>, <integer>) => (<bounding-box>);
  ; open generic function box-size
  ;      (<bounding-box>) => (<integer>, <integer>);
  ; open generic function set-box-size
  ;      (<bounding-box>, <integer>, <integer>) => (<bounding-box>);
  ; function box-left   (<bounding-box>) => (<integer>);
  ; function box-top    (<bounding-box>) => (<integer>);
  ; function box-right  (<bounding-box>) => (<integer>);
  ; function box-bottom (<bounding-box>) => (<integer>);
  ; function box-width  (<bounding-box>) => (<integer>);
  ; function box-height (<bounding-box>) => (<integer>);
  (dolist (reader '(box-edges box-position box-size box-width box-height))
    (check-geometry-generic reader 1))
  (check-geometry-generic 'set-box-edges 5)
  (check-geometry-generic 'set-box-position 3)
  (check-geometry-generic 'set-box-size 3)
  (let ((result (multiple-value-list (make-bounding-box -3/2 0.25d0 5/2 4.5d0))))
    (check-true "make-bounding-box" (and (= (length result) 1) (typep (first result) 'bounding-box)))
    (check-box-protocol (first result)))
  (check-box-protocol (make-instance 'specification-box))

  ; Regions
  (check-true "$everywhere" (typep +everywhere+ 'region))
  (check-true "$nowhere" (typep +nowhere+ 'region))
  (check-true "region is a class" (find-class 'region))
  (dolist (class '(area path region-set))
    (check-true class (subtypep (find-class class) (find-class 'region))))
  (check-geometry-instance 'point 'region)
  (check-geometry-instance 'standard-point 'point)

  ; Transforms
  (check-true "$identity-transform" (typep +identity-transform+ 'transform))
  (check-true "transform constructor" (typep (make-transform 1 2 3 4 5 6) (find-class 'transform)))
  (check-true "transform-error" (subtypep 'transform-error 'error))
  (check-geometry-instance 'singular-transform 'transform-error))


;/ DCs

(defun check-specification-class (class superclass)
  (check-true (format nil "~A is a subclass of ~A" class superclass)
              (subtypep (find-class class) (find-class superclass))))

(defun check-specification-instance (class superclass instance)
  (check-specification-class class superclass)
  (check-true (format nil "constructor for ~A" class) (typep instance class))
  instance)

(defun duim-dcs-specification-suite ()
  ; Colors
  (dolist (ink (list +foreground+ +background+))
    (check-true "indirect ink" (and (ink-p ink) (not (color-p ink)))))
  (loop for color in (list +black+ +blue+ +cyan+ +green+ +magenta+ +red+ +white+ +yellow+)
        for rgb in '((0 0 0) (0 0 1) (0 1 1) (0 1 0) (1 0 1) (1 0 0) (1 1 1) (1 1 0)) do
    (check-true "color?" (color-p color))
    (check-equal "primary color channels" (multiple-value-list (color-rgb color))
                 (append rgb '(1))))
  (check-specification-instance 'color 'ink (make-rgb-color 1 0 0 :opacity 1/2))
  (let ((contrast (check-specification-instance 'contrasting-color 'color
                                               (make-test-instance 'contrasting-color))))
    (check-true "indexed contrasting color" (color-equal contrast +blue+)))
  (dolist (reader '(color-ihs color-rgb color-luminosity))
    (check-true reader (typep (fdefinition reader) 'generic-function)))
  (let* ((limit (contrasting-colors-limit (find-test-port)))
         (colors (make-contrasting-colors limit)))
    (check-true "contrasting colors limit" (typep limit '(integer 2 *)))
    (check-equal "contrasting colors count" (length colors) limit)
    (loop for color across colors for k from 0 do
      (check-true "contrasting color selection"
                  (color-equal color (make-contrasting-colors limit :k k)))))
  (let ((gray (make-gray-color 1/2 :opacity 1/4)))
    (check-equal "gray RGB and opacity" (multiple-value-list (color-rgb gray)) '(1/2 1/2 1/2 1/4))
    (check-equal "gray luminosity" (color-luminosity gray) 1/2)
    (let ((ihs (multiple-value-list (color-ihs gray))))
      (check-true "IHS and opacity" (and (= 4 (length ihs)) (every #'realp ihs)))
      (destructuring-bind (intensity hue saturation opacity) ihs
        (let ((copy (make-ihs-color intensity hue saturation :opacity opacity)))
          (check-true "gray IHS round trip"
                      (every (lambda (a b) (< (abs (- a b)) 1e-5))
                             (multiple-value-list (color-rgb copy)) '(1/2 1/2 1/2 1/4)))))))

  (check-specification-instance 'brush 'standard-object (make-brush))
  (check-specification-instance 'color-not-found 'error (make-test-instance 'color-not-found))
  (check-specification-instance 'device-font 'text-style (make-test-instance 'device-font))
  (let ((dynamic (check-specification-instance 'dynamic-color 'color
                                              (make-test-instance 'dynamic-color))))
    (check-true "initial dynamic color" (color-equal dynamic +red+))
    (setf (dynamic-color-color dynamic) +blue+)
    (check-true "updated dynamic color" (color-equal dynamic +blue+)))
  (check-specification-class 'image 'ink)
  (check-specification-class 'ink 'standard-object)
  (check-specification-instance 'palette-full 'error (make-test-instance 'palette-full))
  (check-specification-instance 'palette 'standard-object (make-test-instance 'palette))
  (let ((pattern (check-specification-instance 'pattern 'stencil (make-test-instance 'pattern))))
    (multiple-value-bind (pixels colors) (decode-pattern pattern)
      (check-equal "pattern indices" pixels #2A((0 1) (1 0)))
      (check-equal "pattern colors" colors (vector +red+ +blue+))))
  (check-specification-instance 'pen 'standard-object (make-pen))
  (let ((stencil (check-specification-instance 'stencil 'image (make-test-instance 'stencil))))
    (check-equal "stencil edges" (multiple-value-list (box-edges stencil)) '(0 0 2 2)))
  (check-specification-instance 'text-style 'standard-object (make-text-style)))


;/ DUIM-Sheets classes

(defun duim-events-specification-suite ()
  (check-specification-class 'event 'standard-object)
  (check-specification-class 'sheet-event 'event)
  (check-specification-class 'device-event 'sheet-event)
  (check-specification-class 'pointer-event 'device-event)
  (check-specification-class 'pointer-button-event 'pointer-event)
  (check-specification-class 'keyboard-event 'device-event)
  (check-specification-class 'window-event 'sheet-event)
  (check-specification-class 'frame-event 'event)
  (loop for (class superclass) in '((pointer-motion-event pointer-event)
                                   (pointer-drag-event pointer-motion-event)
                                   (port-terminated-event frame-event)
                                   (pointer-boundary-event pointer-motion-event)
                                   (pointer-enter-event pointer-boundary-event)
                                   (pointer-exit-event pointer-boundary-event)
                                   (button-press-event pointer-button-event)
                                   (button-release-event pointer-button-event)
                                   (double-click-event pointer-button-event)
                                   (key-press-event keyboard-event)
                                   (key-release-event keyboard-event)
                                   (window-configuration-event window-event)
                                   (window-repaint-event window-event)
                                   (timer-event frame-event))
        for event = (check-specification-instance class superclass (make-test-instance class)) do
    (check-true class (eq (event-client event)
                          (if (typep event 'frame-event) *dummy-frame* *dummy-sheet*)))
    (etypecase event
      (pointer-event
       (check-true class (eq (event-pointer event) *dummy-pointer*))
       (check-equal class (list (event-x event) (event-y event)) '(17 23)))
      (keyboard-event (check-equal class (event-character event) #\a))
      (window-event (check-true class (eq (event-region event) +everywhere+)))
      (frame-event (check-true class (eq (event-frame event) *dummy-frame*))))))

(defun duim-sheets-specification-suite ()
  (let ((*dummy-sheet* (make-instance 'simple-pane))
        (*dummy-pointer* (find-test-pointer))
        (*dummy-frame* (make-instance 'simple-frame :layout (make-instance 'simple-pane))))
    (test-<caret>)
    (test-<display>)
    (test-<clipboard>)
    (check-specification-class 'frame 'standard-object)
    (check-specification-class 'frame-manager 'standard-object)
    ; TODO(cgay): https://github.com/dylan-lang/opendylan/issues/1295
    ;open abstract instantiable class <medium> (<object>);
    (test-<medium>)
    (test-<pointer>)
    (test-<port>)
    (test-<sheet>)
    (test-<undefined-text-style-mapping>)

    (duim-events-specification-suite)))


;/ Layouts

(defun duim-layouts-specification-suite ()
  (check-specification-class 'layout 'abstract-sheet)
  (check-specification-class 'leaf-pane 'sheet)
  (check-specification-class 'basic-composite-pane 'sheet)
  (check-specification-class 'single-child-composite-pane 'basic-composite-pane)
  (check-specification-class 'multiple-child-composite-pane 'basic-composite-pane)
  (let ((filler (check-specification-instance 'null-pane 'leaf-pane (make-instance 'null-pane))))
    (check-equal "null pane preferred size" (multiple-value-list (compose-space filler)) '(1 1)))
  (dolist (class '(drawing-pane simple-pane top-level-sheet))
    (check-specification-instance class 'sheet (make-instance class)))
  (dolist (class '(column-layout fixed-layout pinboard-layout row-layout stack-layout table-layout))
    (check-specification-instance class 'layout (make-instance class)))
  (check-specification-instance 'grid-layout 'table-layout
                                (make-instance 'grid-layout :cell-space-requirement
                                               (make-instance 'space-requirement :width 100 :height 100))))


;/ Graphics

(defun duim-graphics-specification-suite ()
  (let ((medium (make-medium (find-test-port) (make-instance 'simple-pane))))
    (unwind-protect
         (let ((pixmap (check-specification-instance 'pixmap 'image (make-pixmap medium 12 9))))
           (unwind-protect
                (check-equal "Pixmap dimensions" (list (image-width pixmap) (image-height pixmap)) '(12 9))
             (destroy-pixmap pixmap)))
      (destroy-medium medium))))

(defun duim-gadgets-specification-suite ()
  (loop for (class superclass)
          in '((gadget sheet) (action-gadget gadget) (collection-gadget value-gadget)
               (text-gadget value-gadget) (value-gadget gadget) (value-range-gadget value-gadget)
               (label gadget) (password-field text-field) (slider value-range-gadget)
               (text-field text-gadget) (button-box collection-gadget) (button value-gadget)
               (check-box button-box) (check-button button) (check-menu-button menu-button)
               (check-menu-box menu-box) (list-box collection-gadget) (menu-bar gadget)
               (menu-button button) (menu-box collection-gadget) (menu gadget)
               (option-box collection-gadget) (combo-box text-field) (push-box button-box)
               (push-button button) (push-menu-button menu-button) (push-menu-box menu-box)
               (radio-box button-box) (radio-button button) (radio-menu-button menu-button)
               (radio-menu-box menu-box) (spin-box collection-gadget) (status-bar value-gadget)
               (tool-bar gadget) (scroll-bar value-range-gadget) (scroller gadget)
               (viewport layout-pane) (border sheet) (group-box border) (separator gadget)
               (spacing border) (tab-control value-gadget) (tab-control-page sheet)
               (list-control collection-gadget) (tree-control collection-gadget)
               (table-control collection-gadget) (progress-bar value-range-gadget))
        do (check-specification-class class superclass)))

(defun duim-frames-specification-suite ()
  (let ((*dummy-frame* (make-instance 'simple-frame)))
    (loop for (class superclass)
            in '((frame-created-event frame-event) (frame-destroyed-event frame-event)
                 (frame-exit-event frame-event) (frame-exited-event frame-event)
                 (frame-mapped-event frame-event) (frame-unmapped-event frame-event)
                 (application-exited-event frame-exited-event))
          for event = (check-specification-instance class superclass (make-test-instance class))
          do (check-true class (eq (event-frame event) *dummy-frame*))))
  (loop for (class superclass)
          in '((simple-frame frame) (dialog-frame simple-frame) (property-frame dialog-frame)
               (property-page page) (wizard-frame dialog-frame) (wizard-page page)
               (command standard-object) (command-decorator command) (command-table standard-object))
        do (check-specification-class class superclass))
  (check-specification-instance 'command-table 'standard-object (make-test-instance 'command-table)))

;/ Extended Geometry

;---*** This should be in a separate test suite
(defun duim-extended-geometry-specification-suite ()
  (check-geometry-instance 'ellipse 'area)
  (check-geometry-instance 'elliptical-arc 'path)
  (check-geometry-instance 'line 'path)
  (check-geometry-instance 'polygon 'area)
  (check-geometry-instance 'polyline 'path)
  (check-geometry-instance 'rectangle 'area))


(defun run-specification-tests ()
  (duim-geometry-specification-suite)
  (duim-dcs-specification-suite)
  (duim-sheets-specification-suite)
  (duim-graphics-specification-suite)
  (duim-layouts-specification-suite)
  (duim-gadgets-specification-suite)
  (duim-frames-specification-suite)
  (duim-extended-geometry-specification-suite)
  t)
