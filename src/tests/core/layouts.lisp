;;; Module:       duim-test-suite
;;; Synopsis:     DUIM test suite
;;; Author:       Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.reference-tests)

(export 'run-layout-tests)

;/ Layout classes tests

;; Test-port metrics: a fixed button and a list box with elastic axes.
(defclass test-push-button-pane (push-button) ())

(defclass test-list-box (leaf-pane) ())

(defmethod do-compose-space ((pane test-list-box) &key width height)
  (cluim::make-space-requirement :width (or width 30)
                          :height (or height 50)
                          :min-width 30 :min-height 50
                          :max-width +fill+ :max-height +fill+))

(defmethod do-compose-space ((pane test-push-button-pane) &key width height)
  (declare (ignore width height))
  (cluim::make-space-requirement :width 40 :height 15))

(defun gadget-class-name (class)
  (string-downcase (symbol-name class)))

(defun make-test-pane (class &rest args &key x y &allow-other-keys)
  (remf args :x)
  (remf args :y)
  (let ((pane (apply #'make-instance class args)))
    (when (or x y)
      (multiple-value-call #'allocate-space pane (or x 0) (or y 0) (compose-space pane)))
    pane))

(defmethod make-test-instance ((class (eql 'layout-pane)))
  (make-test-pane class))

(defmethod make-test-instance ((class (eql 'grid-layout)))
  (let ((cell-space-requirement (cluim::make-space-requirement :width 100 :height 100)))
    (make-test-pane class :cell-space-requirement cell-space-requirement)))

(defun test-<layout> ()
  ;---*** Fill this in...
  (check-true "layout is a sheet" (typep (make-test-pane 'layout-pane) 'sheet)))

(defun test-<basic-composite-pane> ()
  ;---*** Fill this in...
  (check-true "basic-composite-pane is a sheet" (typep (make-test-pane 'basic-composite-pane) 'sheet)))

(defun test-<drawing-pane> ()
  ;---*** Fill this in...
  (check-true "drawing-pane is a sheet" (typep (make-test-pane 'drawing-pane) 'sheet)))

(defun test-<leaf-pane> ()
  ;---*** Fill this in...
  (check-true "leaf-pane is a sheet" (typep (make-test-pane 'leaf-pane) 'sheet)))

(defun test-<multiple-child-composite-pane> ()
  ;---*** Fill this in...
  (check-true "multiple-child-composite-pane is a sheet" (typep (make-test-pane 'multiple-child-composite-pane) 'sheet)))

(defun test-<null-pane> ()
  ;---*** Fill this in...
  (let ((pane (make-test-pane 'null-pane)))
    (check-true "null-pane is a sheet" (typep pane 'sheet))
    (check-equal "null-pane default requirement"
                 (multiple-value-list (space-requirement-components pane (pane-space-requirement pane)))
                 '(1 0 1 1 0 1)))
  (let ((pane (make-test-pane 'null-pane :width 12 :min-height 2 :max-height 5)))
    (check-equal "null-pane combines partial overrides with defaults"
                 (multiple-value-list (space-requirement-components pane (pane-space-requirement pane)))
                 '(12 0 12 2 2 5))
    (reset-space-requirement pane)
    (check-equal "null-pane retains minimum-height override after a reset"
                 (multiple-value-list (compose-space pane)) '(1 2))))

(defun test-label-space-requirement ()
  (let* ((pane (make-test-pane 'leaf-pane :port (find-test-port)))
         (requirement (make-space-requirement :label "abc")))
    (check-equal "label requirement uses text width and font height"
                 (multiple-value-list (space-requirement-components pane requirement))
                 '(26 26 26 16 16 16))))

(defun test-<simple-pane> ()
  ;---*** Fill this in...
  (check-true "simple-pane is a sheet" (typep (make-test-pane 'simple-pane) 'sheet)))

(defun test-<single-child-composite-pane> ()
  ;---*** Fill this in...
  (check-true "single-child-composite-pane is a sheet" (typep (make-test-pane 'single-child-composite-pane) 'sheet)))

(defun test-<top-level-sheet> ()
  ;---*** Fill this in...
  (check-true "top-level-sheet is a sheet" (typep (make-test-pane 'top-level-sheet) 'sheet)))



;/ layout tests

; some default values

(defparameter *layout-default-width* 200)
(defparameter *layout-default-height* 300)
(defparameter *child-explicit-width* 200)
(defparameter *child-explicit-height* 300)


;/ expected-width and expected-height

; I've made these methods horribly complicated so that each test can
; pick and choose as to the simplest place to redefine. It works as
; follows:
;
; 1. expected-named-size
; This takes the name of the size it is looking for. Redefining on this
; method means you can implement a single method that will do everything.
; 2. expected-named-width/expected-named-height
; This one can also be subclasses, in this case if all of the width
; cases can be handled in one go, for example.
; 3. expected-<xxx>-width/expected-<xxx>-height
; These methods allow redefinition of the methods that produce each
; individual result

(defgeneric expected-default-size
    (name &key width height &allow-other-keys))

(defgeneric expected-named-size
    (pane name &key width height &allow-other-keys))
(defgeneric expected-named-width
    (pane name &key width height &allow-other-keys))
(defgeneric expected-named-height
    (pane name &key width height &allow-other-keys))
(defgeneric expected-width
    (pane &key &allow-other-keys))
(defgeneric expected-min-width
    (pane &key &allow-other-keys))
(defgeneric expected-max-width
    (pane &key &allow-other-keys))
(defgeneric expected-height
    (pane &key &allow-other-keys))
(defgeneric expected-min-height
    (pane &key &allow-other-keys))
(defgeneric expected-max-height
    (pane &key &allow-other-keys))



(defmethod expected-default-size
    ((name symbol) &key width height &allow-other-keys)
  (ecase name
    (:width (or width 100))
    (:min-width 0)
    (:max-width +fill+)
    (:height (or height 100))
    (:min-height 0)
    (:max-height +fill+)))

(defmethod expected-size-function
    ((name symbol))
  (ecase name
    (:width #'expected-width)
    (:min-width #'expected-min-width)
    (:max-width #'expected-max-width)
    (:height #'expected-height)
    (:min-height #'expected-min-height)
    (:max-height #'expected-max-height)))

(defmethod expected-named-size
    (pane name &key width height &allow-other-keys)
  (let ((space (if (or width height)
                   (do-compose-space pane :width width :height height)
                   (cluim::pane-space-requirement pane))))
    (funcall (ecase name
               (:width #'space-requirement-width)
               (:min-width #'space-requirement-min-width)
               (:max-width #'space-requirement-max-width)
               (:height #'space-requirement-height)
               (:min-height #'space-requirement-min-height)
               (:max-height #'space-requirement-max-height))
             pane space)))

(defmethod expected-width-given-default
    (pane &rest args &key width &allow-other-keys)
  (apply #'expected-constrained-width pane width args)
  #|---*** code was this... is it still correct?
  max(apply(expected-min-width, pane, args),
      min(width, apply(expected-max-width, pane, args)))
  |#
)

(defmethod expected-height-given-default
    (pane &rest args &key height &allow-other-keys)
  (apply #'expected-constrained-height pane height args)
  #|---*** code was this... is it still correct?
  max(apply(expected-min-height, pane, args),
      min(height, apply(expected-max-height, pane, args)))
  |#
)

(defmethod expected-named-width
    (pane name &rest args &key &allow-other-keys)
  (apply #'expected-named-size pane name args))

(defmethod expected-named-height
    (pane name &rest args &key &allow-other-keys)
  (apply #'expected-named-size pane name args))

(defmethod expected-width
    (pane &rest args &key width &allow-other-keys)
  (declare (ignore width))
  (apply #'expected-named-width pane :width args))

(defmethod expected-height
    (pane &rest args &key height &allow-other-keys)
  (declare (ignore height))
  (apply #'expected-named-height pane :height args))

(defmethod expected-min-width
    (pane &rest args &key &allow-other-keys)
  (apply #'expected-named-width pane :min-width args))

(defmethod expected-min-height
    (pane &rest args &key &allow-other-keys)
  (apply #'expected-named-height pane :min-height args))

(defmethod expected-max-width
    (pane &rest args &key &allow-other-keys)
  (apply #'expected-named-width pane :max-width args))

(defmethod expected-max-height
    (pane &rest args &key &allow-other-keys)
  (apply #'expected-named-height pane :max-height args))

(defmethod expected-fixed-width?
    (pane &rest args &key &allow-other-keys)
  (equal (apply #'expected-width pane args) (apply #'expected-max-width pane args)))

(defmethod expected-fixed-height?
    (pane &rest args &key &allow-other-keys)
  (equal (apply #'expected-height pane args) (apply #'expected-max-height pane args)))

(defmethod expected-constrained-width
    (pane (width integer) &rest args &key &allow-other-keys)
  (min (max width (apply #'expected-min-width pane args))
      (apply #'expected-max-width pane args)))

(defmethod expected-constrained-height
    (pane (height integer) &rest args &key &allow-other-keys)
  (min (max height (apply #'expected-min-height pane args))
      (apply #'expected-max-height pane args)))

(defmethod normalize-max-size
    ((size integer))
  (min size +fill+))


;/ check-layout-pane-layout

(defmethod check-default-pane-size
    (pane name &rest args &key &allow-other-keys)
  (invalidate-space-requirements pane)
  (multiple-value-bind (width min-width max-width height min-height max-height)
      (space-requirement-components pane (cluim::pane-space-requirement pane))
    (check-equal (concatenate 'string name " compose-space")
                 (multiple-value-list (compose-space pane)) (list width height))
    (check-true (concatenate 'string name " min-width <= default width")
                (<= min-width width))
    (check-true (concatenate 'string name " default width <= max-width")
                (<= width max-width))
    (check-true (concatenate 'string name " min-height <= default height")
                (<= min-height height))
    (check-true (concatenate 'string name " default height <= max-height")
                (<= height max-height))
    (check-equal (concatenate 'string name " default width")
                width
                (apply #'expected-width pane args))
    (check-equal (concatenate 'string name " default height")
                height
                (apply #'expected-height pane args))
    (check-equal (concatenate 'string name " default min-width")
                min-width
                (apply #'expected-min-width pane args))
    (check-equal (concatenate 'string name " default min-height")
                min-height
                (apply #'expected-min-height pane args))
    (check-equal (concatenate 'string name " default max-width")
                (normalize-max-size max-width)
                (normalize-max-size (apply #'expected-max-width pane args)))
    (check-equal (concatenate 'string name " default max-height")
                (normalize-max-size max-height)
                (normalize-max-size (apply #'expected-max-height pane args)))))

(defmethod check-pane-size
    (pane name
     &rest args
     &key ((:width user-width)) ((:height user-height)) &allow-other-keys)
  (invalidate-space-requirements pane)
  (multiple-value-bind (width min-width max-width height min-height max-height)
      (space-requirement-components
       pane (do-compose-space pane :width user-width :height user-height))
    (check-true (concatenate 'string name " min-width <= width")
                (<= min-width width))
    (check-true (concatenate 'string name " width <= max-width")
                (<= width max-width))
    (check-equal (concatenate 'string name " accepts explicit width")
                width
                (max min-width (min user-width max-width)))
    (check-true (concatenate 'string name " min-height <= height")
                (<= min-height height))
    (check-true (concatenate 'string name " height <= max-height")
                (<= height max-height))
    (check-equal (concatenate 'string name " accepts explicit height")
                height
                (max min-height (min user-height max-height)))
    (check-equal (concatenate 'string name " requested width")
                width
                (apply #'expected-width pane args))
    (check-equal (concatenate 'string name " requested height")
                height
                (apply #'expected-height pane args))
    (check-equal (concatenate 'string name " requested min-width")
                min-width
                (apply #'expected-min-width pane args))
    (check-equal (concatenate 'string name " requested min-height")
                min-height
                (apply #'expected-min-height pane args))
    (check-equal (concatenate 'string name " requested max-width")
                (normalize-max-size max-width)
                (normalize-max-size (apply #'expected-max-width pane args)))
    (check-equal (concatenate 'string name " requested max-height")
                (normalize-max-size max-height)
                (normalize-max-size (apply #'expected-max-height pane args)))))

(defgeneric expected-space-allocation
    (pane &key &allow-other-keys))

(defmethod sheet-position-in-parent ((sheet sheet))
  (sheet-position sheet))

(defmethod enforce-fully-within-parent? ((sheet sheet))
  t)

(defmethod check-child-allocations (layout name &rest args)
  (let ((child-allocations (apply #'expected-space-allocation layout args)))
    (multiple-value-bind (layout-width layout-height) (box-size (sheet-region layout))
      (check-equal (concatenate 'string name " child count")
                   (length (sheet-children layout)) (length child-allocations))
      (loop for child in (sheet-children layout)
            for allocation across child-allocations
            for count from 1 do
        (multiple-value-bind (x y) (sheet-position-in-parent child)
          (multiple-value-bind (width height) (box-size (sheet-region child))
            (let ((child-name (format nil "~A child ~D" name count)))
              (when (enforce-fully-within-parent? layout)
                (check-true (concatenate 'string child-name " fully within parent")
                            (and (>= x 0) (>= y 0)
                                 (<= (+ x width) layout-width)
                                 (<= (+ y height) layout-height))))
              (check-equal (concatenate 'string child-name " x") x (aref allocation 0))
              (check-equal (concatenate 'string child-name " y") y (aref allocation 1))
              (check-equal (concatenate 'string child-name " width") width (aref allocation 2))
              (check-equal (concatenate 'string child-name " height") height (aref allocation 3))
              (check-true (concatenate 'string child-name " width >= min-width")
                          (>= width (expected-min-width child)))
              (check-true (concatenate 'string child-name " width <= max-width")
                          (<= width (expected-max-width child)))
              (check-true (concatenate 'string child-name " height >= min-height")
                          (>= height (expected-min-height child)))
              (check-true (concatenate 'string child-name " height <= max-height")
                          (<= height (expected-max-height child))))))))))

(defmethod check-space-allocation
    (pane name &rest args
     &key (width *layout-default-width*) (height *layout-default-height*)
     &allow-other-keys)
  (let ((children (sheet-children pane)))
    (check-true (concatenate 'string name " children's positions = (0,0)")
                (every (lambda (child)
                         (multiple-value-bind (x y) (box-position (sheet-region child))
                           (and (zerop x) (zerop y))))
                       children)))
  (apply #'check-child-allocations pane name :width width :height height args))

(defmethod expected-constrained-size
    (sheet (width integer) (height integer) &rest args &key &allow-other-keys)
  (values (apply #'expected-constrained-width sheet width args)
          (apply #'expected-constrained-height sheet height args)))

(defmethod check-layout-pane-layout
    (pane name &rest args
     &key (x 0) (y 0) width height (allocate-space? t) &allow-other-keys)
  (multiple-value-bind (w h)
      (apply #'expected-constrained-size pane
             (or width *layout-default-width*) (or height *layout-default-height*) args)
    (apply #'check-default-pane-size pane name :width nil :height nil args)
    (apply #'check-pane-size pane name :width w :height h args)
    (when allocate-space?
      (allocate-space pane x y w h)
      (multiple-value-bind (new-width new-height) (box-size pane)
        (check-equal (concatenate 'string name " width") new-width w)
        (check-equal (concatenate 'string name " height") new-height h)))
    (apply #'check-space-allocation pane name :width w :height h args)))


;/ wrapping-layout-pane tests

(defmethod expected-named-size
    ((pane cluim::wrapping-layout-mixin) name &rest args &key &allow-other-keys)
  (let ((child (sheet-child pane)))
    (if child
        (apply (expected-size-function name) child args)
        (apply #'expected-default-size name args))))

(defmethod expected-space-allocation
    ((pane cluim::wrapping-layout-mixin) &key width height &allow-other-keys)
  (let ((child (sheet-child pane)))
    (if child
        (multiple-value-bind (w h) (compose-space child)
          (vector (vector 0 0 (or width w) (or height h))))
        #())))


;/ top-level-sheet tests
(defmethod test-top-level-sheet-layout (name child &rest args)
  (let ((t-l-s (make-test-pane 'top-level-sheet :child child)))
    (apply #'check-layout-pane-layout t-l-s
           (concatenate 'string name " " (gadget-class-name 'top-level-sheet))
           args)))

(defun top-level-sheet-layouts-test ()
  (test-top-level-sheet-layout "empty" nil)
  (test-top-level-sheet-layout "fixed" (make-test-pane 'test-push-button-pane))
  (test-top-level-sheet-layout "non-fixed" (make-test-pane 'test-list-box)))


;/ Fixed layout tests

(defmethod test-fixed-layout (name (children sequence) &rest args)
  (let ((fixed-layout (make-test-pane 'fixed-layout :children children))
        (name (concatenate 'string name " " (gadget-class-name 'fixed-layout))))
    (apply #'check-layout-pane-layout fixed-layout name args)))

; A fixed's children don't have to be within the parent
(defmethod enforce-fully-within-parent? ((layout fixed-layout))
  nil)

(defmethod expected-space-allocation ((pane fixed-layout) &key &allow-other-keys)
  (map 'vector (lambda (child)
                 (multiple-value-bind (x y) (sheet-position-in-parent child)
                   (vector x y (expected-width child) (expected-height child))))
       (sheet-children pane)))

(defun test-<fixed-layout> ()
  (test-fixed-layout "empty" (list))
  (test-fixed-layout "one child"
                    (vector (make-test-pane 'test-list-box
                                          :x 100 :y 200
                                          :width 200 :height 300)))
  (test-fixed-layout "two children"
                    (vector (make-test-pane 'test-list-box
                                          :x 100 :y 200
                                          :width 200 :height 300)
                           (make-test-pane 'test-list-box
                                          :x 200 :y 300
                                          :width 400 :height 500)))
  (test-layout-child-resizing 'fixed-layout)
  (test-multiple-child-layout-manipulation 'fixed-layout))



;/ Pinboard layout tests

(defmethod test-pinboard-layout (name (children sequence) &rest args)
  (let ((pinboard-layout (make-test-pane 'pinboard-layout :children children))
        (name (concatenate 'string name " " (gadget-class-name 'pinboard-layout))))
    (apply #'check-layout-pane-layout pinboard-layout name args)))

; A pinboard's children don't have to be within the parent
(defmethod enforce-fully-within-parent? ((layout pinboard-layout))
  nil)

(defmethod expected-space-allocation ((pane pinboard-layout) &key &allow-other-keys)
  (map 'vector (lambda (child)
                 (multiple-value-bind (x y) (sheet-position-in-parent child)
                   (vector x y (expected-width child) (expected-height child))))
       (sheet-children pane)))

(defun test-<pinboard-layout> ()
  (test-pinboard-layout "empty" (list))
  (test-pinboard-layout "one child"
                       (vector (make-test-pane 'test-list-box
                                             :x 100 :y 200
                                             :width 200 :height 300)))
  (test-pinboard-layout "two children"
                       (vector (make-test-pane 'test-list-box
                                             :x 100 :y 200
                                             :width 200 :height 300)
                              (make-test-pane 'test-list-box
                                             :x 200 :y 300
                                             :width 400 :height 500)))
  (test-layout-child-resizing 'pinboard-layout)
  (test-multiple-child-layout-manipulation 'pinboard-layout))


;/ Stack layout tests

(defmethod test-stack-layout (name (children sequence) &rest args)
  (let ((stack-layout (make-test-pane 'stack-layout :children children))
        (name (concatenate 'string name " " (gadget-class-name 'stack-layout))))
    (apply #'check-layout-pane-layout stack-layout name args)))

(defmethod expected-named-size
    ((pane stack-layout) name &rest args &key width height &allow-other-keys)
  (let ((size-function (expected-size-function name))
        (size 0))
    (cond ((null (sheet-children pane)) (apply #'expected-default-size name args))
          ((and width (eq name :width)) (apply #'expected-width-given-default pane args))
          ((and height (eq name :height)) (apply #'expected-height-given-default pane args))
          (t
           (dolist (child (sheet-children pane))
             (setf size (max size (funcall size-function child))))
           (+ size (* (cluim::layout-border pane) 2))))))

(defmethod expected-space-allocation
    ((pane stack-layout) &key width height &allow-other-keys)
  (let* ((children (sheet-children pane))
         (border (cluim::layout-border pane))
         (border*2 (* border 2))
         (available-width (and width (- width border*2)))
         (available-height (and height (- height border*2))))
    (map 'vector (lambda (child)
                   (vector border border
                           (expected-width child :width available-width)
                           (expected-height child :height available-height)))
         children)))

(defun test-<stack-layout> ()
  ;; Upstream :expected-to-fail-reason "https://github.com/dylan-lang/opendylan/issues/1295"
  (test-stack-layout "empty" (list))
  (test-stack-layout "one child"
                    (vector (make-test-pane 'test-list-box
                                          :x 100 :y 200
                                          :width 200 :height 300)))
  (test-stack-layout "two children"
                    (vector (make-test-pane 'test-list-box
                                          :x 100 :y 200
                                          :width 200 :height 300)
                           (make-test-pane 'test-list-box
                                          :x 200 :y 300
                                          :width 400 :height 500)))
  (test-layout-child-resizing 'stack-layout)
  (test-multiple-child-layout-manipulation 'stack-layout))


;/ Table layout tests

; we make this subclass so that we don't lose the contents field
(defclass test-table-layout-pane (table-layout)
  ((contents :initform #() :initarg :contents :reader contents)))

(defmethod test-class-for-make-pane ((class (eql 'table-layout)))
  (values 'test-table-layout-pane nil))

(defmethod table-number-of-rows ((table test-table-layout-pane))
  (length (contents table)))

(defmethod table-number-of-columns ((table test-table-layout-pane))
  (let ((contents (contents table)))
    (if (zerop (length contents)) 0 (length (aref contents 0)))))

(defmethod expected-width ((table test-table-layout-pane) &rest args &key width &allow-other-keys)
  (if width (apply #'expected-width-given-default table args) (call-next-method)))

(defmethod expected-height ((table test-table-layout-pane) &rest args &key height &allow-other-keys)
  (if height (apply #'expected-height-given-default table args) (call-next-method)))

(defmethod expected-named-width
    ((table test-table-layout-pane) name &rest args &key (x-spacing 0) &allow-other-keys)
  (let ((no-of-columns (table-number-of-columns table)))
    (if (plusp no-of-columns)
        (+ (loop for index below no-of-columns
                 sum (expected-column-named-width table name index))
           (* x-spacing (1- no-of-columns)))
        (apply #'expected-default-size name args))))

(defmethod expected-named-height
    ((table test-table-layout-pane) name &rest args &key (y-spacing 0) &allow-other-keys)
  (let ((no-of-rows (table-number-of-rows table)))
    (if (plusp no-of-rows)
        (+ (loop for index below no-of-rows
                 sum (expected-row-named-height table name index))
           (* y-spacing (1- no-of-rows)))
        (apply #'expected-default-size name args))))

;; The upstream column bound was reversed, and the row tested width.
;; Missing cells impose no constraints on their track.
(defmethod expected-fixed-column? ((table test-table-layout-pane) column-index)
  (every (lambda (row)
           (let ((child (and (< column-index (length row)) (aref row column-index))))
             (or (not child) (expected-fixed-width? child))))
         (contents table)))

(defmethod expected-fixed-row? ((table test-table-layout-pane) row-index)
  (every (lambda (child) (or (not child) (expected-fixed-height? child)))
         (aref (contents table) row-index)))

(defmethod expected-column-named-width ((table test-table-layout-pane) name column-index)
  (let ((size-function (expected-size-function name))
        (width 0))
    (loop for row across (contents table) do
      (when (< column-index (length row))
        (let ((child (aref row column-index)))
          (when child
            (setf width (max width (funcall size-function child)))))))
    width))

(defmethod expected-row-named-height ((table test-table-layout-pane) name row-index)
  (let ((size-function (expected-size-function name))
        (height 0))
    (loop for child across (aref (contents table) row-index) do
      (when child
        (setf height (max height (funcall size-function child)))))
    height))

(defmethod layout-nth-ratio ((n integer) ratios)
  (or (and (< n (length ratios)) (elt ratios n)) 1))

(defun expected-constrained-sizes (items desired-size size-function min-function max-function ratios)
  (declare (ignore size-function))
  (let* ((items (coerce items 'vector))
         (count (length items))
         (sizes (make-array count :initial-element 0))
         (desired-ratios (make-array count :initial-element 1))
         (sized (make-array count :initial-element nil))
         (ratio-denominator 0)
         (size-left desired-size))
    (dotimes (index count)
      (let ((ratio (layout-nth-ratio index ratios)))
        (setf (aref desired-ratios index) ratio)
        (incf ratio-denominator ratio)))
    (loop
      (let ((constrained-size 0) (constraining-mins nil) (constraining-maxs nil))
        (dotimes (index count)
          (unless (aref sized index)
            (let* ((item (aref items index))
                   (ratio (aref desired-ratios index))
                   (desired (if (zerop ratio-denominator) 0
                                (truncate (* size-left ratio) ratio-denominator)))
                   (minimum (funcall min-function item))
                   (maximum (funcall max-function item)))
              (cond ((< desired minimum) (push index constraining-mins))
                    ((> desired maximum) (push index constraining-maxs)))
              (setf (aref sizes index) (max minimum (min maximum desired)))
              (incf constrained-size (aref sizes index)))))
        (let ((limits (cond ((< constrained-size size-left) constraining-maxs)
                            ((> constrained-size size-left) constraining-mins))))
          (unless limits (return sizes))
          (dolist (index limits)
            (decf ratio-denominator (aref desired-ratios index))
            (decf size-left (aref sizes index))
            (setf (aref sized index) t)))))))

(defmethod layout-fixed-size
    ((box layout-pane) (no-of-items integer) size-function fixed-size?-function)
  (loop for count below no-of-items
        when (funcall fixed-size?-function count) sum (funcall size-function count)))

(defmethod layout-ratio-unit
    ((box layout-pane) (no-of-items integer) (total-size integer)
     size-function fixed-size?-function ratios)
  (let ((fixed-size (layout-fixed-size box no-of-items size-function fixed-size?-function))
        (denominator 0))
    (loop for count below no-of-items do
      (unless (funcall fixed-size?-function count)
        (incf denominator (layout-nth-ratio count ratios))))
    ;; As in compose-space-for-items, truncate after weighting each item.
    (if (plusp denominator) (/ (- total-size fixed-size) denominator) 0)))

(defun expected-alignment (alignment index spare)
  (ecase (if (symbolp alignment) alignment (elt alignment index))
    ((:left :top) 0)
    ((:right :bottom) spare)
    ((:centre :center) (floor spare 2))))

(defmethod expected-space-allocation
    ((table test-table-layout-pane)
     &key width height (x-spacing 0) (y-spacing 0) x-ratios y-ratios
          (x-alignment :left) (y-alignment :top) &allow-other-keys)
  (let* ((allocation (make-array 0 :adjustable t :fill-pointer 0))
         (contents (contents table))
         (total-x-spacing (* x-spacing (1- (table-number-of-columns table))))
         (total-y-spacing (* y-spacing (1- (table-number-of-rows table))))
         (column-widths
           (expected-constrained-sizes
            (loop for index below (table-number-of-columns table) collect index)
            (- width total-x-spacing)
            (lambda (index) (expected-column-named-width table :width index))
            (lambda (index) (expected-column-named-width table :min-width index))
            (lambda (index) (expected-column-named-width table :max-width index))
            x-ratios))
         (row-heights
           (expected-constrained-sizes
            (loop for index below (table-number-of-rows table) collect index)
            (- height total-y-spacing)
            (lambda (index) (expected-row-named-height table :height index))
            (lambda (index) (expected-row-named-height table :min-height index))
            (lambda (index) (expected-row-named-height table :max-height index))
            y-ratios))
         (y 0))
    (loop for row across contents for row-index from 0 do
      (let ((x 0)
            (row-height (aref row-heights row-index)))
        (loop for child across row for column-index from 0 do
          (let ((column-width (aref column-widths column-index)))
            (when child
              (let* ((width (expected-constrained-width child column-width))
                     (height (expected-constrained-height child row-height))
                     (x-adjust (expected-alignment x-alignment column-index (- column-width width)))
                     (y-adjust (expected-alignment y-alignment row-index (- row-height height))))
                (vector-push-extend (vector (+ x x-adjust) (+ y y-adjust) width height) allocation)))
            (incf x (+ column-width x-spacing))))
        (incf y (+ row-height y-spacing))))
    allocation))

(defmethod make-table-layout-pane
    ((children sequence) (no-of-columns integer) &rest args &key &allow-other-keys)
  (let* ((no-of-children (length children))
         (no-of-rows (ceiling no-of-children no-of-columns))
         (contents (make-array no-of-rows)))
    (loop for i below no-of-rows do
      (let* ((start (* i no-of-columns))
             (end-index (min (+ start no-of-columns) no-of-children)))
        (setf (aref contents i) (subseq children start end-index))))
    (apply #'make-test-pane (test-class-for-make-pane 'table-layout) :contents contents args)))

(defmethod make-default-table-layout-pane
    (&rest args &key (gadget-class 'test-push-button-pane)
                     (x-spacing 0) (y-spacing 0) &allow-other-keys)
  (remf args :gadget-class)
  (apply #'make-table-layout-pane
         (vector (make-test-pane gadget-class)
                 (make-test-pane gadget-class)
                 (make-test-pane gadget-class)
                 (make-test-pane gadget-class)
                 (make-test-pane gadget-class))
         2 :x-spacing x-spacing :y-spacing y-spacing args))

(defmethod test-default-table-layout-pane-layout
    (gadget-class (name string) &rest args &key &allow-other-keys)
  (let ((gadget-name (gadget-class-name 'table-layout))
        (table (apply #'make-default-table-layout-pane :gadget-class gadget-class args)))
    (apply #'check-layout-pane-layout table (concatenate 'string name " " gadget-name) args)))

(defmethod test-table-layout-pane-layout
    ((children sequence) name &rest args &key &allow-other-keys)
  (let ((gadget-name (gadget-class-name 'table-layout))
        (table (apply #'make-table-layout-pane children 2 args)))
    (apply #'check-layout-pane-layout table (concatenate 'string name " " gadget-name) args)))

(defmethod test-mixed-table-layout-pane-layout (name &rest args &key &allow-other-keys)
  (let ((children (vector (make-test-pane 'test-push-button-pane)
                          (make-test-pane 'test-list-box)
                          (make-test-pane 'test-list-box)
                          (make-test-pane 'test-push-button-pane)
                          (make-test-pane 'test-list-box)
                          (make-test-pane 'test-push-button-pane))))
    (apply #'test-table-layout-pane-layout children name args)))

(defun test-<table-layout> ()
  (let ((x-spacing 10)
        (y-spacing 20))
    (test-table-layout-pane-layout (list) "empty")
    (test-default-table-layout-pane-layout
      'test-push-button-pane "fixed"
       :x-spacing x-spacing :y-spacing y-spacing)

    (test-default-table-layout-pane-layout
      'test-list-box "non-fixed"
       :x-spacing x-spacing :y-spacing y-spacing)

    (test-default-table-layout-pane-layout
      'test-list-box "specified ratios"
       :x-spacing x-spacing :y-spacing y-spacing
       :x-ratios (list 1 2) :y-ratios (list 1 3))

    (test-mixed-table-layout-pane-layout
      "fixed and non-fixed"
       :x-spacing x-spacing :y-spacing y-spacing)

    (loop for alignment across #(:left :center :right #(:right :left)) do
      (test-mixed-table-layout-pane-layout
        (format nil "x ~A aligned" alignment)
         :x-alignment alignment))

    (loop for alignment across #(:top :center :bottom #(:bottom :top :bottom)) do
      (test-mixed-table-layout-pane-layout
        (format nil "y ~A aligned" alignment)
         :y-alignment alignment))

    (let ((children (vector (make-default-table-layout-pane)
                            (make-test-pane 'test-list-box)
                            (make-test-pane 'test-list-box)
                            (make-default-table-layout-pane)
                            (make-test-pane 'test-list-box)
                            (make-default-table-layout-pane))))
      (test-table-layout-pane-layout
        children "non-fixed recursive"
         :x-spacing x-spacing :y-spacing y-spacing))

    (test-table-layout-pane-layout
      (vector nil nil nil) "only gaps"
       :x-spacing x-spacing :y-spacing y-spacing)

    (let ((children (vector nil
                            (make-test-pane 'test-push-button-pane)
                            (make-test-pane 'test-push-button-pane)
                            nil)))
      (test-table-layout-pane-layout
        children "fixed with gaps"
         :x-spacing x-spacing :y-spacing y-spacing))

    (let ((children (vector nil
                            (make-test-pane 'test-list-box)
                            (make-test-pane 'test-list-box)
                            nil)))
      (test-table-layout-pane-layout
        children "non-fixed with gaps"
         :x-spacing x-spacing :y-spacing y-spacing))
    (test-layout-child-resizing 'table-layout :rows 1)
    (test-multiple-child-layout-manipulation 'table-layout :columns 2)))


;/ Grid layout tests

; we make this subclass so that we don't lose the contents field
(defclass test-grid-layout-pane (grid-layout test-table-layout-pane) ())

(defmethod test-class-for-make-pane ((class (eql 'grid-layout)))
  (values 'test-grid-layout-pane nil))

(defun test-<grid-layout> ()
  (let ((x-spacing 10)
        (y-spacing 20)
        (space-req (cluim::make-space-requirement :width 100 :height 100)))

#|---*** This needs to make a <grid-layout> somehow!
  test-table-layout-pane-layout(#(), "empty");
  test-default-table-layout-pane-layout
    (<test-push-button-pane>, "fixed",
     cell-space-requirement: space-req,
     x-spacing: x-spacing, y-spacing: y-spacing);

  test-default-table-layout-pane-layout
    (<test-list-box>, "non-fixed",
     cell-space-requirement: space-req,
     x-spacing: x-spacing, y-spacing: y-spacing);

  test-default-table-layout-pane-layout
    (<test-list-box>, "specified ratios",
     cell-space-requirement: space-req,
     x-spacing: x-spacing, y-spacing: y-spacing,
     x-ratios: #(1, 2), y-ratios: #(1, 3));

  test-mixed-table-layout-pane-layout
    ("fixed and non-fixed",
     cell-space-requirement: space-req,
     x-spacing: x-spacing, y-spacing: y-spacing);

  for (alignment in #(#"left", #"center", #"right", #(#"right", #"left")))
    test-mixed-table-layout-pane-layout
      (format-to-string("x %s aligned", alignment),
       cell-space-requirement: space-req,
       x-alignment: alignment);
  end;

  for (alignment in #(#"top", #"center", #"bottom", #(#"bottom", #"top", #"bottom")))
    test-mixed-table-layout-pane-layout
      (format-to-string("y %s aligned", alignment),
       cell-space-requirement: space-req,
       y-alignment: alignment);
  end;

  let children
    = vector(make-default-table-layout-pane(),
             make-test-pane(<test-list-box>),
             make-test-pane(<test-list-box>),
             make-default-table-layout-pane(),
             make-test-pane(<test-list-box>),
             make-default-table-layout-pane());
  test-table-layout-pane-layout
    (children, "non-fixed recursive",
     cell-space-requirement: space-req,
     x-spacing: x-spacing, y-spacing: y-spacing);

  test-table-layout-pane-layout
    (vector(#f, #f, #f), "only gaps",
     cell-space-requirement: space-req,
     x-spacing: x-spacing, y-spacing: y-spacing);

  let children
    = vector(#f,
             make-test-pane(<test-push-button-pane>),
             make-test-pane(<test-push-button-pane>),
             #f);
  test-table-layout-pane-layout
    (children, "fixed with gaps",
     cell-space-requirement: space-req,
     x-spacing: x-spacing, y-spacing: y-spacing);

  let children
    = vector(#f,
             make-test-pane(<test-list-box>),
             make-test-pane(<test-list-box>),
             #f);
  test-table-layout-pane-layout
    (children, "non-fixed with gaps",
     cell-space-requirement: space-req,
     x-spacing: x-spacing, y-spacing: y-spacing);
  test-layout-child-resizing
     (<grid-layout>,
      cell-space-requirement: space-req,
      rows: 1);
  test-multiple-child-layout-manipulation
    (<grid-layout>,
      cell-space-requirement: space-req,
     columns: 2);
|#
    (let* ((a (make-test-pane 'test-list-box))
           (b (make-test-pane 'test-list-box))
           (c (make-test-pane 'test-list-box))
           (grid (make-test-pane (test-class-for-make-pane 'grid-layout)
                                 :contents (vector (vector a nil b) (vector nil c))
                                 :cell-space-requirement space-req
                                 :x-spacing x-spacing :y-spacing y-spacing)))
      (check-equal "grid size with gaps" (multiple-value-list (compose-space grid)) '(320 220))
      (allocate-space grid 7 11 320 220)
      (check-equal "grid first cell" (multiple-value-list (sheet-bounds a)) '(7 11 100 100))
      (check-equal "grid after gap" (multiple-value-list (sheet-bounds b)) '(227 11 100 100))
      (check-equal "grid ragged row" (multiple-value-list (sheet-bounds c)) '(117 131 100 100)))))


;/ Box pane tests

(defmethod box-compute-major-size
    ((box cluim::box-layout-pane) space-function &key (spacing 0) &allow-other-keys)
  (let ((major-size 0)
        (children (sheet-children box)))
    (dolist (child children)
      (incf major-size (funcall space-function child)))
    (+ major-size (* spacing (1- (length children))))))

(defmethod box-compute-minor-size ((box cluim::box-layout-pane) space-function)
  (let ((size 0))
    (dolist (child (sheet-children box))
      (setf size (max size (funcall space-function child))))
    size))

(defgeneric box-compute-width (box space-function &key &allow-other-keys))

(defgeneric box-compute-height (box space-function &key &allow-other-keys))

(defmethod box-compute-width ((box row-layout) space-function &rest args &key &allow-other-keys)
  (apply #'box-compute-major-size box space-function args))

(defmethod box-compute-height ((box row-layout) space-function &key &allow-other-keys)
  (box-compute-minor-size box space-function))

(defmethod box-compute-width ((box column-layout) space-function &key &allow-other-keys)
  (box-compute-minor-size box space-function))

(defmethod box-compute-height ((box column-layout) space-function &rest args &key &allow-other-keys)
  (apply #'box-compute-major-size box space-function args))

(defmethod expected-width ((box cluim::box-layout-pane) &rest args &key width &allow-other-keys)
  (if width (apply #'expected-width-given-default box args) (call-next-method)))

(defmethod expected-height ((box cluim::box-layout-pane) &rest args &key height &allow-other-keys)
  (if height (apply #'expected-height-given-default box args) (call-next-method)))

(defmethod expected-named-width
    ((box cluim::box-layout-pane) name &rest args &key &allow-other-keys)
  (if (sheet-children box)
      (apply #'box-compute-width box (expected-size-function name) args)
      (apply #'expected-default-size name args)))

(defmethod expected-named-height
    ((box cluim::box-layout-pane) name &rest args &key &allow-other-keys)
  (if (sheet-children box)
      (apply #'box-compute-height box (expected-size-function name) args)
      (apply #'expected-default-size name args)))

(defmethod expected-space-allocation
    ((box row-layout)
     &key (spacing 0) (y-alignment :top) x-ratios (ratios x-ratios)
          width height &allow-other-keys)
  (let* ((children (coerce (sheet-children box) 'vector))
         (number-of-children (length children))
         (total-spacing (* spacing (1- number-of-children)))
         (widths (expected-constrained-sizes
                  children (- width total-spacing)
                  #'expected-width #'expected-min-width #'expected-max-width ratios))
         (x 0)
         (child-allocations (make-array number-of-children)))
    (loop for child across children for count from 0 do
      (let* ((child-width (aref widths count))
             (child-height (expected-constrained-height child height))
             (y (expected-alignment y-alignment count (- height child-height))))
        (setf (aref child-allocations count) (vector x y child-width child-height))
        (incf x (+ child-width spacing))))
    child-allocations))

(defmethod expected-space-allocation
    ((box column-layout)
     &key (spacing 0) (x-alignment :left) y-ratios (ratios y-ratios)
          width height &allow-other-keys)
  (let* ((children (coerce (sheet-children box) 'vector))
         (number-of-children (length children))
         (total-spacing (* spacing (1- number-of-children)))
         (heights (expected-constrained-sizes
                   children (- height total-spacing)
                   #'expected-height #'expected-min-height #'expected-max-height ratios))
         (y 0)
         (child-allocations (make-array number-of-children)))
    (loop for child across children for count from 0 do
      (let* ((child-height (aref heights count))
             (child-width (expected-constrained-width child width))
             (x (expected-alignment x-alignment count (- width child-width))))
        (setf (aref child-allocations count) (vector x y child-width child-height))
        (incf y (+ child-height spacing))))
    child-allocations))

(defmethod test-three-child-layout
    (class child-class &rest args
     &key name (spacing 10) (first-child-class child-class) &allow-other-keys)
  (let* ((gadget-name (gadget-class-name class))
         (test-name (if name (concatenate 'string name " " gadget-name) gadget-name))
         (options (copy-list args)))
    (remf options :name)
    (remf options :first-child-class)
    (remf options (if (eq class 'row-layout) :x-alignment :y-alignment))

    (let* ((children (vector (make-test-pane first-child-class)
                             (make-test-pane child-class)
                             (make-test-pane child-class)))
           (layout (apply #'make-test-pane class :children children :spacing spacing options)))
      (apply #'check-layout-pane-layout layout test-name :spacing spacing args))

    (let* ((children (vector (make-test-pane first-child-class
                                            :width *child-explicit-width*
                                            :height *child-explicit-height*)
                             (make-test-pane child-class)
                             (make-test-pane child-class)))
           (layout (apply #'make-test-pane class :children children :spacing spacing options)))
      (apply #'check-layout-pane-layout layout
             (concatenate 'string "explicit child size " test-name)
             :spacing spacing args))))

(defmethod test-box-pane-layout (class &key (spacing 10))
  (check-layout-pane-layout (make-test-pane class)
                           (concatenate 'string "empty " (gadget-class-name class)))
  (test-three-child-layout class 'test-push-button-pane
                          :spacing spacing)
  (test-three-child-layout class 'test-list-box
                          :name "non-fixed"
                          :spacing spacing)
  (test-three-child-layout class 'test-list-box
                          :name "specified ratios"
                          :spacing spacing
                          :ratios (list 1 2 3))
  (test-three-child-layout class 'test-list-box
                          :first-child-class 'test-push-button-pane
                          :name "fixed and non-fixed"
                          :spacing spacing)
  (test-three-child-layout class 'test-list-box
                          :first-child-class 'test-push-button-pane
                          :name "centered"
                          :x-alignment :center
                          :y-alignment :center)
  (test-three-child-layout class 'test-list-box
                          :first-child-class 'test-push-button-pane
                          :name "right-aligned"
                          :x-alignment :right
                          :y-alignment :bottom))

(defmethod test-nested-layouts (outer-class inner-class &key (spacing 10))
  (let* ((buttons1 (vector (make-test-pane 'test-push-button-pane)
                           (make-test-pane 'test-push-button-pane)
                           (make-test-pane 'test-push-button-pane)))
         (buttons2 (vector (make-test-pane 'test-push-button-pane)
                           (make-test-pane 'test-push-button-pane)
                           (make-test-pane 'test-push-button-pane)))
         (column1 (make-test-pane inner-class :children buttons1))
         (column2 (make-test-pane inner-class :children buttons2))
         (pane (make-test-pane outer-class :children (vector column1 column2)
                               :spacing spacing))
         (name (gadget-class-name outer-class)))
    (check-layout-pane-layout pane (concatenate 'string "nested " name)
                              :spacing spacing)))

(defun test-<column-layout> ()
  (test-box-pane-layout 'column-layout)
  (test-nested-layouts 'column-layout 'row-layout)
  (test-multiple-child-layout-manipulation 'column-layout)
  (test-layout-child-resizing 'column-layout))

(defun test-<row-layout> ()
  (test-box-pane-layout 'row-layout)
  (test-nested-layouts 'row-layout 'column-layout)
  (test-multiple-child-layout-manipulation 'row-layout)
  (test-layout-child-resizing 'row-layout))


;/ Button box layout tests

(defmethod test-button-box (class &key (items (list "red" "green" "blue")))
  ;; Until gadget boxes are available, build their button row directly.
  (let* ((name (gadget-class-name class))
         (button-class (ecase class
                         (push-box 'push-button)
                         (radio-box 'radio-button)
                         (check-box 'check-button)))
         (buttons (mapcar (lambda (item) (make-test-pane button-class :label item
                                                         :fixed-width t :fixed-height t))
                          items))
         (layout (make-test-pane 'row-layout :children buttons :spacing 0)))
    (check-layout-pane-layout layout name)))

(defun button-box-layouts-test ()
  (test-button-box 'push-box)
  (test-button-box 'radio-box)
  (test-button-box 'check-box))


;/ Layout manipulation tests

(defmethod test-single-child-layout-manipulation (class)
  (let* ((class-name (gadget-class-name class))
         (button1 (make-test-pane 'test-push-button-pane))
         (layout (make-test-pane class :child button1))
         (button2 (make-test-pane 'radio-button))
         (button3 (make-test-pane 'check-button))
         (button4 (make-test-pane 'test-push-button-pane)))
    (check-equal (concatenate 'string class-name " child's initial parent")
                (sheet-parent button1) layout)
    (replace-child layout button1 button2)
    (check-equal (concatenate 'string class-name " replace-child old child unparented")
                (sheet-parent button1) nil)
    (check-equal (concatenate 'string class-name " replace-child new child's parent")
                (sheet-parent button2) layout)
    (setf (sheet-child layout) button3)
    (remove-child layout button3)
    (add-child layout button4)
    (check-equal (concatenate 'string class-name " removed child unparented")
                (sheet-parent button3) nil)
    (check-equal (concatenate 'string class-name " added child parent")
                (sheet-parent button4) layout)))

(defmethod test-multiple-child-layout-manipulation
    (class &rest class-args)
  (let* ((class-name (gadget-class-name class))
         (button1 (make-test-pane 'test-push-button-pane))
         (layout (apply #'make-test-pane class :children (vector button1) class-args))
         (button2 (make-test-pane 'radio-button))
         (button3 (make-test-pane 'check-button))
         (button4 (make-test-pane 'test-push-button-pane)))
    (check-equal (concatenate 'string class-name " child's initial parent")
                (sheet-parent button1) layout)
    (replace-child layout button1 button2)
    (check-equal (concatenate 'string class-name " replace-child old child unparented")
                (sheet-parent button1) nil)
    (check-equal (concatenate 'string class-name " replace-child new child's parent")
                (sheet-parent button2) layout)
    (setf (sheet-children layout) (vector button3))
    (add-child layout button4)
    (check-equal (concatenate 'string class-name " add-child old child still parented")
                (sheet-parent button3) layout)
    (check-equal (concatenate 'string class-name " add-child new child's parent")
                (sheet-parent button4) layout)
    (check-equal (concatenate 'string class-name " add-child updates parent's children")
                (sheet-children layout) (list button3 button4))
    (remove-child layout button3)
    (check-equal (concatenate 'string class-name " removed child unparented")
                (sheet-parent button3) nil)))

(defun layout-manipulation-test ()
  ;; The spacing and border gadgets use this single-child wrapping protocol.
  (test-single-child-layout-manipulation 'single-child-wrapping-pane)
  (test-single-child-layout-manipulation 'top-level-sheet)
  (test-single-child-layout-manipulation 'viewport))


;/ Layout resizing

(defmethod expected-space-allocation ((pane viewport) &key width height &allow-other-keys)
  (let ((child (sheet-child pane)))
    (vector (vector 0 0 (expected-constrained-width child width)
                        (expected-constrained-height child height)))))

(defmethod test-layout-child-resizing (class &rest args)
  (let* ((gadget-name (gadget-class-name class))
         (child-1 (make-test-pane 'test-push-button-pane :label "Child 1"))
         (sub-layout (make-test-pane 'column-layout :children (vector child-1)))
         ;; CL distinguishes :child, :children and :contents.
         (layout (cond ((eq class 'table-layout)
                        (apply #'make-test-pane (test-class-for-make-pane class)
                               :contents (vector (vector sub-layout)) args))
                       ((subtypep class 'single-child-mixin)
                        (apply #'make-test-pane class :child sub-layout args))
                       (t (apply #'make-test-pane class :children (vector sub-layout) args)))))
    ;; Fixed parents deliberately leave child geometry to the client.
    (when (typep layout 'fixed-layout)
      (multiple-value-call #'allocate-space sub-layout 0 0 (compose-space sub-layout)))
    (check-layout-pane-layout layout (concatenate 'string "Before resizing " gadget-name))
    (let ((child-2 (make-test-pane 'test-push-button-pane :label "Child 2")))
      (setf (sheet-children sub-layout) (vector child-1 child-2))
      (relayout-parent sub-layout)
      (when (typep layout 'fixed-layout)
        (multiple-value-call #'allocate-space sub-layout 0 0 (compose-space sub-layout)))
      (check-layout-pane-layout layout (concatenate 'string "After resizing " gadget-name)))))

(defun layout-resizing-test ()
  ;; Upstream :expected-to-fail-reason "https://github.com/dylan-lang/opendylan/issues/1295"
  (test-layout-child-resizing 'single-child-wrapping-pane)
  (test-layout-child-resizing 'top-level-sheet)
  (test-layout-child-resizing 'viewport))


;/ Define the layout test suite

(defun duim-layouts-suite ()
  (button-box-layouts-test)
  (top-level-sheet-layouts-test)
  (layout-manipulation-test)
  (layout-resizing-test))

(defun run-layout-tests ()
  (test-<layout>)
  (test-<basic-composite-pane>)
  (test-<drawing-pane>)
  (test-<leaf-pane>)
  (test-<multiple-child-composite-pane>)
  (test-<null-pane>)
  (test-label-space-requirement)
  (test-<simple-pane>)
  (test-<single-child-composite-pane>)
  (test-<top-level-sheet>)
  (test-<fixed-layout>)
  (test-<pinboard-layout>)
  (test-<stack-layout>)
  (test-<table-layout>)
  (test-<grid-layout>)
  (test-<column-layout>)
  (test-<row-layout>)
  (duim-layouts-suite)
  t)
