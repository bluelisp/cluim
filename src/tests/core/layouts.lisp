;;; Module:       duim-test-suite
;;; Synopsis:     DUIM test suite
;;; Author:       Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Layout classes tests

(defmethod make-test-instance
    ((class (subclass <layout>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <layout>)))
  (make-test-pane class))

(defmethod make-test-instance
    ((class (subclass <grid-layout>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <grid-layout>)))
  (let ((cell-space-requirement (make <space-requirement> :width 100 :height 100))))
  (make-test-pane <grid-layout> :cell-space-requirement cell-space-requirement))

(define-test test-<layout>
  ;---*** Fill this in...
)

(define-test test-<basic-composite-pane>
  ;---*** Fill this in...
)

(define-test test-<drawing-pane>
  ;---*** Fill this in...
)

(define-test test-<leaf-pane>
  ;---*** Fill this in...
)

(define-test test-<multiple-child-composite-pane>
  ;---*** Fill this in...
)

(define-test test-<null-pane>
  ;---*** Fill this in...
)

(define-test test-<simple-pane>
  ;---*** Fill this in...
)

(define-test test-<single-child-composite-pane>
  ;---*** Fill this in...
)

(define-test test-<top-level-sheet>
  ;---*** Fill this in...
)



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
    (name &key width height)) (=> size :: <integer>)

(defgeneric expected-named-size
    (pane name &key width height &allow-other-keys)) (=> size :: <integer>)
(defgeneric expected-named-width
    (pane name &key width height &allow-other-keys)) (=> size :: <integer>)
(defgeneric expected-named-height
    (pane name &key width height &allow-other-keys)) (=> size :: <integer>)
(defgeneric expected-width
    (pane &key &allow-other-keys)) (=> width :: <integer>)
(defgeneric expected-min-width
    (pane &key &allow-other-keys)) (=> width :: <integer>)
(defgeneric expected-max-width
    (pane &key &allow-other-keys)) (=> width :: <integer>)
(defgeneric expected-height
    (pane &key &allow-other-keys)) (=> height :: <integer>)
(defgeneric expected-min-height
    (pane &key &allow-other-keys)) (=> height :: <integer>)
(defgeneric expected-max-height
    (pane &key &allow-other-keys)) (=> height :: <integer>)



(defmethod expected-default-size
    ((name <symbol>) &key width height) (declare (dylan-results (size <integer>)))
  (dylan-select name
    :|width| => (or width 100)
    :|min-width| => 0
    :|max-width| => $fill
    :|height| => (or height 100)
    :|min-height| => 0
    :|max-height| => $fill))

(defmethod expected-size-function
    ((name <symbol>)) (declare (dylan-results (size-function <function>)))
  (dylan-select name
    :|width| => expected-width
    :|min-width| => expected-min-width
    :|max-width| => expected-max-width
    :|height| => expected-height
    :|min-height| => expected-min-height
    :|max-height| => expected-max-height))

(defmethod expected-named-size
    (pane name &key width height) (declare (dylan-results (size <integer>)))
  (funcall (dylan-select name
    :|width| => space-requirement-width
    :|min-width| => space-requirement-min-width
    :|max-width| => space-requirement-max-width
    :|height| => space-requirement-height
    :|min-height| => space-requirement-min-height
    :|max-height| => space-requirement-max-height) pane (compose-space pane :width width :height height)))

(defmethod expected-width-given-default
    (pane &rest args &key width &allow-other-keys) (declare (dylan-results (width <integer>)))
  (apply expected-constrained-width pane width args)
  #|---*** code was this... is it still correct?
  max(apply(expected-min-width, pane, args),
      min(width, apply(expected-max-width, pane, args)))
  |#
)

(defmethod expected-height-given-default
    (pane &rest args &key height &allow-other-keys) (declare (dylan-results (width <integer>)))
  (apply expected-constrained-height pane height args)
  #|---*** code was this... is it still correct?
  max(apply(expected-min-height, pane, args),
      min(height, apply(expected-max-height, pane, args)))
  |#
)

(defmethod expected-named-width
    (pane name &rest args &key width height &allow-other-keys)
 (declare (dylan-results (width <integer>)))
  (apply expected-named-size pane name args))

(defmethod expected-named-height
    (pane name &rest args &key width height &allow-other-keys)
 (declare (dylan-results (height <integer>)))
  (apply expected-named-size pane name args))

(defmethod expected-width
    (pane &rest args &key width &allow-other-keys)
 (declare (dylan-results (width <integer>)))
  (ignore width)
  (apply expected-named-width pane :|width| args))

(defmethod expected-height
    (pane &rest args &key height &allow-other-keys)
 (declare (dylan-results (height <integer>)))
  (ignore height)
  (apply expected-named-height pane :|height| args))

(defmethod expected-min-width
    (pane &rest args &key &allow-other-keys)
 (declare (dylan-results (min-width <integer>)))
  (apply expected-named-width pane :|min-width| args))

(defmethod expected-min-height
    (pane &rest args &key &allow-other-keys)
 (declare (dylan-results (min-height <integer>)))
  (apply expected-named-height pane :|min-height| args))

(defmethod expected-max-width
    (pane &rest args &key &allow-other-keys)
 (declare (dylan-results (max-width <integer>)))
  (apply expected-named-width pane :|max-width| args))

(defmethod expected-max-height
    (pane &rest args &key &allow-other-keys)
 (declare (dylan-results (max-height <integer>)))
  (apply expected-named-height pane :|max-height| args))

(defmethod expected-fixed-width?
    (pane &rest args &key &allow-other-keys)
 (declare (dylan-results (fixed? <boolean>)))
  (equal (apply expected-width pane args) (apply expected-max-width pane args)))

(defmethod expected-fixed-height?
    (pane &rest args &key &allow-other-keys)
 (declare (dylan-results (fixed? <boolean>)))
  (equal (apply expected-height pane args) (apply expected-max-height pane args)))

(defmethod expected-constrained-width
    (pane (width <integer>) &rest args &key &allow-other-keys)
 (declare (dylan-results (width <integer>)))
  (min (max width (apply expected-min-width pane args))
      (apply expected-max-width pane args)))

(defmethod expected-constrained-height
    (pane (height <integer>) &rest args &key &allow-other-keys)
 (declare (dylan-results (height <integer>)))
  (min (max height (apply expected-min-height pane args))
      (apply expected-max-height pane args)))

(defmethod normalize-max-size
    ((size <integer>)) (declare (dylan-results (size <integer>)))
  (min size $fill))


;/ check-layout-pane-layout

(defmethod check-default-pane-size
    (pane name &rest args &key &allow-other-keys) (declare (dylan-results))
  (invalidate-space-requirements pane)
  (let ((space (compose-space pane))))
  (multiple-value-bind (width min-width max-width height min-height max-height) (space-requirement-components pane space))
  (check (concatenate name " min-width <= default width") <=
        min-width width)
  (check (concatenate name " default width <= max-width") <=
        width max-width)
  (check (concatenate name " min-height <= default height") <=
        min-height height)
  (check (concatenate name " default height <= max-height") <=
        height max-height)
  (check-equal (concatenate name " default width")
              width
              (apply expected-width pane args))
  (check-equal (concatenate name " default height")
              height
              (apply expected-height pane args))
  (check-equal (concatenate name " default min-width")
              min-width
              (apply expected-min-width pane args))
  (check-equal (concatenate name " default min-height")
              min-height
              (apply expected-min-height pane args))
  (check-equal (concatenate name " default max-width")
              (normalize-max-size max-width)
              (normalize-max-size (apply expected-max-width pane args)))
  (check-equal (concatenate name " default max-height")
              (normalize-max-size max-height)
              (normalize-max-size (apply expected-max-height pane args))))

(defmethod check-pane-size
    (pane name
     &rest args
     &key :width user-width :height user-height &allow-other-keys)
 (declare (dylan-results))
  (invalidate-space-requirements pane)
  (let ((space (compose-space pane
                            :width user-width
                            :height user-height))))
  (multiple-value-bind (width min-width max-width height min-height max-height) (space-requirement-components pane space))
  (check (concatenate name " min-width <= width") <=
        min-width width)
  (check (concatenate name " width <= max-width") <=
        width max-width)
  (check-equal (concatenate name " accepts explicit width")
              width
              (max min-width (min user-width max-width)))
  (check (concatenate name " min-height <= height") <=
        min-height height)
  (check (concatenate name " height <= max-height") <=
        height max-height)
  (check-equal (concatenate name " accepts explicit height")
              height
              (max min-height (min user-height max-height)))
  (check-equal (concatenate name " requested width")
              width
              (apply expected-width pane args))
  (check-equal (concatenate name " requested height")
              height
              (apply expected-height pane args))
  (check-equal (concatenate name " requested min-width")
              min-width
              (apply expected-min-width pane args))
  (check-equal (concatenate name " requested min-height")
              min-height
              (apply expected-min-height pane args))
  (check-equal (concatenate name " requested max-width")
              (normalize-max-size max-width)
              (normalize-max-size (apply expected-max-width pane args)))
  (check-equal (concatenate name " requested max-height")
              (normalize-max-size max-height)
              (normalize-max-size (apply expected-max-height pane args))))

(defgeneric expected-space-allocation
    (pane &key &allow-other-keys))
 (=> space-allocation :: (false-or <sequence>))

(defmethod sheet-position-in-parent
    ((sheet <sheet>)) (declare (dylan-results (x <integer>) (y <integer>)))
  (let ((point (transform-region (sheet-transform sheet)
                               (make <point> :x 0 :y 0)))))
  (values (floor (point-x point)) (floor (point-y point))))

(defmethod enforce-fully-within-parent?
    ((sheet <sheet>)) (declare (dylan-results (enforce? <boolean>)))
  t)

(defmethod check-child-allocations (layout name &rest args) (declare (dylan-results))
  (let ((child-allocations (apply expected-space-allocation layout args))))
  (multiple-value-bind (layout-width layout-height) (box-size (sheet-region layout)))
  (cond (child-allocations
    (loop for child in sheet-children (layout) ,
         allocation in child-allocations ,
         count from 1 do
      (multiple-value-bind (x y) (sheet-position-in-parent child))
      (multiple-value-bind (width height) (box-size (sheet-region child)))
      (let ((child-name (format-to-string "%s child %d" name count))))
      (cond ((enforce-fully-within-parent? layout)
        (check-true (concatenate child-name " fully within parent")
                   (and (and (and (>= x 0) (>= y 0))
                   (<= (+ x width) layout-width))
                   (<= (+ y height) layout-height)))))
      (check-equal (concatenate child-name " x")
                  (floor x) (aref allocation 0))
      (check-equal (concatenate child-name " y")
                  (floor y) (aref allocation 1))
      (check-equal (concatenate child-name " width")
                  width (aref allocation 2))
      (check-equal (concatenate child-name " height")
                  height (aref allocation 3))
      (check (concatenate child-name " width >= min-width") >=
            width (expected-min-width child))
      (check (concatenate child-name " width <= max-width") <=
            width (expected-max-width child))
      (check (concatenate child-name " height >= min-height") >=
            height (expected-min-height child))
      (check (concatenate child-name " height <= max-height") <=
            height (expected-max-height child))))))

(defmethod check-space-allocation
    (pane name &rest args
     &key (width *layout-default-width*) (height *layout-default-height*)
     &allow-other-keys)
 (declare (dylan-results))
  (let ((children (sheet-children pane))))
  (check-true (concatenate name " children's positions = (0,0)")
             (every? (lambda (child)
                      (multiple-value-bind (x y) (box-position (sheet-region child)))
                      (and (equal x 0) (equal y 0)))
                    children))
  (apply check-child-allocations pane name
        :width width :height height
        args))

(defmethod expected-constrained-size
    (sheet (width <integer>) (height <integer>)
     &rest args
     &key &allow-other-keys)
 (declare (dylan-results (constrained-width <integer>) (constrained-height <integer>)))
  (let ((w (min (max width (apply expected-min-width sheet args))
              (apply expected-max-width sheet args)))))
  (let ((h (min (max height (apply expected-min-height sheet args))
              (apply expected-max-height sheet args)))))
  (values w h))

(defmethod check-layout-pane-layout
    (pane name
     &rest args
     &key (x 0) (y 0) width height (allocate-space? t)
     &allow-other-keys) (declare (dylan-results))
  (multiple-value-bind (w h) (apply expected-constrained-size pane
                     (or width *layout-default-width*)
                     (or height *layout-default-height*)
                     args))
  (apply check-default-pane-size pane name :width nil :height nil args)
  (apply check-pane-size pane name :width w :height h args)
  (cond (allocate-space?
    (cond ((or (equal w 0) (equal h 0))
      (allocate-space pane w h))
    (t
      (set-sheet-edges pane x y w h)
      (multiple-value-bind (new-width new-height) (box-size pane))
      (check-equal (concatenate name " width") new-width w)
      (check-equal (concatenate name " height") new-height h)))))
  (apply check-space-allocation pane name :width w :height h args))


;/ wrapping-layout-pane tests

(defmethod expected-named-size
    ((pane <wrapping-layout-mixin>) name &rest args &key width height)
 (declare (dylan-results (size <integer>)))
  (ignore width height)
  (let ((child (sheet-child pane))))
  (dylan-case
    child => (apply (expected-size-function name) child args)
    otherwise => (apply expected-default-size name args)))

(defmethod expected-space-allocation
    ((pane <wrapping-layout-mixin>) &key width height &allow-other-keys)
 (declare (dylan-results (space-allocation (false-or <vector>))))
  (let ((child (sheet-child pane))))
  (cond (child
    (let ((space (compose-space child :width width :height height))))
    (vector (vector 0 0
                  (or width (space-requirement-width child space))
                  (or height (space-requirement-height child space)))))))


;/ top-level-sheet tests
(defmethod test-top-level-sheet-layout
    (name child &rest args &key) (declare (dylan-results))
  (let ((t-l-s (make-test-pane <top-level-sheet> :child child))))
  (apply check-layout-pane-layout t-l-s
        (concatenate name " " (gadget-class-name <top-level-sheet>))
        args))

(define-test top-level-sheet-layouts-test
  (test-top-level-sheet-layout "empty" nil)
  (test-top-level-sheet-layout "fixed" (make-test-pane <test-push-button-pane>))
  (test-top-level-sheet-layout "non-fixed" (make-test-pane <test-list-box>)))


;/ Fixed layout tests

(defmethod test-fixed-layout
    (name (children <sequence>) &rest args &key) (declare (dylan-results))
  (let ((fixed-layout (make-test-pane <fixed-layout> :children children))))
  (let ((name (concatenate name " " (gadget-class-name <fixed-layout>)))))
  (apply check-layout-pane-layout
        fixed-layout name
        args))

; A fixed's children don't have to be within the parent
(defmethod enforce-fully-within-parent?
    ((layout <fixed-layout>)) (declare (dylan-results (enforce? <boolean>)))
  nil)

(defmethod expected-space-allocation
    ((pane <fixed-layout>) &key)
 (declare (dylan-results (space-allocation (false-or <sequence>))))
  (let ((children (sheet-children pane))))
  (let ((space-allocations (make <vector> :size (size children)))))
  (loop for child in children ,
       count from 0 do
    (multiple-value-bind (x y) (sheet-position-in-parent child))
    (let ((width (expected-width child))))
    (let ((height (expected-height child))))
    (setf (aref space-allocations count) (vector x y width height)))
  space-allocations)

(define-test test-<fixed-layout>
  (test-fixed-layout "empty" (list))
  (test-fixed-layout "one child"
                    (vector (make-test-pane <test-list-box>
                                          :x 100 :y 200
                                          :width 200 :height 300)))
  (test-fixed-layout "two children"
                    (vector (make-test-pane <test-list-box>
                                          :x 100 :y 200
                                          :width 200 :height 300)
                           (make-test-pane <test-list-box>
                                          :x 200 :y 300
                                          :width 400 :height 500)))
  (test-layout-child-resizing <fixed-layout>)
  (test-multiple-child-layout-manipulation <fixed-layout>))



;/ Pinboard layout tests

(defmethod test-pinboard-layout
    (name (children <sequence>) &rest args &key) (declare (dylan-results))
  (let ((pinboard-layout (make-test-pane <pinboard-layout> :children children))))
  (let ((name (concatenate name " " (gadget-class-name <pinboard-layout>)))))
  (apply check-layout-pane-layout
        pinboard-layout name
        args))

; A pinboard's children don't have to be within the parent
(defmethod enforce-fully-within-parent?
    ((layout <pinboard-layout>)) (declare (dylan-results (enforce? <boolean>)))
  nil)

(defmethod expected-space-allocation
    ((pane <pinboard-layout>) &key)
 (declare (dylan-results (space-allocation (false-or <sequence>))))
  (let ((children (sheet-children pane))))
  (let ((space-allocations (make <vector> :size (size children)))))
  (loop for child in children ,
       count from 0 do
    (multiple-value-bind (x y) (sheet-position-in-parent child))
    (let ((width (expected-width child))))
    (let ((height (expected-height child))))
    (setf (aref space-allocations count) (vector x y width height)))
  space-allocations)

(define-test test-<pinboard-layout>
  (test-pinboard-layout "empty" (list))
  (test-pinboard-layout "one child"
                       (vector (make-test-pane <test-list-box>
                                             :x 100 :y 200
                                             :width 200 :height 300)))
  (test-pinboard-layout "two children"
                       (vector (make-test-pane <test-list-box>
                                             :x 100 :y 200
                                             :width 200 :height 300)
                              (make-test-pane <test-list-box>
                                             :x 200 :y 300
                                             :width 400 :height 500)))
  (test-layout-child-resizing <pinboard-layout>)
  (test-multiple-child-layout-manipulation <pinboard-layout>))


;/ Stack layout tests

(defmethod test-stack-layout
    (name (children <sequence>) &rest args &key) (declare (dylan-results))
  (let ((stack-layout (make-test-pane <stack-layout> :children children))))
  (let ((name (concatenate name " " (gadget-class-name <stack-layout>)))))
  (apply check-layout-pane-layout
        stack-layout name
        args))

(defmethod expected-named-size
    ((pane <stack-layout>) name &key width height)
 (declare (dylan-results (size <integer>)))
  (let ((size-function (expected-size-function name))))
  (let ((size 0)))
  (loop for child in sheet-children (pane) do
    (setf size (max size (size-function child))))
  (+ size (* (layout-border pane) 2)))

(defmethod expected-space-allocation
    ((pane <stack-layout>) &key width height &allow-other-keys)
 (declare (dylan-results (space-allocation (false-or <sequence>))))
  (let ((children (sheet-children pane))))
  (let ((border (layout-border pane))))
  (let ((border*2 (* border 2))))
  (let ((space-allocations (make <vector> :size (size children)))))
  (let ((available-width (and width (- width border*2)))))
  (let ((available-height (and height (- height border*2)))))
  (loop for child in children ,
       count from 0 do
    (let ((width (expected-width child :width available-width))))
    (let ((height (expected-height child :height available-height))))
    (setf (aref space-allocations count) (vector border border width height)))
  space-allocations)

(define-test test-<stack-layout>
    :expected-to-fail-reason "https://github.com/dylan-lang/opendylan/issues/1295"
  (test-stack-layout "empty" (list))
  (test-stack-layout "one child"
                    (vector (make-test-pane <test-list-box>
                                          :x 100 :y 200
                                          :width 200 :height 300)))
  (test-stack-layout "two children"
                    (vector (make-test-pane <test-list-box>
                                          :x 100 :y 200
                                          :width 200 :height 300)
                           (make-test-pane <test-list-box>
                                          :x 200 :y 300
                                          :width 400 :height 500)))
  (test-layout-child-resizing <stack-layout>)
  (test-multiple-child-layout-manipulation <stack-layout>))


;/ Table layout tests

; we make this subclass so that we don't lose the contents field
(defclass <test-table-layout-pane> (<table-layout>) ((dylan-slot
  constant slot contents :: <sequence> = #() ,
    :init-keyword :contents)))

(defmethod class-for-make-pane
    ((framem <test-frame-manager>) (class (eql <table-layout>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <test-table-layout-pane> nil))

(defmethod table-number-of-rows
    ((table <test-table-layout-pane>)) (declare (dylan-results (rows <integer>)))
  (size (contents table)))

(defmethod table-number-of-columns
    ((table <test-table-layout-pane>)) (declare (dylan-results (columns <integer>)))
  (let ((contents (contents table))))
  (dylan-case
    (empty? contents) => 0
    otherwise => (size (aref contents 0))))

(defmethod expected-width
    ((table <test-table-layout-pane>) &rest args &key width)
 (declare (dylan-results (width <integer>)))
  (dylan-case
    width => (apply expected-width-given-default table args)
    otherwise => (next-method)))

(defmethod expected-height
    ((table <test-table-layout-pane>) &rest args &key height)
 (declare (dylan-results (height <integer>)))
  (dylan-case
    height => (apply expected-height-given-default table args)
    otherwise => (next-method)))

(defmethod expected-named-width
    ((table <test-table-layout-pane>) name
     &rest args &key width height (x-spacing 0))
 (declare (dylan-results (width <integer>)))
  (let ((size-function (expected-size-function name))))
  (let ((no-of-columns (table-number-of-columns table))))
  (let ((width 0)))
  (cond ((> no-of-columns 0)
    (loop for column-index from 0 below no-of-columns do
      (let ((subwidth 0)))
      (loop for column in contents (table) do
        (cond ((< column-index (size column))
          (let ((child (aref column column-index))))
          (cond (child
            (setf subwidth (max subwidth (size-function child))))))))
      (setf width (+ width subwidth)))
    (+ width (* x-spacing (- no-of-columns 1))))
  (t
    (apply expected-default-size name args))))

(defmethod expected-named-height
    ((table <test-table-layout-pane>) name
     &key (y-spacing 0) width height)
 (declare (dylan-results (height <integer>)))
  (let ((size-function (expected-size-function name))))
  (let ((no-of-rows (table-number-of-rows table))))
  (let ((height 0)))
  (let ((rows (contents table))))
  (cond ((not (empty? rows))
    (loop for row in rows do
      (let ((subheight 0)))
      (loop for child in row do
        (cond (child
          (setf subheight (max subheight (size-function child))))))
      (setf height (+ height subheight)))
    (+ height (* y-spacing (- no-of-rows 1))))
  (t
    (expected-default-size name))))

(defmethod expected-fixed-column?
    ((table <test-table-layout-pane>) column-index)
 (declare (dylan-results (fixed-column? <boolean>)))
  (every? (lambda (row)
           (let ((child (and (>= column-index (size row)) (aref row column-index)))))
           (cond (child
             (expected-fixed-width? child))))
         (contents table)))

(defmethod expected-fixed-row?
    ((table <test-table-layout-pane>) row-index)
 (declare (dylan-results (fixed-row? <boolean>)))
  (every? (lambda (child)
           (cond (child
             (expected-fixed-width? child))))
         (aref (contents table) row-index)))

(defmethod expected-column-named-width
    ((table <test-table-layout-pane>) name column-index)
 (declare (dylan-results (width <integer>)))
  (let ((size-function (expected-size-function name))))
  (let ((width 0)))
  (do (lambda (row)
       (cond ((< column-index (size row))
         (let ((child (aref row column-index))))
         (cond (child
           (max! width (size-function child)))))))
     (contents table))
  width)

(defmethod expected-row-named-height
    ((table <test-table-layout-pane>) name row-index)
 (declare (dylan-results (height <integer>)))
  (let ((size-function (expected-size-function name))))
  (let ((height 0)))
  (do (lambda (child)
       (cond (child
         (max! height (size-function child)))))
     (aref (contents table) row-index))
  height)

(defmethod layout-nth-ratio
    ((n <integer>) (ratios (false-or <sequence>))) (declare (dylan-results (ratio <integer>)))
  (or (and (and ratios (< n (size ratios))) (aref ratios n))
    1))

(defmethod layout-fixed-size
    ((box <layout-pane>) (no-of-items <integer>)
     (size-function <function>) (fixed-size?-function <function>))
 (declare (dylan-results (fixed-size <integer>)))
  (let ((size 0)))
  (loop for count from 0 below no-of-items do
    (cond ((fixed-size?-function count)
      (inc! size (size-function count)))))
  size)

(defmethod layout-ratio-unit
    ((box <layout-pane>) (no-of-items <integer>) (total-size <integer>)
     (size-function <function>) (fixed-size?-function <function>)
     (ratios (false-or <sequence>)))
 (declare (dylan-results (unit <integer>)))
  (let ((fixed-size (layout-fixed-size box no-of-items size-function fixed-size?-function))))
  (let ((denominator 0)))
  (loop for count from 0 below no-of-items do
    (unless (fixed-size?-function count)
      (inc! denominator (layout-nth-ratio count ratios))))
  (cond ((> denominator 0)
    (floor/ (- total-size fixed-size) denominator))
  (t
    0)))

(defmethod expected-space-allocation
    ((table <test-table-layout-pane>)
     &key width height
          (x-spacing 0) (y-spacing 0)
          x-ratios y-ratios
          (x-alignment :|left|) (y-alignment :|top|))
 (declare (dylan-results (space-allocation (false-or <sequence>))))
  (let ((allocation (make <stretchy-vector>))))
  (let ((contents (contents table))))
  (let ((total-x-spacing (* x-spacing (- (table-number-of-columns table) 1)))))
  (let ((total-y-spacing (* y-spacing (- (table-number-of-rows table) 1)))))
  (let ((x-ratio-unit (layout-ratio-unit table (table-number-of-columns table)
                        (- width total-x-spacing)
                        (curry expected-column-named-width table :|width|)
                        (curry expected-fixed-column? table)
                        x-ratios))))
  (let ((y-ratio-unit (layout-ratio-unit table (table-number-of-rows table)
                        (- height total-y-spacing)
                        (curry expected-row-named-height table :|height|)
                        (curry expected-fixed-row? table)
                        y-ratios))))
  (let ((y 0)))
  (loop for row in contents ,
       row-index from 0 do
    (let ((x 0)))
    (let ((y-ratio (layout-nth-ratio row-index y-ratios))))
    (let ((row-height (cond ((expected-fixed-row? table row-index)
                       (expected-row-named-height table :|height| row-index))
                     (t
                       (fix-coordinate (* y-ratio-unit y-ratio)))))))
    (loop for child in row ,
         column-index from 0 do
      (let ((x-ratio (layout-nth-ratio column-index x-ratios))))
      (let ((column-width (cond ((expected-fixed-column? table column-index)
                           (expected-column-named-width table :|width|
                                                       column-index))
                         (t
                           (fix-coordinate (* x-ratio-unit x-ratio)))))))
      (when child
        (let ((width (dylan-case
                      (expected-fixed-width? child) => (expected-width child)
                      otherwise => column-width))))
        (let ((height (dylan-case
                       (expected-fixed-height? child) => (expected-height child)
                       otherwise => row-height))))
        (let ((this-x-alignment (cond ((instance? x-alignment <sequence>)
              (aref x-alignment column-index))
            (t
              x-alignment)))))
        (let ((this-y-alignment (cond ((instance? y-alignment <sequence>)
              (aref y-alignment row-index))
            (t
              y-alignment)))))
        (let ((x-adjust (dylan-select this-x-alignment
                         :|left| => 0
                         :|right| => (- column-width width)
                         :|centre| , :|center| => (floor/ (- column-width width) 2)))))
        (let ((y-adjust (dylan-select this-y-alignment
                         :|top| => 0
                         :|bottom| => (- row-height height)
                         :|centre| , :|center| => (floor/ (- row-height height) 2)))))
        (add! allocation (vector (+ x x-adjust) (+ y y-adjust) width height)))
      (inc! x (+ column-width x-spacing)))
    (inc! y (+ row-height y-spacing)))
  allocation)

(defmethod make-table-layout-pane
    ((children <sequence>) (no-of-columns <integer>) &rest args &key &allow-other-keys)
 (declare (dylan-results (sheet <table-layout>)))
  (let ((no-of-children (size children))))
  (let ((no-of-rows (ceiling/ no-of-children no-of-columns))))
  (let ((contents (make <vector> :size no-of-rows))))
  (loop for i from 0 below no-of-rows do
    (let ((start (* i no-of-columns))))
    (let ((end-index (min (+ start no-of-columns) no-of-children))))
    (setf (aref contents i) (copy-sequence children :start start :end end-index)))
  (apply make-test-pane <test-table-layout-pane> :contents contents args))

(defmethod make-default-table-layout-pane
    (&rest args
     &key (gadget-class <test-push-button-pane>)
          (x-spacing 0)
          (y-spacing 0))
 (declare (dylan-results (sheet <table-layout>)))
  (apply make-table-layout-pane
        (vector (make-test-pane gadget-class)
               (make-test-pane gadget-class)
               (make-test-pane gadget-class)
               (make-test-pane gadget-class)
               (make-test-pane gadget-class))
        2
        :x-spacing x-spacing :y-spacing y-spacing
        args))

(defmethod test-default-table-layout-pane-layout
    ((gadget-class <class>) (name <string>) &rest args &key &allow-other-keys) (declare (dylan-results))
  (let ((gadget-name (gadget-class-name <table-layout>))))
  (let ((table (apply make-default-table-layout-pane
            :gadget-class gadget-class
            args))))
  (apply check-layout-pane-layout table
        (concatenate name " " gadget-name)
        args))

(defmethod test-table-layout-pane-layout
    ((children <sequence>) name &rest args &key &allow-other-keys) (declare (dylan-results))
  (let ((gadget-name (gadget-class-name <table-layout>))))
  (let ((table (apply make-table-layout-pane children 2 args))))
  (apply check-layout-pane-layout table
        (concatenate name " " gadget-name)
        args))

(defmethod test-mixed-table-layout-pane-layout
    (name &rest args &key &allow-other-keys) (declare (dylan-results))
  (let ((children (vector (make-test-pane <test-push-button-pane>)
                        (make-test-pane <test-list-box>)
                        (make-test-pane <test-list-box>)
                        (make-test-pane <test-push-button-pane>)
                        (make-test-pane <test-list-box>)
                        (make-test-pane <test-push-button-pane>)))))
  (apply test-table-layout-pane-layout children name args))

(define-test test-<table-layout>
  (let ((x-spacing 10)))
  (let ((y-spacing 20)))
  (test-table-layout-pane-layout (list) "empty")
  (test-default-table-layout-pane-layout
    <test-push-button-pane> "fixed"
     :x-spacing x-spacing :y-spacing y-spacing)

  (test-default-table-layout-pane-layout
    <test-list-box> "non-fixed"
     :x-spacing x-spacing :y-spacing y-spacing)

  (test-default-table-layout-pane-layout
    <test-list-box> "specified ratios"
     :x-spacing x-spacing :y-spacing y-spacing
     :x-ratios (list 1 2) :y-ratios (list 1 3))

  (test-mixed-table-layout-pane-layout
    "fixed and non-fixed"
     :x-spacing x-spacing :y-spacing y-spacing)

  (loop for alignment in #(:|left| , :|center| , :|right| , #(:|right| , :|left|)) do
    (test-mixed-table-layout-pane-layout
      (format-to-string "x %s aligned" alignment)
       :x-alignment alignment))

  (loop for alignment in #(:|top| , :|center| , :|bottom| , #(:|bottom| , :|top| , :|bottom|)) do
    (test-mixed-table-layout-pane-layout
      (format-to-string "y %s aligned" alignment)
       :y-alignment alignment))

  (let ((children (vector (make-default-table-layout-pane)
             (make-test-pane <test-list-box>)
             (make-test-pane <test-list-box>)
             (make-default-table-layout-pane)
             (make-test-pane <test-list-box>)
             (make-default-table-layout-pane)))))
  (test-table-layout-pane-layout
    children "non-fixed recursive"
     :x-spacing x-spacing :y-spacing y-spacing)

  (test-table-layout-pane-layout
    (vector nil nil nil) "only gaps"
     :x-spacing x-spacing :y-spacing y-spacing)

  (let ((children (vector nil
             (make-test-pane <test-push-button-pane>)
             (make-test-pane <test-push-button-pane>)
             nil))))
  (test-table-layout-pane-layout
    children "fixed with gaps"
     :x-spacing x-spacing :y-spacing y-spacing)

  (let ((children (vector nil
             (make-test-pane <test-list-box>)
             (make-test-pane <test-list-box>)
             nil))))
  (test-table-layout-pane-layout
    children "non-fixed with gaps"
     :x-spacing x-spacing :y-spacing y-spacing)
  (test-layout-child-resizing <table-layout> :rows 1)
  (test-multiple-child-layout-manipulation <table-layout> :columns 2))


;/ Grid layout tests

; we make this subclass so that we don't lose the contents field
(defclass <test-grid-layout-pane> (<grid-layout> <test-table-layout-pane>) ())

(defmethod class-for-make-pane
    ((framem <test-frame-manager>) (class (eql <grid-layout>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <test-grid-layout-pane> nil))

(define-test test-<grid-layout>
  (let ((x-spacing 10)))
  (let ((y-spacing 20)))
  (let ((space-req (make <space-requirement> :width 100 :height 100))))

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
)


;/ Box pane tests

(defmethod box-compute-major-size
    ((box <box-layout-pane>) (space-function <function>)
     &key (spacing 0) &allow-other-keys)
 (declare (dylan-results (major-size <integer>)))
  (let ((major-size 0)))
  (let ((children (sheet-children box))))
  (loop for child in children do
    (setf major-size (+ major-size (space-function child))))
  (+ major-size (* spacing (- (size children) 1))))

(defmethod box-compute-minor-size
    ((box <box-layout-pane>) (space-function <function>))
 (declare (dylan-results (minor-size <integer>)))
  (let ((size 0)))
  (loop for child in sheet-children (box) do
    (setf size (max size (space-function child))))
  size)

(defgeneric box-compute-width
    ((box <layout>) (space-function <function>) &key &allow-other-keys))
 (=> width :: <integer>)

(defgeneric box-compute-height
    ((box <layout>) (space-function <function>) &key &allow-other-keys))
 (=> height :: <integer>)

(defmethod box-compute-width
    ((box <row-layout>) (space-function <function>) &rest args &key)
 (declare (dylan-results (width <integer>)))
  (apply box-compute-major-size box space-function args))

(defmethod box-compute-height
    ((box <row-layout>) (space-function <function>) &rest args &key)
 (declare (dylan-results (height <integer>)))
  (box-compute-minor-size box space-function))

(defmethod box-compute-width
    ((box <column-layout>) (space-function <function>) &rest args &key)
 (declare (dylan-results (width <integer>)))
  (box-compute-minor-size box space-function))

(defmethod box-compute-height
    ((box <column-layout>) (space-function <function>) &rest args &key)
 (declare (dylan-results (height <integer>)))
  (apply box-compute-major-size box space-function args))

(defmethod expected-width
    ((table <box-layout-pane>) &rest args &key width)
 (declare (dylan-results (width <integer>)))
  (dylan-case
    width => (apply expected-width-given-default table args)
    otherwise => (next-method)))

(defmethod expected-height
    ((table <box-layout-pane>) &rest args &key height)
 (declare (dylan-results (height <integer>)))
  (dylan-case
    height => (apply expected-height-given-default table args)
    otherwise => (next-method)))

(defmethod expected-named-width
    ((box <box-layout-pane>) name &rest args &key width height)
 (declare (dylan-results (width <integer>)))
  (cond ((not (empty? (sheet-children box)))
    (apply box-compute-width box (expected-size-function name) args))
  (t
    (apply expected-default-size name args))))

(defmethod expected-named-height
    ((box <box-layout-pane>) name &rest args &key width height)
 (declare (dylan-results (height <integer>)))
  (cond ((not (empty? (sheet-children box)))
    (apply box-compute-height box (expected-size-function name) args))
  (t
    (apply expected-default-size name args))))

(defmethod expected-space-allocation
    ((box <row-layout>)
     &key (spacing 0)
          (y-alignment :|top|)
          x-ratios
          (ratios x-ratios)
          width height)
 (declare (dylan-results (space-allocation (false-or <sequence>))))
  (let ((children (sheet-children box))))
  (let ((number-of-children (size children))))
  (let ((total-spacing (* spacing (- number-of-children 1)))))
  (let ((non-fixed-width-unit (layout-ratio-unit box number-of-children (- width total-spacing)
                        (lambda (count)
                          (expected-width (aref children count)))
                        (lambda (count)
                          (expected-fixed-width? (aref children count)))
                        ratios))))
  (let ((x 0)))
  (let ((child-allocations (make <stretchy-vector>))))
  (loop for child in children ,
       count from 0 do
    (let ((ratio (layout-nth-ratio count ratios))))
    (let ((child-width (cond ((expected-fixed-width? child)
          (expected-width child))
        (t
          (expected-constrained-width
            child (fix-coordinate (* non-fixed-width-unit ratio))))))))
    (let ((child-height (expected-constrained-height child height))))
    (let ((y (dylan-select y-alignment
              :|top| => 0
              :|bottom| => (- height child-height)
              :|centre| , :|center| => (floor/ (- height child-height) 2)))))
    (add! child-allocations (vector x y child-width child-height))
    (inc! x (+ child-width spacing)))
  child-allocations)

(defmethod expected-space-allocation
    ((box <column-layout>)
     &key (spacing 0)
          (x-alignment :|left|)
          y-ratios
          (ratios y-ratios)
          width height)
 (declare (dylan-results (space-allocation (false-or <sequence>))))
  (let ((children (sheet-children box))))
  (let ((number-of-children (size children))))
  (let ((total-spacing (* spacing (- number-of-children 1)))))
  (let ((non-fixed-height-unit (layout-ratio-unit box number-of-children (- height total-spacing)
                        (lambda (count)
                          (expected-height (aref children count)))
                        (lambda (count)
                          (expected-fixed-height? (aref children count)))
                        ratios))))
  (let ((y 0)))
  (let ((child-allocations (make <stretchy-vector>))))
  (loop for child in children ,
       count from 0 do
    (let ((ratio (layout-nth-ratio count ratios))))
    (let ((child-height (cond ((expected-fixed-height? child)
          (expected-height child))
        (t
          (expected-constrained-height
            child (fix-coordinate (* non-fixed-height-unit ratio))))))))
    (let ((child-width (expected-constrained-width child width))))
    (let ((x (dylan-select x-alignment
              :|left| => 0
              :|right| => (- width child-width)
              :|center| , :|centre| => (floor/ (- width child-width) 2)))))
    (add! child-allocations (vector x y child-width child-height))
    (inc! y (+ child-height spacing)))
  child-allocations)

(defmethod test-three-child-layout
    ((class <class>) (child-class <class>)
     &rest args
     &key name
          (spacing 10)
          (first-child-class child-class)
     &allow-other-keys) (declare (dylan-results))
  (let ((gadget-name (gadget-class-name class))))
  (let ((test-name (cond (name
                    (concatenate name " " gadget-name))
                  (t
                    gadget-name)))))

  (let ((children (vector (make-test-pane first-child-class)
                        (make-test-pane child-class)
                        (make-test-pane child-class)))))
  (let ((layout (apply make-test-pane class :children children :spacing spacing args))))
  (apply check-layout-pane-layout layout test-name :spacing spacing args)

  (let ((children (vector (make-test-pane first-child-class
                             :width *child-explicit-width*
                             :height *child-explicit-height*)
                        (make-test-pane child-class)
                        (make-test-pane child-class)))))
  (let ((layout (apply make-test-pane class :children children :spacing spacing args))))
  (apply check-layout-pane-layout layout
        (concatenate "explicit child size " test-name)
        :spacing spacing
        args))

(defmethod test-box-pane-layout
    ((class <class>) &key (spacing 10)) (declare (dylan-results))
  (check-layout-pane-layout (make-test-pane class)
                           (concatenate "empty " (gadget-class-name class)))
  (test-three-child-layout class <test-push-button-pane>
                          :spacing spacing)
  (test-three-child-layout class <test-list-box>
                          :name "non-fixed"
                          :spacing spacing)
  (test-three-child-layout class <test-list-box>
                          :name "specified ratios"
                          :spacing spacing
                          :ratios (list 1 2 3))
  (test-three-child-layout class <test-list-box>
                          :first-child-class <test-push-button-pane>
                          :name "fixed and non-fixed"
                          :spacing spacing)
  (test-three-child-layout class <test-list-box>
                          :first-child-class <test-push-button-pane>
                          :name "centered"
                          :x-alignment :|center|
                          :y-alignment :|center|)
  (test-three-child-layout class <test-list-box>
                          :first-child-class <test-push-button-pane>
                          :name "right-aligned"
                          :x-alignment :|right|
                          :y-alignment :|bottom|))

(defmethod test-nested-layouts
    ((outer-class <class>) (inner-class <class>) &key (spacing 10)) (declare (dylan-results))
  (let ((buttons1 (vector (make-test-pane <test-push-button-pane>)
                        (make-test-pane <test-push-button-pane>)
                        (make-test-pane <test-push-button-pane>)))))
  (let ((buttons2 (vector (make-test-pane <test-push-button-pane>)
                        (make-test-pane <test-push-button-pane>)
                        (make-test-pane <test-push-button-pane>)))))
  (let ((column1 (make-test-pane inner-class :children buttons1))))
  (let ((column2 (make-test-pane inner-class :children buttons2))))
  (let ((pane (make-test-pane outer-class :children (vector column1 column2)
                  :spacing spacing))))
  (let ((name (gadget-class-name outer-class))))
  (check-layout-pane-layout pane (concatenate "nested " name)
                           :spacing spacing))

(define-test test-<column-layout>
  (test-box-pane-layout <column-layout>)
  (test-nested-layouts <column-layout> <row-layout>)
  (test-multiple-child-layout-manipulation <column-layout>)
  (test-layout-child-resizing <column-layout>))

(define-test test-<row-layout>
  (test-box-pane-layout <row-layout>)
  (test-nested-layouts <row-layout> <column-layout>)
  (test-multiple-child-layout-manipulation <row-layout>)
  (test-layout-child-resizing <row-layout>))


;/ Button box layout tests

(defmethod test-button-box
    ((class <class>) &key (items (list "red" "green" "blue"))) (declare (dylan-results))
  (let ((name (gadget-class-name class))))
  (let ((box (make-test-pane class :items items :spacing 0))))
  (let ((layout (sheet-child box))))
  (check-layout-pane-layout layout name))

(define-test button-box-layouts-test
  (test-button-box <push-box>)
  (test-button-box <radio-box>)
  (test-button-box <check-box>))


;/ Layout manipulation tests

(defmethod test-single-child-layout-manipulation ((class <class>)) (declare (dylan-results))
  (let ((class-name (gadget-class-name class))))
  (let ((button1 (make-test-pane <test-push-button-pane>))))
  (let ((layout (make-test-pane class :child button1))))
  (check-equal (concatenate class-name " child's initial parent")
              (sheet-parent button1) layout)
  (let ((button2 (make-test-pane <test-radio-button-pane>))))
  (replace-child layout button1 button2)
  (check-equal (concatenate class-name " replace-child old child unparented")
              (sheet-parent button1) nil)
  (check-equal (concatenate class-name " replace-child new child's parent")
              (sheet-parent button2) layout)
  (let ((button3 (make-test-pane <test-check-button-pane>))))
  (setf (sheet-child layout) button3)
  (let ((button4 (make-test-pane <test-push-button-pane>))))
  (remove-child layout button3)
  (add-child layout button4)
  (check-equal (concatenate class-name " removed child unparented")
              (sheet-parent button3) nil)
  (check-equal (concatenate class-name " added child parent")
              (sheet-parent button4) layout))

(defmethod test-multiple-child-layout-manipulation
    ((class <class>) &rest class-args) (declare (dylan-results))
  (let ((class-name (gadget-class-name class))))
  (let ((button1 (make-test-pane <test-push-button-pane>))))
  (let ((layout (apply make-test-pane class :children (vector button1) class-args))))
  (check-equal (concatenate class-name " child's initial parent")
              (sheet-parent button1) layout)
  (let ((button2 (make-test-pane <test-radio-button-pane>))))
  (replace-child layout button1 button2)
  (check-equal (concatenate class-name " replace-child old child unparented")
              (sheet-parent button1) nil)
  (check-equal (concatenate class-name " replace-child new child's parent")
              (sheet-parent button2) layout)
  (let ((button3 (make-test-pane <test-check-button-pane>))))
  (setf (sheet-children layout) (vector button3))
  (let ((button4 (make-test-pane <test-push-button-pane>))))
  (add-child layout button4)
  (check-equal (concatenate class-name " add-child old child still parented")
              (sheet-parent button3) layout)
  (check-equal (concatenate class-name " add-child new child's parent")
              (sheet-parent button4) layout)
  (check-equal (concatenate class-name " add-child updates parent's children")
              (sheet-children layout) (vector button3 button4))
  (remove-child layout button3)
  (check-equal (concatenate class-name " removed child unparented")
              (sheet-parent button3) nil))

(define-test layout-manipulation-test
  (test-single-child-layout-manipulation <spacing-pane>)
  (test-single-child-layout-manipulation <border-pane>)
  (test-single-child-layout-manipulation <test-viewport>))


;/ Layout resizing

(defmethod test-layout-child-resizing
    ((class <class>) &rest args) (declare (dylan-results))
  (let ((gadget-name (gadget-class-name class))))
  (let ((child-1 (make-test-pane <push-button> :label "Child 1"))))
  (let ((sub-layout (make-test-pane <column-layout> :children (vector child-1)))))
  (let ((layout (apply make-test-pane class
            :child sub-layout :contents (vector (vector sub-layout))
            args))))
  (check-layout-pane-layout layout
                           (concatenate "Before resizing " gadget-name))
  (let ((child-2 (make-test-pane <push-button> :label "Child 2"))))
  (setf (sheet-children sub-layout) (vector child-1 child-2))
  (relayout-parent sub-layout)
  (check-layout-pane-layout layout
                           (concatenate "After resizing " gadget-name)))

(define-test layout-resizing-test
    :expected-to-fail-reason "https://github.com/dylan-lang/opendylan/issues/1295"
  (test-layout-child-resizing <spacing-pane>)
  (test-layout-child-resizing <border-pane>)
  (test-layout-child-resizing <viewport>))


;/ Define the layout test suite

(define-suite duim-layouts-suite
  test button-box-layouts-test
  test top-level-sheet-layouts-test
  test layout-manipulation-test
  test layout-resizing-test)
