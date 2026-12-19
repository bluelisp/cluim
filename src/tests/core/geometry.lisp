;;; Module:       duim-test-suite
;;; Synopsis:     DUIM test suite
;;; Author:       Andy Armstrong, Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.reference-tests)

;/ Geometry tests

(defmethod make-test-instance
    ((class (eql 'point)))
  (make-point 10 20))

(defun test-$largest-coordinate ()
  (check-true "$largest-coordinate is an integer" (integerp +largest-coordinate+))
  (check-true "$smallest-coordinate < $largest-coordinate"
             (< +smallest-coordinate+ +largest-coordinate+))
  (check-true "$largest-coordinate > 10000"
             (> +largest-coordinate+ 10000)))

(defun test-$smallest-coordinate ()
  (check-true "$smallest-coordinate is an integer" (integerp +smallest-coordinate+))
  (check-true "$smallest-coordinate < -10000"
             (< +smallest-coordinate+ -10000)))


;/ Function tests

(defun test-do-coordinates ()
  ;---*** Fill this in...
  (let ((pairs nil))
    (check-equal "do-coordinates returns no values"
                 (multiple-value-list
                  (do-coordinates (lambda (x y) (push (list x y) pairs)) '(0 2 4 6)))
                 nil)
    (check-equal "coordinate order" (nreverse pairs) '((0 2) (4 6)))))

(defun test-do-endpoint-coordinates ()
  ;---*** Fill this in...
  (let ((segments nil))
    (check-equal "do-endpoint-coordinates returns no values"
                 (multiple-value-list
                  (do-endpoint-coordinates (lambda (&rest segment) (push segment segments))
                                           '(0 1 2 3 4 5 6 7)))
                 nil)
    (check-equal "endpoint order" (nreverse segments) '((0 1 2 3) (4 5 6 7)))))

(defun test-fix-coordinate ()
  ;---*** Fill this in...
  (loop for (input expected) in '((-7/4 -1) (0 0) (3.75d0 3)) do
    (check-true "truncate toward zero to one integer"
                (equal (multiple-value-list (fix-coordinate input)) (list expected)))))

(defun test-bounding-box ()
  ;---*** Fill this in...
  (let ((into (make-bounding-box 1 2 3 4)))
    (check-true "fresh point bounds are a box"
                (typep (bounding-box (make-test-instance 'point)) 'bounding-box))
    (check-true "reuse destination" (eq into (bounding-box (make-test-instance 'point) :into into)))
    (check-equal "point bounds" (multiple-value-list (box-edges into)) '(10 20 11 21))))

(defun test-bounding-box? ()
  ;---*** Fill this in...
  (check-true "bounding-box? returns true for a box"
              (eq t (bounding-box-p (make-test-instance 'bounding-box))))
  (check-false "points are not boxes" (bounding-box-p (make-test-instance 'point))))

(defun test-box-edges ()
  ;---*** Fill this in...
  (dolist (operation '(box-edges set-box-edges box-position set-box-position box-size set-box-size))
    (check-true (format nil "~A is an open generic" operation)
                (typep (fdefinition operation) 'generic-function)))
  (check-equal "four edges" (multiple-value-list (box-edges (make-test-instance 'bounding-box)))
               '(0 0 100 100)))

(defun test-set-box-edges ()
  ;---*** Fill this in...
  (let ((box (make-bounding-box 1 2 3 4)))
    (check-true "mutate box" (eq box (set-box-edges box 2 3 5 7)))))

(defun test-box-position ()
  ;---*** Fill this in...
  (check-equal "position" (multiple-value-list (box-position (make-bounding-box -3 2 1 4))) '(-3 2)))

(defun test-set-box-position ()
  ;---*** Fill this in...
  (let ((box (set-box-position (make-test-instance 'bounding-box) -5 7)))
    (check-equal "shifted edges" (multiple-value-list (box-edges box)) '(-5 7 95 107))))

(defun test-box-size ()
  ;---*** Fill this in...
  (check-equal "size" (multiple-value-list (box-size (make-bounding-box -3 2 1 4))) '(4 2)))

(defun test-set-box-size ()
  ;---*** Fill this in...
  (let ((box (set-box-size (make-test-instance 'bounding-box) 0 0)))
    (check-true "collapse box" (region-empty-p box))))

(defun test-box-left ()
  ;---*** Fill this in...
  (check-equal "left" (box-left (make-bounding-box 5 7 -3 -9)) -3))

(defun test-box-top ()
  ;---*** Fill this in...
  (check-equal "top" (box-top (make-bounding-box 5 7 -3 -9)) -9))

(defun test-box-right ()
  ;---*** Fill this in...
  (check-equal "right" (box-right (make-bounding-box 5 7 -3 -9)) 5))

(defun test-box-bottom ()
  ;---*** Fill this in...
  (check-equal "bottom" (box-bottom (make-bounding-box 5 7 -3 -9)) 7))

(defun test-box-height ()
  ;---*** Fill this in...
  (check-equal "height" (box-height (make-bounding-box 5 7 -3 -9)) 16))

(defun test-box-width ()
  ;---*** Fill this in...
  (check-equal "width" (box-width (make-bounding-box 5 7 -3 -9)) 8))

(defun test-make-bounding-box ()
  ;---*** Fill this in...
  (let ((box (make-bounding-box -3/2 0.25d0 5/2 4.5d0)))
    (check-true "real corners produce a bounding box" (typep box 'bounding-box))
    (check-true "integer edges enclose real corners"
                (equal (multiple-value-list (box-edges box)) '(-2 0 3 5))))
  (check-equal "reversed corners" (make-bounding-box 5 7 -3 -9) (make-bounding-box -3 -9 5 7)))


;/ Tests
(defun coordinates-test ()
  (let ((x-count 0)
        (y-count 0))
    (do-coordinates (lambda (x y)
                      (incf x-count x)
                      (incf y-count y))
                    (vector 10 100
                            90 200))
    (check-true "do-coordinates in x" (equal x-count 100))
    (check-true "do-coordinates in y" (equal y-count 300)))
  (let ((top-count 0)
        (left-count 0)
        (bottom-count 0)
        (right-count 0))
    (do-endpoint-coordinates
      (lambda (left top right bottom)
        (incf left-count left)
        (incf top-count top)
        (incf right-count right)
        (incf bottom-count bottom))
      (vector 10 100
              150 300
              90 200
              250 400))
    (check-true "do-endpoint-coordinates for left" (equal left-count 100))
    (check-true "do-endpoint-coordinates for top" (equal top-count 300))
    (check-true "do-endpoint-coordinates for right" (equal right-count 400))
    (check-true "do-endpoint-coordinates for bottom" (equal bottom-count 700))))


;/ Geometry class tests

(defmethod make-test-instance
    ((class (eql 'bounding-box)))
  (make-bounding-box 0 0 100 100))

(defmethod make-test-instance
    ((class (eql 'standard-point)))
  (make-point 100 150))

(defmethod make-test-instance
    ((class (eql 'reflection-underspecified)))
  (make-condition 'reflection-underspecified :points (list)))

(defmethod make-test-instance
    ((class (eql 'singular-transform)))
  (make-condition 'singular-transform :transform (make-transform 0 0 0 0 0 0)))

(defmethod make-test-instance
    ((class (eql 'transform-underspecified)))
  (make-condition 'transform-underspecified :points (list)))

;; Check the declared class relationship as well as the factory's result:
;; a concrete subclass alone could implement both unrelated protocols.
(defun check-geometry-instance (class superclass)
  (check-true (format nil "~A is a subclass of ~A" class superclass)
              (subtypep class superclass))
  (let ((instance (make-test-instance class)))
    (check-true (format nil "constructor for ~A" class) (typep instance class))
    instance))

(defun test-<bounding-box> ()
  (check-geometry-instance 'bounding-box 'region)
  (let ((box (make-bounding-box 50 100 150 300)))
    (check-true "bounding-box?(box)" (bounding-box-p box))
    (check-false "bounding-box?(100)" (bounding-box-p 100))
    (check-equal "box-left" (box-left box) 50)
    (check-equal "box-top" (box-top box) 100)
    (check-equal "box-right" (box-right box) 150)
    (check-equal "box-bottom" (box-bottom box) 300)
    (check-equal "box-width" (box-width box) 100)
    (check-equal "box-height" (box-height box) 200)
    (multiple-value-bind (x y) (box-position box)
      (check-equal "box-position x" x 50)
      (check-equal "box-position y" y 100))
    (multiple-value-bind (left top right bottom) (box-edges box)
      (check-equal "box-edges left" left 50)
      (check-equal "box-edges top" top 100)
      (check-equal "box-edges right" right 150)
      (check-equal "box-edges bottom" bottom 300))
    (check-true "set-box-size returns the box" (eq box (set-box-size box 400 450)))
    (check-equal "set-box-size keeps old left" (box-left box) 50)
    (check-equal "set-box-size keeps old top" (box-top box) 100)
    (check-equal "set-box-size new width" (box-width box) 400)
    (check-equal "set-box-size new height" (box-height box) 450)
    (check-true "set-box-position returns the box" (eq box (set-box-position box 0 50)))
    (check-equal "set-box-position new left" (box-left box) 0)
    (check-equal "set-box-position new top" (box-top box) 50)
    (check-equal "set-box-position keeps old width" (box-width box) 400)
    (check-equal "set-box-position keeps old height" (box-height box) 450)
    (check-true "set-box-edges returns the box" (eq box (set-box-edges box 100 150 200 400)))
    (check-equal "set-box-edges box-left" (box-left box) 100)
    (check-equal "set-box-edges box-top" (box-top box) 150)
    (check-equal "set-box-edges box-right" (box-right box) 200)
    (check-equal "set-box-edges box-bottom" (box-bottom box) 400)
    (let ((new-box (bounding-box box)))
      (check-false "bounding-box creates a new box" (eq new-box box))
      (check-equal "bounding-box creates identical box" new-box box))))

(defun test-<area> ()
  ;---*** Fill this in...
  (check-true "area is a region" (subtypep 'area 'region))
  (check-true "rectangle area" (area-p (make-rectangle 0 0 1 1))))

(defun test-<path> ()
  ;---*** Fill this in...
  (check-true "path is a region" (subtypep 'path 'region))
  (check-true "line path" (path-p (make-line 0 0 1 1))))

(defun test-<point> ()
  ;---*** Fill this in...
  (check-equal "point position" (multiple-value-list (point-position (check-geometry-instance 'point 'region)))
               '(10 20)))

(defun test-<region-set> ()
  ;---*** Fill this in...
  (check-true "region-set is a region" (subtypep 'region-set 'region))
  (check-true "disjoint points" (region-set-p (region-union (make-point 1 2) (make-point 2 1)))))

(defun test-<region> ()
  ;---*** Fill this in...
  (check-true "everywhere is a region" (typep +everywhere+ 'region))
  (check-true "nowhere is a region" (typep +nowhere+ 'region))
  (check-true "point region" (region-p (make-test-instance 'point))))

(defun test-<standard-point> ()
  ;---*** Fill this in...
  (let ((point (check-geometry-instance 'standard-point 'point)))
    (check-equal "standard point coordinates" (multiple-value-list (point-position point)) '(100 150))))

(defun test-<singular-transform> ()
  ;---*** Fill this in...
  (let* ((condition (check-geometry-instance 'singular-transform 'transform-error))
         (tr (singular-transform-transform condition)))
    (check-true "singular inverse"
                (handler-case (progn (invert-transform tr) nil)
                  (singular-transform (c) (eq tr (singular-transform-transform c)))))))

(defun test-<transform-error> ()
  ;---*** Fill this in...
  (check-true "transform errors are errors" (subtypep 'transform-error 'error))
  (dolist (class '(reflection-underspecified transform-underspecified))
    (let ((condition (make-test-instance class)))
      (check-true "transform error" (typep condition 'transform-error))
      (check-false "empty points" (transform-error-points condition)))))

(defun test-<transform> ()
  ;---*** Fill this in...
  (check-true "affine constructor" (typep (make-transform 1 2 3 4 5 6) 'transform))
  (check-true "translation" (transform-p (make-translation-transform -1 1))))

(defun test-<polygon> ()
  ;---*** Fill this in...
  (let ((shape (check-geometry-instance 'polygon 'area)))
    (check-equal "no vertices" (length (polygon-points shape)) 0)
    (check-true "empty vertex sequence" (region-empty-p shape)))
  (check-true "triangle" (polygon-p (make-polygon #(0 0 1 0 0 1)))))

(defun test-<line> ()
  ;---*** Fill this in...
  (let ((shape (check-geometry-instance 'line 'path)))
    (check-equal "start" (line-start-point shape) (make-point 0 0))
    (check-equal "end" (line-end-point shape) (make-point 100 100)))
  (check-true "line" (line-p (make-line 0 0 1 1))))

(defun test-<elliptical-arc> ()
  ;---*** Fill this in...
  (let ((shape (check-geometry-instance 'elliptical-arc 'path)))
    (check-equal "center" (multiple-value-list (ellipse-center-position shape)) '(100 100))
    (check-equal "radius vectors" (multiple-value-list (ellipse-radii shape)) '(100 100 100 100))
    (check-true "parallel radii give an empty region" (region-empty-p shape)))
  (check-true "arc" (elliptical-arc-p (make-elliptical-arc 0 0 2 0 0 1))))

(defun test-<rectangle> ()
  ;---*** Fill this in...
  (let ((shape (check-geometry-instance 'rectangle 'area)))
    (check-equal "minimum" (rectangle-min-point shape) (make-point 0 0))
    (check-equal "maximum" (rectangle-max-point shape) (make-point 100 100)))
  (check-true "rectangle" (rectangle-p (make-rectangle 0 0 3 1))))

(defun test-<ellipse> ()
  ;---*** Fill this in...
  (let ((shape (check-geometry-instance 'ellipse 'area)))
    (check-equal "center" (multiple-value-list (ellipse-center-position shape)) '(100 100))
    (check-equal "radius vectors" (multiple-value-list (ellipse-radii shape)) '(100 100 100 100))
    (check-true "parallel radii give an empty region" (region-empty-p shape)))
  (check-true "ellipse" (ellipse-p (make-ellipse 0 0 2 0 0 1))))

(defun test-<polyline> ()
  ;---*** Fill this in...
  (let ((shape (check-geometry-instance 'polyline 'path)))
    (check-equal "no vertices" (length (polygon-points shape)) 0)
    (check-true "empty vertex sequence" (region-empty-p shape)))
  (check-true "polyline" (polyline-p (make-polyline #(0 0 1 0 0 1)))))


;/ Install the geometry test suite

(defun duim-geometry-suite ()
  (test-$largest-coordinate)
  (test-$smallest-coordinate)
  (test-do-coordinates)
  (test-do-endpoint-coordinates)
  (test-fix-coordinate)
  (test-bounding-box)
  (test-bounding-box?)
  (test-box-edges)
  (test-set-box-edges)
  (test-box-position)
  (test-set-box-position)
  (test-box-size)
  (test-set-box-size)
  (test-box-left)
  (test-box-top)
  (test-box-right)
  (test-box-bottom)
  (test-box-height)
  (test-box-width)
  (test-make-bounding-box)
  (coordinates-test)
  (test-<bounding-box>)
  (test-<area>)
  (test-<path>)
  (test-<point>)
  (test-<region-set>)
  (test-<region>)
  (test-<standard-point>)
  (test-<singular-transform>)
  (test-<transform-error>)
  (test-<transform>)
  (test-<polygon>)
  (test-<line>)
  (test-<elliptical-arc>)
  (test-<rectangle>)
  (test-<ellipse>)
  (test-<polyline>))
