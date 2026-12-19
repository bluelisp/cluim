;;; Module:       duim-test-suite
;;; Synopsis:     DUIM test suite
;;; Author:       Andy Armstrong, Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Geometry tests

(defmethod make-test-instance
    ((class (eql <point>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <point>)))
  (make <point> :x 10 :y 20))

(define-test test-$largest-coordinate
  (check-true "$smallest-coordinate < $largest-coordinate"
             (< $smallest-coordinate $largest-coordinate))
  (check-true "$largest-coordinate > 10000"
             (> $largest-coordinate 10000)))

(define-test test-$smallest-coordinate
  (check-true "$smallest-coordinate < -10000"
             (< $smallest-coordinate -10000)))


;/ Function tests

(define-test test-do-coordinates
  ;---*** Fill this in...
)

(define-test test-do-endpoint-coordinates
  ;---*** Fill this in...
)

(define-test test-fix-coordinate
  ;---*** Fill this in...
)

(define-test test-bounding-box
  ;---*** Fill this in...
)

(define-test test-bounding-box?
  ;---*** Fill this in...
)

(define-test test-box-edges
  ;---*** Fill this in...
)

(define-test test-set-box-edges
  ;---*** Fill this in...
)

(define-test test-box-position
  ;---*** Fill this in...
)

(define-test test-set-box-position
  ;---*** Fill this in...
)

(define-test test-box-size
  ;---*** Fill this in...
)

(define-test test-set-box-size
  ;---*** Fill this in...
)

(define-test test-box-left
  ;---*** Fill this in...
)

(define-test test-box-top
  ;---*** Fill this in...
)

(define-test test-box-right
  ;---*** Fill this in...
)

(define-test test-box-bottom
  ;---*** Fill this in...
)

(define-test test-box-height
  ;---*** Fill this in...
)

(define-test test-box-width
  ;---*** Fill this in...
)

(define-test test-make-bounding-box
  ;---*** Fill this in...
)


;/ Tests
(define-test coordinates-test
  (let ((x-count 0)))
  (let ((y-count 0)))
  (do-coordinates (lambda (x y)
                   (setf x-count (+ x-count x))
                   (setf y-count (+ y-count y)))
                 (vector 10 100
                        90 200))
  (check-true "do-coordinates in x" (equal x-count 100))
  (check-true "do-coordinates in y" (equal y-count 300))
  (let ((top-count 0)))
  (let ((left-count 0)))
  (let ((bottom-count 0)))
  (let ((right-count 0)))
  (do-endpoint-coordinates
    (lambda (left top right bottom)
       (setf left-count (+ left-count left))
       (setf top-count (+ top-count top))
       (setf right-count (+ right-count right))
       (setf bottom-count (+ bottom-count bottom)))
     (vector 10 100
            150 300
            90 200
            250 400))
  (check-true "do-endpoint-coordinates for left" (equal left-count 100))
  (check-true "do-endpoint-coordinates for top" (equal top-count 300))
  (check-true "do-endpoint-coordinates for right" (equal right-count 400))
  (check-true "do-endpoint-coordinates for bottom" (equal bottom-count 700)))


;/ Geometry class tests

(defmethod make-test-instance
    ((class (eql <bounding-box>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (box <bounding-box>)))
  (make <bounding-box> :left 0 :top 0 :right 100 :bottom 100))

(defmethod make-test-instance
    ((class (eql <standard-point>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (box <standard-point>)))
  (make <standard-point> :x 100 :y 150))

(defmethod make-test-instance
    ((class (eql <reflection-underspecified>))) (declare (dylan-modifiers sideways))
 (declare (dylan-results (instance <reflection-underspecified>)))
  (make <reflection-underspecified> :points (list)))

(defmethod make-test-instance
    ((class (eql <singular-transform>))) (declare (dylan-modifiers sideways)) (declare (dylan-results (instance <singular-transform>)))
  (make <singular-transform> :transform (make-transform 0 0 0 0 0 0)))

(defmethod make-test-instance
    ((class (eql <transform-underspecified>))) (declare (dylan-modifiers sideways))
 (declare (dylan-results (instance <transform-underspecified>)))
  (make <transform-underspecified> :points (list)))

(define-test test-<bounding-box>
  (let ((box (make-bounding-box 50 100 150 300))))
  (check-true "bounding-box?(box)" (bounding-box? box))
  (check-false "bounding-box?(100)" (bounding-box? 100))
  (check-equal "box-left" (box-left box) 50)
  (check-equal "box-top" (box-top box) 100)
  (check-equal "box-right" (box-right box) 150)
  (check-equal "box-bottom" (box-bottom box) 300)
  (check-equal "box-width" (box-width box) 100)
  (check-equal "box-height" (box-height box) 200)
  (multiple-value-bind (x y) (box-position box))
  (check-equal "box-position x" x 50)
  (check-equal "box-position y" y 100)
  (multiple-value-bind (left top right bottom) (box-edges box))
  (check-equal "box-edges left" left 50)
  (check-equal "box-edges top" top 100)
  (check-equal "box-edges right" right 150)
  (check-equal "box-edges bottom" bottom 300)
  (set-box-size box 400 450)
  (check-equal "set-box-size keeps old left" (box-left box) 50)
  (check-equal "set-box-size keeps old top" (box-top box) 100)
  (check-equal "set-box-size new width" (box-width box) 400)
  (check-equal "set-box-size new height" (box-height box) 450)
  (set-box-position box 0 50)
  (check-equal "set-box-position new left" (box-left box) 0)
  (check-equal "set-box-position new top" (box-top box) 50)
  (check-equal "set-box-position keeps old width" (box-width box) 400)
  (check-equal "set-box-position keeps old height" (box-height box) 450)
  (set-box-edges box 100 150 200 400)
  (check-equal "set-box-edges box-left" (box-left box) 100)
  (check-equal "set-box-edges box-top" (box-top box) 150)
  (check-equal "set-box-edges box-right" (box-right box) 200)
  (check-equal "set-box-edges box-bottom" (box-bottom box) 400)
  (let ((new-box (bounding-box box))))
  (check-false "bounding-box creates a new box" (eq new-box box))
  (check-equal "bounding-box creates identical box" new-box box))

(define-test test-<area>
  ;---*** Fill this in...
)

(define-test test-<path>
  ;---*** Fill this in...
)

(define-test test-<point>
  ;---*** Fill this in...
)

(define-test test-<region-set>
  ;---*** Fill this in...
)

(define-test test-<region>
  ;---*** Fill this in...
)

(define-test test-<standard-point>
  ;---*** Fill this in...
)

(define-test test-<singular-transform>
  ;---*** Fill this in...
)

(define-test test-<transform-error>
  ;---*** Fill this in...
)

(define-test test-<transform>
  ;---*** Fill this in...
)

(define-test test-<polygon>
  ;---*** Fill this in...
)

(define-test test-<line>
  ;---*** Fill this in...
)

(define-test test-<elliptical-arc>
  ;---*** Fill this in...
)

(define-test test-<rectangle>
  ;---*** Fill this in...
)

(define-test test-<ellipse>
  ;---*** Fill this in...
)

(define-test test-<polyline>
  ;---*** Fill this in...
)


;/ Install the geometry test suite

(define-suite duim-geometry-suite
  test coordinates-test)
