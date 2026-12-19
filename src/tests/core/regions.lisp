;;; Module:       duim-test-suite
;;; Synopsis:     DUIM test suite
;;; Author:       Andy Armstrong, Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.reference-tests)

;/ Region constant tests

(defun test-$everywhere ()
  (check-false "$everywhere is not empty" (region-empty-p +everywhere+)))

(defun test-$nowhere ()
  (check-true "$nowhere is empty" (region-empty-p +nowhere+)))


;/ Region tests

(defmethod printable-value ((point point))
  (vector "POINT" (point-x point) (point-y point)))

(defmethod printable-value ((line line))
  (multiple-value-bind (x1 y1) (point-position (line-start-point line))
    (multiple-value-bind (x2 y2) (point-position (line-end-point line))
      (vector "LINE" x1 y1 x2 y2))))

(defmethod printable-value ((rectangle rectangle))
  (multiple-value-bind (left top right bottom) (rectangle-edges rectangle)
    (vector "RECTANGLE" left top right bottom)))

(defparameter *regions-for-region-equal-tests* (list +nowhere+
         +everywhere+
         (make-point 0 0)
         (make-point 1 1)
         (make-line 0 0 10 10)
         (make-line 10 10 20 20)
         (make-rectangle 0 0 10 10)
         (make-rectangle 10 10 20 20)
         (make-polygon (vector 0 0 10 10 20 20 30 30 0 0))
         (make-polygon (vector 0 0 10 10 20 20 30 30 40 40 0 0))
         (make-ellipse 20 20 10 0 0 10)
         (make-ellipse 20 20 20 0 0 10)))

(defun region-equal-test ()
  (loop for region1 in *regions-for-region-equal-tests* do
    (loop for region2 in *regions-for-region-equal-tests* do
      (let ((name (format nil "~S = ~S?"
                          (printable-value region1)
                          (printable-value region2))))
        (check-equal name (region-equal region1 region2) (eq region1 region2))))))

; region, position, expected result
(defparameter *regions-for-region-contains-position-tests* (list (list +nowhere+ (make-point 0 0) nil)
         (list +nowhere+ (make-point 5 5) nil)
         (list +everywhere+ (make-point 0 0) t)
         (list +everywhere+ (make-point 5 5) t)
         (list (make-point 0 0) (make-point 0 0) t)
         (list (make-point 0 0) (make-point 5 5) nil)
         (list (make-line 0 0 10 10) (make-point 0 0) t)
         (list (make-line 0 0 10 10) (make-point 5 5) t)
         (list (make-line 0 0 10 10) (make-point 10 10) t)
         (list (make-line 5 0 5 10) (make-point 0 0) nil)
         (list (make-line 5 0 5 10) (make-point 5 5) t)
         (list (make-rectangle 0 0 10 10) (make-point 0 0) t)
         (list (make-rectangle 0 0 10 10) (make-point 5 5) t)
         (list (make-rectangle 0 0 10 10) (make-point 10 10) t)
         (list (make-rectangle 0 0 10 10) (make-point 20 20) nil)
         (list (make-rectangle 10 10 20 20) (make-point 5 5) nil)
         (list (make-rectangle 10 10 20 20) (make-point 10 10) t)))

(defun region-contains-position-test ()
  (loop for (region point expected) in *regions-for-region-contains-position-tests* do
    (let ((result (region-contains-position-p region (point-x point) (point-y point)))
          (name (format nil "~S ~A point ~S"
                        (printable-value region)
                        (if expected "contains" "does not contain")
                        (printable-value point))))
      (check-equal name result expected))))

(defparameter *regions-for-region-contains-region-tests* (list (list +nowhere+ +everywhere+ nil t)
         (list +nowhere+ (make-point 0 0) nil t)
         (list +everywhere+ (make-point 0 0) t nil)
         (list (make-point 0 0) (make-point 1 1) nil nil)
         (list (make-point 0 0) (make-line 0 0 10 10) nil t)
         (list (make-point 5 5) (make-line 0 0 10 10) nil t)
         (list (make-point 5 5) (make-line 5 0 5 10) nil t)
         (list +nowhere+ (make-line 0 0 10 10) nil t)
         (list +everywhere+ (make-line 0 0 10 10) t nil)
         (list (make-line 0 0 10 10) (make-line 10 10 20 20) nil nil)
         (list (make-rectangle 0 0 10 10) (make-point 0 0) t nil)
         (list (make-rectangle 0 0 10 10) (make-point 1 1) t nil)
         (list (make-rectangle 0 0 10 10) (make-line 0 0 10 10) t nil)
         (list (make-rectangle 0 0 10 10) (make-rectangle 2 3 6 7) t nil)
         (list (make-rectangle 0 0 10 10) (make-rectangle 10 10 20 20) nil nil)))

(defun region-contains-region-test ()
  (flet ((check-direction (outer inner expected)
           (let ((result (region-contains-region-p outer inner))
                 (name (format nil "~S ~A ~S"
                               (printable-value outer)
                               (if expected "contains" "does not contain")
                               (printable-value inner))))
             (check-equal name result expected))))
    (loop for (region1 region2 expected1 expected2) in *regions-for-region-contains-region-tests* do
      (check-direction region1 region2 expected1)
      (check-direction region2 region1 expected2))))


; region1, region2, 1-contains-2, 2-contains-1
; region1, region2, expected result
(defparameter *regions-for-region-intersects-region-tests* (list (list (make-point 0 0) (make-point 1 1) nil)
         (list (make-point 0 0) (make-point 5 5) nil)
         (list (make-point 0 0) (make-line 0 0 10 10) t)
         (list (make-point 5 5) (make-line 0 0 10 10) t)
         (list (make-point 5 5) (make-line 5 0 5 10) t)
         (list (make-line 0 0 10 10) (make-line 10 10 20 20) t)
         (list (make-rectangle 0 0 10 10) (make-point 0 0) t)
         (list (make-rectangle 0 0 10 10) (make-point 1 1) t)
         (list (make-rectangle 0 0 10 10) (make-line 0 0 10 10) t)
         (list (make-rectangle 0 10 20 20) (make-line 0 0 20 30) t)
         (list (make-rectangle 0 0 10 10) (make-rectangle 2 3 6 7) t)
         (list (make-rectangle 0 0 10 10) (make-rectangle 20 20 30 30) nil)
         (list (make-rectangle 0 0 10 10) (make-rectangle 10 10 20 20) t)))

(defun region-intersects-region-test ()
  (loop for (region1 region2 expected) in *regions-for-region-intersects-region-tests* do
    (check-equal (format nil "intersects?(~S, ~S)"
                                 (printable-value region1)
                                 (printable-value region2))
                (region-intersects-region-p region1 region2)
                expected)
    (check-equal (format nil "intersects?(~S, ~S)"
                                 (printable-value region2)
                                 (printable-value region1))
                (region-intersects-region-p region2 region1)
                expected)
    (check-true (format nil "~S intersects $everywhere"
                                (printable-value region1))
               (region-intersects-region-p region1 +everywhere+))
    (check-false (format nil "~S doesn't intersect $nowhere"
                                 (printable-value region1))
                (region-intersects-region-p region1 +nowhere+))))


;/ LTRB test harness

(defmethod printable-value ((box bounding-box))
  (multiple-value-bind (left top right bottom) (box-edges box)
    (vector (floor left) (floor top) (floor right) (floor bottom))))

(defmethod printable-value ((sequence sequence))
  (map 'vector #'printable-value sequence))

(defmethod expected-ltrb-equals-boxes?
    (expected boxes)
  (equal expected boxes))

(defmethod expected-ltrb-equals-boxes?
    ((expected bounding-box) (boxes sequence))
  (and (= (length boxes) 1) (region-equal (elt boxes 0) expected)))

; This method has to allow for the boxes to be in a different order
(defmethod expected-ltrb-equals-boxes?
    ((expected sequence) (boxes sequence))
  (and (= (length expected) (length boxes))
       (every (lambda (box)
                (find box boxes :test #'region-equal))
              expected)))

(defmethod ltrb-transform-result
    ((transform transform) value)
  value)

(defmethod ltrb-transform-result
    ((transform transform) (box bounding-box))
  (transform-region transform box))

(defmethod ltrb-transform-result
    ((transform transform) (value sequence))
  (map 'vector (lambda (item) (ltrb-transform-result transform item)) value))

(defun ltrb-apply-with-transformed-box
    (function transform
     l1 t1 r1 b1 l2 t2 r2 b2
     expected)
  (let* ((box1 (make-bounding-box l1 t1 r1 b1))
         (box2 (make-bounding-box l2 t2 r2 b2))
         (tbox1 (transform-region transform box1))
         (tbox2 (transform-region transform box2))
         (transformed-expected (and expected
                                    (ltrb-transform-result transform expected))))
    (multiple-value-call function (box-edges tbox1) (box-edges tbox2) transformed-expected)))

(defun ltrb-apply-function (transform function test)
  (apply #'ltrb-apply-with-transformed-box function transform test))

(defun ltrb-apply-to-x-and-y (transform function test)
  (ltrb-apply-function transform function test)
  (destructuring-bind (l1 t1 r1 b1 l2 t2 r2 b2 expected) test
    (ltrb-apply-with-transformed-box
      function transform
      l2 t2 r2 b2 l1 t1 r1 b1 expected)))

(defparameter *ltrb-transformations* (list +identity-transform+
         (make-transform 0 1 1 0 0 0)
         (make-transform -1 0 0 1 0 0)
         (make-transform 1 0 0 -1 0 0)
         (make-translation-transform 20 20)))

(defun do-ltrb-tests (function tests &key (commutative? t))
  (let ((run (if commutative? #'ltrb-apply-to-x-and-y #'ltrb-apply-function)))
    (dolist (test tests)
      (dolist (transform *ltrb-transformations*)
        (funcall run transform function test)))))


;/ <or-result>
;/ An object that has a number of equally valid test results

(defclass or-result ()
  ((values :reader or-values :initarg :values)))

(defun or-result (&rest values)
  (make-instance 'or-result :values values))

(defmethod printable-value ((value or-result))
  (format nil "OR ~S"
          (map 'vector #'printable-value (or-values value))))

(defmethod expected-ltrb-equals-boxes?
    ((expected or-result) boxes)
  (some (lambda (or-value)
          (expected-ltrb-equals-boxes? or-value boxes))
        (or-values expected)))

(defmethod ltrb-transform-result
    ((transform transform) (value or-result))
  (make-instance 'or-result
                 :values (map 'vector
                              (lambda (item) (ltrb-transform-result transform item))
                              (or-values value))))


;/ ltrb tests

; note that the or-result value here is because there are two equally
; valid possible values for the difference, and the one that gets chosen
; depends on how the ltrbs are transformed. Also it is better to have
; all possible values known by the test, even if one of them is never
; returned with the current algorithm.
(defparameter *ltrb-difference-tests* (list (list 0 0 0 0 0 0 0 0
              nil)
         (list 0 0 10 10 20 20 30 30
              (make-bounding-box 0 0 10 10))
         (list -5 0 5 0 -2 -1 2 1
              (vector (make-bounding-box -5 0 -2 0)
                      (make-bounding-box 2 0 5 0)))
         (list 10 0 30 20 20 10 40 30
              (or-result (vector (make-bounding-box 10 10 20 20)
                               (make-bounding-box 10 0 30 10))
                        (vector (make-bounding-box 20 0 30 10)
                               (make-bounding-box 10 0 20 20))))))


(defmethod check-ltrb-test
    ((name string) l1 t1 r1 b1 l2 t2 r2 b2 value expected)
  (let ((args (format nil "(~D, ~D, ~D, ~D, ~D, ~D, ~D, ~D)"
                      (floor l1) (floor t1) (floor r1) (floor b1)
                      (floor l2) (floor t2) (floor r2) (floor b2))))
    (check-equal (concatenate 'string name args) value expected)))

(defmethod expected-ltrb-difference?
    (l1 t1 r1 b1 l2 t2 r2 b2 expected)
  (let ((difference (ltrb-difference l1 t1 r1 b1 l2 t2 r2 b2)))
    (check-ltrb-test "ltrb-difference" l1 t1 r1 b1 l2 t2 r2 b2
                     (expected-ltrb-equals-boxes? expected difference)
                     t)))

(defun ltrb-difference-test ()
  (do-ltrb-tests #'expected-ltrb-difference? *ltrb-difference-tests*
                :commutative? nil))

(defparameter *ltrb-equals-ltrb?-tests* (list (list 0 0 0 0 0 0 0 0 t)
         (list 100 0 0 0 0 0 0 0 nil)
         (list 0 100 0 0 0 0 0 0 nil)
         (list 0 0 100 0 0 0 0 0 nil)
         (list 0 0 0 100 0 0 0 0 nil)
         (list 0 0 0 0 100 0 0 0 nil)
         (list 0 0 0 0 0 100 0 0 nil)
         (list 0 0 0 0 0 0 100 0 nil)
         (list 0 0 0 0 0 0 0 100 nil)
         (list 100 100 200 200 100 100 200 200 t)))

(defun ltrb-equals-ltrb?-test ()
  (loop for (l1 t1 r1 b1 l2 t2 r2 b2 expected) in *ltrb-equals-ltrb?-tests* do
    (check-ltrb-test "ltrb-equals-ltrb?"
                     l1 t1 r1 b1 l2 t2 r2 b2
                     (ltrb-equals-ltrb-p l1 t1 r1 b1 l2 t2 r2 b2)
                     expected)))

(defparameter *ltrb-intersection-tests* (list (list 0 0 0 0 0 0 0 0 (make-bounding-box 0 0 0 0))
         (list 0 0 20 20 0 0 20 20
              (make-bounding-box 0 0 20 20))
         (list 0 0 40 40 10 10 30 30
              (make-bounding-box 10 10 30 30))
         (list 0 0 100 100 50 50 200 200
              (make-bounding-box 50 50 100 100))
         (list 0 0 100 100 200 200 300 300
              nil)
         (list 0 0 20 20 10 10 30 30
              (make-bounding-box 10 10 20 20))
         (list 0 10 20 30 10 0 30 20
              (make-bounding-box 10 10 20 20))
         (list 0 0 40 20 10 10 30 30
              (make-bounding-box 10 10 30 20))
         (list 0 10 40 30 10 0 30 20
              (make-bounding-box 10 10 30 20))
         (list 0 0 100 100 200 200 300 300
              nil)
         (list 0 0 100 100 100 100 200 200
              (make-bounding-box 100 100 100 100))))

(defmethod expected-ltrb-intersection?
    (l1 t1 r1 b1 l2 t2 r2 b2 expected)
  (let ((intersection (ltrb-intersection l1 t1 r1 b1 l2 t2 r2 b2)))
    (check-ltrb-test "ltrb-intersection" l1 t1 r1 b1 l2 t2 r2 b2
                     intersection expected)))

(defun ltrb-intersection-test ()
  (do-ltrb-tests #'expected-ltrb-intersection? *ltrb-intersection-tests*))

(defmethod expected-ltrb-intersects-ltrb?
    (l1 t1 r1 b1 l2 t2 r2 b2 expected)
  (let ((intersection (ltrb-intersects-ltrb-p l1 t1 r1 b1 l2 t2 r2 b2)))
    (check-ltrb-test "ltrb-intersects-ltrb?" l1 t1 r1 b1 l2 t2 r2 b2
                     intersection (not (null expected)))))

(defun ltrb-intersects-ltrb?-test ()
  (do-ltrb-tests #'expected-ltrb-intersects-ltrb? *ltrb-intersection-tests*))


(defparameter *ltrb-union-tests* (list (list 0 0 100 100 0 0 200 200
              (make-bounding-box 0 0 200 200))
         (list 0 0 100 100 100 100 200 200
              (vector (make-bounding-box 0 0 100 100)
                     (make-bounding-box 100 100 200 200)))))

(defmethod expected-ltrb-union?
    (l1 t1 r1 b1 l2 t2 r2 b2 expected-union)
  (let ((union (ltrb-union l1 t1 r1 b1 l2 t2 r2 b2)))
    (check-ltrb-test "ltrb-union" l1 t1 r1 b1 l2 t2 r2 b2
                     (expected-ltrb-equals-boxes? expected-union union)
                     t)))

(defun ltrb-union-test ()
  ;; Upstream :expected-to-fail-reason "https://github.com/dylan-lang/opendylan/issues/1295"
  (do-ltrb-tests #'expected-ltrb-union? *ltrb-union-tests*))

(defun regions-test ()
  (check-true "region-empty? on an empty region"
             (region-empty-p (make-bounding-box 0 0 0 0)))
  (check-false "region-empty? false on a non-empty region"
              (region-empty-p (make-bounding-box 0 0 100 100))))


(defun compound-region-tests ()
  (let* ((a (make-point 1 1))
         (b (make-point 2 2))
         (c (make-point 3 3))
         (pair (region-union a b))
         (three (region-union pair c))
         (cut (region-difference three pair))
         (shifted (transform-region (make-translation-transform -1 4) cut)))
    (check-equal "flattened union order" (region-set-regions three) (vector c a b))
    (check-true "difference operation survives transformation"
                (eq (region-set-function shifted) #'region-difference))
    (check-true "difference includes surviving point" (region-contains-position-p shifted 2 7))
    (check-false "difference excludes removed point" (region-contains-position-p shifted 1 6))
    (let (parts)
      (do-regions (lambda (region) (push region parts)) cut)
      (check-equal "difference retains operand order" (nreverse parts) (list three pair)))))

(defun box-set-tests ()
  (let* ((a (make-bounding-box -6 -4 -2 4))
         (b (make-bounding-box 2 -4 6 4))
         (pair (region-union a b))
         (bridge (make-bounding-box -4 -2 4 2))
         (joined (region-union pair bridge))
         (frame (make-bounding-box -6 -4 6 4)))
    (check-true "box precedes existing set" (eq bridge (aref (region-set-regions joined) 0)))
    (check-equal "transformed set bounds"
                 (multiple-value-list (box-edges (transform-region (make-translation-transform 2 3) joined)))
                 '(-4 -1 8 7))
    (check-false "gap is not covered" (region-contains-region-p pair frame))
    (check-true "joint coverage across members"
                (region-contains-region-p joined (make-bounding-box -5 -1 5 1)))
    (dolist (result (list (region-intersection pair a) (region-intersection a pair)
                          (region-difference pair b)))
      (check-true "one surviving member remains a set" (region-set-p result))
      (check-true "single member matches" (expected-ltrb-equals-boxes? a (region-set-regions result))))
    (let ((middle (region-difference frame pair)))
      (check-true "successive subtraction leaves only the gap"
                  (expected-ltrb-equals-boxes? (make-bounding-box -2 -4 2 4)
                                               (region-set-regions middle)))
      (check-equal "subtract a covering set" (region-difference pair joined) +nowhere+))
    (dolist (mode '(:x-banding :y-banding))
      (let ((bands (region-set-regions joined :normalize mode))
            (visited nil))
        (do-regions (lambda (box) (push box visited)) joined :normalize mode)
        (check-equal "normalized traversal uses cached boxes" (nreverse visited) (coerce bands 'list))
        (check-equal "union area counts overlaps once"
                     (loop for box across bands sum (* (box-width box) (box-height box))) 80)))
    (set-box-edges bridge -4 -1 4 1)
    (dolist (mode '(:x-banding :y-banding))
      (check-equal "inner edge change invalidates both band caches"
                   (loop for box across (region-set-regions joined :normalize mode)
                         sum (* (box-width box) (box-height box))) 72)))
  (let* ((empty (cluim::make-box-set))
         (line (make-bounding-box -1 2 5 2))
         (box (make-bounding-box 0 0 4 4))
         (set (cluim::make-box-set empty (cluim::make-box-set line box))))
    (check-true "empty box set" (region-empty-p empty))
    (check-equal "nested sets flatten" (region-set-regions set) (vector line box))
    (check-equal "normalization omits empty bands" (length (region-set-regions set :normalize :x-banding)) 1)
    (check-true "raw union retains protruding line" (region-contains-position-p (region-union line box) 5 2))))

(defun degenerate-geometry-tests ()
  (check-false "collapsed ellipse" (position-inside-ellipse-p 100 0 0 0 0 0))
  (check-false "collinear ellipse radii" (position-on-thick-ellipse-p 10 10 1 1 2 2))
  (check-true "wide circle stroke includes center" (position-on-thick-ellipse-p 0 0 2 0 0 2 :thickness 3))
  (check-false "empty polygon" (position-inside-polygon-p 0 0 #()))
  (check-true "wrapped angle" (angle-between-angles-p (* 4 pi) (- (/ pi 2)) (/ pi 2)))
  (check-false "angle excludes endpoint" (angle-between-angles-p pi 0 pi))
  (check-equal "cardinal endpoints do not add a pixel"
               (multiple-value-list (elliptical-arc-box 0 0 4 0 0 3 :start-angle pi :end-angle (* 3/2 pi)))
               '(-4 -3 0 0))
  (check-equal "zero matrix decomposition"
               (multiple-value-list (singular-value-decomposition-2x2 0 0 0 0)) '(0 0 0 0))
  (check-equal "rank-one decomposition"
               (nth-value 2 (singular-value-decomposition-2x2 1 2 2 4)) 0)
  (check-true "nearly singular matrix retains its negative scale"
              (minusp (nth-value 2 (singular-value-decomposition-2x2 1 1 1 (- 1 1/10000000000))))))


;/ Define the regions test suite

(defun duim-regions-suite ()
  (test-$everywhere)
  (test-$nowhere)
  (region-equal-test)
  (region-contains-position-test)
  (region-contains-region-test)
  (region-intersects-region-test)
  (ltrb-difference-test)
  (ltrb-equals-ltrb?-test)
  (ltrb-intersection-test)
  (ltrb-intersects-ltrb?-test)
  (ltrb-union-test)
  (regions-test)
  (compound-region-tests)
  (box-set-tests)
  (degenerate-geometry-tests))
