;;; Module:       duim-test-suite
;;; Synopsis:     DUIM test suite
;;; Author:       Andy Armstrong, Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Region constant tests

(define-test test-$everywhere
  (check-false "$everywhere is not empty" (region-empty? $everywhere)))

(define-test test-$nowhere
  (check-true "$nowhere is empty" (region-empty? $nowhere)))


;/ Region tests

(defmethod printable-value ((point <point>)) (declare (dylan-results value))
  (vector "POINT" (point-x point) (point-y point)))

(defmethod printable-value ((line <line>)) (declare (dylan-results value))
  (multiple-value-bind (x1 y1) (point-position (line-start-point line)))
  (multiple-value-bind (x2 y2) (point-position (line-end-point line)))
  (vector "LINE" x1 y1 x2 y2))

(defmethod printable-value ((rectangle <rectangle>)) (declare (dylan-results value))
  (multiple-value-bind (left right top bottom) (rectangle-edges rectangle))
  (vector "RECTANGLE" left right top bottom))

(defconstant *regions-for-region-equal-tests* (list $nowhere
         $everywhere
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

(define-test region-equal-test
  (loop for region1 in *regions-for-region-equal-tests* do
    (loop for region2 in *regions-for-region-equal-tests* do
      (let ((name (format-to-string "%= = %=?"
                                  (printable-value region1)
                                  (printable-value region2)))))
      (check-equal name (region-equal region1 region2) (eq region1 region2)))))

; region, position, expected result
(defconstant *regions-for-region-contains-position-tests* (list (list $nowhere (make-point 0 0) nil)
         (list $nowhere (make-point 5 5) nil)
         (list $everywhere (make-point 0 0) t)
         (list $everywhere (make-point 5 5) t)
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

(define-test region-contains-position-test
  (loop for x in *regions-for-region-contains-position-tests* do
    (let ((region (aref x 0))))
    (let ((point (aref x 1))))
    (let ((expected (aref x 2))))
    (let ((result (region-contains-position? region (point-x point) (point-y point)))))
    (let ((name (format-to-string "%= %s point %="
                                (printable-value region)
                                (dylan-case
                                  expected => "contains"
                                  otherwise => "does not contain")
                                (printable-value point)))))
    (check-equal name result expected)))

(defconstant *regions-for-region-contains-region-tests* (list (list $nowhere $everywhere nil t)
         (list $nowhere (make-point 0 0) nil t)
         (list $everywhere (make-point 0 0) t nil)
         (list (make-point 0 0) (make-point 1 1) nil nil)
         (list (make-point 0 0) (make-line 0 0 10 10) nil t)
         (list (make-point 5 5) (make-line 0 0 10 10) nil t)
         (list (make-point 5 5) (make-line 5 0 5 10) nil t)
         (list $nowhere (make-line 0 0 10 10) nil t)
         (list $everywhere (make-line 0 0 10 10) t nil)
         (list (make-line 0 0 10 10) (make-line 10 10 20 20) nil nil)
         (list (make-rectangle 0 0 10 10) (make-point 0 0) t nil)
         (list (make-rectangle 0 0 10 10) (make-point 1 1) t nil)
         (list (make-rectangle 0 0 10 10) (make-line 0 0 10 10) t nil)
         (list (make-rectangle 0 0 10 10) (make-rectangle 2 3 6 7) t nil)
         (list (make-rectangle 0 0 10 10) (make-rectangle 10 10 20 20) nil nil)))

(define-test region-contains-region-test
  (loop for x in *regions-for-region-contains-region-tests* do
    (let ((region1 (aref x 0))))
    (let ((region2 (aref x 1))))
    (let ((expected1 (aref x 2))))
    (let ((expected2 (aref x 3))))
    (let ((result (region-contains-region? region1 region2))))
    (let ((name (format-to-string "%= %s %="
                                (printable-value region1)
                                (dylan-case
                                  expected1 => "contains"
                                  otherwise => "does not contain")
                                (printable-value region2)))))
    (check-equal name result expected1)
    (let ((result (region-contains-region? region2 region1))))
    (let ((name (format-to-string "%= %s %="
                                (printable-value region2)
                                (dylan-case
                                  expected1 => "contains"
                                  otherwise => "does not contain")
                                (printable-value region1)))))
    (check-equal name result expected2)))


; region1, region2, 1-contains-2, 2-contains-1
; region1, region2, expected result
(defconstant *regions-for-region-intersects-region-tests* (list (list (make-point 0 0) (make-point 1 1) nil)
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

(define-test region-intersects-region-test
  (loop for x in *regions-for-region-intersects-region-tests* do
    (let ((region1 (aref x 0))))
    (let ((region2 (aref x 1))))
    (let ((expected (aref x 2))))
    (check-equal (format-to-string "intersects?(%=, %=)"
                                 (printable-value region1)
                                 (printable-value region2))
                (region-intersects-region? region1 region2)
                expected)
    (check-equal (format-to-string "intersects?(%=, %=)"
                                 (printable-value region2)
                                 (printable-value region1))
                (region-intersects-region? region2 region1)
                expected)
    (check-true (format-to-string "%= intersects $everywhere"
                                (printable-value region1))
               (region-intersects-region? region1 $everywhere))
    (check-false (format-to-string "%= doesn't intersect $nowhere"
                                 (printable-value region1))
                (region-intersects-region? region1 $nowhere))))


;/ LTRB test harness

(defmethod printable-value ((box <bounding-box>)) (declare (dylan-results value))
  (multiple-value-bind (left top right bottom) (box-edges box))
  (vector (floor left) (floor top) (floor right) (floor bottom)))

(defmethod printable-value ((sequence <sequence>)) (declare (dylan-results value))
  (map-as <vector> printable-value sequence))

(defmethod expected-ltrb-equals-boxes?
    (expected boxes)
 (declare (dylan-results (equal? <boolean>)))
  (equal expected boxes))

(defmethod expected-ltrb-equals-boxes?
    ((expected <bounding-box>) (boxes <sequence>))
 (declare (dylan-results (equal? <boolean>)))
  (and (equal (size boxes) 1) (equal (aref boxes 0) expected)))

; This method has to allow for the boxes to be in a different order
(defmethod expected-ltrb-equals-boxes?
    ((expected <sequence>) (boxes <sequence>))
 (declare (dylan-results (equal? <boolean>)))
  (and (equal (size expected) (size boxes))
    (every? (lambda (box)
               (member? box boxes :test =))
             expected)))

(defmethod ltrb-transform-result
    ((transform <transform>) value) (declare (dylan-results value))
  value)

(defmethod ltrb-transform-result
    ((transform <transform>) (box <bounding-box>)) (declare (dylan-results region))
  (transform-region transform box))

(defmethod ltrb-transform-result
    ((transform <transform>) (value <sequence>)) (declare (dylan-results result))
  (map-as <vector> (curry ltrb-transform-result transform) value))

(defmethod ltrb-apply-with-transformed-box
    ((function <function>) (transform <transform>)
     l1 t1 r1 b1 l2 t2 r2 b2
     expected)
  (let ((box1 (make-bounding-box l1 t1 r1 b1))))
  (let ((box2 (make-bounding-box l2 t2 r2 b2))))
  (let ((tbox1 (transform-region transform box1))))
  (let ((tbox2 (transform-region transform box2))))
  (let ((transformed-expected (and expected
                               (ltrb-transform-result transform expected)))))
  (multiple-value-bind (l1 t1 r1 b1) (box-edges tbox1))
  (multiple-value-bind (l2 t2 r2 b2) (box-edges tbox2))
  (function l1 t1 r1 b1 l2 t2 r2 b2 transformed-expected))

(defmethod ltrb-apply-function
    ((transform <transform>) (function <function>) (test <sequence>))
  (ltrb-apply-with-transformed-box
     function transform
      (aref test 0) (aref test 1) (aref test 2) (aref test 3)
      (aref test 4) (aref test 5) (aref test 6) (aref test 7)
      (aref test 8)))

(defmethod ltrb-apply-to-x-and-y
    ((transform <transform>) (function <function>) (test <sequence>))
  (and (ltrb-apply-with-transformed-box
     function transform
      (aref test 0) (aref test 1) (aref test 2) (aref test 3)
      (aref test 4) (aref test 5) (aref test 6) (aref test 7)
      (aref test 8))
  (ltrb-apply-with-transformed-box
       function transform
        (aref test 4) (aref test 5) (aref test 6) (aref test 7)
        (aref test 0) (aref test 1) (aref test 2) (aref test 3)
        (aref test 8))))

(defparameter *ltrb-transformations* (list $identity-transform
         (make-transform 0 1 1 0 0 0)
         (make-transform -1 0 0 1 0 0)
         (make-transform 1 0 0 -1 0 0)
         (make-translation-transform 20 20)))

(defmethod do-ltrb-tests
    ((function <function>) (tests <sequence>) &key (commutative? t)) (declare (dylan-results))
  (do (lambda (test)
       (do (rcurry (dylan-case
                   commutative? => ltrb-apply-to-x-and-y
                   otherwise => ltrb-apply-function)
                 function test)
              *ltrb-transformations*))
     tests))


;/ <or-result>
;/ An object that has a number of equally valid test results

(defclass <or-result> (<object>) ((dylan-slot
  constant slot or-values , :init-keyword :values)))

(defmethod or-result
    (&rest values) (declare (dylan-results (or-result <or-result>)))
  (make <or-result> :values values))

(defmethod printable-value ((value <or-result>)) (declare (dylan-results value))
  (format-to-string "OR %="
                   (map-as <vector> printable-value (or-values value))))

(defmethod expected-ltrb-equals-boxes?
    ((expected <or-result>) boxes) (declare (dylan-results (equal? <boolean>)))
  (any? (lambda (or-value)
         (expected-ltrb-equals-boxes? or-value boxes))
       (or-values expected)))

(defmethod ltrb-transform-result
    ((transform <transform>) (value <or-result>))
 (declare (dylan-results (result <or-result>)))
  (make <or-result>
       :values (map-as <vector>
                      (curry ltrb-transform-result transform)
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
         (list 10 0 30 20 20 10 40 30
              (or-result (vector (make-bounding-box 10 10 20 20)
                               (make-bounding-box 10 0 30 10))
                        (vector (make-bounding-box 20 0 30 10)
                               (make-bounding-box 10 0 20 20))))))


(defmethod check-ltrb-test
    ((name <string>) l1 t1 r1 b1 l2 t2 r2 b2 value expected) (declare (dylan-results))
  (let ((args (format-to-string "(%d, %d, %d, %d, %d, %d, %d, %d)"
                              (floor l1) (floor t1) (floor r1) (floor b1)
                              (floor l2) (floor t2) (floor r2) (floor b2)))))
  (check-equal (concatenate name args) value expected))

(defmethod expected-ltrb-difference?
    (l1 t1 r1 b1 l2 t2 r2 b2 expected)
  (let ((difference (ltrb-difference l1 t1 r1 b1 l2 t2 r2 b2))))
  (check-ltrb-test "ltrb-difference" l1 t1 r1 b1 l2 t2 r2 b2
                  (expected-ltrb-equals-boxes? expected difference)
                  t))

(define-test ltrb-difference-test
  (do-ltrb-tests expected-ltrb-difference? *ltrb-difference-tests*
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

(define-test ltrb-equals-ltrb?-test
  (loop for test in *ltrb-equals-ltrb?-tests* do
    (check-ltrb-test "ltrb-equals-ltrb?"
                    (aref test 0) (aref test 1) (aref test 2) (aref test 3)
                    (aref test 4) (aref test 5) (aref test 6) (aref test 7)
                    (ltrb-equals-ltrb? (aref test 0) (aref test 1) (aref test 2) (aref test 3)
                                      (aref test 4) (aref test 5) (aref test 6) (aref test 7))
                    (aref test 8))))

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
  (let ((intersection (ltrb-intersection l1 t1 r1 b1 l2 t2 r2 b2))))
  (check-ltrb-test "ltrb-intersection" l1 t1 r1 b1 l2 t2 r2 b2
                  intersection expected))

(define-test ltrb-intersection-test
  (do-ltrb-tests expected-ltrb-intersection? *ltrb-intersection-tests*))

(defmethod expected-ltrb-intersects-ltrb?
    (l1 t1 r1 b1 l2 t2 r2 b2 expected)
  (let ((expected (cond (expected t) (t nil)))))
  (let ((intersection (ltrb-intersects-ltrb? l1 t1 r1 b1 l2 t2 r2 b2))))
  (check-ltrb-test "ltrb-intersects-ltrb?" l1 t1 r1 b1 l2 t2 r2 b2
                  expected intersection))

(define-test ltrb-intersects-ltrb?-test
  (do-ltrb-tests expected-ltrb-intersects-ltrb? *ltrb-intersection-tests*))


(defparameter *ltrb-union-tests* (list (list 0 0 100 100 0 0 200 200
              (make-bounding-box 0 0 200 200))
         (list 0 0 100 100 100 100 200 200
              (vector (make-bounding-box 0 0 100 100)
                     (make-bounding-box 100 100 200 200)))))

(defmethod expected-ltrb-union?
    (l1 t1 r1 b1 l2 t2 r2 b2 expected-union)
  (let ((union (ltrb-union l1 t1 r1 b1 l2 t2 r2 b2))))
  (check-ltrb-test "ltrb-union" l1 t1 r1 b1 l2 t2 r2 b2
                  (expected-ltrb-equals-boxes? expected-union union)
                  t))

(define-test ltrb-union-test
    :expected-to-fail-reason "https://github.com/dylan-lang/opendylan/issues/1295"
  (do-ltrb-tests expected-ltrb-union? *ltrb-union-tests*))

(define-test regions-test
  (check-true "region-empty? on an empty region"
             (region-empty? (make-bounding-box 0 0 0 0)))
  (check-false "region-empty? false on a non-empty region"
              (region-empty? (make-bounding-box 0 0 100 100))))


;/ Define the regions test suite

(define-suite duim-regions-suite
  test region-equal-test
  test region-contains-position-test
  test region-contains-region-test
  test region-intersects-region-test
  test ltrb-difference-test
  test ltrb-equals-ltrb?-test
  test ltrb-intersection-test
  test ltrb-intersects-ltrb?-test
  test ltrb-union-test
  test regions-test)
