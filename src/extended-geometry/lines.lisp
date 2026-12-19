;;; Module:       duim-extended-geometry-internals
;;; Synopsis:     DUIM extended geometry
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Lines

(define-protocol <<line-protocol>> <<polygon-protocol>>
  function (line-start-point
    line :: <line>) (=> point :: <point>)
  function (line-end-point
    line :: <line>) (=> point :: <point>)
  function (line-start-position
    line :: <line>) (=> x :: <real> y :: <real>)
  function (line-end-position
    line :: <line>) (=> x :: <real> y :: <real>))

(defclass <standard-line> (<line>) ((dylan-slot
  sealed constant slot %start-x :: <real> ,
    :required-init-keyword :start-x) (dylan-slot
  sealed constant slot %start-y :: <real> ,
    :required-init-keyword :start-y) (dylan-slot
  sealed constant slot %end-x :: <real> ,
    :required-init-keyword :end-x) (dylan-slot
  sealed constant slot %end-y :: <real> ,
    :required-init-keyword :end-y) (dylan-slot
  sealed slot %points :: false-or (<vector>) = nil ,
    :init-keyword :points)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<standard-line>))
(define-domain initialize sealed <standard-line>)

(defun make-line
    (start-x start-y end-x end-y) (declare (dylan-modifiers inline)) (declare (dylan-results (line <standard-line>)))
  (make <standard-line>
       :start-x start-x :start-y start-y
       :end-x end-x :end-y end-y))

(defun make-line*
    (start-point end-point) (declare (dylan-modifiers inline)) (declare (dylan-results (line <standard-line>)))
  (make <standard-line>
       :start-x (point-x start-point) :start-y (point-y start-point)
       :end-x (point-x end-point) :end-y (point-y end-point)
       :points (vector start-point end-point)))

(defmethod make
    ((class (eql <line>)) &key start-point end-point) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (line <standard-line>)))
  (make-line* start-point end-point))

(defmethod line-start-position
    ((line <standard-line>)) (declare (dylan-results (x <real>) (y <real>)))
  (values (%start-x line) (%start-y line)))

(defmethod line-end-position
    ((line <standard-line>)) (declare (dylan-results (x <real>) (y <real>)))
  (values (%end-x line) (%end-y line)))

(defmethod polygon-points ((line <standard-line>)) (declare (dylan-results (points <vector>)))
  (or (%points line)
  (setf (%points line) (vector (make-point (%start-x line) (%start-y line))
                            (make-point (%end-x line) (%end-y line))))))

(defmethod line-start-point
    ((line <standard-line>)) (declare (dylan-results (point <standard-point>)))
  (aref (polygon-points line) 0))

(defmethod line-end-point
    ((line <standard-line>)) (declare (dylan-results (point <standard-point>)))
  (aref (polygon-points line) 1))

(defmethod polyline-closed? ((line <standard-line>)) (declare (dylan-results (true? <boolean>)))
  nil)

(defmethod do-polygon-coordinates
    ((function <function>) (line <standard-line>)) (declare (dylan-results))
  (function (%start-x line) (%start-y line))
  (function (%end-x line) (%end-y line)))

(defmethod do-polygon-segments
    ((function <function>) (line <standard-line>)) (declare (dylan-results))
  (function (%start-x line) (%start-y line) (%end-x line) (%end-y line)))

(defmethod transform-region
    ((transform <transform>) (line <standard-line>)) (declare (dylan-results (line <standard-line>)))
  (multiple-value-bind (sx sy) (transform-position transform (%start-x line) (%start-y line)))
  (multiple-value-bind (ex ey) (transform-position transform (%end-x line) (%end-y line)))
  (make-line sx sy ex ey))

(defmethod box-edges
    ((line <standard-line>))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (fix-box (min (%start-x line) (%end-x line)) (min (%start-y line) (%end-y line))
          (max (%start-x line) (%end-x line)) (max (%start-y line) (%end-y line))))

(defmethod region-equal
    ((line1 <standard-line>) (line2 <standard-line>)) (declare (dylan-results (true? <boolean>)))
  (or (and (and (and (equal (%start-x line1) (%start-x line2))
   (equal (%start-y line1) (%start-y line2)))
   (equal (%end-x line1) (%end-x line2)))
   (equal (%end-y line1) (%end-y line2)))
  (and (and (and (equal (%start-x line1) (%end-x line2))
     (equal (%start-y line1) (%end-y line2)))
     (equal (%end-x line1) (%start-x line2)))
     (equal (%end-y line1) (%start-y line2)))))

(defmethod region-contains-position?
    ((line <standard-line>) (x <real>) (y <real>)) (declare (dylan-results (true? <boolean>)))
  (multiple-value-bind (left top right bottom) (box-edges line))
  (and (ltrb-contains-position? left top right bottom
                          (fix-coordinate x) (fix-coordinate y))
  (position-close-to-line? x y
                            (%start-x line) (%start-y line)
                            (%end-x line) (%end-y line))))

(defmethod region-contains-region?
    ((line1 <standard-line>) (line2 <standard-line>)) (declare (dylan-results (true? <boolean>)))
  (and (region-contains-position? line1 (%start-x line2) (%start-y line2))
  (region-contains-position? line1 (%end-x line2) (%end-y line2))))

(defmethod region-intersects-region?
    ((line1 <standard-line>) (line2 <standard-line>)) (declare (dylan-results (true? <boolean>)))
  (line-intersects-line? (%start-x line1) (%start-y line1) (%end-x line1) (%end-y line1)
                        (%start-x line2) (%start-y line2) (%end-x line2) (%end-y line2)))

(defmethod region-intersection
    ((line1 <standard-line>) (line2 <standard-line>)) (declare (dylan-results (region <region>)))
  (cond ((region-intersects-region? line1 line2)
    (make-line
      (max (%start-x line1) (%start-x line2))
       (max (%start-y line1) (%start-y line2)) (min (%end-x line1) (%end-x line2))
       (min (%end-y line1) (%end-y line2))))
  (t
    $nowhere)))


;/ Line geometry

(defmethod line-intersects-line?
    ((sx1 <real>) (sy1 <real>) (ex1 <real>) (ey1 <real>)
     (sx2 <real>) (sy2 <real>) (ex2 <real>) (ey2 <real>))
 (declare (dylan-results (true? <boolean>)))
  (and (and (>= (max sx2 ex2) (min sx1 ex1))
  (>= (max sx1 ex1) (min sx2 ex2)))
  (progn
      (let ((dx1 (- ex1 sx1))))
      (let ((dy1 (- ey1 sy1))))
      (let ((dx2 (- ex2 sx2))))
      (let ((dy2 (- ey2 sy2))))
      (and (equal (* dx1 dy2) (* dx2 dy1))                ; slopes equal
      (equal (* dx1 (- sy1 sy2)) (* dy1 (- sx1 sx2)))))))

; Returns either the new line endpoints, or (#f,#f,#f,#f) if the line is gone
(defmethod clip-line-to-box
    ((x0 <real>) (y0 <real>) (x1 <real>) (y1 <real>)
     (left <real>) (top <real>) (right <real>) (bottom <real>))
 (declare (dylan-results (x0 (false-or <real>)) (y0 (false-or <real>))
     (x1 (false-or <real>)) (y1 (false-or <real>))))
  (block return
    (local (local-method clip-bound (value lower upper) (declare (dylan-results how))
            (dylan-case
              (< value lower) => :|below|
              (> value upper) => :|above|
              otherwise => nil))
          (local-method interpolate (u0 v0 u1 v1 u) (declare (dylan-results u1))
            (/ (+ (* (- u1 u) v0) (* (- u u0) v1)) (as <single-float> (- u1 u0)))))
    (let ((bx0 (clip-bound x0 left right))))
    (let ((by0 (clip-bound y0 top bottom))))
    (let ((bx1 (clip-bound x1 left right))))
    (let ((by1 (clip-bound y1 top bottom))))
    (when (or (and bx0 (eq bx0 bx1)) (and by0 (eq by0 by1)))
      (return nil nil nil nil))
    (let ((cy0 by0)))
    (let ((cy1 by1)))
    (when bx0
      (cond ((eq bx0 :|below|)
        (setf y0 (interpolate x0 y0 x1 y1 left))
        (setf x0 left))
      (t        (setf ; bx0 == #"above"
        y0 (interpolate x0 y0 x1 y1 right))
        (setf x0 right)))
      (setf cy0 (clip-bound y0 top bottom))
      (when (and cy0 (eq cy0 cy1))
        (return nil nil nil nil)))
    (when bx1
      (cond ((eq bx1 :|below|)
        (setf y1 (interpolate x0 y0 x1 y1 left))
        (setf x1 left))
      (t        (setf ; bx1 == #"above"
        y1 (interpolate x0 y0 x1 y1 right))
        (setf x1 right)))
      (setf cy1 (clip-bound y1 top bottom))
      (when (and cy1 (eq cy0 cy1))
        (return nil nil nil nil)))
    (when cy0
      (cond ((eq cy0 :|below|)
        (setf x0 (interpolate y0 x0 y1 x1 top))
        (setf y0 top))
      (t        (setf ; cy0 == #"above"
        x0 (interpolate y0 x0 y1 x1 bottom))
        (setf y0 bottom))))
    (when cy1
      (cond ((eq cy1 :|below|)
        (setf x1 (interpolate y0 x0 y1 x1 top))
        (setf y1 top))
      (t        (setf ; cy0 == #"above"
        x1 (interpolate y0 x0 y1 x1 bottom))
        (setf y1 bottom))))
    (values x0 y0 x1 y1)))
