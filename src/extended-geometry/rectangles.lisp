;;; Module:       duim-extended-geometry-internals
;;; Synopsis:     DUIM extended geometry
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Rectangles

(define-protocol <<rectangle-protocol>> <<polygon-protocol>>
  function (rectangle-edges
    rectangle :: <rectangle>)
 (=> min-x :: <real> min-y :: <real> max-x :: <real> max-y :: <real>)
  function (rectangle-min-point
    rectangle :: <rectangle>) (=> point :: <point>)
  function (rectangle-max-point
    rectangle :: <rectangle>) (=> point :: <point>)
  function (rectangle-min-position
    rectangle :: <rectangle>) (=> x :: <real> y :: <real>)
  function (rectangle-max-position
    rectangle :: <rectangle>) (=> x :: <real> y :: <real>)
  function (rectangle-size
    rectangle :: <rectangle>) (=> width :: <real> height :: <real>)
  function (rectangle-width
    rectangle :: <rectangle>) (=> width :: <real>)
  function (rectangle-height
    rectangle :: <rectangle>) (=> height :: <real>))

(defclass <standard-rectangle> (<rectangle>) ((dylan-slot
  sealed constant slot %min-x :: <real> ,
    :required-init-keyword :min-x) (dylan-slot
  sealed constant slot %min-y :: <real> ,
    :required-init-keyword :min-y) (dylan-slot
  sealed constant slot %max-x :: <real> ,
    :required-init-keyword :max-x) (dylan-slot
  sealed constant slot %max-y :: <real> ,
    :required-init-keyword :max-y) (dylan-slot
  sealed slot %points :: false-or (<vector>) = nil ,
    :init-keyword :points)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<standard-rectangle>))
(define-domain initialize sealed <standard-rectangle>)

(defmethod rectangle-min-position
    ((rectangle <standard-rectangle>)) (declare (dylan-results (x <real>) (y <real>)))
  (values (%min-x rectangle) (%min-y rectangle)))

(defmethod rectangle-max-position
    ((rectangle <standard-rectangle>)) (declare (dylan-results (x <real>) (y <real>)))
  (values (%max-x rectangle) (%max-y rectangle)))

(defun make-rectangle
    (x1 y1 x2 y2) (declare (dylan-modifiers inline)) (declare (dylan-results (rectangle <standard-rectangle>)))
  (when (> x1 x2)
    (swap! x1 x2))
  (when (> y1 y2)
    (swap! y1 y2))
  (make <standard-rectangle>
       :min-x x1 :min-y y1 :max-x x2 :max-y y2))

(defun make-rectangle*
    (min-point max-point) (declare (dylan-results (rectangle <standard-rectangle>)))
  (multiple-value-bind (min-x min-y) (point-position min-point))
  (multiple-value-bind (max-x max-y) (point-position max-point))
  (assert (and (<= min-x max-x) (<= min-y max-y))
         "The min point must be to the upper-left of the max point")
  (make <standard-rectangle>
       :min-x min-x :min-y min-y
       :max-x max-x :max-y max-y
       :points (vector min-point (make-point min-x max-y)
                      max-point (make-point max-x min-y))))

(defmethod make
    ((class (eql <rectangle>)) &key min-point max-point) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (rectangle <standard-rectangle>)))
  (make-rectangle* min-point max-point))

(defmethod rectangle-edges
    ((rectangle <standard-rectangle>))
 (declare (dylan-results (min-x <real>) (min-y <real>) (max-x <real>) (max-y <real>)))
  (values (%min-x rectangle) (%min-y rectangle)
         (%max-x rectangle) (%max-y rectangle)))

(defmethod polygon-points
    ((rectangle <standard-rectangle>)) (declare (dylan-results (points <vector>)))
  (or (%points rectangle)
  (setf (%points rectangle)
       (vector (make-point (%min-x rectangle) (%min-y rectangle))        (funcall ; min
                 make-point (%min-x rectangle) (%max-y rectangle))
                 (make-point (%max-x rectangle) (%max-y rectangle))        (funcall ; max
                 make-point (%max-x rectangle) (%min-y rectangle))))))

(defmethod rectangle-min-point
    ((rectangle <standard-rectangle>)) (declare (dylan-results (point <standard-point>)))
  (aref (polygon-points rectangle) 0))

(defmethod rectangle-max-point
    ((rectangle <standard-rectangle>)) (declare (dylan-results (point <standard-point>)))
  (aref (polygon-points rectangle) 2))

(defmethod rectangle-width
    ((rectangle <standard-rectangle>)) (declare (dylan-results (width <real>)))
  (- (%max-x rectangle) (%min-x rectangle)))

(defmethod rectangle-height
    ((rectangle <standard-rectangle>)) (declare (dylan-results (height <real>)))
  (- (%max-y rectangle) (%min-y rectangle)))

(defmethod rectangle-size
    ((rectangle <standard-rectangle>)) (declare (dylan-results (width <real>) (height <real>)))
  (values
    (- (%max-x rectangle) (%min-x rectangle)) (- (%max-y rectangle) (%min-y rectangle))))

(defmethod do-polygon-coordinates
    ((function <function>) (rectangle <standard-rectangle>)) (declare (dylan-results))
  (function (%min-x rectangle) (%min-y rectangle))
  (function (%min-x rectangle) (%max-y rectangle))
  (function (%max-x rectangle) (%max-y rectangle))
  (function (%max-x rectangle) (%min-y rectangle)))

(defmethod do-polygon-segments
    ((function <function>) (rectangle <standard-rectangle>)) (declare (dylan-results))
  (let ((min-x (%min-x rectangle))))
  (let ((min-y (%min-x rectangle))))
  (let ((max-x (%max-x rectangle))))
  (let ((max-y (%max-x rectangle))))
  (function min-x min-y min-x max-y)
  (function min-x max-y max-x max-y)
  (function max-x max-y max-x min-y)
  (function max-x min-y min-x min-y)
  nil)

(defmethod transform-region
    ((transform <transform>) (rectangle <standard-rectangle>))
 (declare (dylan-results (region (type-union <standard-rectangle> <standard-polygon>))))
  (cond ((rectilinear-transform? transform)
    (multiple-value-bind (x1 y1) (transform-position transform (%min-x rectangle) (%min-y rectangle)))
    (multiple-value-bind (x2 y2) (transform-position transform (%max-x rectangle) (%max-y rectangle)))
    (make-rectangle x1 y1 x2 y2))
  (t
    (let ((coords (make <stretchy-vector>))) (declare (dylan-type coords <stretchy-object-vector>)))
    (local (local-method transform-coord (x y) (declare (dylan-results))
            (multiple-value-bind (nx ny) (transform-position transform x y))
            (add! coords ny)
            (add! coords nx)))
    (do-polygon-coordinates transform-coord rectangle)
    (make-polygon coords))))

(defmethod box-edges
    ((rectangle <standard-rectangle>))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (fix-box (min (%min-x rectangle) (%max-x rectangle))
          (min (%min-y rectangle) (%max-y rectangle))
          (max (%min-x rectangle) (%max-x rectangle))
          (max (%min-y rectangle) (%max-y rectangle))))

(defmethod region-equal
    ((rect1 <standard-rectangle>) (rect2 <standard-rectangle>)) (declare (dylan-results (true? <boolean>)))
  (and (and (and (equal (%min-x rect1) (%min-x rect2))
  (equal (%min-y rect1) (%min-y rect2)))
  (equal (%max-x rect1) (%max-x rect2)))
  (equal (%max-y rect1) (%max-y rect2))))

(defmethod region-contains-position?
    ((rectangle <standard-rectangle>) (x <real>) (y <real>)) (declare (dylan-results (true? <boolean>)))
  (and (and (and (<= (%min-x rectangle) x) (<= (%min-y rectangle) y))
  (>= (%max-x rectangle) x)) (>= (%max-y rectangle) y)))

(defmethod region-contains-region?
    ((rect1 <standard-rectangle>) (rect2 <standard-rectangle>)) (declare (dylan-results (true? <boolean>)))
  (and (and (and (<= (%min-x rect1) (%min-x rect2))
  (<= (%min-y rect1) (%min-y rect2)))
  (>= (%max-x rect1) (%max-x rect2)))
  (>= (%max-y rect1) (%max-y rect2))))

(defmethod region-intersects-region?
    ((rect1 <standard-rectangle>) (rect2 <standard-rectangle>)) (declare (dylan-results (true? <boolean>)))
  (let ((left (max (%min-x rect1) (%min-x rect2)))))
  (let ((top (max (%min-y rect1) (%min-y rect2)))))
  (let ((right (min (%max-x rect1) (%max-x rect2)))))
  (let ((bottom (min (%max-y rect1) (%max-y rect2)))))
  (and (>= right left) (>= bottom top)))


;/ Lines x Rectangles

(defmethod region-contains-region?
    ((rect <rectangle>) (line <standard-line>)) (declare (dylan-results (true? <boolean>)))
  (and (region-contains-position? rect (%start-x line) (%start-y line))
  (region-contains-position? rect (%end-x line) (%end-y line))))

(defmethod region-intersects-region?
    ((rect <rectangle>) (line <standard-line>)) (declare (dylan-results (true? <boolean>)))
  (multiple-value-bind (left top right bottom) (rectangle-edges rect))
  (multiple-value-bind (x0 y0 x1 y1) (clip-line-to-box (%start-x line) (%start-y line) (%end-x line) (%end-y line)
                       left top right bottom))
  (ignore y0 x1 y1)
  (and x0 t))

(defmethod region-intersects-region?
    ((line <standard-line>) (rect <rectangle>)) (declare (dylan-results (true? <boolean>)))
  (multiple-value-bind (left top right bottom) (rectangle-edges rect))
  (multiple-value-bind (x0 y0 x1 y1) (clip-line-to-box (%start-x line) (%start-y line) (%end-x line) (%end-y line)
                       left top right bottom))
  (ignore y0 x1 y1)
  (and x0 t))
