;;; Module:       duim-extended-geometry-internals
;;; Synopsis:     DUIM extended geometry
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Polygons and polylines

(define-protocol <<polygon-protocol>> <<region-protocol>>
  function (polygon-points
    polygon) (=> points :: <sequence>)
  function (do-polygon-coordinates
    function :: <function> polygon) (=>)
  function (do-polygon-segments
    function :: <function> polygon) (=>)
  function (polyline-closed?
    polyline) (=> true? :: <boolean>))


(defclass <polygon-mixin> (<object>) ((dylan-slot
  sealed slot %coords :: false-or (<vector>) = nil ,
    :init-keyword :coordinates) (dylan-slot
  sealed slot %points :: false-or (<vector>) = nil ,
    :init-keyword :points)) (declare (dylan-modifiers abstract)))

(defmethod polygon-points
    ((polygon <polygon-mixin>)) (declare (dylan-results (points <vector>)))
  (or (%points polygon)
  (progn
      ; If %points empty, %coords will not be
      (let ((coords (%coords polygon))))
      (let ((npoints (truncate/ (size coords) 2))) (declare (dylan-type npoints <integer>)))
      (let ((points (make <simple-vector> :size npoints))) (declare (dylan-type points <simple-object-vector>)))
      (without-bounds-checks
        (loop for i :: <integer> from 0 below npoints do
          (setf (aref points i) (make-point (aref coords (+ (* i 2) 0)) (aref coords (+ (* i 2) 1))))))
      (setf (%points polygon) points))))

(defmethod polygon-coordinates
    ((polygon <polygon-mixin>)) (declare (dylan-results (coords <vector>)))
  (or (%coords polygon)
  (progn
      ; If %coords empty, %points will not be
      (let ((points (%points polygon))))
      (let ((npoints (size points))) (declare (dylan-type npoints <integer>)))
      (let ((coords (make <simple-vector> :size (* npoints 2)))) (declare (dylan-type coords <simple-object-vector>)))
      (without-bounds-checks
        (loop for i :: <integer> from 0 below npoints do
          (setf (aref coords (+ (* i 2) 0)) (point-x (aref points i)))
          (setf (aref coords (+ (* i 2) 1)) (point-y (aref points i)))))
      (setf (%coords polygon) coords))))

(defmethod do-polygon-coordinates
    ((function <function>) (polygon <polygon-mixin>)) (declare (dylan-results))
  (cond ((%coords polygon)
    (let ((coords (%coords polygon))))
    (let ((ncoords (- (size coords) 1))) (declare (dylan-type ncoords <integer>)))
    (let ((i -1)) (declare (dylan-type i <integer>)))
    (loop until (equal i ncoords) do
      (function (aref coords (inc! i)) (aref coords (inc! i)))))
  (t
    (local (local-method do-coords (point) (declare (dylan-results))
            (function (point-x point) (point-y point))))
    (do do-coords (%points polygon)))))

(defmethod do-polygon-segments
    ((function <function>) (polygon <polygon-mixin>)) (declare (dylan-results))
  (cond ((%coords polygon)
    (let ((coords (%coords polygon))))
    (let ((ncoords (- (size coords) 1))) (declare (dylan-type ncoords <integer>)))
    (let ((x1 (aref coords 0))))
    (let ((y1 (aref coords 1))))
    (let ((x x1)))
    (let ((y y1)))
    (let ((i 1)) (declare (dylan-type i <integer>)))
    (loop until (equal i ncoords) do
      (function x y
               (setf x (aref coords (inc! i))) (setf y (aref coords (inc! i)))))
    (when (polyline-closed? polygon)
      (function x y x1 y1)))
  (t
    (multiple-value-bind (x1 y1) (point-position (aref (%points polygon) 0)))
    (let ((x x1)))
    (let ((y y1)))
    (let ((points (%points polygon))))
    (let ((npoints (size points))) (declare (dylan-type npoints <integer>)))
    (loop for i :: <integer> from 0 below npoints - 1 do
      (multiple-value-bind (nx ny) (point-position (aref points (+ i 1))))
      (function x y nx ny)
      (setf x nx)
      (setf y ny))
    (when (polyline-closed? polygon)
      (function x y x1 y1)))))

(defmethod box-edges
    ((polygon <polygon-mixin>))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (let ((min-x $largest-coordinate)))
  (let ((min-y $largest-coordinate)))
  (let ((max-x $smallest-coordinate)))
  (let ((max-y $smallest-coordinate)))
  (local (local-method add-coord (x y) (declare (dylan-results))
          (min! min-x x)
          (min! min-y y)
          (max! max-x x)
          (max! max-y y)))
  (do-polygon-coordinates add-coord polygon)
  (fix-box min-x min-y max-x max-y))


(defclass <standard-polyline> (<polygon-mixin> <polyline>) ((dylan-slot
  sealed constant slot polyline-closed? :: <boolean> = nil ,
    :init-keyword :closed?)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<standard-polyline>))
(define-domain initialize sealed <standard-polyline>)

(defun make-polyline
    (coord-seq &key closed?) (declare (dylan-modifiers inline)) (declare (dylan-results (polyline <standard-polyline>)))
  (assert (even? (size coord-seq))
         "There must be an even number of coordinates in %=" coord-seq)
  (make <standard-polyline>
       :coordinates (as <simple-vector> coord-seq)
       :closed? closed?))

(defun make-polyline*
    (point-seq &key closed?) (declare (dylan-modifiers inline)) (declare (dylan-results (polyline <standard-polyline>)))
  (make <standard-polyline>
       :points (as <simple-vector> point-seq) :closed? closed?))

(defmethod make
    ((class (eql <polyline>)) &key points closed?) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (polyline <standard-polyline>)))
  (make-polyline* points :closed? closed?))

(defmethod transform-region
    ((transform <transform>) (polyline <standard-polyline>))
 (declare (dylan-results (polyline <standard-polyline>)))
  (let ((coords (make <stretchy-vector>))) (declare (dylan-type coords <stretchy-object-vector>)))
  (local (local-method transform-coord (x y) (declare (dylan-results))
          (multiple-value-bind (nx ny) (transform-position transform x y))
          (add! coords ny)
          (add! coords nx)))
  (do-polygon-coordinates transform-coord polyline)
  (make-polyline coords :closed? (polyline-closed? polyline)))

(defmethod region-equal
    ((p1 <standard-polyline>) (p2 <standard-polyline>)) (declare (dylan-results (true? <boolean>)))
  (and (equal (polygon-coordinates p1) (polygon-coordinates p2))
  (equal (polyline-closed? p1) (polyline-closed? p2))))


(defclass <standard-polygon> (<polygon-mixin> <polygon>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<standard-polygon>))
(define-domain initialize sealed <standard-polygon>)

(defun make-polygon
    (coord-seq) (declare (dylan-modifiers inline)) (declare (dylan-results (polygon <standard-polygon>)))
  (assert (even? (size coord-seq))
         "There must be an even number of coordinates in %=" coord-seq)
  (make <standard-polygon>
       :coordinates (as <simple-vector> coord-seq)))

(defun make-polygon*
    (point-seq) (declare (dylan-modifiers inline)) (declare (dylan-results (polygon <standard-polygon>)))
  (make <standard-polygon>
       :points (as <simple-vector> point-seq)))

(defmethod make
    ((class (eql <polygon>)) &key points) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (polygon <standard-polygon>)))
  (make-polygon* points))

(defmethod polyline-closed? ((polygon <standard-polygon>)) (declare (dylan-results (true? <boolean>)))
  t)

(defmethod transform-region
    ((transform <transform>) (polygon <standard-polygon>))
 (declare (dylan-results (polygon <standard-polygon>)))
  (let ((coords (make <stretchy-vector>))) (declare (dylan-type coords <stretchy-object-vector>)))
  (local (local-method transform-coord (x y) (declare (dylan-results))
          (multiple-value-bind (nx ny) (transform-position transform x y))
          (add! coords ny)
          (add! coords nx)))
  (do-polygon-coordinates transform-coord polygon)
  (make-polygon coords))

(defmethod region-equal
    ((p1 <standard-polygon>) (p2 <standard-polygon>)) (declare (dylan-results (true? <boolean>)))
  (equal (polygon-coordinates p1) (polygon-coordinates p2)))

(defmethod region-contains-position?
    ((polygon <standard-polygon>) (x <real>) (y <real>)) (declare (dylan-results (true? <boolean>)))
  (multiple-value-bind (left top right bottom) (box-edges polygon))
  (and (ltrb-contains-position? left top right bottom
                          (fix-coordinate x) (fix-coordinate y))
  (position-inside-polygon? x y (polygon-coordinates polygon) :closed? t)))
