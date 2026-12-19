;;; Module:       duim-extended-geometry-internals
;;; Synopsis:     DUIM extended geometry
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Rectangles

(in-package #:cluim)

;; Geometry owns RECTANGLE, MAKE-RECTANGLE and RECTANGLE-EDGES because the
;; box arithmetic and sheet protocols already use them before graphics loads.
(defgeneric rectangle-min-position (rectangle))
(defgeneric rectangle-max-position (rectangle))
(defgeneric rectangle-min-point (rectangle))
(defgeneric rectangle-max-point (rectangle))
(defgeneric rectangle-width (rectangle))
(defgeneric rectangle-height (rectangle))
(defgeneric rectangle-size (rectangle))

(defclass standard-rectangle (rectangle)
  ((points :initarg :points :initform nil :accessor %points)))

(defun rectangle-p (object) (typep object 'rectangle))

(defmethod rectangle-min-position ((r rectangle))
  (multiple-value-bind (x y) (rectangle-edges r) (values x y)))

(defmethod rectangle-max-position ((r rectangle))
  (multiple-value-bind (left top x y) (rectangle-edges r)
    (declare (ignore left top))
    (values x y)))

(defun make-rectangle*
    (min-point max-point)
  (multiple-value-bind (min-x min-y) (point-position min-point)
    (multiple-value-bind (max-x max-y) (point-position max-point)
      (assert (and (<= min-x max-x) (<= min-y max-y)) ()
              "The min point must be to the upper-left of the max point")
      (make-instance 'standard-rectangle
                     :left min-x :top min-y
                     :right max-x :bottom max-y
                     :points (vector min-point (make-point min-x max-y)
                                     max-point (make-point max-x min-y))))))

(defmethod make-instance
    ((class (eql (find-class 'rectangle))) &rest args
     &key min-point max-point left top right bottom)
  (declare (ignore args))
  ;; Geometry's coordinate factory reaches this method with ordered edges.
  (if (or min-point max-point)
      (make-rectangle* min-point max-point)
      (make-instance 'standard-rectangle :left (min left right) :top (min top bottom)
                                         :right (max left right) :bottom (max top bottom))))

(defmethod polygon-points ((rectangle standard-rectangle))
  (or (%points rectangle) (setf (%points rectangle) (call-next-method))))

(defmethod polygon-points
    ((rectangle rectangle))
  (multiple-value-bind (min-x min-y max-x max-y) (rectangle-edges rectangle)
    (vector (make-point min-x min-y)        ; min
            (make-point min-x max-y)
            (make-point max-x max-y)        ; max
            (make-point max-x min-y))))

(defmethod rectangle-min-point
    ((rectangle rectangle))
  (aref (polygon-points rectangle) 0))

(defmethod rectangle-max-point
    ((rectangle rectangle))
  (aref (polygon-points rectangle) 2))

(defmethod rectangle-width ((r rectangle)) (values (rectangle-size r)))

(defmethod rectangle-height ((r rectangle)) (nth-value 1 (rectangle-size r)))

(defmethod rectangle-size ((r rectangle))
  (multiple-value-bind (min-x min-y max-x max-y) (rectangle-edges r)
    (values (- max-x min-x) (- max-y min-y))))

(defmethod polyline-closed-p ((r rectangle)) t)

(defmethod do-polygon-coordinates
    (function (rectangle rectangle))
  (multiple-value-bind (min-x min-y max-x max-y) (rectangle-edges rectangle)
    (funcall function min-x min-y)
    (funcall function min-x max-y)
    (funcall function max-x max-y)
    (funcall function max-x min-y))
  (values))

(defmethod do-polygon-segments
    (function (rectangle rectangle))
  ;; Use Y edges for Y coordinates, not the repeated X edges in Dylan.
  (multiple-value-bind (min-x min-y max-x max-y) (rectangle-edges rectangle)
    (funcall function min-x min-y min-x max-y)
    (funcall function min-x max-y max-x max-y)
    (funcall function max-x max-y max-x min-y)
    (funcall function max-x min-y min-x min-y))
  (values))

;; Geometry handles rectilinear transforms, bounds, equality, containment
;; and intersection. Only a nonrectilinear transform requires a polygon.
(defmethod transform-rectangle-as-polygon ((tr transform) (r rectangle))
  (make-polygon (transform-coordinate-sequence tr (polygon-coordinates r))))


;/ Lines x Rectangles

(defmethod region-contains-region-p ((a rectangle) (b line))
  (and (multiple-value-call #'region-contains-position-p a (line-start-position b))
       (multiple-value-call #'region-contains-position-p a (line-end-position b))))

(defmethod region-contains-region-p ((a rectangle) (b polygon)) (contains-vertices-p a b))
(defmethod region-contains-region-p ((a rectangle) (b polyline)) (contains-vertices-p a b))
(defmethod region-contains-region-p ((a bounding-box) (b line)) (contains-vertices-p a b))
(defmethod region-contains-region-p ((a bounding-box) (b polygon)) (contains-vertices-p a b))
(defmethod region-contains-region-p ((a bounding-box) (b polyline)) (contains-vertices-p a b))

(defun clipped-line (line box)
  (multiple-value-bind (x y xx yy)
      (multiple-value-call #'clip-line-to-box (line-start-position line) (line-end-position line)
        (if (rectangle-p box) (rectangle-edges box) (box-edges box)))
    (if x (make-line x y xx yy) +nowhere+)))

(defmethod region-intersection ((a line) (b rectangle)) (clipped-line a b))
(defmethod region-intersection ((a rectangle) (b line)) (clipped-line b a))
(defmethod region-intersection ((a line) (b bounding-box)) (clipped-line a b))
(defmethod region-intersection ((a bounding-box) (b line)) (clipped-line b a))

(defmethod region-intersects-region-p ((a line) (b rectangle)) (not (eq (clipped-line a b) +nowhere+)))
(defmethod region-intersects-region-p ((a rectangle) (b line)) (region-intersects-region-p b a))
(defmethod region-intersects-region-p ((a line) (b bounding-box)) (not (eq (clipped-line a b) +nowhere+)))
(defmethod region-intersects-region-p ((a bounding-box) (b line)) (region-intersects-region-p b a))

(defmethod region-intersects-region-p ((a polygon) (b rectangle)) (polygon-contact-p a b))
(defmethod region-intersects-region-p ((a rectangle) (b polygon)) (polygon-contact-p b a))
(defmethod region-intersects-region-p ((a polygon) (b bounding-box))
  (polygon-contact-p a (multiple-value-call #'make-rectangle (box-edges b))))
(defmethod region-intersects-region-p ((a bounding-box) (b polygon)) (region-intersects-region-p b a))
