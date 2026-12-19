;;; Module:       duim-extended-geometry-internals
;;; Synopsis:     DUIM extended geometry
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Polygons and polylines

(in-package #:cluim)

(defgeneric polygon-points (shape)
  (:documentation "Return the vertices in traversal order. The closing edge is implicit."))
(defgeneric polygon-coordinates (shape)
  (:documentation "Return alternating X,Y coordinates in traversal order."))
(defgeneric do-polygon-coordinates (function shape)
  (:documentation "Call FUNCTION with X and Y for each vertex. Return no values."))
(defgeneric do-polygon-segments (function shape)
  (:documentation "Call FUNCTION with X1,Y1,X2,Y2 for each edge, including any closing edge."))
(defgeneric polyline-closed-p (shape))


(defclass vertex-sequence ()
  ((coords :initarg :coordinates :initform nil :accessor %coords)
   (points :initarg :points :initform nil :accessor %points)))

(defun vertex-coordinates (points)
  ;; The coordinate utility accepts standard points only. This protocol
  ;; also admits client-defined points through POINT-POSITION.
  (let ((coords (make-array (* 2 (length points)))) (i 0))
    (map nil (lambda (point)
               (multiple-value-bind (x y) (point-position point)
                 (setf (aref coords i) x (aref coords (1+ i)) y)
                 (incf i 2)))
         points)
    coords))

(defmethod polygon-points
    ((polygon vertex-sequence))
  (or (%points polygon)
      ; If %points empty, %coords will not be
      (let* ((coords (%coords polygon))
             (npoints (truncate (length coords) 2))
             (points (make-array npoints)))
        (loop for i below npoints do
          (setf (aref points i) (make-point (aref coords (* i 2)) (aref coords (1+ (* i 2))))))
        (setf (%points polygon) points))))

(defmethod polygon-coordinates
    ((polygon vertex-sequence))
  (or (%coords polygon)
      ; If %coords empty, %points will not be
      (setf (%coords polygon) (vertex-coordinates (%points polygon)))))

(defmethod polygon-coordinates (shape)
  (vertex-coordinates (polygon-points shape)))

;; Implementations outside the standard mixin need only supply their
;; vertices and, for polylines, the closure flag.
(defmethod do-polygon-coordinates (function shape)
  (do-coordinates function (polygon-coordinates shape))
  (values))

(defmethod do-polygon-coordinates
    (function (polygon vertex-sequence))
  (if (%coords polygon)
      (do-coordinates function (%coords polygon))
      (map nil (lambda (point) (multiple-value-call function (point-position point)))
           (%points polygon)))
  (values))

(defmethod do-polygon-segments
    (function polygon)
  (let (x1 y1 x y)
    (do-polygon-coordinates
     (lambda (nx ny)
       (if x (funcall function x y nx ny) (setf x1 nx y1 ny))
       (setf x nx y ny))
     polygon)
    (when (and x (polyline-closed-p polygon))
      (funcall function x y x1 y1)))
  (values))

(defmethod box-edges
    ((polygon polygon))
  (coordinate-sequence-box (polygon-coordinates polygon)))


(defclass standard-polyline (vertex-sequence polyline)
  ((closed :initarg :closed :initform nil :reader polyline-closed-p)))

(defun polyline-p (object) (typep object 'polyline))

(defun make-polyline
    (coord-seq &key closed)
  (assert (evenp (length coord-seq)) ()
          "There must be an even number of coordinates in ~S" coord-seq)
  (make-instance 'standard-polyline :coordinates (coerce coord-seq 'simple-vector)
                                    :closed closed))

(defun make-polyline* (points &key closed)
  (make-instance 'standard-polyline :points (coerce points 'simple-vector) :closed closed))

(defmethod make-instance
    ((class (eql (find-class 'polyline))) &rest args &key points coordinates closed)
  (declare (ignore args))
  (if coordinates (make-polyline coordinates :closed closed)
      (make-polyline* points :closed closed)))

;; The transform returns X then Y. Do not reverse them as in the Dylan loop.
(defmethod transform-region ((tr transform) (r polyline))
  (make-polyline (transform-coordinate-sequence tr (polygon-coordinates r))
                 :closed (polyline-closed-p r)))

(defmethod region-equal ((a polyline) (b polyline))
  (and (eq (polyline-closed-p a) (polyline-closed-p b))
       (equalp (polygon-coordinates a) (polygon-coordinates b))))

(defmethod box-edges ((r polyline))
  (coordinate-sequence-box (polygon-coordinates r)))

(defmethod region-empty-p ((r polyline)) (< (length (polygon-coordinates r)) 4))


(defclass standard-polygon (vertex-sequence polygon) ())

(defun polygon-p (object) (typep object 'polygon))

(defun make-polygon
    (coord-seq)
  (assert (evenp (length coord-seq)) ()
          "There must be an even number of coordinates in ~S" coord-seq)
  (make-instance 'standard-polygon :coordinates (coerce coord-seq 'simple-vector)))

(defun make-polygon* (points)
  (make-instance 'standard-polygon :points (coerce points 'simple-vector)))

(defmethod make-instance
    ((class (eql (find-class 'polygon))) &rest args &key points coordinates)
  (declare (ignore args))
  (if coordinates (make-polygon coordinates) (make-polygon* points)))

(defmethod polyline-closed-p ((r polygon)) t)

(defmethod transform-region ((tr transform) (r polygon))
  (make-polygon (transform-coordinate-sequence tr (polygon-coordinates r))))

(defmethod region-equal ((a polygon) (b polygon))
  (equalp (polygon-coordinates a) (polygon-coordinates b)))

(defmethod region-empty-p ((r polygon)) (< (length (polygon-coordinates r)) 6))

(defun on-segment-p (x y x1 y1 x2 y2)
  (and (<= (min x1 x2) x (max x1 x2)) (<= (min y1 y2) y (max y1 y2))
       (= (* (- x x1) (- y2 y1)) (* (- y y1) (- x2 x1)))))

(defmethod region-contains-position-p ((r polygon) x y)
  (unless (region-empty-p r)
    (do-polygon-segments (lambda (a b c d)
                           (when (on-segment-p x y a b c d)
                             (return-from region-contains-position-p t))) r)
    (position-inside-polygon-p x y (polygon-coordinates r))))
