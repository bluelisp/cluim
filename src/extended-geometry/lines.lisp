;;; Module:       duim-extended-geometry-internals
;;; Synopsis:     DUIM extended geometry
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Lines

(in-package #:cluim)

(export '(clip-line-to-box))

(defgeneric line-start-point (line))
(defgeneric line-end-point (line))
(defgeneric line-start-position (line))
(defgeneric line-end-position (line))

(defclass standard-line (vertex-sequence line) ())

(defun line-p (object) (typep object 'line))

(defun make-line
    (start-x start-y end-x end-y)
  (check-type start-x real)
  (check-type start-y real)
  (check-type end-x real)
  (check-type end-y real)
  (make-instance 'standard-line :coordinates (vector start-x start-y end-x end-y)))

(defun make-line*
    (start-point end-point)
  (let ((points (vector start-point end-point)))
    (make-instance 'standard-line :coordinates (vertex-coordinates points)
                                  :points points)))

(defmethod make-instance
    ((class (eql (find-class 'line))) &rest args &key start-point end-point)
  (declare (ignore args))
  (make-line* start-point end-point))

(defmethod line-start-position ((r standard-line))
  (values (aref (%coords r) 0) (aref (%coords r) 1)))

(defmethod line-end-position ((r standard-line))
  (values (aref (%coords r) 2) (aref (%coords r) 3)))

;; For independent implementations, the two positions suffice.
(defmethod polygon-points ((r line))
  (vector (multiple-value-call #'make-point (line-start-position r))
          (multiple-value-call #'make-point (line-end-position r))))

(defmethod line-start-point ((r line)) (aref (polygon-points r) 0))

(defmethod line-end-point ((r line)) (aref (polygon-points r) 1))

(defmethod polyline-closed-p ((r line)) nil)

;; The shared vertex-sequence methods visit both endpoints and one segment.
(defmethod transform-region ((tr transform) (r line))
  (multiple-value-call #'make-line
    (multiple-value-call #'transform-position tr (line-start-position r))
    (multiple-value-call #'transform-position tr (line-end-position r))))

(defmethod box-edges ((line line))
  (multiple-value-bind (sx sy) (line-start-position line)
    (multiple-value-bind (ex ey) (line-end-position line)
      (fix-box (min sx ex) (min sy ey) (max sx ex) (max sy ey)))))

(defmethod region-equal ((a line) (b line))
  (multiple-value-bind (x y) (line-start-position a)
    (multiple-value-bind (xx yy) (line-end-position a)
      (multiple-value-bind (u v) (line-start-position b)
        (multiple-value-bind (uu vv) (line-end-position b)
          (or (and (= x u) (= y v) (= xx uu) (= yy vv))
              (and (= x uu) (= y vv) (= xx u) (= yy v))))))))

(defmethod region-contains-position-p ((r line) x y)
  (and (multiple-value-call #'ltrb-contains-position-p (box-edges r)
         (values (fix-coordinate x) (fix-coordinate y)))
       (multiple-value-call #'position-close-to-line-p x y (line-start-position r) (line-end-position r))))

(defun contains-vertices-p (outer inner)
  (every (lambda (p) (region-contains-region-p outer p)) (polygon-points inner)))

(defmethod region-contains-region-p ((a line) (b line))
  (and (multiple-value-call #'region-contains-position-p a (line-start-position b))
       (multiple-value-call #'region-contains-position-p a (line-end-position b))))

(declaim (ftype function line-intersects-line-p))
(defmethod region-intersects-region-p ((a line) (b line))
  (multiple-value-call #'line-intersects-line-p (line-start-position a) (line-end-position a)
                                                (line-start-position b) (line-end-position b)))

(declaim (ftype function intersect-segments))
(defmethod region-intersection ((a line) (b line))
  (multiple-value-call #'intersect-segments (line-start-position a) (line-end-position a)
                                           (line-start-position b) (line-end-position b)))


;/ Line geometry

;; Test crossings as well as collinear overlaps, including vertical segments.
(declaim (ftype function clip-line-to-box))
(defun intersect-segments (x y xx yy u v uu vv)
  (let* ((dx (- xx x)) (dy (- yy y)) (du (- uu u)) (dv (- vv v))
         (parallel (= (* dx dv) (* dy du)))                ; slopes equal
         (a (- u x)) (b (- v y)))
    (cond ((not parallel)
           (let* ((det (- (* dx dv) (* dy du)))
                  (s (/ (- (* a dv) (* b du)) det))
                  (q (/ (- (* a dy) (* b dx)) det)))
             (if (and (<= 0 s 1) (<= 0 q 1)) (make-point (+ x (* s dx)) (+ y (* s dy))) +nowhere+)))
          ((= dx dy 0) (if (on-segment-p x y u v uu vv) (make-point x y) +nowhere+))
          ((/= (* a dy) (* b dx)) +nowhere+)
          (t (multiple-value-bind (sx sy ex ey)
                 (clip-line-to-box x y xx yy (min u uu) (min v vv) (max u uu) (max v vv))
               (cond ((null sx) +nowhere+)
                     ((and (= sx ex) (= sy ey)) (make-point sx sy))
                     (t (make-line sx sy ex ey))))))))

(defun line-intersects-line-p (sx1 sy1 ex1 ey1 sx2 sy2 ex2 ey2)
  (not (eq +nowhere+ (intersect-segments sx1 sy1 ex1 ey1 sx2 sy2 ex2 ey2))))

; Returns either the new line endpoints, or (#f,#f,#f,#f) if the line is gone
(defun clip-line-to-box
    (x0 y0 x1 y1 left top right bottom)
  (flet ((clip-bound (value lower upper)
           (cond ((< value lower) :below)
                 ((> value upper) :above)))
         (interpolate (u0 v0 u1 v1 u)
           (/ (+ (* (- u1 u) v0) (* (- u u0) v1)) (- u1 u0))))
    (let* ((bx0 (clip-bound x0 left right))
           (by0 (clip-bound y0 top bottom))
           (bx1 (clip-bound x1 left right))
           (by1 (clip-bound y1 top bottom))
           (cy0 by0)
           (cy1 by1))
      (when (or (and bx0 (eq bx0 bx1)) (and by0 (eq by0 by1)))
        (return-from clip-line-to-box (values nil nil nil nil)))
      (when bx0
        (cond ((eq bx0 :below)
               (setf y0 (interpolate x0 y0 x1 y1 left)
                     x0 left))
              (t        (setf ; bx0 == #"above"
                         y0 (interpolate x0 y0 x1 y1 right)
                         x0 right)))
        (setf cy0 (clip-bound y0 top bottom))
        (when (and cy0 (eq cy0 cy1))
          (return-from clip-line-to-box (values nil nil nil nil))))
      (when bx1
        (cond ((eq bx1 :below)
               (setf y1 (interpolate x0 y0 x1 y1 left)
                     x1 left))
              (t        (setf ; bx1 == #"above"
                         y1 (interpolate x0 y0 x1 y1 right)
                         x1 right)))
        (setf cy1 (clip-bound y1 top bottom))
        (when (and cy1 (eq cy0 cy1))
          (return-from clip-line-to-box (values nil nil nil nil))))
      (when cy0
        (cond ((eq cy0 :below)
               (setf x0 (interpolate y0 x0 y1 x1 top)
                     y0 top))
              (t        (setf ; cy0 == #"above"
                         x0 (interpolate y0 x0 y1 x1 bottom)
                         y0 bottom))))
      (when cy1
        (cond ((eq cy1 :below)
               (setf x1 (interpolate y0 x0 y1 x1 top)
                     y1 top))
              (t        (setf ; cy0 == #"above"
                         x1 (interpolate y0 x0 y1 x1 bottom)
                         y1 bottom))))
      (values x0 y0 x1 y1))))

(defmethod region-contains-position-p ((r polyline) x y)
  (do-polygon-segments (lambda (a b c d)
                         (when (region-contains-position-p (make-line a b c d) x y)
                           (return-from region-contains-position-p t))) r)
  nil)

(defun polygon-contact-p (a b)
  (flet ((vertex-inside (outer inner)
           (some (lambda (p) (region-contains-region-p outer p)) (polygon-points inner))))
    (when (or (vertex-inside a b) (and (area-p b) (vertex-inside b a)))
      (return-from polygon-contact-p t)))
  (do-polygon-segments
   (lambda (x y xx yy)
     (do-polygon-segments
      (lambda (u v uu vv)
        (unless (eq +nowhere+ (intersect-segments x y xx yy u v uu vv))
          (return-from polygon-contact-p t))) b)) a)
  nil)

(defmethod region-intersects-region-p ((a polygon) (b polygon)) (polygon-contact-p a b))
(defmethod region-intersects-region-p ((a polygon) (b line)) (polygon-contact-p a b))
(defmethod region-intersects-region-p ((a polygon) (b polyline)) (polygon-contact-p a b))
(defmethod region-intersects-region-p ((a line) (b polygon)) (polygon-contact-p b a))
(defmethod region-intersects-region-p ((a polyline) (b polygon)) (polygon-contact-p b a))
