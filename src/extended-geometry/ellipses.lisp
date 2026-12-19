;;; Module:       duim-extended-geometry-internals
;;; Synopsis:     DUIM extended geometry
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Ellipses and elliptical arcs

(in-package #:cluim)

(defgeneric ellipse-center-point (ellipse))
(defgeneric ellipse-center-position (ellipse))
(defgeneric ellipse-radii (ellipse))
(defgeneric ellipse-start-angle (ellipse))
(defgeneric ellipse-end-angle (ellipse))


(defclass conic ()
  ((center-x :initarg :center-x :reader %center-x)
   (center-y :initarg :center-y :reader %center-y)
   (center :initarg :center :reader ellipse-center-point)
   (radii :initarg :radii :reader %radii)
   (start :initarg :start :reader ellipse-start-angle)
   (end :initarg :end :reader ellipse-end-angle)))

(defmethod ellipse-center-position ((r conic))
  (values (%center-x r) (%center-y r)))

(defmethod ellipse-center-point (ellipse)
  (multiple-value-call #'make-point (ellipse-center-position ellipse)))

(defmethod ellipse-radii ((r conic)) (values-list (%radii r)))

(defun make-conic (class center a b c d start end)
  (check-type center point)
  (check-type a real)
  (check-type b real)
  (check-type c real)
  (check-type d real)
  (check-type start (or null real))
  (check-type end (or null real))
  (multiple-value-bind (cx cy) (point-position center)
    (make-instance class :center center :center-x cx :center-y cy
                         :radii (list a b c d)
                         :start (or start (and end 0d0)) :end (or end (and start (* 2 pi))))))

(defmethod region-empty-p ((r elliptical-arc))
  (multiple-value-bind (a b c d) (ellipse-radii r) (= (* a d) (* b c))))

(defmethod region-empty-p ((r ellipse))
  (multiple-value-bind (a b c d) (ellipse-radii r) (= (* a d) (* b c))))

(declaim (ftype function make-ellipse make-elliptical-arc))

;; The radii are a basis. Transforming it already carries the angular
;; coordinates along, so transforming the angles again would rotate twice.
(defun transform-conic (tr r start-angle end-angle)
  (multiple-value-bind (a b c d) (ellipse-radii r)
    (multiple-value-call (if (typep r 'ellipse) #'make-ellipse #'make-elliptical-arc)
      (multiple-value-call #'transform-position tr (ellipse-center-position r))
      (transform-distance tr a b) (transform-distance tr c d)
      :start-angle start-angle :end-angle end-angle)))

(defun arc-sweep (r)
  (let ((span (mod (- (or (ellipse-end-angle r) 0) (or (ellipse-start-angle r) 0)) (* 2 pi))))
    (if (zerop span) (* 2 pi) span)))

(defun arc-includes-p (r angle)
  (or (null (ellipse-start-angle r))
      (<= (mod (- angle (ellipse-start-angle r)) (* 2 pi)) (arc-sweep r))))

(defun conic-position (r angle)
  (multiple-value-bind (x y) (ellipse-center-position r)
    (multiple-value-bind (a b c d) (ellipse-radii r)
      ;; Exact quarter turns must not move an integral edge by one pixel
      ;; when a tiny trigonometric residual is rounded outwards.
      (multiple-value-bind (turn remainder) (round angle (/ pi 2))
        (let ((co (if (zerop remainder) (aref #(1 0 -1 0) (mod turn 4)) (cos angle)))
              (si (if (zerop remainder) (aref #(0 1 0 -1) (mod turn 4)) (sin angle))))
          (values (+ x (* a co) (* c si)) (+ y (* b co) (* d si))))))))

(defun conic-box (r &key (thickness 0))
  (if (null (ellipse-start-angle r))
      (multiple-value-call #'elliptical-arc-box (ellipse-center-position r) (ellipse-radii r)
                           :thickness thickness)
      (multiple-value-bind (a b c d) (ellipse-radii r)
        (let ((angles (list (ellipse-start-angle r) (ellipse-end-angle r)))
              (coords (unless thickness (multiple-value-list (ellipse-center-position r)))))
          (flet ((extrema (x y)
                   (unless (= x y 0)
                     (let ((angle (atan (float y 1d0) (float x 1d0))))
                       (when (arc-includes-p r angle) (push angle angles))
                       (when (arc-includes-p r (+ angle pi)) (push (+ angle pi) angles))))))
            (extrema a c) (extrema b d))
          (dolist (angle angles)
            (multiple-value-bind (x y) (conic-position r angle) (push y coords) (push x coords)))
          (coordinate-sequence-box coords)))))


(defclass standard-elliptical-arc (conic elliptical-arc) ())

(defun elliptical-arc-p (object) (typep object 'elliptical-arc))

;--- Should signal <ellipse-not-well-defined> if the axes are collinear
(defun make-elliptical-arc (x y a b c d &key start-angle end-angle)
  (make-conic 'standard-elliptical-arc (make-point x y) a b c d start-angle end-angle))

;--- Should signal <ellipse-not-well-defined> if the axes are collinear
(defun make-elliptical-arc* (center a b c d &key start-angle end-angle)
  (make-conic 'standard-elliptical-arc center a b c d start-angle end-angle))

(defmethod make-instance
    ((class (eql (find-class 'elliptical-arc))) &rest args
     &key center-point radius-1-dx radius-1-dy radius-2-dx radius-2-dy start-angle end-angle)
  (declare (ignore args))
  (make-elliptical-arc* center-point
                        radius-1-dx radius-1-dy radius-2-dx radius-2-dy
                        :start-angle start-angle :end-angle end-angle))

(defmethod transform-region
    ((transform transform) (ellipse elliptical-arc))
  (let ((start-angle (ellipse-start-angle ellipse))
        (end-angle (ellipse-end-angle ellipse)))
    (when start-angle                ; non-#f => end angle is non-#f
      (assert end-angle))
    (transform-conic transform ellipse start-angle end-angle)))

(defmethod box-edges
    ((ellipse elliptical-arc))
  (conic-box ellipse))

(defun conic-equal (a b)
  (and (equalp (multiple-value-list (ellipse-center-position a))
               (multiple-value-list (ellipse-center-position b)))
       (equalp (multiple-value-list (ellipse-radii a)) (multiple-value-list (ellipse-radii b)))
       (equalp (ellipse-start-angle a) (ellipse-start-angle b))
       (equalp (ellipse-end-angle a) (ellipse-end-angle b))))

(defmethod region-equal
    ((e1 elliptical-arc) (e2 elliptical-arc))
  (conic-equal e1 e2))

(defun conic-contains-position-p (r x y predicate)
  (multiple-value-bind (cx cy) (ellipse-center-position r)
    (multiple-value-bind (a b c d) (ellipse-radii r)
      (let ((dx (- x cx)) (dy (- y cy)) (det (- (* a d) (* b c))))
        (and (not (zerop det))
             (funcall predicate dx dy a b c d)
             (or (= dx dy 0) (null (ellipse-start-angle r))
                 (arc-includes-p r (atan (float (/ (- (* a dy) (* b dx)) det) 1d0)
                                         (float (/ (- (* d dx) (* c dy)) det) 1d0)))))))))

(defmethod region-contains-position-p
    ((ellipse elliptical-arc) x y)
  (and (multiple-value-call #'ltrb-contains-position-p (box-edges ellipse)
         (values (fix-coordinate x) (fix-coordinate y)))
       (conic-contains-position-p ellipse x y #'position-on-thick-ellipse-p)))


(defclass standard-ellipse (conic ellipse) ())

(defun ellipse-p (object) (typep object 'ellipse))

(defun make-ellipse (x y a b c d &key start-angle end-angle)
  (make-conic 'standard-ellipse (make-point x y) a b c d start-angle end-angle))

(defun make-ellipse* (center a b c d &key start-angle end-angle)
  (make-conic 'standard-ellipse center a b c d start-angle end-angle))

(defmethod make-instance
    ((class (eql (find-class 'ellipse))) &rest args
     &key center-point radius-1-dx radius-1-dy radius-2-dx radius-2-dy start-angle end-angle)
  (declare (ignore args))
  (make-ellipse* center-point
                 radius-1-dx radius-1-dy radius-2-dx radius-2-dy
                 :start-angle start-angle :end-angle end-angle))

(defmethod transform-region
    ((transform transform) (ellipse ellipse))
  (let ((start-angle (ellipse-start-angle ellipse))
        (end-angle (ellipse-end-angle ellipse)))
    (when start-angle                ; non-#f => end angle is non-#f
      (assert end-angle))
    (transform-conic transform ellipse start-angle end-angle)))

(defmethod box-edges
    ((ellipse ellipse))
  (conic-box ellipse :thickness nil)        ; filled...
)

(defmethod region-equal
    ((e1 ellipse) (e2 ellipse))
  (conic-equal e1 e2))

(defmethod region-contains-position-p
    ((ellipse ellipse) x y)
  (conic-contains-position-p ellipse x y #'position-inside-ellipse-p))
