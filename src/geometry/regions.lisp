;;; Module:       duim-geometry-internals
;;; Synopsis:     DUIM geometry
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ The basic region protocol

(in-package #:cluim)

(export '(region region-set point standard-point path area make-point point-x point-y
          region-p region-set-p point-p path-p area-p everywhere-p
          point-position +nowhere+ +everywhere+ region-empty-p region-equal
          region-contains-position-p region-contains-region-p region-intersects-region-p
          region-union region-intersection region-difference region-set-function
          region-set-regions do-regions transform-region untransform-region
          transform-region! untransform-region!
          rectangle make-rectangle rectangle-left rectangle-top rectangle-right
          rectangle-bottom rectangle-edges))

(progn
  ; Basic protocol
  (defgeneric region-empty-p (region))
  (defgeneric region-equal (region1 region2)
    (:documentation "Test identity first, then geometric equality; CL:= remains numeric."))
  (defgeneric region-contains-position-p (region x y))
  (defgeneric region-contains-region-p (region1 region2))
  (defgeneric region-intersects-region-p (region1 region2))
  (defgeneric region-union (region1 region2))
  (defgeneric region-intersection (region1 region2))
  (defgeneric region-difference (region1 region2))
  ; Compound regions
  (defgeneric do-regions (function region &key normalize)
    (:documentation "Call FUNCTION on each immediate component, in order, and return no values."))
  (defgeneric region-set-function (region))
  (defgeneric region-set-regions (region &key normalize)
    (:documentation "Return the component vector; normalize box sets by :X-BANDING or :Y-BANDING."))
  ; Regions meet transforms
  (defgeneric transform-region (transform region))
  (defgeneric untransform-region (transform region))
  (defgeneric transform-region! (transform region)
    (:documentation "Transform REGION, reusing its storage when possible. Use the result."))
  (defgeneric untransform-region! (transform region)))


;/ The basic region classes

(defun region-p (object) (typep object 'region))
(defun region-set-p (object) (typep object 'region-set))
(defun point-p (object) (typep object 'point))
(defun path-p (object) (typep object 'path))
(defun area-p (object) (typep object 'area))

(defmethod untransform-region
    ((transform transform) (region region))
  (transform-region (invert-transform transform) region))

; The default method creates a new region
(defmethod transform-region!
    ((transform transform) (region region))
  (transform-region transform region))

; The default method creates a new region
(defmethod untransform-region!
    ((transform transform) (region region))
  (transform-region! (invert-transform transform) region))

(defmethod region-equal :around
    ((region1 region) (region2 region))
  (or (eq region1 region2)
      (call-next-method)))


;/ General cases of region arithmetic

; Exclude the general case of 'region-equal'
(defmethod region-equal
    ((region1 region) (region2 region))
  nil)

; Exclude the general case of 'region-contains-position?'
(defmethod region-contains-position-p
    ((region region) (x real) (y real))
  nil)

; Exclude the general case of 'region-contains-region?'
(defmethod region-contains-region-p
    ((region1 region) (region2 region))
  nil)

; Exclude the general case of 'region-intersects-region?'
(defmethod region-intersects-region-p
    ((region1 region) (region2 region))
  nil)

(defmethod region-empty-p ((region region))
  nil)


;/ Nowhere

(defclass nowhere (region) ())

(defvar +nowhere+ (make-instance 'nowhere))

(defmethod region-equal
    ((nowhere1 nowhere) (nowhere2 nowhere))
  t)

(defmethod region-contains-region-p
    ((region region) (nowhere nowhere))
  t)

(defmethod region-contains-region-p
    ((nowhere nowhere) (region region))
  nil)

(defmethod region-contains-region-p
    ((nowhere1 nowhere) (nowhere2 nowhere))
  nil)

(defmethod region-empty-p ((region nowhere))
  t)

(defmethod transform-region
    ((transform transform) (region nowhere))
  region)


;/ Everywhere

(defclass everywhere (region) ())

(defvar +everywhere+ (make-instance 'everywhere))

(defun everywhere-p (region)
  (eq region +everywhere+))

(defmethod region-equal
    ((everywhere1 everywhere) (everywhere2 everywhere))
  t)

(defmethod region-contains-position-p
    ((everywhere everywhere) (x real) (y real))
  t)

(defmethod region-contains-region-p
    ((region region) (everywhere everywhere))
  nil)

(defmethod region-contains-region-p
    ((everywhere everywhere) (region region))
  t)

(defmethod region-contains-region-p
    ((everywhere1 everywhere) (everywhere2 everywhere))
  t)

(defmethod region-intersects-region-p
    ((everywhere everywhere) (region region))
  (not (eq region +nowhere+)))

(defmethod region-intersects-region-p
    ((region region) (everywhere everywhere))
  (not (eq region +nowhere+)))

(defmethod region-intersects-region-p
    ((everywhere1 everywhere) (everywhere2 everywhere))
  t)

(defmethod region-empty-p ((region everywhere))
  nil)

(defmethod transform-region
    ((transform transform) (region everywhere))
  region)


;/ Points

(defgeneric point-position (point))
(defgeneric point-x (point))
(defgeneric (setf point-x) (value point))
(defgeneric point-y (point))
(defgeneric (setf point-y) (value point))

(defclass standard-point (point)
  ((point-x :accessor point-x :type real
            :initarg :x :initform (error "Missing point :X"))
   (point-y :accessor point-y :type real
            :initarg :y :initform (error "Missing point :Y"))))

(defun make-point
    (x y)
  (make-instance 'standard-point :x x :y y))

(defmethod make-instance
    ((class (eql (find-class 'point))) &rest args &key x y)
  (declare (ignore args))
  (make-point x y))

(defmethod shared-initialize :before
    ((point standard-point) slot-names &key (x nil x-p) (y nil y-p))
  (declare (ignore slot-names))
  (when x-p (check-type x real))
  (when y-p (check-type y real)))

(defmethod (setf point-x) :before (value (point standard-point))
  (check-type value real))

(defmethod (setf point-y) :before (value (point standard-point))
  (check-type value real))

(defmethod point-position
    ((point point))
  (values (point-x point) (point-y point)))

(defmethod region-equal
    ((point1 point) (point2 point))
  (and (= (point-x point1) (point-x point2))
       (= (point-y point1) (point-y point2))))

(defmethod transform-region
    ((transform transform) (point point))
  (multiple-value-bind (x y) (transform-position transform (point-x point) (point-y point))
    (make-point x y)))

(defgeneric box-edges (region)
  (:documentation "Required primitive. Return left, top, right, bottom; positive Y runs down."))

(defmethod box-edges
    ((point point))
  (fix-box (point-x point) (point-y point)
          (+ (point-x point) 1) (+ (point-y point) 1)))

(defmethod region-contains-position-p
    ((point point) (x real) (y real))
  (and (= (point-x point) x)
       (= (point-y point) y)))

(defmethod region-contains-region-p
    ((point1 point) (point2 point))
  (region-equal point1 point2))

(defmethod region-contains-region-p
    ((region region) (point point))
  (region-contains-position-p region (point-x point) (point-y point)))

(defmethod region-intersects-region-p
    ((point1 point) (point2 point))
  (region-equal point1 point2))

(defmethod region-intersects-region-p
    ((point point) (region region))
  (region-contains-position-p region (point-x point) (point-y point)))

(defmethod region-intersects-region-p
    ((region region) (point point))
  (region-contains-position-p region (point-x point) (point-y point)))

(defmethod region-intersection
    ((point1 point) (point2 point))
  (if (region-equal point1 point2)
      point1
      +nowhere+))


;/ Region Sets

(defmethod region-set-function ((region region))
  #'region-union)

(defmethod region-set-regions
    ((region region) &key normalize)
  (declare (ignore normalize))
  (vector region))

(defmethod region-set-regions
    ((region region-set) &key normalize)
  (declare (ignore normalize))
  (error "Region set ~S must implement REGION-SET-REGIONS." region))

(defmethod do-regions
    (function (region region) &key normalize)
  (declare (ignore normalize))
  (funcall function region)
  (values))

(defmethod do-regions
    (function (region region-set) &rest args &key normalize)
  (declare (dynamic-extent args) (ignore normalize))
  (map nil function (apply #'region-set-regions region args))
  (values))

(defmethod region-empty-p ((region region-set))
  (do-regions (lambda (part)
                (unless (region-empty-p part)
                  (return-from region-empty-p nil)))
              region)
  t)

(defmethod region-contains-position-p
    ((region-set region-set) (x real) (y real))
  (block found
    (flet ((contains-position-p (region)
             (when (region-contains-position-p region x y)
               (return-from found t))))
      (do-regions #'contains-position-p region-set))
    nil))

(defmethod region-contains-region-p
    ((region-set region-set) (other-region region))
  (block found
    (flet ((contains-region-p (region)
             (when (region-contains-region-p region other-region)
               (return-from found t))))
      (do-regions #'contains-region-p region-set))
    nil))

(defmethod region-intersects-region-p
    ((region-set region-set) (other-region region))
  (do-regions (lambda (region)
                (when (region-intersects-region-p region other-region)
                  (return-from region-intersects-region-p t)))
              region-set)
  nil)

(defmethod region-intersects-region-p
    ((region region) (region-set region-set))
  (region-intersects-region-p region-set region))

(defmethod box-edges
    ((region-set region-set))
  (let ((left +largest-coordinate+)
        (top +largest-coordinate+)
        (right +smallest-coordinate+)
        (bottom +smallest-coordinate+))
    (flet ((add-region (region)
             (multiple-value-bind (rl rt rr rb) (box-edges region)
               (setf left (min left rl)
                     top (min top rt)
                     right (max right rr)
                     bottom (max bottom rb)))))
      (do-regions #'add-region region-set))
    (values left top right bottom)))


;; Rectangles are continuous areas, not integer device bounds.
(defclass rectangle (area)
  ((left :initarg :left :reader rectangle-left)
   (top :initarg :top :reader rectangle-top)
   (right :initarg :right :reader rectangle-right)
   (bottom :initarg :bottom :reader rectangle-bottom)))

(defun make-rectangle (left top right bottom)
  (make-instance 'rectangle :left (min left right) :top (min top bottom)
                            :right (max left right) :bottom (max top bottom)))
(defgeneric rectangle-edges (rectangle))
(defmethod rectangle-edges ((r rectangle))
  (values (rectangle-left r) (rectangle-top r) (rectangle-right r) (rectangle-bottom r)))
(defmethod box-edges ((r rectangle)) (multiple-value-call #'fix-box (rectangle-edges r)))

(defmethod region-empty-p ((r rectangle))
  (or (= (rectangle-left r) (rectangle-right r))
      (= (rectangle-top r) (rectangle-bottom r))))
(defgeneric transform-rectangle-as-polygon (transform rectangle))
(defmethod transform-region ((tr transform) (r rectangle))
  (if (rectilinear-transform-p tr)
      (multiple-value-call #'make-rectangle
        (transform-position tr (rectangle-left r) (rectangle-top r))
        (transform-position tr (rectangle-right r) (rectangle-bottom r)))
      (transform-rectangle-as-polygon tr r)))
