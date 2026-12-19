;;; Module:       duim-geometry-internals
;;; Synopsis:     DUIM geometry
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim)

(export '(transform-coordinate-sequence transform-coordinates-into!
          transform transform-p transform-components transform-equal
          +identity-transform+ identity-transform-p translation-transform-p
          scaling-transform-p even-scaling-transform-p rectilinear-transform-p
          rigid-transform-p reflection-transform-p invertible-transform-p
          make-transform make-translation-transform make-scaling-transform
          make-rotation-transform make-reflection-transform
          make-scaling-transform* make-rotation-transform* make-reflection-transform*
          compose-transforms invert-transform
          compose-translation-with-transform compose-transform-with-translation
          compose-scaling-with-transform compose-transform-with-scaling
          compose-rotation-with-transform compose-transform-with-rotation
          transform-position untransform-position transform-distance untransform-distance
          transform-box untransform-box transform-angles untransform-angles
          transform-error singular-transform singular-transform-transform
          make-translation-transform-into! compose-transform-into! compose-translation-into!))

;/ Transformation protocol

(defun transform-p (object) (typep object 'transform))

(defgeneric transform-components (transform)
  (:documentation "Return six reals MXX, MXY, MYX, MYY, TX, TY in row order followed by translation."))
(defgeneric transform-coordinate-sequence (transform coordinates &key copy)
  (:documentation "Return a vector; share only an identity-transformed vector when COPY is false."))
(defgeneric transform-coordinates-into! (transform coordinates result))
  ; Constructors
(defgeneric make-transform (mxx mxy myx myy tx ty))
(defgeneric make-translation-transform (tx ty))
(defgeneric make-scaling-transform (mx my &key origin-x origin-y))
(defgeneric make-scaling-transform* (mx my &key origin))
(defgeneric make-rotation-transform (angle &key origin-x origin-y)
  (:documentation "Rotate by ANGLE radians around the supplied origin (clockwise on a Y-down display)."))
(defgeneric make-rotation-transform* (angle &key origin))
(defgeneric make-reflection-transform (x1 y1 x2 y2))
(defgeneric make-reflection-transform* (p q))
  ; Predicates
(defgeneric transform-equal (first second))
(defgeneric identity-transform-p (transform))
(defgeneric translation-transform-p (transform))
(defgeneric invertible-transform-p (transform))
(defgeneric reflection-transform-p (transform))
(defgeneric rigid-transform-p (transform))
(defgeneric even-scaling-transform-p (transform))
(defgeneric scaling-transform-p (transform))
(defgeneric rectilinear-transform-p (transform))
  ; Composition
(defgeneric compose-transforms (outer inner)
  (:documentation "Return OUTER after INNER, i.e. apply the rightmost argument first."))
(defgeneric compose-translation-with-transform (transform tx ty))
(defgeneric compose-transform-with-translation (transform tx ty))
(defgeneric compose-scaling-with-transform (transform mx my &key origin))
(defgeneric compose-transform-with-scaling (transform mx my &key origin))
(defgeneric compose-rotation-with-transform (transform angle &key origin))
(defgeneric compose-transform-with-rotation (transform angle &key origin))
(defgeneric invert-transform (transform)
  (:documentation "Return the inverse, signalling SINGULAR-TRANSFORM for zero determinant."))
  ; Simple transformations
(defgeneric transform-position (transform x y))
(defgeneric untransform-position (transform x y))
(defgeneric transform-distance (transform dx dy))
(defgeneric untransform-distance (transform dx dy))
(defgeneric transform-angles (transform start end))
(defgeneric untransform-angles (transform start end))
  ; Boxes, by definition, have integer coordinates
(defgeneric transform-box (transform x1 y1 x2 y2)
  (:documentation "Return ordered integer edges for two opposite corners. Requires a rectilinear map."))
(defgeneric untransform-box (transform x1 y1 x2 y2))


;/ The identity transform

(defclass identity-transform (transform) ())

(defmethod transform-components ((tr identity-transform))
  (values 1 0 0 1 0 0))

;; DEFVAR preserves the singleton across reloads without a non-EQL DEFCONSTANT.
(defvar +identity-transform+ (make-instance 'identity-transform))


;/ Translation transformations

(defclass translation-transform (transform)
  ((inverse :initform nil :accessor %inverse)
   (tx :initarg :tx :accessor %tx) (ty :initarg :ty :accessor %ty)))


;/ Float translation transformations

(defclass float-translation-transform (translation-transform)
  ((tx :type single-float :initarg :tx)
   (ty :type single-float :initarg :ty)))

(defmethod transform-components
    ((transform float-translation-transform))
  (values 1.0 0.0 0.0 1.0 (%tx transform) (%ty transform)))


;/ Integer translation transformations

(defclass integer-translation-transform (translation-transform)
  ((tx :type integer :initarg :tx)
   (ty :type integer :initarg :ty)))

(defmethod transform-components
    ((transform integer-translation-transform))
  (values 1 0 0 1 (%tx transform) (%ty transform)))


;/ Conditions

(define-condition transform-error (error) ())
(define-condition singular-transform (transform-error)
  ((transform :initarg :transform :reader singular-transform-transform))
  (:report (lambda (c stream)
             (format stream "The transformation ~S is singular."
                     (singular-transform-transform c)))))


;/ Constructors

(defun integral-coordinate-p (x) (= x (truncate x)))

(defmethod make-translation-transform
    ((tx real) (ty real))
  (cond ((and (zerop tx) (zerop ty))
         +identity-transform+)
        ((and (integral-coordinate-p tx) (integral-coordinate-p ty))
         (make-instance 'integer-translation-transform
                        :tx (truncate tx) :ty (truncate ty)))
        (t
         (make-instance 'float-translation-transform
                        :tx (float tx 1.0) :ty (float ty 1.0)))))

;; Dylan's MAKE on the abstract translation type is a factory.
(defmethod make-instance ((class (eql (find-class 'translation-transform))) &rest args &key (tx 0) (ty 0))
  (declare (ignore args))
  (make-translation-transform tx ty))


;/ Predicates

(defmethod transform-equal
    ((tr1 identity-transform) (tr2 identity-transform))
  t)

(defmethod transform-equal
    ((tr1 translation-transform) (tr2 translation-transform))
  (and (= (%tx tr1) (%tx tr2)) ; NB: the translations can be integers or single floats here
       (= (%ty tr1) (%ty tr2))))

;; CL:= is numeric only. Fold Dylan's pointer equality shortcut into this generic.
(defmethod transform-equal
    ((tr1 transform) (tr2 transform))
  (or (eq tr1 tr2)
      (every #'= (multiple-value-list (transform-components tr1))
                 (multiple-value-list (transform-components tr2)))))


; Identity transform?
(defmethod identity-transform-p
    ((transform identity-transform))
  t)

(defmethod identity-transform-p
    ((transform translation-transform))
  nil)


; Translation transform?
(defmethod translation-transform-p
    ((transform identity-transform))
  t)

(defmethod translation-transform-p
    ((transform translation-transform))
  t)


; Invertible transform?
(defmethod invertible-transform-p
    ((transform identity-transform))
  t)

(defmethod invertible-transform-p
    ((transform translation-transform))
  t)


; Reflection transform?
(defmethod reflection-transform-p
    ((transform identity-transform))
  nil)

(defmethod reflection-transform-p
    ((transform translation-transform))
  nil)


; Rigid transform?
(defmethod rigid-transform-p
    ((transform identity-transform))
  t)

(defmethod rigid-transform-p
    ((transform translation-transform))
  t)


; Even scaling transform?
(defmethod even-scaling-transform-p
    ((transform identity-transform))
  t)

(defmethod even-scaling-transform-p
    ((transform translation-transform))
  t)


; Scaling transform?
(defmethod scaling-transform-p
    ((transform identity-transform))
  t)

(defmethod scaling-transform-p
    ((transform translation-transform))
  t)


; Rectilinear transform?
(defmethod rectilinear-transform-p
    ((transform identity-transform))
  t)

(defmethod rectilinear-transform-p
    ((transform translation-transform))
  t)


;/ Inversion

(defmethod invert-transform
    ((transform identity-transform))
  transform)

(defmethod invert-transform
    ((transform translation-transform))
      ; NB: the translations can be integers or single floats here, so this
      ; call might make either a normal or an integer translation
  (make-translation-transform (- (%tx transform)) (- (%ty transform))))

(defgeneric cache-inverse-link-p (transform))
(defmethod cache-inverse-link-p ((tr translation-transform)) t)

(defmethod invert-transform :around ((tr translation-transform))
  (or (%inverse tr)
      (let ((inverse (call-next-method)))
        ;; Never link an immutable inverse back to a mutable source.
        (when (and (typep inverse 'translation-transform) (cache-inverse-link-p tr))
          (setf (%inverse inverse) tr))
        (setf (%inverse tr) inverse))))


;/ Composition operators

(defmethod compose-transforms
    ((tr1 identity-transform) (tr2 transform))
  tr2)

(defmethod compose-transforms
    ((tr1 transform) (tr2 identity-transform))
  tr1)

(defmethod compose-transforms
    ((tr1 identity-transform) (tr2 identity-transform))
  +identity-transform+)

(defmethod compose-transforms
    ((tr1 translation-transform) (tr2 translation-transform))
  ; NB: the translations can be integers or single floats here
  (let ((tx (+ (%tx tr1) (%tx tr2)))
        (ty (+ (%ty tr1) (%ty tr2))))
    (make-translation-transform tx ty)))

(defmethod compose-transforms
    ((tr1 integer-translation-transform) (tr2 integer-translation-transform))
  (let ((tx (+ (%tx tr1) (%tx tr2)))
        (ty (+ (%ty tr1) (%ty tr2))))
    (if (and (zerop tx) (zerop ty))
        +identity-transform+
        (make-instance 'integer-translation-transform :tx tx :ty ty))))


;/ Translation composition operators

(defmethod compose-translation-with-transform
    ((transform identity-transform) (tx real) (ty real))
  (make-translation-transform tx ty))

(defmethod compose-translation-with-transform
    ((transform translation-transform) (tx real) (ty real))
  (let ((tx (float tx 1.0))
        (ty (float ty 1.0)))
    (if (and (zerop tx) (zerop ty))
        transform
        (make-translation-transform (+ tx (%tx transform)) (+ ty (%ty transform))))))

(defmethod compose-translation-with-transform
    ((transform integer-translation-transform) (tx real) (ty real))
  (make-translation-transform (+ (%tx transform) tx) (+ (%ty transform) ty)))

(defmethod compose-transform-with-translation
    ((transform transform) (tx real) (ty real))
  (compose-transforms (make-translation-transform tx ty) transform))


;/ Transforming and untransforming of "spread" points

(defmethod transform-position
    ((transform identity-transform) (x real) (y real))
  (values x y))

(defmethod transform-position
    ((transform translation-transform) (x real) (y real))
  (values (+ x (%tx transform)) (+ y (%ty transform))))

(defmethod transform-position
    ((transform integer-translation-transform) (x real) (y real))
  (values (+ x (%tx transform)) (+ y (%ty transform))))

(defmethod transform-position
    ((transform integer-translation-transform) (x integer) (y integer))
  (values (+ x (%tx transform)) (+ y (%ty transform))))

(defmethod untransform-position
    ((transform identity-transform) (x real) (y real))
  (values x y))

(defmethod untransform-position
    ((transform translation-transform) (x real) (y real))
  (values (- x (%tx transform)) (- y (%ty transform))))

(defmethod untransform-position
    ((transform integer-translation-transform) (x real) (y real))
  (values (- x (%tx transform)) (- y (%ty transform))))

(defmethod untransform-position
    ((transform integer-translation-transform) (x integer) (y integer))
  (values (- x (%tx transform)) (- y (%ty transform))))


;/ Transforming and untransforming of distances

(defmethod transform-distance
    ((transform identity-transform) (dx real) (dy real))
  (values dx dy))

(defmethod transform-distance
    ((transform translation-transform) (dx real) (dy real))
  (values dx dy))

(defmethod transform-distance
    ((transform translation-transform) (dx integer) (dy integer))
  (values dx dy))

(defmethod untransform-distance
    ((transform identity-transform) (dx real) (dy real))
  (values dx dy))

(defmethod untransform-distance
    ((transform translation-transform) (dx real) (dy real))
  (values dx dy))

(defmethod untransform-distance
    ((transform translation-transform) (dx integer) (dy integer))
  (values dx dy))


;/ Transforming and untransforming of angles

(defmethod transform-angles
    ((transform identity-transform) (start-angle real) (end-angle real))
  (values start-angle end-angle))

(defmethod transform-angles
    ((transform translation-transform) (start-angle real) (end-angle real))
  (values start-angle end-angle))

(defmethod untransform-angles
    ((transform identity-transform) (start-angle real) (end-angle real))
  (values start-angle end-angle))

(defmethod untransform-angles
    ((transform translation-transform) (start-angle real) (end-angle real))
  (values start-angle end-angle))


;/ Transforming and untransforming of "spread" rectangles

(defmethod transform-box
    ((transform identity-transform)
     (x1 integer) (y1 integer) (x2 integer) (y2 integer))
  (values (min x1 x2) (min y1 y2)
         (max x1 x2) (max y1 y2)))

(defmethod transform-box
    ((transform translation-transform)
     (x1 integer) (y1 integer) (x2 integer) (y2 integer))
  (let ((nx1 (+ x1 (%tx transform)))
        (ny1 (+ y1 (%ty transform)))
        (nx2 (+ x2 (%tx transform)))
        (ny2 (+ y2 (%ty transform))))
    (fix-box (min nx1 nx2) (min ny1 ny2)
            (max nx1 nx2) (max ny1 ny2))))

(defmethod transform-box
    ((transform integer-translation-transform)
     (x1 integer) (y1 integer) (x2 integer) (y2 integer))
  (let ((nx1 (+ x1 (%tx transform)))
        (ny1 (+ y1 (%ty transform)))
        (nx2 (+ x2 (%tx transform)))
        (ny2 (+ y2 (%ty transform))))
    (values (min nx1 nx2) (min ny1 ny2)
            (max nx1 nx2) (max ny1 ny2))))

(defmethod untransform-box
    ((transform identity-transform)
     (x1 integer) (y1 integer) (x2 integer) (y2 integer))
  (values (min x1 x2) (min y1 y2)
         (max x1 x2) (max y1 y2)))

(defmethod untransform-box
    ((transform translation-transform)
     (x1 integer) (y1 integer) (x2 integer) (y2 integer))
  (let ((nx1 (- x1 (%tx transform)))
        (ny1 (- y1 (%ty transform)))
        (nx2 (- x2 (%tx transform)))
        (ny2 (- y2 (%ty transform))))
    (fix-box (min nx1 nx2) (min ny1 ny2)
            (max nx1 nx2) (max ny1 ny2))))

(defmethod untransform-box
    ((transform integer-translation-transform)
     (x1 integer) (y1 integer) (x2 integer) (y2 integer))
  (let ((nx1 (- x1 (%tx transform)))
        (ny1 (- y1 (%ty transform)))
        (nx2 (- x2 (%tx transform)))
        (ny2 (- y2 (%ty transform))))
    (values (min nx1 nx2) (min ny1 ny2)
           (max nx1 nx2) (max ny1 ny2))))


; Transforms all of the coordinate pairs in the sequence.  This returns
; the original sequence if the transformation is the identity and COPY?
; is false, otherwise it returns a new vector containing the result.
(defmethod transform-coordinate-sequence
    ((transform transform) (coordinates vector) &key copy)
  (let ((length (coordinate-count coordinates)))
    (if (eq transform +identity-transform+)
        (if copy (copy-seq coordinates) coordinates)
        (let ((result (make-array length)))
          (transform-coordinates-into! transform coordinates result)))))

(defmethod transform-coordinate-sequence
    ((transform transform) (coordinates sequence) &key copy)
  (declare (ignore copy))
  (coordinate-count coordinates)
  (let ((result (coerce coordinates 'simple-vector)))
    (if (eq transform +identity-transform+)
        result
        (transform-coordinates-into! transform result result))))

(defmethod transform-coordinates-into!
    ((transform transform) (coordinates vector) (result vector))
  ; Inline 'do-coordinates' for speed...
  (let ((ncoords (coordinate-count coordinates)))
    (when (< (length result) ncoords) (error "Coordinate destination too short."))
    (loop for i from 0 below ncoords by 2 do
      (let ((x (aref coordinates i))
            (y (aref coordinates (+ i 1))))
        (transform-coordinates! transform x y)
        (setf (aref result i) x)
        (setf (aref result (+ i 1)) y))))
  result)


;/ Mutable integer translation transforms

(defgeneric make-translation-transform-into! (tx ty into))
(defgeneric compose-transform-into! (transform into))
(defgeneric compose-translation-into! (tx ty into))


(defclass mutable-translation-transform (integer-translation-transform) ())
(defmethod cache-inverse-link-p ((tr mutable-translation-transform)) nil)


(defmethod make-translation-transform-into!
    ((tx real) (ty real) (into transform))
  (cond ((and (integral-coordinate-p tx) (integral-coordinate-p ty))
    (make-instance 'mutable-translation-transform
         :tx (truncate tx) :ty (truncate ty)))
  (t
    (make-translation-transform tx ty))))

(defmethod make-translation-transform-into!
    ((tx integer) (ty integer) (into mutable-translation-transform))
  (setf (%tx into) tx)
  (setf (%ty into) ty)
  (setf (%inverse into) nil)
  into)


(defmethod compose-transform-into!
    ((transform transform) (into transform))
  (compose-transforms transform into))

(defmethod compose-transform-into!
    ((transform identity-transform) (into transform))
  into)

(defmethod compose-transform-into!
    ((transform integer-translation-transform) (into mutable-translation-transform))
  (setf (%tx into) (+ (%tx into) (%tx transform)))
  (setf (%ty into) (+ (%ty into) (%ty transform)))
  (setf (%inverse into) nil)
  into)


(defmethod compose-translation-into!
    ((tx real) (ty real) (into transform))
  (compose-translation-with-transform into tx ty))

(defmethod compose-translation-into!
    ((tx real) (ty real) (into mutable-translation-transform))
  (cond ((and (integral-coordinate-p tx) (integral-coordinate-p ty))
    (setf (%tx into) (+ (%tx into) (truncate tx)))
    (setf (%ty into) (+ (%ty into) (truncate ty)))
    (setf (%inverse into) nil)
    into)
  (t
    (compose-translation-with-transform into tx ty))))
