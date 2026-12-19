;;; Module:       duim-geometry-internals
;;; Synopsis:     DUIM geometry
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Transformation protocol

(define-protocol <<transform-protocol>>
  function (transform-components
    transform :: <transform>)
 (=> mxx :: <real> mxy :: <real> myx :: <real> myy :: <real>
     tx :: <real> ty :: <real>)
  function (transform-coordinate-sequence
    transform :: <transform> coordinates :: <sequence> &key copy?)
 (=> coordinates :: <vector>)
  ; Constructors
  function (make-transform
    mxx :: <real> mxy :: <real> myx :: <real> myy :: <real>
     tx :: <real> ty :: <real>) (=> transform :: <transform>)
  function (make-translation-transform
    tx :: <real> ty :: <real>) (=> transform :: <transform>)
  function (make-scaling-transform
    mx :: <real> my :: <real> &key origin-x origin-y)
 (=> transform :: <transform>)
  function (make-scaling-transform*
    mx :: <real> my :: <real> &key origin) (=> transform :: <transform>)
  function (make-rotation-transform
    angle :: <real> &key origin-x origin-y) (=> transform :: <transform>)
  function (make-rotation-transform*
    angle :: <real> &key origin) (=> transform :: <transform>)
  function (make-reflection-transform
    x1 :: <real> y1 :: <real> x2 :: <real> y2 :: <real>)
 (=> transform :: <transform>)
  function (make-reflection-transform*
    point-1 :: <point> point-2 :: <point>) (=> transform :: <transform>)
  ; Predicates
  function (transform-equal
    transform1 :: <transform> transform2 :: <transform>)
 (=> true? :: <boolean>)
  function (identity-transform?
    transform :: <transform>) (=> true? :: <boolean>)
  function (translation-transform?
    transform :: <transform>) (=> true? :: <boolean>)
  function (invertible-transform?
    transform :: <transform>) (=> true? :: <boolean>)
  function (reflection-transform?
    transform :: <transform>) (=> true? :: <boolean>)
  function (rigid-transform?
    transform :: <transform>) (=> true? :: <boolean>)
  function (even-scaling-transform?
    transform :: <transform>) (=> true? :: <boolean>)
  function (scaling-transform?
    transform :: <transform>) (=> true? :: <boolean>)
  function (rectilinear-transform?
    transform :: <transform>) (=> true? :: <boolean>)
  ; Composition
  function (compose-transforms
    transform1 :: <transform> transform2 :: <transform>)
 (=> transform :: <transform>)
  function (compose-translation-with-transform
    transform :: <transform> tx :: <real> ty :: <real>)
 (=> transform :: <transform>)
  function (compose-transform-with-translation
    transform :: <transform> tx :: <real> ty :: <real>)
 (=> transform :: <transform>)
  function (compose-scaling-with-transform
    transform :: <transform> mx :: <real> my :: <real> &key origin)
 (=> transform :: <transform>)
  function (compose-transform-with-scaling
    transform :: <transform> mx :: <real> my :: <real> &key origin)
 (=> transform :: <transform>)
  function (compose-rotation-with-transform
    transform :: <transform> angle :: <real> &key origin)
 (=> transform :: <transform>)
  function (compose-transform-with-rotation
    transform :: <transform> angle :: <real> &key origin)
 (=> transform :: <transform>)
  function (invert-transform
    transform :: <transform>) (=> transform :: <transform>)
  ; Simple transformations
  function (transform-position
    transform :: <transform> x :: <real> y :: <real>)
 (=> x :: <real> y :: <real>)
  function (untransform-position
    transform :: <transform> x :: <real> y :: <real>)
 (=> x :: <real> y :: <real>)
  function (transform-distance
    transform :: <transform> dx :: <real> dy :: <real>)
 (=> dx :: <real> dy :: <real>)
  function (untransform-distance
    transform :: <transform> dx :: <real> dy :: <real>)
 (=> dx :: <real> dy :: <real>)
  function (transform-angles
    transform :: <transform> start-angle :: <real> end-angle :: <real>)
 (=> start-angle :: <real> end-angle :: <real>)
  function (untransform-angles
    transform :: <transform> start-angle :: <real> end-angle :: <real>)
 (=> start-angle :: <real> end-angle :: <real>)
  ; Boxes, by definition, have integer coordinates
  function (transform-box
    transform :: <transform> x1 :: <integer> y1 :: <integer> x2 :: <integer> y2 :: <integer>)
 (=> left :: <integer> top :: <integer> right :: <integer> bottom :: <integer>)
  function (untransform-box
    transform :: <transform> x1 :: <integer> y1 :: <integer> x2 :: <integer> y2 :: <integer>)
(=> left :: <integer> top :: <integer> right :: <integer> bottom :: <integer>))


;/ The identity transform

(defclass <identity-transform> (<transform>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<identity-transform>))
(define-domain initialize sealed <identity-transform>)

(defmethod transform-components
    ((transform <identity-transform>)) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (mxx <integer>) (mxy <integer>) (myx <integer>) (myy <integer>)
     (tx <integer>) (ty <integer>)))
  (values 1 0 0 1 0 0))

(defconstant $identity-transform (make <identity-transform>) (declare (dylan-type $identity-transform <identity-transform>)))


;/ Translation transformations

(defclass <translation-transform> (<transform>) ((dylan-slot
  sealed slot %inverse :: false-or (<translation-transform>) = nil)) (declare (dylan-modifiers open abstract)))


;/ Float translation transformations

(defclass <float-translation-transform> (<translation-transform>) ((dylan-slot
  sealed slot %tx :: <single-float> ,
    :required-init-keyword :tx) (dylan-slot
  sealed slot %ty :: <single-float> ,
    :required-init-keyword :ty)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<float-translation-transform>))
(define-domain initialize sealed <float-translation-transform>)

(defmethod transform-components
    ((transform <float-translation-transform>)) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (mxx <single-float>) (mxy <single-float>) (myx <single-float>) (myy <single-float>)
     (tx <single-float>) (ty <single-float>)))
  (values 1.0 0.0 0.0 1.0 (%tx transform) (%ty transform)))


;/ Integer translation transformations

(defclass <integer-translation-transform> (<translation-transform>) ((dylan-slot
  sealed slot %tx :: <integer> ,
    :required-init-keyword :tx) (dylan-slot
  sealed slot %ty :: <integer> ,
    :required-init-keyword :ty)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<integer-translation-transform>))
(define-domain initialize sealed <integer-translation-transform>)

(defmethod transform-components
    ((transform <integer-translation-transform>)) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (mxx <integer>) (mxy <integer>) (myx <integer>) (myy <integer>)
     (tx <integer>) (ty <integer>)))
  (values 1 0 0 1 (%tx transform) (%ty transform)))


;/ Conditions

(defclass <transform-error> (<error>) () (declare (dylan-modifiers open abstract)))

(defclass <singular-transform> (<transform-error>) ((dylan-slot
  sealed constant slot %transform ,
    :required-init-keyword :transform)) (declare (dylan-modifiers sealed)))

(defmethod condition-to-string
    ((condition <singular-transform>)) (declare (dylan-results (string <string>)))
  (format-to-string "The transformation %= is singular" (%transform condition)))


;/ Constructors

(defmethod make-translation-transform
    ((tx <real>) (ty <real>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (transform <transform>)))
  (dylan-case
    (and (zero? tx) (zero? ty)) =>
      $identity-transform
    (and (integral? tx) (integral? ty)) =>
      (make <integer-translation-transform>
           :tx (truncate tx) :ty (truncate ty))
    otherwise =>
      (make <float-translation-transform>
           :tx (as <single-float> tx) :ty (as <single-float> ty))))

(defmethod make
    ((class (eql <translation-transform>)) &key (tx 0) (ty 0)) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (transform <transform>)))
  (make-translation-transform tx ty))


;/ Predicates

(defmethod =
    ((tr1 <transform>) (tr2 <transform>)) (declare (dylan-results (true? <boolean>)))
  (or (eq tr1 tr2)
  (transform-equal tr1 tr2)))

(defmethod transform-equal
    ((tr1 <identity-transform>) (tr2 <identity-transform>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  t)

(defmethod transform-equal
    ((tr1 <translation-transform>) (tr2 <translation-transform>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  (and (equal (%tx ; NB: the translations can be integers or single floats here
    tr1) (%tx tr2))
  (equal (%ty tr1) (%ty tr2))))

(defmethod transform-equal
    ((tr1 <transform>) (tr2 <transform>)) (declare (dylan-results (true? <boolean>)))
  (multiple-value-bind (mxx1 mxy1 myx1 myy1 tx1 ty1) (transform-components tr1))
  (multiple-value-bind (mxx2 mxy2 myx2 myy2 tx2 ty2) (transform-components tr2))
  (and (and (and (and (and (equal mxx1 mxx2)
  (equal mxy1 mxy2))
  (equal myx1 myx2))
  (equal myy1 myy2))
  (equal tx1 tx2))
  (equal ty1 ty2)))


; Identity transform?
(defmethod identity-transform?
    ((transform <identity-transform>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  t)

(defmethod identity-transform?
    ((transform <translation-transform>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  nil)


; Translation transform?
(defmethod translation-transform?
    ((transform <identity-transform>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  t)

(defmethod translation-transform?
    ((transform <translation-transform>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  t)


; Invertible transform?
(defmethod invertible-transform?
    ((transform <identity-transform>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  t)

(defmethod invertible-transform?
    ((transform <translation-transform>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  t)


; Reflection transform?
(defmethod reflection-transform?
    ((transform <identity-transform>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  nil)

(defmethod reflection-transform?
    ((transform <translation-transform>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  nil)


; Rigid transform?
(defmethod rigid-transform?
    ((transform <identity-transform>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  t)

(defmethod rigid-transform?
    ((transform <translation-transform>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  t)


; Even scaling transform?
(defmethod even-scaling-transform?
    ((transform <identity-transform>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  t)

(defmethod even-scaling-transform?
    ((transform <translation-transform>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  t)


; Scaling transform?
(defmethod scaling-transform?
    ((transform <identity-transform>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  t)

(defmethod scaling-transform?
    ((transform <translation-transform>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  t)


; Rectilinear transform?
(defmethod rectilinear-transform?
    ((transform <identity-transform>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  t)

(defmethod rectilinear-transform?
    ((transform <translation-transform>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  t)


;/ Inversion

(defmethod invert-transform
    ((transform <identity-transform>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (transform <transform>)))
  transform)

(defmethod invert-transform
    ((transform <translation-transform>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (transform <transform>)))
  (or (%inverse transform)
  (progn
      ; NB: the translations can be integers or single floats here, so this
      ; call might make either a normal or an integer translation
      (let ((inverse (make-translation-transform (- (%tx transform)) (- (%ty transform))))) (declare (dylan-type inverse <translation-transform>)))
      (setf (%inverse inverse) transform)
      (setf (%inverse transform) inverse)
      inverse)))


;/ Composition operators

(defmethod compose-transforms
    ((tr1 <identity-transform>) (tr2 <transform>)) (declare (dylan-results (transform <transform>)))
  tr2)

(defmethod compose-transforms
    ((tr1 <transform>) (tr2 <identity-transform>)) (declare (dylan-results (transform <transform>)))
  tr1)

(defmethod compose-transforms
    ((tr1 <identity-transform>) (tr2 <identity-transform>)) (declare (dylan-results (transform <transform>)))
  $identity-transform)

(defmethod compose-transforms
    ((tr1 <translation-transform>) (tr2 <translation-transform>))
 (declare (dylan-results (transform <transform>)))
  ; NB: the translations can be integers or single floats here
  (let ((tx (+ (%tx tr1) (%tx tr2)))))
  (let ((ty (+ (%ty tr1) (%ty tr2)))))
  (make-translation-transform tx ty))

(defmethod compose-transforms
    ((tr1 <integer-translation-transform>) (tr2 <integer-translation-transform>))
 (declare (dylan-results (transform <transform>)))
  (let ((tx (+ (%tx tr1) (%tx tr2)))))
  (let ((ty (+ (%ty tr1) (%ty tr2)))))
  (cond ((and (zero? tx) (zero? ty))
    $identity-transform)
  (t
    (make <integer-translation-transform> :tx tx :ty ty))))


;/ Translation composition operators

(defmethod compose-translation-with-transform
    ((transform <identity-transform>) (tx <real>) (ty <real>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (transform <transform>)))
  (make-translation-transform tx ty))

(defmethod compose-translation-with-transform
    ((transform <translation-transform>) (tx <real>) (ty <real>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (transform <transform>)))
  (let ((tx (as <single-float> tx))))
  (let ((ty (as <single-float> ty))))
  (cond ((and (equal tx 0.0) (equal ty 0.0))
    transform)
  (t
    (let ((tx (+ tx (%tx transform)))))
    (let ((ty (+ ty (%ty transform)))))
    (cond ((and (equal tx 0.0) (equal ty 0.0))
      $identity-transform)
    (t
      (make-translation-transform tx ty))))))

(defmethod compose-translation-with-transform
    ((transform <integer-translation-transform>) (tx <real>) (ty <real>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (transform <transform>)))
  (make-translation-transform (+ (%tx transform) tx) (+ (%ty transform) ty)))

(defmethod compose-transform-with-translation
    ((transform <transform>) (tx <real>) (ty <real>))
 (declare (dylan-results (transform <transform>)))
  (compose-transforms (make-translation-transform tx ty) transform))


;/ Transforming and untransforming of "spread" points

(defmethod transform-position
    ((transform <identity-transform>) (x <real>) (y <real>)) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (x <real>) (y <real>)))
  (values x y))

(defmethod transform-position
    ((transform <translation-transform>) (x <real>) (y <real>)) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (x <real>) (y <real>)))
  (values (+ x (%tx transform)) (+ y (%ty transform))))

(defmethod transform-position
    ((transform <integer-translation-transform>) (x <real>) (y <real>)) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (x <real>) (y <real>)))
  (values (+ x (%tx transform)) (+ y (%ty transform))))

(defmethod transform-position
    ((transform <integer-translation-transform>) (x <integer>) (y <integer>)) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (x <integer>) (y <integer>)))
  (values (+ x (%tx transform)) (+ y (%ty transform))))

(defmethod untransform-position
    ((transform <identity-transform>) (x <real>) (y <real>)) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (x <real>) (y <real>)))
  (values x y))

(defmethod untransform-position
    ((transform <translation-transform>) (x <real>) (y <real>)) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (x <real>) (y <real>)))
  (values (- x (%tx transform)) (- y (%ty transform))))

(defmethod untransform-position
    ((transform <integer-translation-transform>) (x <real>) (y <real>)) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (x <real>) (y <real>)))
  (values (- x (%tx transform)) (- y (%ty transform))))

(defmethod untransform-position
    ((transform <integer-translation-transform>) (x <integer>) (y <integer>)) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (x <integer>) (y <integer>)))
  (values (- x (%tx transform)) (- y (%ty transform))))


;/ Transforming and untransforming of distances

(defmethod transform-distance
    ((transform <identity-transform>) (dx <real>) (dy <real>)) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (x <real>) (y <real>)))
  (values dx dy))

(defmethod transform-distance
    ((transform <translation-transform>) (dx <real>) (dy <real>)) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (dx <real>) (dy <real>)))
  (values dx dy))

(defmethod transform-distance
    ((transform <translation-transform>) (dx <integer>) (dy <integer>)) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (dx <integer>) (dy <integer>)))
  (values dx dy))

(defmethod untransform-distance
    ((transform <identity-transform>) (dx <real>) (dy <real>)) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (dx <real>) (dy <real>)))
  (values dx dy))

(defmethod untransform-distance
    ((transform <translation-transform>) (dx <real>) (dy <real>)) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (dx <real>) (dy <real>)))
  (values dx dy))

(defmethod untransform-distance
    ((transform <translation-transform>) (dx <integer>) (dy <integer>)) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (dx <integer>) (dy <integer>)))
  (values dx dy))


;/ Transforming and untransforming of angles

(defmethod transform-angles
    ((transform <identity-transform>) (start-angle <real>) (end-angle <real>)) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (start-angle <real>) (end-angle <real>)))
  (values start-angle end-angle))

(defmethod transform-angles
    ((transform <translation-transform>) (start-angle <real>) (end-angle <real>)) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (start-angle <real>) (end-angle <real>)))
  (values start-angle end-angle))

(defmethod untransform-angles
    ((transform <identity-transform>) (start-angle <real>) (end-angle <real>)) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (start-angle <real>) (end-angle <real>)))
  (values start-angle end-angle))

(defmethod untransform-angles
    ((transform <translation-transform>) (start-angle <real>) (end-angle <real>)) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (start-angle <real>) (end-angle <real>)))
  (values start-angle end-angle))


;/ Transforming and untransforming of "spread" rectangles

(defmethod transform-box
    ((transform <identity-transform>)
     (x1 <integer>) (y1 <integer>) (x2 <integer>) (y2 <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (values (min x1 x2) (min y1 y2)
         (max x1 x2) (max y1 y2)))

(defmethod transform-box
    ((transform <translation-transform>)
     (x1 <integer>) (y1 <integer>) (x2 <integer>) (y2 <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (let ((nx1 (+ x1 (%tx transform)))))
  (let ((ny1 (+ y1 (%ty transform)))))
  (let ((nx2 (+ x2 (%tx transform)))))
  (let ((ny2 (+ y2 (%ty transform)))))
  (fix-box (min nx1 nx2) (min ny1 ny2)
          (max nx1 nx2) (max ny1 ny2)))

(defmethod transform-box
    ((transform <integer-translation-transform>)
     (x1 <integer>) (y1 <integer>) (x2 <integer>) (y2 <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (left <integer>) (top <integer>)
     (right <integer>) (bottom <integer>)))
  (let ((nx1 (+ x1 (%tx transform)))))
  (let ((ny1 (+ y1 (%ty transform)))))
  (let ((nx2 (+ x2 (%tx transform)))))
  (let ((ny2 (+ y2 (%ty transform)))))
  (values (min nx1 nx2) (min ny1 ny2)
         (max nx1 nx2) (max ny1 ny2)))

(defmethod untransform-box
    ((transform <identity-transform>)
     (x1 <integer>) (y1 <integer>) (x2 <integer>) (y2 <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (values (min x1 x2) (min y1 y2)
         (max x1 x2) (max y1 y2)))

(defmethod untransform-box
    ((transform <translation-transform>)
     (x1 <integer>) (y1 <integer>) (x2 <integer>) (y2 <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (let ((nx1 (- x1 (%tx transform)))))
  (let ((ny1 (- y1 (%ty transform)))))
  (let ((nx2 (- x2 (%tx transform)))))
  (let ((ny2 (- y2 (%ty transform)))))
  (fix-box (min nx1 nx2) (min ny1 ny2)
          (max nx1 nx2) (max ny1 ny2)))

(defmethod untransform-box
    ((transform <integer-translation-transform>)
     (x1 <integer>) (y1 <integer>) (x2 <integer>) (y2 <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (let ((nx1 (- x1 (%tx transform)))))
  (let ((ny1 (- y1 (%ty transform)))))
  (let ((nx2 (- x2 (%tx transform)))))
  (let ((ny2 (- y2 (%ty transform)))))
  (values (min nx1 nx2) (min ny1 ny2)
         (max nx1 nx2) (max ny1 ny2)))


; Transforms all of the coordinate pairs in the sequence.  This returns
; the original sequence if the transformation is the identity and COPY?
; is false, otherwise it returns a new vector containing the result.
(defmethod transform-coordinate-sequence
    ((transform <transform>) (coordinates <vector>) &key copy?)
 (declare (dylan-results (coordinates <vector>)))
  (let ((length (size coordinates))) (declare (dylan-type length <integer>)))
  (assert (even? length)
         "Coordinate sequences must have an even number of x/y pairs")
  (cond ((eq transform $identity-transform)
    (cond (copy? (copy-sequence coordinates)) (t coordinates)))
  (t
    (let ((result (make <simple-vector> :size length))))
    (transform-coordinates-into! transform coordinates result))))

(defmethod transform-coordinate-sequence
    ((transform <transform>) (coordinates <sequence>) &key copy?)
 (declare (dylan-results (coordinates <vector>)))
  (ignore copy?)
  (let ((length (size coordinates))) (declare (dylan-type length <integer>)))
  (assert (even? length)
         "Coordinate sequences must have an even number of x/y pairs")
  (let ((result (as <simple-vector> coordinates))))
  (cond ((eq transform $identity-transform)
    result)
  (t
    (transform-coordinates-into! transform result result))))

(defmethod transform-coordinates-into!
    ((transform <transform>) (coordinates <vector>) (result <vector>))
 (declare (dylan-results (result <vector>)))
  ; Inline 'do-coordinates' for speed...
  (let ((ncoords (size coordinates))) (declare (dylan-type ncoords <integer>)))
  (without-bounds-checks
    (loop for i :: <integer> = 0 then i + 2 ,
         :until i = ncoords do
      (let ((x (aref coordinates i))))
      (let ((y (aref coordinates (+ i 1)))))
      (transform-coordinates! transform x y)
      (setf (aref result i) x)
      (setf (aref result (+ i 1)) y)))
  result)


;/ Mutable integer translation transforms

(defgeneric make-translation-transform-into!
    ((tx <real>) (ty <real>) (into <transform>)))
 (=> into :: <transform>)
(defgeneric compose-transform-into!
    ((transform <transform>) (into <transform>)))
 (=> into :: <transform>)
(defgeneric compose-translation-into!
    ((x <real>) (y <real>) (into <transform>)))
 (=> into :: <transform>)


(defclass <mutable-translation-transform> (<integer-translation-transform>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<mutable-translation-transform>))
(define-domain initialize sealed <mutable-translation-transform>)


(defmethod make-translation-transform-into!
    ((tx <real>) (ty <real>) (into <transform>)) (declare (dylan-results (into <transform>)))
  (cond ((and (integral? tx) (integral? ty))
    (make <mutable-translation-transform>
         :tx (truncate tx) :ty (truncate ty)))
  (t
    (make-translation-transform tx ty))))

(defmethod make-translation-transform-into!
    ((tx <integer>) (ty <integer>) (into <mutable-translation-transform>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (into <mutable-translation-transform>)))
  (setf (%tx into) tx)
  (setf (%ty into) ty)
  (setf (%inverse into) nil)
  into)


(defmethod compose-transform-into!
    ((transform <transform>) (into <transform>))
 (declare (dylan-results (into <transform>)))
  (compose-transforms transform into))

(defmethod compose-transform-into!
    ((transform <identity-transform>) (into <transform>))
 (declare (dylan-results (into <transform>)))
  into)

(defmethod compose-transform-into!
    ((transform <integer-translation-transform>) (into <mutable-translation-transform>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (into <mutable-translation-transform>)))
  (setf (%tx into) (+ (%tx into) (%tx transform)))
  (setf (%ty into) (+ (%ty into) (%ty transform)))
  (setf (%inverse into) nil)
  into)


(defmethod compose-translation-into!
    ((tx <real>) (ty <real>) (into <transform>))
 (declare (dylan-results (into <transform>)))
  (compose-translation-with-transform into tx ty))

(defmethod compose-translation-into!
    ((tx <real>) (ty <real>) (into <mutable-translation-transform>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (into <transform>)))
  (cond ((and (integral? tx) (integral? ty))
    (setf (%tx into) (+ (%tx into) (truncate tx)))
    (setf (%ty into) (+ (%ty into) (truncate ty)))
    (setf (%inverse into) nil)
    into)
  (t
    (compose-translation-with-transform into tx ty))))
