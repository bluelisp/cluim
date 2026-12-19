;;; Module:       duim-extended-geometry-internals
;;; Synopsis:     DUIM extended geometry
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Extended transformation protocol

;/ General transformations

(defclass <general-transform> (<transform>) ((dylan-slot
  sealed constant slot %mxx :: <single-float> ,
    :required-init-keyword :mxx) (dylan-slot
  sealed constant slot %mxy :: <single-float> ,
    :required-init-keyword :mxy) (dylan-slot
  sealed constant slot %myx :: <single-float> ,
    :required-init-keyword :myx) (dylan-slot
  sealed constant slot %myy :: <single-float> ,
    :required-init-keyword :myy) (dylan-slot
  sealed constant slot %tx :: <single-float> ,
    :required-init-keyword :tx) (dylan-slot
  sealed constant slot %ty :: <single-float> ,
    :required-init-keyword :ty) (dylan-slot
  sealed slot %inverse :: false-or (<transform>) = nil)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<general-transform>))
(define-domain initialize sealed <general-transform>)

(defmethod transform-components
    ((transform <general-transform>))
 (declare (dylan-results (mxx <single-float>) (mxy <single-float>) (myx <single-float>) (myy <single-float>)
     (tx <single-float>) (ty <single-float>)))
  (values (%mxx transform) (%mxy transform)
         (%myx transform) (%myy transform)
         (%tx transform) (%ty transform)))


;/ Conditions

(defclass <transform-underspecified> (<transform-error>) ((dylan-slot
  sealed constant slot %underspecified-points ,
    :required-init-keyword :points)) (declare (dylan-modifiers sealed)))

(defmethod condition-to-string
    ((condition <transform-underspecified>)) (declare (dylan-results (string <string>)))
  (format-to-string (concatenate 'string "You can't make a transformation from the three collinear points "
                   "(%d,%d), (%d,%d), and (%d,%d)")
                   (aref (%underspecified-points condition) 0)
                   (aref (%underspecified-points condition) 1)
                   (aref (%underspecified-points condition) 2)
                   (aref (%underspecified-points condition) 3)
                   (aref (%underspecified-points condition) 4)
                   (aref (%underspecified-points condition) 5)))

(defclass <reflection-underspecified> (<transform-underspecified>) () (declare (dylan-modifiers sealed)))

(defmethod condition-to-string
    ((condition <reflection-underspecified>)) (declare (dylan-results (string <string>)))
  (format-to-string (concatenate 'string "You can't make a reflection from the two coincident points "
                   "(%d,%d) and (%d,%d)")
                   (aref (%underspecified-points condition) 0)
                   (aref (%underspecified-points condition) 1)
                   (aref (%underspecified-points condition) 2)
                   (aref (%underspecified-points condition) 3)))


;/ Constructors

; External interface ensures everything is a single float
(defmethod make-transform
    ((mxx <real>) (mxy <real>) (myx <real>) (myy <real>)
     (tx <real>) (ty <real>)) (declare (dylan-modifiers sideways))
 (declare (dylan-results (transform <transform>)))
  (make-transform-1
    (as <single-float> mxx) (as <single-float> mxy)
     (as <single-float> myx) (as <single-float> myy)
     (as <single-float> tx) (as <single-float> ty)))

;--- 'sideways' because <transform> is defined in DUIM-Geometry
(defmethod make
    ((class (eql <transform>))
     &key (mxx 1.0) (mxy 0.0) (myx 0.0) (myy 1.0) (tx 0.0) (ty 0.0)) (declare (dylan-modifiers sealed inline sideways))
 (declare (dylan-results (transform <transform>)))
  (make-transform mxx mxy myx myy tx ty))

; Internal version receives single floats
(defmethod make-transform-1
    ((mxx <single-float>) (mxy <single-float>) (myx <single-float>) (myy <single-float>)
     (tx <single-float>) (ty <single-float>))
 (declare (dylan-results (transform <transform>)))
  (dylan-case
    (not (and (and (and (equal mxx 1.0) (equal mxy 0.0)) (equal myx 0.0)) (equal myy 1.0))) =>
      (make <general-transform>
           :mxx mxx :mxy mxy :myx myx :myy myy :tx tx :ty ty)
    (not (and (zero? tx) (zero? ty))) =>
      (cond ((and (integral? tx) (integral? ty))
        (make <integer-translation-transform>
             :tx (truncate tx) :ty (truncate ty)))
      (t
        (make <float-translation-transform>
             :tx (as <single-float> tx) :ty (as <single-float> ty))))
    otherwise =>
      $identity-transform))

(defmethod make-rotation-transform
    ((angle <real>) &key (origin-x 0) (origin-y 0)) (declare (dylan-modifiers sideways))
 (declare (dylan-results (transform <transform>)))
  (let ((angle (as <single-float> (modulo angle $2pi)))))
  (cond ((equal angle 0.0)
    $identity-transform)
  (t
    (let ((cos (cos angle))))
    (let ((sin (sin angle))))
    (let ((one-minus-cos (- 1.0 cos))))
    (let ((origin-x (as <single-float> origin-x))))
    (let ((origin-y (as <single-float> origin-y))))
    (make <general-transform>
         :mxx cos (- :mxy sin)
         :myx sin :myy cos
         :tx (+ (* one-minus-cos origin-x) (* sin origin-y))
         :ty (- (* one-minus-cos origin-y) (* sin origin-x))))))

(defmethod make-rotation-transform*
    ((angle <real>) &key origin) (declare (dylan-modifiers sideways)) (declare (dylan-results (transform <transform>)))
  (cond (origin
    (make-rotation-transform angle
                            :origin-x (point-x origin)
                            :origin-x (point-y origin)))
  (t
    (make-rotation-transform angle))))

(defmethod make-scaling-transform
    ((mx <real>) (my <real>) &key (origin-x 0) (origin-y 0)) (declare (dylan-modifiers sideways))
 (declare (dylan-results (transform <transform>)))
  (let ((mx (as <single-float> mx))))
  (let ((my (as <single-float> my))))
  (cond ((and (equal mx 1.0) (equal my 1.0))
    $identity-transform)
  (t
    (make <general-transform>
         :mxx mx :mxy 0.0
         :myx 0.0 :myy my
         (* (:tx (- 1.0 mx)) (as <single-float> origin-x))
         (* (:ty (- 1.0 my)) (as <single-float> origin-y))))))

(defmethod make-scaling-transform*
    ((mx <real>) (my <real>) &key origin) (declare (dylan-modifiers sideways)) (declare (dylan-results (transform <transform>)))
  (cond (origin
    (make-scaling-transform mx my
                           :origin-x (point-x origin)
                           :origin-y (point-y origin)))
  (t
    (make-scaling-transform mx my))))

(defmethod make-reflection-transform
    ((x1 <real>) (y1 <real>) (x2 <real>) (y2 <real>)) (declare (dylan-modifiers sideways))
 (declare (dylan-results (transform <transform>)))
  (when (and (equal x1 x2) (equal y1 y2))
    (error (make <reflection-underspecified> :points (list x1 y1 x2 y2))))
  (let ((x1 (as <single-float> x1))))
  (let ((y1 (as <single-float> y1))))
  (let ((x2 (as <single-float> x2))))
  (let ((y2 (as <single-float> y2))))
  (let ((nx (- y1 y2))))
  (let ((ny (- x2 x1))))
  (let ((nxx (* nx nx))))
  (let ((nxy (- (* nx ny)))))
  (let ((nyy (* ny ny))))
  ; Now normalize...
  (let ((norm (/ 2.0 (+ nxx nyy)))))
  (setf nxx (* nxx norm))
  (setf nxy (* nxy norm))
  (setf nyy (* nyy norm))
  (make <general-transform>
       :mxx (- 1.0 nxx) :mxy nxy
       :myx nxy :myy (- 1.0 nyy)
       :tx (- (* nxx x1) (* nxy y1)) :ty (- (* nyy y1) (* nxy x1))))

(defmethod make-reflection-transform*
    ((point-1 <standard-point>) (point-2 <standard-point>)) (declare (dylan-modifiers sideways))
 (declare (dylan-results (transform <transform>)))
  (make-reflection-transform (point-x point-1) (point-y point-1)
                            (point-x point-2) (point-y point-2)))

(defmethod make-3-point-transform
    (x1 y1 x2 y2 x3 y3
     x1-image y1-image x2-image y2-image x3-image y3-image) (declare (dylan-modifiers sideways))
 (declare (dylan-results (transform <transform>)))
  (let ((x1y2 (* x1 y2))))
  (let ((x2y1 (* x2 y1))))
  (let ((x2y3 (* x2 y3))))
  (let ((x3y2 (* x3 y2))))
  (let ((x3y1 (* x3 y1))))
  (let ((x1y3 (* x1 y3))))
  (let ((one/det (+ (+ (+ (+ (+ x1y2 (- x2y1)) x2y3) (- x3y2)) x3y1) (- x1y3)))))
  (when (zero? one/det)
    (error (make <transform-underspecified>
               :points (list x1 y1 x2 y2 x3 y3))))
  (setf one/det (/ 1.0 one/det))
  (let ((x2-x1 (- x2 x1))))
  (let ((y1-y2 (- y1 y2))))
  (let ((x3-x2 (- x3 x2))))
  (let ((y2-y3 (- y2 y3))))
  (let ((x1-x3 (- x1 x3))))
  (let ((y3-y1 (- y3 y1))))
  (let ((x1y2-x2y1 (- x1y2 x2y1))))
  (let ((x2y3-x3y2 (- x2y3 x3y2))))
  (let ((x3y1-x1y3 (- x3y1 x1y3))))
  (make-transform
    (* (+ (+ (* x1-image y2-y3) (* x2-image y3-y1)) (* x3-image y1-y2)) one/det)
     (* (+ (+ (* x1-image x3-x2) (* x2-image x1-x3)) (* x3-image x2-x1)) one/det)
     (* (+ (+ (* y1-image y2-y3) (* y2-image y3-y1)) (* y3-image y1-y2)) one/det)
     (* (+ (+ (* y1-image x3-x2) (* y2-image x1-x3)) (* y3-image x2-x1)) one/det)
     (* (+ (+ (* x1-image x2y3-x3y2) (* x2-image x3y1-x1y3)) (* x3-image x1y2-x2y1)) one/det)
     (* (+ (+ (* y1-image x2y3-x3y2) (* y2-image x3y1-x1y3)) (* y3-image x1y2-x2y1)) one/det)))

(defmethod make-3-point-transform*
    (point-1 point-2 point-3
     point-1-image point-2-image point-3-image) (declare (dylan-modifiers sideways))
 (declare (dylan-results (transform <transform>)))
  (make-3-point-transform
    (point-x point-1) (point-y point-1)
     (point-x point-2) (point-y point-2)
     (point-x point-3) (point-y point-3)
     (point-x point-1-image) (point-y point-1-image)
     (point-x point-2-image) (point-y point-2-image)
     (point-x point-3-image) (point-y point-3-image)))


;/ Predicates

(defmethod transform-equal
    ((tr1 <general-transform>) (tr2 <general-transform>)) (declare (dylan-results (true? <boolean>)))
  (and (and (and (and (and (equal (%mxx tr1) (%mxx tr2))
  (equal (%mxy tr1) (%mxy tr2)))
  (equal (%myx tr1) (%myx tr2)))
  (equal (%myy tr1) (%myy tr2)))
  (equal (%tx tr1) (%tx tr2)))
  (equal (%ty tr1) (%ty tr2))))

(defmethod identity-transform? ((transform <general-transform>)) (declare (dylan-results (true? <boolean>)))
  nil)

(defmethod translation-transform? ((transform <general-transform>)) (declare (dylan-results (true? <boolean>)))
  nil)

(defmethod invertible-transform? ((transform <general-transform>)) (declare (dylan-results (true? <boolean>)))
  (not (zero? (- (* (%mxx transform) (%myy transform)) (* (%mxy transform) (%myx transform))))))

(defmethod reflection-transform? ((transform <general-transform>)) (declare (dylan-results (true? <boolean>)))
  (negative? (- (* (%mxx transform) (%myy transform)) (* (%mxy transform) (%myx transform)))))

(defmethod rigid-transform? ((transform <general-transform>)) (declare (dylan-results (true? <boolean>)))
    (and (and (equal (- (* (%mxx transform) (%myy transform)) (* (%mxy transform) (%myx transform))) 1.0)
  (equal (+ (* (%mxx transform) (%mxy transform)) (* (%myx transform) (%myy transform))) 1.0))
  (equal (+ (* (%mxx transform) (%mxx transform)) (* (%myx transform) (%myx transform))) 1.0)))

(defmethod even-scaling-transform? ((transform <general-transform>)) (declare (dylan-results (true? <boolean>)))
  (and (and (equal (%mxy transform) 0.0)
  (equal (%myx transform) 0.0))
  (equal (%mxx transform) (%myy transform))))

(defmethod scaling-transform? ((transform <general-transform>)) (declare (dylan-results (true? <boolean>)))
  (and (equal (%mxy transform) 0.0)
  (equal (%myx transform) 0.0)))

(defmethod rectilinear-transform? ((transform <general-transform>)) (declare (dylan-results (true? <boolean>)))
  (or (and (equal (%mxy transform) 0.0) (equal (%myx transform) 0.0))
  (and (equal (%mxx transform) 0.0) (equal (%myy transform) 0.0))))


;/ Inversion

(defmethod invert-transform
    ((transform <general-transform>)) (declare (dylan-results (transform <transform>)))
  (or (%inverse transform)
  (progn
      (let ((one/det (- (* (%mxx transform) (%myy transform)) (* (%mxy transform) (%myx transform))))))
      (when (zero? one/det)
        (error (make <singular-transform> :transform transform)))
      (setf one/det (/ 1.0 one/det))
      (let ((inverse (make <general-transform>
               :mxx (* (%myy transform) one/det) (- :mxy (* (%mxy transform) one/det))
               (- :myx (* (%myx transform) one/det)) :myy (* (%mxx transform) one/det)
               (* (:tx (- (* (%mxy transform) (%ty transform)) (* (%myy transform) (%tx transform)))) one/det)
               (* (:ty (- (* (%myx transform) (%tx transform)) (* (%mxx transform) (%ty transform)))) one/det)))) (declare (dylan-type inverse <general-transform>)))
      (setf (%inverse ; Link the transform to its inverse
      inverse) transform)
      (setf (%inverse transform) inverse)
      inverse)))


;/ Composition operators

(defmethod compose-transforms
    ((tr1 <general-transform>) (tr2 <general-transform>))
 (declare (dylan-results (transform <transform>)))
  (make-transform-1
    (+ (* (%mxx tr1) (%mxx tr2)) (* (%mxy tr1) (%myx tr2)))
     (+ (* (%mxx tr1) (%mxy tr2)) (* (%mxy tr1) (%myy tr2)))
     (+ (* (%myx tr1) (%mxx tr2)) (* (%myy tr1) (%myx tr2)))
     (+ (* (%myx tr1) (%mxy tr2)) (* (%myy tr1) (%myy tr2)))
     (+ (+ (%tx tr1) (* (%mxx tr1) (%tx tr2))) (* (%mxy tr1) (%ty tr2)))
     (+ (+ (%ty tr1) (* (%myx tr1) (%tx tr2))) (* (%myy tr1) (%ty tr2)))))

(defmethod compose-transforms
    ((tr1 <general-transform>) (tr2 <translation-transform>))
 (declare (dylan-results (transform <transform>)))
  ; NB: the translations can be integers or single floats here
  (multiple-value-bind (mxx2 mxy2 myx2 myy2 tx2 ty2) (transform-components tr2))
  (ignore mxx2 mxy2 myx2 myy2)
  (make <general-transform>
       :mxx (%mxx tr1) :mxy (%mxy tr1)
       :myx (%myx tr1) :myy (%myy tr1)
       ; Floating point contagion will ensure tx/ty are OK
       :tx (+ (+ (%tx tr1) (* (%mxx tr1) tx2)) (* (%mxy tr1) ty2))
       :ty (+ (+ (%ty tr1) (* (%myx tr1) tx2)) (* (%myy tr1) ty2))))

(defmethod compose-transforms
    ((tr1 <translation-transform>) (tr2 <general-transform>))
 (declare (dylan-results (transform <transform>)))
  ; NB: the translations can be integers or single floats here
  (multiple-value-bind (mxx1 mxy1 myx1 myy1 tx1 ty1) (transform-components tr1))
  (ignore mxx1 mxy1 myx1 myy1)
  (make <general-transform>
       :mxx (%mxx tr2) :mxy (%mxy tr2)
       :myx (%myx tr2) :myy (%myy tr2)
       ; Floating point contagion will ensure tx/ty are OK
       :tx (+ tx1 (%tx tr2)) :ty (+ ty1 (%ty tr2))))


;/ Translation composition operators

(defmethod compose-translation-with-transform
    ((transform <general-transform>) (tx <real>) (ty <real>))
 (declare (dylan-results (transform <transform>)))
  (let ((tx (as <single-float> tx))))
  (let ((ty (as <single-float> ty))))
  (cond ((and (equal tx 0.0) (equal ty 0.0))
    transform)
  (t
    (make <general-transform>
         :mxx (%mxx transform) :mxy (%mxy transform)
         :myx (%myx transform) :myy (%myy transform)
         :tx (+ (+ (%tx transform) (* (%mxx transform) tx)) (* (%mxy transform) ty))
         :ty (+ (+ (%ty transform) (* (%myx transform) tx)) (* (%myy transform) ty))))))


;/ Scaling composition operators

(defmethod compose-scaling-with-transform
    ((transform <identity-transform>) (mx <real>) (my <real>) &key origin) (declare (dylan-modifiers sideways))
 (declare (dylan-results (transform <transform>)))
  (make-scaling-transform* mx my :origin origin))

(defmethod compose-scaling-with-transform
    ((transform <translation-transform>) (mx <real>) (my <real>) &key origin) (declare (dylan-modifiers sideways))
 (declare (dylan-results (transform <transform>)))
  (let ((mx (as <single-float> mx))))
  (let ((my (as <single-float> my))))
  (cond ((and (equal mx 1.0) (equal my 1.0))
    transform)
  (t
    (multiple-value-bind (mxx mxy myx myy tx ty) (transform-components transform))
    (ignore mxx mxy myx myy)
    ; NB: the translations can be integers or single floats here
    (cond (origin
      (make-transform-1
        mx 0.0 0.0 my
         (+ tx (* (- 1.0 mx) (as <single-float> (point-x origin))))
         (+ ty (* (- 1.0 my) (as <single-float> (point-y origin))))))
    (t
      (make-transform-1 mx 0.0 0.0 my
                       (as <single-float> tx) (as <single-float> ty)))))))

(defmethod compose-scaling-with-transform
    ((transform <general-transform>) (mx <real>) (my <real>) &key origin)
 (declare (dylan-results (transform <transform>)))
  (let ((mx (as <single-float> mx))))
  (let ((my (as <single-float> my))))
  (cond ((and (equal mx 1.0) (equal my 1.0))
    transform)
  (t
    (cond (origin
      (let ((tx2 (* (- 1.0 mx) (as <single-float> (point-x origin))))))
      (let ((ty2 (* (- 1.0 my) (as <single-float> (point-y origin))))))
      (make-transform-1
        (* (%mxx transform) mx) (* (%mxy transform) my) (* (%myx transform) mx)
         (* (%myy transform) my)
         (+ (+ (%tx transform) (* (%mxx transform) tx2)) (* (%mxy transform) ty2))
         (+ (+ (%ty transform) (* (%myx transform) tx2)) (* (%myy transform) ty2))))
    (t
      (make-transform-1
        (* (%mxx transform) mx) (* (%mxy transform) my) (* (%myx transform) mx)
         (* (%myy transform) my) (%tx transform) (%ty transform)))))))

(defmethod compose-transform-with-scaling
    ((transform <transform>) (mx <real>) (my <real>) &key origin) (declare (dylan-modifiers sideways))
 (declare (dylan-results (transform <transform>)))
  (compose-transforms (make-scaling-transform* mx my :origin origin) transform))


;/ Rotation composition operators

(defmethod compose-rotation-with-transform
    ((transform <identity-transform>) (angle <real>) &key origin) (declare (dylan-modifiers sideways))
 (declare (dylan-results (transform <transform>)))
  (make-rotation-transform* angle :origin origin))

(defmethod compose-rotation-with-transform
    ((transform <translation-transform>) (angle <real>) &key origin) (declare (dylan-modifiers sideways))
 (declare (dylan-results (transform <transform>)))
  (let ((angle (modulo angle $2pi))) (declare (dylan-type angle <single-float>)))
  (cond ((equal angle 0.0)
    transform)
  (t
    ; NB: the translations can be integers or single floats here
    (multiple-value-bind (mxx mxy myx myy tx ty) (transform-components transform))
    (ignore mxx mxy myx myy)
    (let ((cos (cos angle))))
    (let ((sin (sin angle))))
    (let ((one-minus-cos (- 1.0 cos))) (declare (dylan-type one-minus-cos <single-float>)))
    (cond (origin
      (let ((origin-x (as <single-float> (point-x origin)))))
      (let ((origin-y (as <single-float> (point-y origin)))))
      (make <general-transform>
           :mxx cos (- :mxy sin)
           :myx sin :myy cos
           :tx (+ (+ tx (* one-minus-cos origin-x)) (* sin origin-y))
           :ty (+ ty (- (* one-minus-cos origin-y) (* sin origin-x)))))
    (t
      (make <general-transform>
           :mxx cos (- :mxy sin) :myx sin :myy cos
           :tx (as <single-float> tx) :ty (as <single-float> ty)))))))

(defmethod compose-rotation-with-transform
    ((transform <general-transform>) (angle <real>) &key origin)
 (declare (dylan-results (transform <transform>)))
  (let ((angle (modulo angle $2pi))) (declare (dylan-type angle <single-float>)))
  (cond ((equal angle 0.0)
    transform)
  (t
    (let ((cos (cos angle))))
    (let ((sin (sin angle))))
    (let ((one-minus-cos (- 1.0 cos))))
    (let ((mxx (+ (* (%mxx transform) cos) (* (%mxy transform) sin)))))
    (let ((mxy (- (* (%mxy transform) cos) (* (%mxx transform) sin)))))
    (let ((myx (+ (* (%myx transform) cos) (* (%myy transform) sin)))))
    (let ((myy (- (* (%myy transform) cos) (* (%myx transform) sin)))))
    (cond (origin
      (let ((origin-x (as <single-float> (point-x origin)))))
      (let ((origin-y (as <single-float> (point-y origin)))))
      (let ((tx2 (+ (* one-minus-cos origin-x) (* sin origin-y)))))
      (let ((ty2 (- (* one-minus-cos origin-y) (* sin origin-x)))))
      (make-transform-1
        mxx mxy myx myy
         (+ (+ (%tx transform) (* (%mxx transform) tx2)) (* (%mxy transform) ty2))
         (+ (+ (%ty transform) (* (%myx transform) tx2)) (* (%myy transform) ty2))))
    (t
      (make-transform-1 mxx mxy myx myy (%tx transform) (%ty transform)))))))

(defmethod compose-transform-with-rotation
    ((transform <transform>) (angle <real>) &key origin) (declare (dylan-modifiers sideways))
 (declare (dylan-results (transform <transform>)))
  (compose-transforms (make-rotation-transform* angle :origin origin) transform))


;/ Transforming and untransforming of "spread" points

(defmethod transform-position
    ((transform <general-transform>) (x <real>) (y <real>))
 (declare (dylan-results (x <real>) (y <real>)))
  (values (+ (+ (* x (%mxx transform)) (* y (%mxy transform))) (%tx transform))
         (+ (+ (* x (%myx transform)) (* y (%myy transform))) (%ty transform))))

(defmethod untransform-position
    ((transform <general-transform>) (x <real>) (y <real>))
 (declare (dylan-results (x <real>) (y <real>)))
  (transform-position (invert-transform transform) x y))


;/ Transforming and untransforming of distances

(defmethod transform-distance
    ((transform <general-transform>) (dx <real>) (dy <real>))
 (declare (dylan-results (dx <real>) (dy <real>)))
  (values (+ (* dx (%mxx transform)) (* dy (%mxy transform)))
         (+ (* dx (%myx transform)) (* dy (%myy transform)))))

(defmethod untransform-distance
    ((transform <general-transform>) (dx <real>) (dy <real>))
 (declare (dylan-results (dx <real>) (dy <real>)))
  (transform-distance (invert-transform transform) dx dy))


;/ Transforming and untransforming of angles

(defmethod transform-angles
    ((transform <general-transform>) (start-angle <real>) (end-angle <real>))
 (declare (dylan-results (start-angle <real>) (end-angle <real>)))
  (when (reflection-transform? transform)
    (swap! start-angle end-angle))
  (let ((sx (cos start-angle))))
  (let ((sy (sin start-angle))))
  (let ((ex (cos end-angle))))
  (let ((ey (sin end-angle))))
  (transform-distances! transform sx sy ex ey)
  (values (atan2 sy sx) (atan2 ey ex)))

(defmethod untransform-angles
    ((transform <general-transform>) (start-angle <real>) (end-angle <real>))
 (declare (dylan-results (start-angle <real>) (end-angle <real>)))
  (transform-angles (invert-transform transform) start-angle end-angle))


;/ Transforming and untransforming of "spread" rectangles

(defmethod transform-box
    ((transform <general-transform>)
     (x1 <integer>) (y1 <integer>) (x2 <integer>) (y2 <integer>))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (assert (rectilinear-transform? transform)
         "Bounding boxes can only be transformed by a rectilinear transform")
  (let ((nx1 (+ (+ (* x1 (%mxx transform)) (* y1 (%mxy transform))) (%tx transform)))))
  (let ((ny1 (+ (+ (* x1 (%myx transform)) (* y1 (%myy transform))) (%ty transform)))))
  (let ((nx2 (+ (+ (* x2 (%mxx transform)) (* y2 (%mxy transform))) (%tx transform)))))
  (let ((ny2 (+ (+ (* x2 (%myx transform)) (* y2 (%myy transform))) (%ty transform)))))
  (fix-box (min nx1 nx2) (min ny1 ny2)
          (max nx1 nx2) (max ny1 ny2)))

(defmethod untransform-box
    ((transform <general-transform>)
     (x1 <integer>) (y1 <integer>) (x2 <integer>) (y2 <integer>))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (transform-box (invert-transform transform) x1 y1 x2 y2))
