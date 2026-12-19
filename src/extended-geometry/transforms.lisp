;;; Module:       duim-extended-geometry-internals
;;; Synopsis:     DUIM extended geometry
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Extended transformation protocol

(in-package #:cluim)

(export '(transform-error-points))

(defgeneric make-3-point-transform (x1 y1 x2 y2 x3 y3 u1 v1 u2 v2 u3 v3))
(defgeneric make-3-point-transform* (p q r u v w))

;; Methods expressed through TRANSFORM-COMPONENTS also serve independent
;; implementations of TRANSFORM. Only built-in matrices cache their inverse.

;/ General transformations

(defclass general-transform (transform)
  ((mxx :type single-float :reader %mxx :initarg :mxx)
   (mxy :type single-float :reader %mxy :initarg :mxy)
   (myx :type single-float :reader %myx :initarg :myx)
   (myy :type single-float :reader %myy :initarg :myy)
   (tx :type single-float :reader %tx :initarg :tx)
   (ty :type single-float :reader %ty :initarg :ty)
   (inverse :accessor %inverse :initform nil)))

(defmethod transform-components
    ((transform general-transform))
  (values (%mxx transform) (%mxy transform)
         (%myx transform) (%myy transform)
         (%tx transform) (%ty transform)))


;/ Conditions

(define-condition transform-underspecified (transform-error)
  ((points :initarg :points :reader transform-error-points))
  (:report (lambda (condition stream)
             (apply #'format stream
                    "You can't make a transformation from the three collinear points ~
                     (~A,~A), (~A,~A), and (~A,~A)"
                    (transform-error-points condition)))))

(define-condition reflection-underspecified (transform-underspecified) ()
  (:report (lambda (condition stream)
             (apply #'format stream
                    "You can't make a reflection from the two coincident points ~
                     (~A,~A) and (~A,~A)"
                    (transform-error-points condition)))))


;/ Constructors

; External interface ensures everything is a single float
(declaim (ftype function make-transform-1))
(defmethod make-transform
    ((mxx real) (mxy real) (myx real) (myy real)
     (tx real) (ty real))
  (make-transform-1
    (float mxx 1.0) (float mxy 1.0)
    (float myx 1.0) (float myy 1.0)
    (float tx 1.0) (float ty 1.0)))

;--- 'sideways' because <transform> is defined in DUIM-Geometry
(defmethod make-instance
    ((class (eql (find-class 'transform))) &rest args
     &key (mxx 1.0) (mxy 0.0) (myx 0.0) (myy 1.0) (tx 0.0) (ty 0.0))
  (declare (ignore args))
  (make-transform mxx mxy myx myy tx ty))

; Internal version receives single floats
(defun make-transform-1 (mxx mxy myx myy tx ty)
  (declare (type single-float mxx mxy myx myy tx ty))
  (if (and (= mxx myy 1.0) (= mxy myx 0.0))
      (make-translation-transform tx ty)
      (make-instance 'general-transform
                     :mxx mxx :mxy mxy :myx myx :myy myy :tx tx :ty ty)))

(defmethod make-rotation-transform
    ((angle real) &key (origin-x 0) (origin-y 0))
  ;; Reduce CL double-float angles against CL:PI and DUIM angles against
  ;; its single-float constant so a full turn is exactly the identity.
  (let ((angle (float (mod angle (if (typep angle 'double-float) (* 2 pi) $2pi)) 1.0)))
    (if (zerop angle)
        +identity-transform+
        (let* ((cos (cos angle))
               (sin (sin angle))
               (one-minus-cos (- 1.0 cos))
               (origin-x (float origin-x 1.0))
               (origin-y (float origin-y 1.0)))
          (make-instance 'general-transform
                         :mxx cos :mxy (- sin)
                         :myx sin :myy cos
                         :tx (+ (* one-minus-cos origin-x) (* sin origin-y))
                         :ty (- (* one-minus-cos origin-y) (* sin origin-x)))))))

(defmethod make-rotation-transform*
    ((angle real) &key origin)
  ;; The Dylan source repeats origin-x: for the second coordinate.
  (if origin
      (make-rotation-transform angle
                               :origin-x (point-x origin)
                               :origin-y (point-y origin))
      (make-rotation-transform angle)))

(defmethod make-scaling-transform
    ((mx real) (my real) &key (origin-x 0) (origin-y 0))
  (let ((mx (float mx 1.0))
        (my (float my 1.0)))
    (if (= mx my 1.0)
        +identity-transform+
        (make-instance 'general-transform
                       :mxx mx :mxy 0.0
                       :myx 0.0 :myy my
                       :tx (* (- 1.0 mx) (float origin-x 1.0))
                       :ty (* (- 1.0 my) (float origin-y 1.0))))))

(defmethod make-scaling-transform*
    ((mx real) (my real) &key origin)
  (if origin
      (make-scaling-transform mx my
                              :origin-x (point-x origin)
                              :origin-y (point-y origin))
      (make-scaling-transform mx my)))

(defmethod make-reflection-transform
    ((x1 real) (y1 real) (x2 real) (y2 real))
  (when (and (= x1 x2) (= y1 y2))
    (error 'reflection-underspecified :points (list x1 y1 x2 y2)))
  ;; Form the normal before rounding to single floats, so nearby distinct
  ;; integer points cannot collapse to the same point during conversion.
  (let* ((nx (- y1 y2))
         (ny (- x2 x1))
         (nxx (* nx nx))
         (nxy (- (* nx ny)))
         (nyy (* ny ny)))
    ; Now normalize...
    (let ((norm (/ 2 (+ nxx nyy))))
      (setf nxx (* nxx norm))
      (setf nxy (* nxy norm))
      (setf nyy (* nyy norm))
      (make-transform (- 1 nxx) nxy
                      nxy (- 1 nyy)
                      (- (* nxx x1) (* nxy y1)) (- (* nyy y1) (* nxy x1))))))

(defmethod make-reflection-transform*
    ((point-1 point) (point-2 point))
  (make-reflection-transform (point-x point-1) (point-y point-1)
                            (point-x point-2) (point-y point-2)))

(defmethod make-3-point-transform (x1 y1 x2 y2 x3 y3 u1 v1 u2 v2 u3 v3)
  ;; Solve the two rows independently in the basis of the source triangle.
  (let* ((dx (- x2 x1)) (dy (- y2 y1)) (ex (- x3 x1)) (ey (- y3 y1))
         (det (- (* dx ey) (* dy ex))))
    (when (zerop det)
      (error 'transform-underspecified :points (list x1 y1 x2 y2 x3 y3)))
    (flet ((row (p q r)
             (let ((a (/ (- (* (- q p) ey) (* (- r p) dy)) det))
                   (b (/ (- (* (- r p) dx) (* (- q p) ex)) det)))
               (values a b (- p (* a x1) (* b y1))))))
      (multiple-value-bind (a b tx) (row u1 u2 u3)
        (multiple-value-bind (c d ty) (row v1 v2 v3)
          (make-transform a b c d tx ty))))))

(defmethod make-3-point-transform*
    (point-1 point-2 point-3
     point-1-image point-2-image point-3-image)
  (make-3-point-transform
    (point-x point-1) (point-y point-1)
     (point-x point-2) (point-y point-2)
     (point-x point-3) (point-y point-3)
     (point-x point-1-image) (point-y point-1-image)
     (point-x point-2-image) (point-y point-2-image)
     (point-x point-3-image) (point-y point-3-image)))


;/ Predicates

(defmethod transform-equal
    ((tr1 general-transform) (tr2 general-transform))
  (and (= (%mxx tr1) (%mxx tr2))
       (= (%mxy tr1) (%mxy tr2))
       (= (%myx tr1) (%myx tr2))
       (= (%myy tr1) (%myy tr2))
       (= (%tx tr1) (%tx tr2))
       (= (%ty tr1) (%ty tr2))))

(defmethod identity-transform-p ((transform general-transform))
  nil)

(defmethod identity-transform-p ((tr transform)) (transform-equal tr +identity-transform+))

(defmethod translation-transform-p ((transform general-transform))
  nil)

(defmethod translation-transform-p ((tr transform))
  (multiple-value-bind (a b c d) (transform-components tr)
    (and (= a d 1) (= b c 0))))

(defmethod invertible-transform-p ((tr transform))
  (multiple-value-bind (a b c d) (transform-components tr)
    (/= (* a d) (* b c))))

(defmethod reflection-transform-p ((tr transform))
  (multiple-value-bind (a b c d) (transform-components tr)
    (< (* a d) (* b c))))

;; Preserve DUIM's general-transform test (including its unusual dot product
;; of one); translations and identity have their own affirmative methods there.
(defmethod rigid-transform-p ((tr transform))
  (multiple-value-bind (a b c d) (transform-components tr)
    (or (translation-transform-p tr)
        (= 1 (- (* a d) (* b c)) (+ (* a b) (* c d)) (+ (* a a) (* c c))))))

(defmethod even-scaling-transform-p ((tr transform))
  (multiple-value-bind (a b c d) (transform-components tr)
    (and (= b c 0) (= a d))))

(defmethod scaling-transform-p ((tr transform))
  (multiple-value-bind (a b c) (transform-components tr)
    (declare (ignore a)) (= b c 0)))

(defmethod rectilinear-transform-p ((tr transform))
  (multiple-value-bind (a b c d) (transform-components tr)
    (or (= a d 0) (= b c 0))))


;/ Inversion

(defmethod invert-transform
    ((transform general-transform))
  (or (%inverse transform)
      (multiple-value-bind (a b c d x y) (transform-components transform)
        (let ((det (- (* a d) (* b c))))
          (when (zerop det)
            (error 'singular-transform :transform transform))
          (let* ((one/det (/ 1.0 det))
                 (inverse (make-instance 'general-transform
                              :mxx (* d one/det) :mxy (* (- b) one/det)
                              :myx (* (- c) one/det) :myy (* a one/det)
                              :tx (* (- (* b y) (* d x)) one/det)
                              :ty (* (- (* c x) (* a y)) one/det))))
            (setf (%inverse inverse) transform ; Link the transform to its inverse
                  (%inverse transform) inverse)
            inverse)))))

(defmethod invert-transform ((tr transform))
  (multiple-value-bind (a b c d x y) (transform-components tr)
    (let ((det (- (* a d) (* b c))))
      (when (zerop det) (error 'singular-transform :transform tr))
      (make-transform (/ d det) (/ (- b) det) (/ (- c) det) (/ a det)
                      (/ (- (* b y) (* d x)) det) (/ (- (* c x) (* a y)) det)))))


;/ Composition operators

(defmethod compose-transforms
    ((tr1 general-transform) (tr2 general-transform))
  (make-transform-1
    (+ (* (%mxx tr1) (%mxx tr2)) (* (%mxy tr1) (%myx tr2)))
     (+ (* (%mxx tr1) (%mxy tr2)) (* (%mxy tr1) (%myy tr2)))
     (+ (* (%myx tr1) (%mxx tr2)) (* (%myy tr1) (%myx tr2)))
     (+ (* (%myx tr1) (%mxy tr2)) (* (%myy tr1) (%myy tr2)))
     (+ (+ (%tx tr1) (* (%mxx tr1) (%tx tr2))) (* (%mxy tr1) (%ty tr2)))
     (+ (+ (%ty tr1) (* (%myx tr1) (%tx tr2))) (* (%myy tr1) (%ty tr2)))))

(defmethod compose-transforms ((outer transform) (inner transform))
  (multiple-value-bind (a b c d x y) (transform-components outer)
    (multiple-value-bind (e f g h u v) (transform-components inner)
      (make-transform (+ (* a e) (* b g)) (+ (* a f) (* b h))
                      (+ (* c e) (* d g)) (+ (* c f) (* d h))
                      (+ x (* a u) (* b v)) (+ y (* c u) (* d v))))))

(defmethod compose-transforms
    ((tr1 general-transform) (tr2 translation-transform))
  ; NB: the translations can be integers or single floats here
  (multiple-value-bind (mxx2 mxy2 myx2 myy2 tx2 ty2) (transform-components tr2)
    (declare (ignore mxx2 mxy2 myx2 myy2))
    (make-instance 'general-transform
       :mxx (%mxx tr1) :mxy (%mxy tr1)
       :myx (%myx tr1) :myy (%myy tr1)
       ; Floating point contagion will ensure tx/ty are OK
       :tx (+ (+ (%tx tr1) (* (%mxx tr1) tx2)) (* (%mxy tr1) ty2))
       :ty (+ (+ (%ty tr1) (* (%myx tr1) tx2)) (* (%myy tr1) ty2)))))

(defmethod compose-transforms
    ((tr1 translation-transform) (tr2 general-transform))
  ; NB: the translations can be integers or single floats here
  (multiple-value-bind (mxx1 mxy1 myx1 myy1 tx1 ty1) (transform-components tr1)
    (declare (ignore mxx1 mxy1 myx1 myy1))
    (make-instance 'general-transform
       :mxx (%mxx tr2) :mxy (%mxy tr2)
       :myx (%myx tr2) :myy (%myy tr2)
       ; Floating point contagion will ensure tx/ty are OK
       :tx (+ tx1 (%tx tr2)) :ty (+ ty1 (%ty tr2)))))


;/ Translation composition operators

(defmethod compose-translation-with-transform
    ((transform general-transform) (tx real) (ty real))
  (let ((tx (float tx 1.0))
        (ty (float ty 1.0)))
    (if (= tx ty 0.0)
        transform
        (make-instance 'general-transform
                       :mxx (%mxx transform) :mxy (%mxy transform)
                       :myx (%myx transform) :myy (%myy transform)
                       :tx (+ (%tx transform) (* (%mxx transform) tx) (* (%mxy transform) ty))
                       :ty (+ (%ty transform) (* (%myx transform) tx) (* (%myy transform) ty))))))

(defmethod compose-translation-with-transform ((tr transform) tx ty)
  (compose-transforms tr (make-translation-transform tx ty)))


;/ Scaling composition operators

(defmethod compose-scaling-with-transform
    ((transform identity-transform) (mx real) (my real) &key origin)
  (make-scaling-transform* mx my :origin origin))

(defmethod compose-scaling-with-transform
    ((transform translation-transform) (mx real) (my real) &key origin)
  (let ((scaling (make-scaling-transform* mx my :origin origin)))
    ; NB: the translations can be integers or single floats here
    (compose-transforms transform scaling)))

(defmethod compose-scaling-with-transform
    ((transform general-transform) (mx real) (my real) &key origin)
  (let ((mx (float mx 1.0))
        (my (float my 1.0)))
    (if (= mx my 1.0)
        transform
        (multiple-value-bind (tx ty)
            (if origin
                (transform-position transform
                                    (* (- 1.0 mx) (float (point-x origin) 1.0))
                                    (* (- 1.0 my) (float (point-y origin) 1.0)))
                (values (%tx transform) (%ty transform)))
          (make-transform-1
            (* (%mxx transform) mx) (* (%mxy transform) my)
            (* (%myx transform) mx) (* (%myy transform) my) tx ty)))))

(defmethod compose-scaling-with-transform ((tr transform) mx my &key origin)
  (compose-transforms tr (make-scaling-transform* mx my :origin origin)))

(defmethod compose-transform-with-scaling
    ((transform transform) (mx real) (my real) &key origin)
  (compose-transforms (make-scaling-transform* mx my :origin origin) transform))


;/ Rotation composition operators

(defmethod compose-rotation-with-transform
    ((transform identity-transform) (angle real) &key origin)
  (make-rotation-transform* angle :origin origin))

(defmethod compose-rotation-with-transform
    ((transform translation-transform) (angle real) &key origin)
  (let ((rotation (make-rotation-transform* angle :origin origin)))
    ; NB: the translations can be integers or single floats here
    (compose-transforms transform rotation)))

;; Use the same matrix product for general and client-defined transforms.
(defmethod compose-rotation-with-transform ((tr transform) angle &key origin)
  (compose-transforms tr (make-rotation-transform* angle :origin origin)))

(defmethod compose-transform-with-rotation
    ((transform transform) (angle real) &key origin)
  (compose-transforms (make-rotation-transform* angle :origin origin) transform))


;/ Transforming and untransforming of "spread" points

(defmethod transform-position ((tr transform) x y)
  (multiple-value-bind (a b c d tx ty) (transform-components tr)
    (values (+ (* a x) (* b y) tx) (+ (* c x) (* d y) ty))))

(defmethod untransform-position
    ((transform transform) (x real) (y real))
  (transform-position (invert-transform transform) x y))


;/ Transforming and untransforming of distances

(defmethod transform-distance ((tr transform) dx dy)
  (multiple-value-bind (a b c d) (transform-components tr)
    (values (+ (* a dx) (* b dy)) (+ (* c dx) (* d dy)))))

(defmethod untransform-distance
    ((transform transform) (dx real) (dy real))
  (transform-distance (invert-transform transform) dx dy))


;/ Transforming and untransforming of angles

(defmethod transform-angles
    ((transform transform) (start-angle real) (end-angle real))
  (when (translation-transform-p transform)
    (return-from transform-angles (values start-angle end-angle)))
  (when (reflection-transform-p transform)
    (rotatef start-angle end-angle))
  (let ((sx (cos start-angle))
        (sy (sin start-angle))
        (ex (cos end-angle))
        (ey (sin end-angle)))
    (transform-distances! transform sx sy ex ey)
    (values (atan sy sx) (atan ey ex))))

(defmethod untransform-angles
    ((transform transform) (start-angle real) (end-angle real))
  (transform-angles (invert-transform transform) start-angle end-angle))


;/ Transforming and untransforming of "spread" rectangles

(defmethod transform-box ((tr transform) x1 y1 x2 y2)
  (unless (rectilinear-transform-p tr)
    (error "Bounding boxes require a rectilinear transform: ~S." tr))
  (multiple-value-bind (u v) (transform-position tr x1 y1)
    (multiple-value-bind (s w) (transform-position tr x2 y2)
      (fix-box (min u s) (min v w) (max u s) (max v w)))))

(defmethod untransform-box ((tr transform) x1 y1 x2 y2)
  (transform-box (invert-transform tr) x1 y1 x2 y2))
