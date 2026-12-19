;;; Module:       duim-geometry-internals
;;; Synopsis:     DUIM geometry
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Bounding boxes

(in-package #:cluim)

(export '(bounding-box bounding-box-p make-bounding-box
          box-edges set-box-edges box-position set-box-position box-size set-box-size
          box-left box-top box-right box-bottom box-width box-height box-center
          box-center* box-edges-equal box-positions-equal box-sizes-equal
          shift-box-position position-difference box-position-difference
          box-invalidated-p invalidate-box!))

;/ Box protocol

(defgeneric bounding-box (region &key into)
  (:documentation "Return fresh integer bounds, or update and return the compatible box INTO."))
(defgeneric set-box-edges (region left top right bottom)
  (:documentation "Mutable primitive. Return REGION or a replacement if its representation changes."))
(defgeneric box-position (region))
(defgeneric set-box-position (region x y))
(defgeneric box-size (region))
(defgeneric set-box-size (region width height))
(defgeneric box-width (region))
(defgeneric box-height (region))
(defgeneric box-center (region))
(defgeneric box-center* (region))
(defgeneric invalidate-box! (box))
(defgeneric box-invalidated-p (box))
(defgeneric shift-box-position (region dx dy &key into)
  (:documentation "Shift a general INTO box itself, otherwise shift a fresh copy of REGION."))

(defun bounding-box-p (object) (typep object 'bounding-box))


;/ Box creation

; Canonicalizes x1/y1/x2/y2 into left/top/right/bottom
; Note that boxes are in an _inverted_ cartesian coordinate system,
; with the positive Y axis running _downward_.  This matches the
; notion of most window systems
(defun make-bounding-box
    (x1 y1 x2 y2)
  (multiple-value-bind (x1 y1 x2 y2) (fix-box x1 y1 x2 y2)
    (when (> x1 x2)
      (rotatef x1 x2))
    (when (> y1 y2)
      (rotatef y1 y2))
    (cond ((and (zerop x1) (zerop y1))
           (make-instance 'simple-box :width x2 :height y2))
          (t
           (make-instance 'general-box :left x1 :top y1 :right x2 :bottom y2)))))

(defmethod make-instance
    ((class (eql (find-class 'bounding-box))) &rest args &key left top right bottom)
  (declare (ignore args))
  (make-bounding-box left top right bottom))

; Seal the constructors and initializers for all bounding boxes
; CLOS leaves subclasses open; check the shared integer invariant before mutation.
(defmethod set-box-edges :before
    ((box bounding-box) left top right bottom)
  (check-type left integer)
  (check-type top integer)
  (check-type right integer)
  (check-type bottom integer))


;/ General bounding boxes

(defclass general-box (bounding-box)
  ((left :accessor %left :type integer
         :initarg :left :initform (error "Missing :LEFT"))
   (top :accessor %top :type integer
        :initarg :top :initform (error "Missing :TOP"))
   (right :accessor %right :type integer
          :initarg :right :initform (error "Missing :RIGHT"))
   (bottom :accessor %bottom :type integer
           :initarg :bottom :initform (error "Missing :BOTTOM"))))

(defmethod shared-initialize :before
    ((box general-box) slot-names &key (left nil left-p) (top nil top-p)
                                       (right nil right-p) (bottom nil bottom-p))
  (declare (ignore slot-names))
  (when left-p (check-type left integer))
  (when top-p (check-type top integer))
  (when right-p (check-type right integer))
  (when bottom-p (check-type bottom integer)))

(defmethod box-edges
    ((box general-box))
  (values (%left box) (%top box) (%right box) (%bottom box)))

(defmethod transform-region
    ((transform transform) (box general-box))
  (multiple-value-bind (x1 y1 x2 y2) (transform-box transform (%left box) (%top box) (%right box) (%bottom box))
    (make-bounding-box x1 y1 x2 y2)))

(defmethod untransform-region
    ((transform transform) (box general-box))
  (multiple-value-bind (x1 y1 x2 y2) (untransform-box transform (%left box) (%top box) (%right box) (%bottom box))
    (make-bounding-box x1 y1 x2 y2)))

(defmethod transform-region!
    ((transform transform) (box general-box))
  (multiple-value-bind (x1 y1 x2 y2) (transform-box transform (%left box) (%top box) (%right box) (%bottom box))
    (when (> x1 x2)
      (rotatef x1 x2))
    (when (> y1 y2)
      (rotatef y1 y2))
    (set-box-edges box x1 y1 x2 y2)))

(defmethod untransform-region!
    ((transform transform) (box general-box))
  (multiple-value-bind (x1 y1 x2 y2) (untransform-box transform (%left box) (%top box) (%right box) (%bottom box))
    (when (> x1 x2)
      (rotatef x1 x2))
    (when (> y1 y2)
      (rotatef y1 y2))
    (set-box-edges box x1 y1 x2 y2)))

(defmethod region-empty-p
    ((box general-box))
  (or (<= (%right box) (%left box))
      (<= (%bottom box) (%top box))))

; Set the edges of the box, and return the box as the value
; Note that we don't downgrade a <general-box> to a <simple-box>,
; because that seems more likely to cause oscillating consathons
(defmethod set-box-edges
    ((box general-box)
     (left integer) (top integer) (right integer) (bottom integer))
  (setf (%left box) left)
  (setf (%top box) top)
  (setf (%right box) right)
  (setf (%bottom box) bottom)
  box)

; Set the position of the box, and return the box as the value
(defmethod set-box-position
    ((box general-box) (x integer) (y integer))
  (let ((width (- (%right box) (%left box)))
        (height (- (%bottom box) (%top box))))
    (set-box-edges box x y (+ x width) (+ y height))))

; Set the size of the box, and return the box as the value
(defmethod set-box-size
    ((box general-box) (width integer) (height integer))
  (let ((new-right (+ (%left box) width))
        (new-bottom (+ (%top box) height)))
    (setf (%right box) new-right)
    (setf (%bottom box) new-bottom)
    box))

(defmethod invalidate-box!
    ((box general-box))
  (setf (%left box) +largest-coordinate+)
  (values))

(defmethod box-invalidated-p
    ((box general-box))
  (= (%left box) +largest-coordinate+))


;/ Simple bounding boxes

(defclass simple-box (bounding-box)
  ((width :accessor %width :type integer
          :initarg :width :initform (error "Missing :WIDTH"))
   (height :accessor %height :type integer
           :initarg :height :initform (error "Missing :HEIGHT"))))

(defmethod shared-initialize :before
    ((box simple-box) slot-names &key (width nil width-p) (height nil height-p))
  (declare (ignore slot-names))
  (when width-p (check-type width integer))
  (when height-p (check-type height integer)))

(defmethod box-edges
    ((box simple-box))
  (values 0 0 (%width box) (%height box)))

(defmethod transform-region
    ((transform transform) (box simple-box))
  (multiple-value-bind (x1 y1 x2 y2) (transform-box transform 0 0 (%width box) (%height box))
    (make-bounding-box x1 y1 x2 y2)))

(defmethod untransform-region
    ((transform transform) (box simple-box))
  (multiple-value-bind (x1 y1 x2 y2) (untransform-box transform 0 0 (%width box) (%height box))
    (make-bounding-box x1 y1 x2 y2)))

(defmethod transform-region!
    ((transform transform) (box simple-box))
  (multiple-value-bind (x1 y1 x2 y2) (transform-box transform 0 0 (%width box) (%height box))
    (when (> x1 x2)
      (rotatef x1 x2))
    (when (> y1 y2)
      (rotatef y1 y2))
    (set-box-edges box x1 y1 x2 y2)))

(defmethod untransform-region!
    ((transform transform) (box simple-box))
  (multiple-value-bind (x1 y1 x2 y2) (untransform-box transform 0 0 (%width box) (%height box))
    (when (> x1 x2)
      (rotatef x1 x2))
    (when (> y1 y2)
      (rotatef y1 y2))
    (set-box-edges box x1 y1 x2 y2)))

(defmethod region-empty-p
    ((box simple-box))
  (or (<= (%width box) 0)
      (<= (%height box) 0)))

; Set the edges of the box, and return the box as the value
(defmethod set-box-edges
    ((box simple-box)
     (left integer) (top integer) (right integer) (bottom integer))
  (cond ((and (zerop left) (zerop top))
         (setf (%width box) right)
         (setf (%height box) bottom)
         box)
        (t
         (make-bounding-box left top right bottom))))

; Set the position of the box, and return the box as the value
(defmethod set-box-position
    ((box simple-box) (x integer) (y integer))
  (cond ((and (zerop x) (zerop y))
         box)
        (t
         (make-bounding-box x y (+ x (%width box)) (+ y (%height box))))))

; Set the size of the box, and return the box as the value
(defmethod set-box-size
    ((box simple-box) (width integer) (height integer))
  (setf (%width box) width)
  (setf (%height box) height)
  box)

(defmethod invalidate-box!
    ((box simple-box))
  (setf (%width box) +smallest-coordinate+)
  (values))

(defmethod box-invalidated-p
    ((box simple-box))
  (= (%width box) +smallest-coordinate+))


;/ The rest of the box protocol...

(declaim (ftype function ltrb-equals-ltrb-p ltrb-contains-position-p
                ltrb-contains-ltrb-p ltrb-intersects-ltrb-p ltrb-size-equal-p))

(defmethod region-equal
    ((box1 bounding-box) (box2 bounding-box))
  (multiple-value-call #'ltrb-equals-ltrb-p (box-edges box1) (box-edges box2)))

(defmethod region-contains-position-p
    ((box bounding-box) (x real) (y real))
  (multiple-value-bind (left top right bottom) (box-edges box)
    (ltrb-contains-position-p left top right bottom
                            (fix-coordinate x) (fix-coordinate y))))

(defmethod region-contains-region-p
    ((box1 bounding-box) (box2 bounding-box))
  (multiple-value-call #'ltrb-contains-ltrb-p (box-edges box1) (box-edges box2)))

(defmethod region-intersects-region-p
    ((box1 bounding-box) (box2 bounding-box))
  (values (multiple-value-call #'ltrb-intersects-ltrb-p (box-edges box1) (box-edges box2))))


(defmethod box-position
    (region)
  (multiple-value-bind (left top right bottom) (box-edges region)
    (declare (ignore right bottom))
    (values left top)))


(defmethod box-width
    (region)
  (multiple-value-bind (left top right bottom) (box-edges region)
    (declare (ignore top bottom))
    (- right left)))

(defmethod box-height
    (region)
  (multiple-value-bind (left top right bottom) (box-edges region)
    (declare (ignore left right))
    (- bottom top)))

(defmethod box-size
    (region)
  (multiple-value-bind (left top right bottom) (box-edges region)
    (values (- right left) (- bottom top))))

(defmethod set-box-position (region (x integer) (y integer))
  (multiple-value-bind (width height) (box-size region)
    (set-box-edges region x y (+ x width) (+ y height))))

(defmethod set-box-size (region (width integer) (height integer))
  (multiple-value-bind (left top) (box-position region)
    (set-box-edges region left top (+ left width) (+ top height))))

(defun box-positions-equal
    (region1 region2)
  (multiple-value-bind (x1 y1) (box-position region1)
    (multiple-value-bind (x2 y2) (box-position region2)
      (and (= x1 x2) (= y1 y2)))))

(defun box-edges-equal
    (region1 region2)
  (multiple-value-bind (left1 top1 right1 bottom1) (box-edges region1)
    (multiple-value-bind (left2 top2 right2 bottom2) (box-edges region2)
      (and (= left1 left2) (= top1 top2) (= right1 right2) (= bottom1 bottom2)))))

; This should only be used to compare integer coordinates
(defun position-difference
    (x1 y1 x2 y2)
  (check-type x1 integer)
  (check-type y1 integer)
  (check-type x2 integer)
  (check-type y2 integer)
  (values (- x1 x2) (- y1 y2)))

(defun box-position-difference
    (region1 region2)
  (multiple-value-call #'position-difference (box-position region1) (box-position region2)))

(defun box-sizes-equal
    (region1 region2)
  (multiple-value-call #'ltrb-size-equal-p (box-edges region1) (box-edges region2)))


;/ Convenience functions

; Guaranteed to cons a new box unless INTO is supplied
(defmethod bounding-box
    (region &key into)
  (multiple-value-bind (left top right bottom) (box-edges region)
    (cond (into
           (check-type into bounding-box)
           (when (typep into 'simple-box)
             (assert (and (zerop left) (zerop top)) ()
                     "The simple box ~S cannot be modified this way" into))
           (set-box-edges into left top right bottom))
          (t
           (make-bounding-box left top right bottom)))))

; Make a new bounding box for the region, and shift its position by DX,DY,
; and return the new box
(defmethod shift-box-position
    (region (dx integer) (dy integer) &key into)
  (multiple-value-bind (left top right bottom) (box-edges region)
    (let ((box (cond ((typep into 'general-box)
                      into)
                     (t
                      (make-instance 'general-box
                                     :left left :top top :right right :bottom bottom)))))
      (incf (%left box) dx)
      (incf (%top box) dy)
      (incf (%right box) dx)
      (incf (%bottom box) dy)
      box)))


(defmethod box-center
    (region)
  (multiple-value-bind (left top right bottom) (box-edges region)
    (values (+ left (floor (- right left) 2)) (+ top (floor (- bottom top) 2)))))

(defmethod box-center*
    (region)
  (multiple-value-bind (left top right bottom) (box-edges region)
    (make-point (+ left (floor (- right left) 2)) (+ top (floor (- bottom top) 2)))))


;/ The following are always implemented in terms of 'box-edges'

(defun box-left
    (region)
  (multiple-value-bind (left top right bottom) (box-edges region)
    (declare (ignore top right bottom))
    left))

(defun box-top
    (region)
  (multiple-value-bind (left top right bottom) (box-edges region)
    (declare (ignore left right bottom))
    top))

(defun box-right
    (region)
  (multiple-value-bind (left top right bottom) (box-edges region)
    (declare (ignore left top bottom))
    right))

(defun box-bottom
    (region)
  (multiple-value-bind (left top right bottom) (box-edges region)
    (declare (ignore left top right))
    bottom))


(defmethod region-equal ((a rectangle) (b rectangle))
  (multiple-value-call #'ltrb-equals-ltrb-p (rectangle-edges a) (rectangle-edges b)))
(defmethod region-contains-position-p ((r rectangle) x y)
  (multiple-value-call #'ltrb-contains-position-p (rectangle-edges r) (values x y)))
(defmethod region-contains-region-p ((a rectangle) (b rectangle))
  (multiple-value-call #'ltrb-contains-ltrb-p (rectangle-edges a) (rectangle-edges b)))
(defmethod region-contains-region-p ((a bounding-box) (b rectangle))
  (multiple-value-call #'ltrb-contains-ltrb-p (box-edges a) (rectangle-edges b)))
(defmethod region-contains-region-p ((a rectangle) (b bounding-box))
  (multiple-value-call #'ltrb-contains-ltrb-p (rectangle-edges a) (box-edges b)))
(defmethod region-intersects-region-p ((a rectangle) (b bounding-box))
  (values (multiple-value-call #'ltrb-intersects-ltrb-p (rectangle-edges a) (box-edges b))))
(defmethod region-intersects-region-p ((a bounding-box) (b rectangle))
  (region-intersects-region-p b a))
(defmethod region-intersects-region-p ((a rectangle) (b rectangle))
  (values (multiple-value-call #'ltrb-intersects-ltrb-p (rectangle-edges a) (rectangle-edges b))))
