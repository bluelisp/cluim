;;; Module:       duim-geometry-internals
;;; Synopsis:     DUIM geometry
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Bounding boxes

;/ Box protocol

(define-protocol <<box-protocol>>
  function (bounding-box
    region &key into) (=> box :: <bounding-box>)
  function (box-edges
    region)
 (=> left :: <integer> top :: <integer> right :: <integer> bottom :: <integer>)
  function (set-box-edges
    region left :: <integer> top :: <integer> right :: <integer> bottom :: <integer>)
 (=> region)
  function (box-position region) (=> x :: <integer> y :: <integer>)
  function (set-box-position region x :: <integer> y :: <integer>) (=> region)
  function (box-size region) (=> width :: <integer> height :: <integer>)
  function (set-box-size region width :: <integer> height :: <integer>) (=> region)
  function (box-width region) (=> width :: <integer>)
  function (box-height region) (=> height :: <integer>))


;/ Box creation

; Canonicalizes x1/y1/x2/y2 into left/top/right/bottom
; Note that boxes are in an _inverted_ cartesian coordinate system,
; with the positive Y axis running _downward_.  This matches the
; notion of most window systems
(defmethod make-bounding-box
    ((x1 <real>) (y1 <real>) (x2 <real>) (y2 <real>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (box <bounding-box>)))
  (multiple-value-bind ((x1 <integer>) (y1 <integer>) (x2 <integer>) (y2 <integer>)) (fix-box x1 y1 x2 y2))
  (when (> x1 x2)
    (swap! x1 x2))
  (when (> y1 y2)
    (swap! y1 y2))
  (cond ((and (zero? x1) (zero? y1))
    (make <simple-box> :width x2 :height y2))
  (t
    (make <general-box> :left x1 :top y1 :right x2 :bottom y2))))

(defmethod make
    ((class (eql <bounding-box>)) &key left top right bottom) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (box <bounding-box>)))
  (make-bounding-box left top right bottom))

; Seal the constructors and initializers for all bounding boxes
(define-domain make sealed subclass (<bounding-box>))
(define-domain initialize sealed <bounding-box>)


;/ General bounding boxes

(defclass <general-box> (<bounding-box>) ((dylan-slot
  sealed slot %left :: <integer> ,
    :required-init-keyword :left) (dylan-slot
  sealed slot %top :: <integer> ,
    :required-init-keyword :top) (dylan-slot
  sealed slot %right :: <integer> ,
    :required-init-keyword :right) (dylan-slot
  sealed slot %bottom :: <integer> ,
    :required-init-keyword :bottom)) (declare (dylan-modifiers sealed)))

(defmethod box-edges
    ((box <general-box>)) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (values (%left box) (%top box) (%right box) (%bottom box)))

(defmethod transform-region
    ((transform <transform>) (box <general-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (box <bounding-box>)))
  (multiple-value-bind (x1 y1 x2 y2) (transform-box transform (%left box) (%top box) (%right box) (%bottom box)))
  (make-bounding-box x1 y1 x2 y2))

(defmethod untransform-region
    ((transform <transform>) (box <general-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (box <bounding-box>)))
  (multiple-value-bind (x1 y1 x2 y2) (untransform-box transform (%left box) (%top box) (%right box) (%bottom box)))
  (make-bounding-box x1 y1 x2 y2))

(defmethod transform-region!
    ((transform <transform>) (box <general-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (box <bounding-box>)))
  (multiple-value-bind (x1 y1 x2 y2) (transform-box transform (%left box) (%top box) (%right box) (%bottom box)))
  (when (> x1 x2)
    (swap! x1 x2))
  (when (> y1 y2)
    (swap! y1 y2))
  (setf (%left box) x1)
  (setf (%top box) y1)
  (setf (%right box) x2)
  (setf (%bottom box) y2)
  box)

(defmethod untransform-region!
    ((transform <transform>) (box <general-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (box <bounding-box>)))
  (multiple-value-bind (x1 y1 x2 y2) (untransform-box transform (%left box) (%top box) (%right box) (%bottom box)))
  (when (> x1 x2)
    (swap! x1 x2))
  (when (> y1 y2)
    (swap! y1 y2))
  (setf (%left box) x1)
  (setf (%top box) y1)
  (setf (%right box) x2)
  (setf (%bottom box) y2)
  box)

(defmethod region-empty?
    ((box <general-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
    (or (<= (%right box) (%left box))
  (<= (%bottom box) (%top box))))

; Set the edges of the box, and return the box as the value
; Note that we don't downgrade a <general-box> to a <simple-box>,
; because that seems more likely to cause oscillating consathons
(defmethod set-box-edges
    ((box <general-box>)
     (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (box <general-box>)))
  (setf (%left box) left)
  (setf (%top box) top)
  (setf (%right box) right)
  (setf (%bottom box) bottom)
  box)

; Set the position of the box, and return the box as the value
(defmethod set-box-position
    ((box <general-box>) (x <integer>) (y <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (box <general-box>)))
  (let ((width (- (%right box) (%left box)))) (declare (dylan-type width <integer>)))
  (let ((height (- (%bottom box) (%top box)))) (declare (dylan-type height <integer>)))
  (setf (%left box) x)
  (setf (%top box) y)
  (setf (%right box) (+ x width))
  (setf (%bottom box) (+ y height))
  box)

; Set the size of the box, and return the box as the value
(defmethod set-box-size
    ((box <general-box>) (width <integer>) (height <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (box <general-box>)))
  (let ((new-right (+ (%left box) width))) (declare (dylan-type new-right <integer>)))
  (let ((new-bottom (+ (%top box) height))) (declare (dylan-type new-bottom <integer>)))
  (setf (%right box) new-right)
  (setf (%bottom box) new-bottom)
  box)

(defmethod invalidate-box!
    ((box <general-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (%left box) $largest-coordinate))

(defmethod box-invalidated?
    ((box <general-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (invalid? <boolean>)))
  (equal (%left box) $largest-coordinate))


;/ Simple bounding boxes

(defclass <simple-box> (<bounding-box>) ((dylan-slot
  sealed slot %width :: <integer> ,
    :required-init-keyword :width) (dylan-slot
  sealed slot %height :: <integer> ,
    :required-init-keyword :height)) (declare (dylan-modifiers sealed)))

(defmethod box-edges
    ((box <simple-box>)) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (values 0 0 (%width box) (%height box)))

(defmethod transform-region
    ((transform <transform>) (box <simple-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (box <bounding-box>)))
  (multiple-value-bind (x1 y1 x2 y2) (transform-box transform 0 0 (%width box) (%height box)))
  (make-bounding-box x1 y1 x2 y2))

(defmethod untransform-region
    ((transform <transform>) (box <simple-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (box <bounding-box>)))
  (multiple-value-bind (x1 y1 x2 y2) (untransform-box transform 0 0 (%width box) (%height box)))
  (make-bounding-box x1 y1 x2 y2))

(defmethod transform-region!
    ((transform <transform>) (box <simple-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (box <bounding-box>)))
  (multiple-value-bind (x1 y1 x2 y2) (transform-box transform 0 0 (%width box) (%height box)))
  (when (> x1 x2)
    (swap! x1 x2))
  (when (> y1 y2)
    (swap! y1 y2))
  (cond ((and (zero? x1) (zero? y1))
    (setf (%width box) x2)
    (setf (%height box) y2)
    box)
  (t
    (make <general-box> :left x1 :top y1 :right x2 :bottom y2))))

(defmethod untransform-region!
    ((transform <transform>) (box <simple-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (box <bounding-box>)))
  (multiple-value-bind (x1 y1 x2 y2) (untransform-box transform 0 0 (%width box) (%height box)))
  (when (> x1 x2)
    (swap! x1 x2))
  (when (> y1 y2)
    (swap! y1 y2))
  (cond ((and (zero? x1) (zero? y1))
    (setf (%width box) x2)
    (setf (%height box) y2)
    box)
  (t
    (make <general-box> :left x1 :top y1 :right x2 :bottom y2))))

(defmethod region-empty?
    ((box <simple-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  (or (<= (%width box) 0)
  (<= (%height box) 0)))

; Set the edges of the box, and return the box as the value
(defmethod set-box-edges
    ((box <simple-box>)
     (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (box <bounding-box>)))
  (cond ((and (zero? left) (zero? top))
    (setf (%width box) right)
    (setf (%height box) bottom)
    box)
  (t
    (make-bounding-box left top right bottom))))

; Set the position of the box, and return the box as the value
(defmethod set-box-position
    ((box <simple-box>) (x <integer>) (y <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (box <bounding-box>)))
  (cond ((and (zero? x) (zero? y))
    box)
  (t
    (make-bounding-box x y (+ x (%width box)) (+ y (%height box))))))

; Set the size of the box, and return the box as the value
(defmethod set-box-size
    ((box <simple-box>) (width <integer>) (height <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (box <simple-box>)))
  (setf (%width box) width)
  (setf (%height box) height)
  box)

(defmethod invalidate-box!
    ((box <simple-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (%width box) $smallest-coordinate))

(defmethod box-invalidated?
    ((box <simple-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (invalid? <boolean>)))
  (equal (%width box) $smallest-coordinate))


;/ The rest of the box protocol...

(defmethod region-equal
    ((box1 <bounding-box>) (box2 <bounding-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  (multiple-value-bind (left1 top1 right1 bottom1) (box-edges box1))
  (multiple-value-bind (left2 top2 right2 bottom2) (box-edges box2))
  (ltrb-equals-ltrb? left1 top1 right1 bottom1
                    left2 top2 right2 bottom2))

(defmethod region-contains-position?
    ((box <bounding-box>) (x <real>) (y <real>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  (multiple-value-bind (left top right bottom) (box-edges box))
  (ltrb-contains-position? left top right bottom
                          (fix-coordinate x) (fix-coordinate y)))

(defmethod region-contains-region?
    ((box1 <bounding-box>) (box2 <bounding-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  (multiple-value-bind (left1 top1 right1 bottom1) (box-edges box1))
  (multiple-value-bind (left2 top2 right2 bottom2) (box-edges box2))
  (ltrb-contains-ltrb? left1 top1 right1 bottom1
                      left2 top2 right2 bottom2))

(defmethod region-intersects-region?
    ((box1 <bounding-box>) (box2 <bounding-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  (multiple-value-bind (left1 top1 right1 bottom1) (box-edges box1))
  (multiple-value-bind (left2 top2 right2 bottom2) (box-edges box2))
  (ltrb-intersects-ltrb? left1 top1 right1 bottom1
                        left2 top2 right2 bottom2))


(defmethod box-position
    (region) (declare (dylan-results (x <integer>) (y <integer>)))
  (multiple-value-bind (left top right bottom) (box-edges region))
  (ignore right bottom)
  (values left top))


(defmethod box-width
    (region) (declare (dylan-results (width <integer>)))
  (multiple-value-bind (left top right bottom) (box-edges region))
  (ignore top bottom)
  (- right left))

(defmethod box-height
    (region) (declare (dylan-results (height <integer>)))
  (multiple-value-bind (left top right bottom) (box-edges region))
  (ignore left right)
  (- bottom top))

(defmethod box-size
    (region) (declare (dylan-results (width <integer>) (height <integer>)))
  (multiple-value-bind (left top right bottom) (box-edges region))
  (values (- right left) (- bottom top)))


(defun box-positions-equal
    (region1 region2) (declare (dylan-results (true? <boolean>)))
  (multiple-value-bind (x1 y1) (box-position region1))
  (multiple-value-bind (x2 y2) (box-position region2))
  (and (equal x1 x2) (equal y1 y2)))

(defun box-edges-equal
    (region1 region2) (declare (dylan-results (true? <boolean>)))
  (multiple-value-bind (left1 top1 right1 bottom1) (box-edges region1))
  (multiple-value-bind (left2 top2 right2 bottom2) (box-edges region2))
  (and (and (and (equal left1 left2) (equal top1 top2)) (equal right1 right2)) (equal bottom1 bottom2)))

; This should only be used to compare integer coordinates
(defun position-difference
    ((x1 <integer>) (y1 <integer>)
     (x2 <integer>) (y2 <integer>)) (declare (dylan-modifiers inline))
 (declare (dylan-results (dx <integer>) (dy <integer>)))
  (values (- x1 x2) (- y1 y2)))

(defun box-position-difference
    (region1 region2) (declare (dylan-results (dx <integer>) (dy <integer>)))
  (multiple-value-bind (x1 y1) (box-position region1))
  (multiple-value-bind (x2 y2) (box-position region2))
  (position-difference x1 y1 x2 y2))

(defun box-sizes-equal
    (region1 region2) (declare (dylan-results (true? <boolean>)))
  (multiple-value-bind (left1 top1 right1 bottom1) (box-edges region1))
  (multiple-value-bind (left2 top2 right2 bottom2) (box-edges region2))
  (ltrb-size-equal? left1 top1 right1 bottom1
                   left2 top2 right2 bottom2))


;/ Convenience functions

; Guaranteed to cons a new box unless INTO is supplied
(defmethod bounding-box
    (region &key into) (declare (dylan-modifiers sealed)) (declare (dylan-results (box <bounding-box>)))
  (multiple-value-bind (left top right bottom) (box-edges region))
  (cond (into
    (dylan-select into by instance?
      <simple-box> =>
        (assert (and (zero? left) (zero? top))
               "The simple box %= cannot be modified this way" into)
        (setf (%width into) right)
        (setf (%height into) bottom)
        into
      <general-box> =>
        (setf (%left into) left)
        (setf (%top into) top)
        (setf (%right into) right)
        (setf (%bottom into) bottom)
        into))
  (t
    (make-bounding-box left top right bottom))))

; Make a new bounding box for the region, and shift its position by DX,DY,
; and return the new box
(defmethod shift-box-position
    (region (dx <integer>) (dy <integer>) &key into) (declare (dylan-modifiers sealed))
 (declare (dylan-results (box <bounding-box>)))
  (multiple-value-bind (left top right bottom) (box-edges region))
  (let ((box (cond ((and into (instance? into <general-box>))
        into)
      (t
        (make <general-box>
             :left left :top top :right right :bottom bottom))))) (declare (dylan-type box <general-box>)))
  (setf (%left box) (+ (%left box) dx))
  (setf (%top box) (+ (%top box) dy))
  (setf (%right box) (+ (%right box) dx))
  (setf (%bottom box) (+ (%bottom box) dy))
  box)


(defmethod box-center
    (region) (declare (dylan-results (x <integer>) (y <integer>)))
  (multiple-value-bind (left top right bottom) (box-edges region))
  (values (+ left (floor/ (- right left) 2)) (+ top (floor/ (- bottom top) 2))))

(defmethod box-center*
    (region) (declare (dylan-results (point <standard-point>)))
  (multiple-value-bind (left top right bottom) (box-edges region))
  (make-point (+ left (floor/ (- right left) 2)) (+ top (floor/ (- bottom top) 2))))


;/ The following are always implemented in terms of 'box-edges'

(defun box-left
    (region) (declare (dylan-modifiers inline)) (declare (dylan-results (left <integer>)))
  (multiple-value-bind (left top right bottom) (box-edges region))
  (ignore top right bottom)
  left)

(defun box-top
    (region) (declare (dylan-modifiers inline)) (declare (dylan-results (top <integer>)))
  (multiple-value-bind (left top right bottom) (box-edges region))
  (ignore left right bottom)
  top)

(defun box-right
    (region) (declare (dylan-modifiers inline)) (declare (dylan-results (right <integer>)))
  (multiple-value-bind (left top right bottom) (box-edges region))
  (ignore left top bottom)
  right)

(defun box-bottom
    (region) (declare (dylan-modifiers inline)) (declare (dylan-results (bottom <integer>)))
  (multiple-value-bind (left top right bottom) (box-edges region))
  (ignore left top right)
  bottom)
