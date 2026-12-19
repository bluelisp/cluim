;;; Module:       duim-extended-geometry-internals
;;; Synopsis:     DUIM extended geometry
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Ellipses and elliptical arcs

(define-protocol <<ellipse-protocol>> <<region-protocol>>
  function (ellipse-center-point
    ellipse) (=> point :: <point>)
  function (ellipse-center-position
    ellipse) (=> x :: <real> y :: <real>)
  function (ellipse-radii
    ellipse)
 (=> radius-1-dx :: <real> radius-1-dy :: <real>
     radius-2-dx :: <real> radius-2-dy :: <real>)
  function (ellipse-start-angle
    ellipse) (=> angle :: (false-or <real>))
  function (ellipse-end-angle
    ellipse) (=> angle :: (false-or <real>)))


(defclass <ellipse-mixin> (<object>) ((dylan-slot
  sealed constant slot %center-x :: <real> ,
    :required-init-keyword :center-x) (dylan-slot
  sealed constant slot %center-y :: <real> ,
    :required-init-keyword :center-y) (dylan-slot
  sealed slot %center-point :: false-or (<standard-point>) = nil ,
    :init-keyword :center-point) (dylan-slot
  sealed constant slot %radius-1-dx :: <real> ,
    :required-init-keyword :radius-1-dx) (dylan-slot
  sealed constant slot %radius-1-dy :: <real> ,
    :required-init-keyword :radius-1-dy) (dylan-slot
  sealed constant slot %radius-2-dx :: <real> ,
    :required-init-keyword :radius-2-dx) (dylan-slot
  sealed constant slot %radius-2-dy :: <real> ,
    :required-init-keyword :radius-2-dy) (dylan-slot
  sealed constant slot ellipse-start-angle :: false-or (<single-float>) = nil ,
    :init-keyword :start-angle) (dylan-slot
  sealed constant slot ellipse-end-angle :: false-or (<single-float>) = nil ,
    :init-keyword :end-angle)) (declare (dylan-modifiers abstract)))

(defmethod ellipse-center-position
    ((ellipse <ellipse-mixin>)) (declare (dylan-results (x <real>) (y <real>)))
  (values (%center-x ellipse) (%center-y ellipse)))

(defmethod ellipse-center-point
    ((ellipse <ellipse-mixin>)) (declare (dylan-results (point <standard-point>)))
  (or (%center-point ellipse)
  (setf (%center-point ellipse) (make-point (%center-x ellipse) (%center-y ellipse)))))

(defmethod ellipse-radii
    ((ellipse <ellipse-mixin>))
 (declare (dylan-results (radius-1-dx <real>) (radius-1-dy <real>)
     (radius-2-dx <real>) (radius-2-dy <real>)))
  (values (%radius-1-dx ellipse) (%radius-1-dy ellipse)
         (%radius-2-dx ellipse) (%radius-2-dy ellipse)))


(defclass <standard-elliptical-arc>
    (<ellipse-mixin> <elliptical-arc>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<standard-elliptical-arc>))
(define-domain initialize sealed <standard-elliptical-arc>)

;--- Should signal <ellipse-not-well-defined> if the axes are collinear
(defun make-elliptical-arc
    ((center-x <real>) (center-y <real>)
     (radius-1-dx <real>) (radius-1-dy <real>) (radius-2-dx <real>) (radius-2-dy <real>)
     &key start-angle end-angle) (declare (dylan-modifiers inline))
 (declare (dylan-results (arc <standard-elliptical-arc>)))
  (make <standard-elliptical-arc>
       :center-x center-x :center-y center-y
       :radius-1-dx radius-1-dx :radius-1-dy radius-1-dy
       :radius-2-dx radius-2-dx :radius-2-dy radius-2-dy
       :start-angle (dylan-case
                      start-angle => (as <single-float> start-angle)
                      end-angle => 0.0
                      otherwise => nil)
       :end-angle (dylan-case
                    end-angle => (as <single-float> end-angle)
                    start-angle => $2pi
                    otherwise => nil)))

;--- Should signal <ellipse-not-well-defined> if the axes are collinear
(defun make-elliptical-arc*
    ((center-point <standard-point>)
     (radius-1-dx <real>) (radius-1-dy <real>) (radius-2-dx <real>) (radius-2-dy <real>)
     &key start-angle end-angle) (declare (dylan-modifiers inline))
 (declare (dylan-results (arc <standard-elliptical-arc>)))
  (make <standard-elliptical-arc>
       :center-point center-point
       :center-x (point-x center-point) :center-y (point-y center-point)
       :radius-1-dx radius-1-dx :radius-1-dy radius-1-dy
       :radius-2-dx radius-2-dx :radius-2-dy radius-2-dy
       :start-angle (dylan-case
                      start-angle => (as <single-float> start-angle)
                      end-angle => 0.0
                      otherwise => nil)
       :end-angle (dylan-case
                    end-angle => (as <single-float> end-angle)
                    start-angle => $2pi
                    otherwise => nil)))

(defmethod make
    ((class (eql <elliptical-arc>))
     &key center-point radius-1-dx radius-1-dy radius-2-dx radius-2-dy
          start-angle end-angle) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (arc <standard-elliptical-arc>)))
  (make-elliptical-arc* center-point
                       radius-1-dx radius-1-dy radius-2-dx radius-2-dy
                       :start-angle start-angle :end-angle end-angle))

(defmethod transform-region
    ((transform <transform>) (ellipse <standard-elliptical-arc>))
 (declare (dylan-results (arc <standard-elliptical-arc>)))
  (multiple-value-bind (cx cy) (transform-position transform (%center-x ellipse) (%center-y ellipse)))
  (multiple-value-bind (r1-dx r1-dy) (transform-distance
        transform (%radius-1-dx ellipse) (%radius-1-dy ellipse)))
  (multiple-value-bind (r2-dx r2-dy) (transform-distance
        transform (%radius-2-dx ellipse) (%radius-2-dy ellipse)))
  (let ((start-angle (ellipse-start-angle ellipse))))
  (let ((end-angle (ellipse-end-angle ellipse))))
  (when start-angle                ; non-#f => end angle is non-#f
    (multiple-value-bind (sa ea) (transform-angles transform start-angle end-angle))
    (setf start-angle sa)
    (setf end-angle ea))
  (make-elliptical-arc cx cy r1-dx r1-dy r2-dx r2-dy
                      :start-angle start-angle :end-angle end-angle))

(defmethod box-edges
    ((ellipse <standard-elliptical-arc>))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (elliptical-arc-box (%center-x ellipse) (%center-y ellipse)
                     (%radius-1-dx ellipse) (%radius-1-dy ellipse)
                     (%radius-2-dx ellipse) (%radius-2-dy ellipse)
                     :start-angle (ellipse-start-angle ellipse)
                     :end-angle (ellipse-end-angle ellipse)))

(defmethod region-equal
    ((e1 <standard-elliptical-arc>) (e2 <standard-elliptical-arc>)) (declare (dylan-results (true? <boolean>)))
  (and (and (and (and (and (and (and (equal (%center-x e1) (%center-x e2))
  (equal (%center-y e1) (%center-y e2)))
  (equal (%radius-1-dx e1) (%radius-1-dx e2)))
  (equal (%radius-1-dy e1) (%radius-1-dy e2)))
  (equal (%radius-2-dx e1) (%radius-2-dx e2)))
  (equal (%radius-2-dy e1) (%radius-2-dy e2)))
  (equal (ellipse-start-angle e1) (ellipse-start-angle e2)))
  (equal (ellipse-end-angle e1) (ellipse-end-angle e2))))

(defmethod region-contains-position?
    ((ellipse <standard-elliptical-arc>) (x <real>) (y <real>)) (declare (dylan-results (true? <boolean>)))
  (multiple-value-bind (left top right bottom) (box-edges ellipse))
  (and (ltrb-contains-position? left top right bottom
                          (fix-coordinate x) (fix-coordinate y))
  (position-on-thick-ellipse? (- x (%center-x ellipse)) (- y (%center-y ellipse))
                               (%radius-1-dx ellipse) (%radius-1-dy ellipse)
                               (%radius-2-dx ellipse) (%radius-2-dy ellipse))))


(defclass <standard-ellipse>
    (<ellipse-mixin> <ellipse>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<standard-ellipse>))
(define-domain initialize sealed <standard-ellipse>)

(defun make-ellipse
    ((center-x <real>) (center-y <real>)
     (radius-1-dx <real>) (radius-1-dy <real>) (radius-2-dx <real>) (radius-2-dy <real>)
     &key start-angle end-angle) (declare (dylan-modifiers inline))
 (declare (dylan-results (ellipse <standard-ellipse>)))
  (make <standard-ellipse>
       :center-x center-x :center-y center-y
       :radius-1-dx radius-1-dx :radius-1-dy radius-1-dy
       :radius-2-dx radius-2-dx :radius-2-dy radius-2-dy
       :start-angle (dylan-case
                      start-angle => (as <single-float> start-angle)
                      end-angle => 0.0
                      otherwise => nil)
       :end-angle (dylan-case
                    end-angle => (as <single-float> end-angle)
                    start-angle => $2pi
                    otherwise => nil)))

(defun make-ellipse*
    ((center-point <standard-point>)
     (radius-1-dx <real>) (radius-1-dy <real>) (radius-2-dx <real>) (radius-2-dy <real>)
     &key start-angle end-angle) (declare (dylan-modifiers inline))
 (declare (dylan-results (ellipse <standard-ellipse>)))
  (make <standard-ellipse>
       :center-point center-point
       :center-x (point-x center-point) :center-y (point-y center-point)
       :radius-1-dx radius-1-dx :radius-1-dy radius-1-dy
       :radius-2-dx radius-2-dx :radius-2-dy radius-2-dy
       :start-angle (dylan-case
                      start-angle => (as <single-float> start-angle)
                      end-angle => 0.0
                      otherwise => nil)
       :end-angle (dylan-case
                    end-angle => (as <single-float> end-angle)
                    start-angle => $2pi
                    otherwise => nil)))

(defmethod make
    ((class (eql <ellipse>))
     &key center-point radius-1-dx radius-1-dy radius-2-dx radius-2-dy
         start-angle end-angle) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (ellipse <standard-ellipse>)))
  (make-ellipse* center-point
                radius-1-dx radius-1-dy radius-2-dx radius-2-dy
                :start-angle start-angle :end-angle end-angle))

(defmethod transform-region
    ((transform <transform>) (ellipse <standard-ellipse>))
 (declare (dylan-results (ellipse <standard-ellipse>)))
  (multiple-value-bind (cx cy) (transform-position transform (%center-x ellipse) (%center-y ellipse)))
  (multiple-value-bind (r1-dx r1-dy) (transform-distance transform (%radius-1-dx ellipse) (%radius-1-dy ellipse)))
  (multiple-value-bind (r2-dx r2-dy) (transform-distance transform (%radius-2-dx ellipse) (%radius-2-dy ellipse)))
  (let ((start-angle (ellipse-start-angle ellipse))))
  (let ((end-angle (ellipse-end-angle ellipse))))
  (when start-angle                ; non-#f => end angle is non-#f
    (multiple-value-bind (sa ea) (transform-angles transform start-angle end-angle))
    (setf start-angle sa)
    (setf end-angle ea))
  (make-ellipse cx cy r1-dx r1-dy r2-dx r2-dy
               :start-angle start-angle :end-angle end-angle))

(defmethod box-edges
    ((ellipse <standard-ellipse>))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (elliptical-arc-box (%center-x ellipse) (%center-y ellipse)
                     (%radius-1-dx ellipse) (%radius-1-dy ellipse)
                     (%radius-2-dx ellipse) (%radius-2-dy ellipse)
                     :start-angle (ellipse-start-angle ellipse)
                     :end-angle (ellipse-end-angle ellipse)
                     :thickness nil)        ; filled...
)

(defmethod region-equal
    ((e1 <standard-ellipse>) (e2 <standard-ellipse>)) (declare (dylan-results (true? <boolean>)))
  (and (and (and (and (and (and (and (equal (%center-x e1) (%center-x e2))
  (equal (%center-y e1) (%center-y e2)))
  (equal (%radius-1-dx e1) (%radius-1-dx e2)))
  (equal (%radius-1-dy e1) (%radius-1-dy e2)))
  (equal (%radius-2-dx e1) (%radius-2-dx e2)))
  (equal (%radius-2-dy e1) (%radius-2-dy e2)))
  (equal (ellipse-start-angle e1) (ellipse-start-angle e2)))
  (equal (ellipse-end-angle e1) (ellipse-end-angle e2))))

(defmethod region-contains-position?
    ((ellipse <standard-ellipse>) (x <real>) (y <real>)) (declare (dylan-results (true? <boolean>)))
  (multiple-value-bind (left top right bottom) (box-edges ellipse))
  (and (ltrb-contains-position? left top right bottom
                          (fix-coordinate x) (fix-coordinate y))
  (position-inside-ellipse? (- x (%center-x ellipse)) (- y (%center-y ellipse))
                             (%radius-1-dx ellipse) (%radius-1-dy ellipse)
                             (%radius-2-dx ellipse) (%radius-2-dy ellipse))))
