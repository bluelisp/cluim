;;; Module:       duim-extended-geometry-internals
;;; Synopsis:     DUIM extended geometry
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Region class-based graphics

(defgeneric draw-design
    ((drawable <drawable>) (design <region>)) (declare (dylan-modifiers open))) (=> record)


;/ Easy cases

(defmethod draw-design
    ((sheet <sheet>) (region <everywhere>)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  ; Just fill with the foreground color
  (multiple-value-bind (left top right bottom) (box-edges (sheet-region sheet)))
  (with-drawing-options sheet :brush $foreground
    (draw-rectangle sheet left top right bottom :filled? t)))

(defmethod draw-design
    ((medium <medium>) (region <everywhere>)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (let ((sheet (medium-sheet medium))))
  (multiple-value-bind (left top right bottom) (box-edges (sheet-region sheet)))
  (with-drawing-options medium :brush $foreground
    (draw-rectangle medium left top right bottom :filled? t)))

(defmethod draw-design
    ((drawable <drawable>) (region <nowhere>)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  nil)


;/ Composite regions

(defmethod draw-design
    ((drawable <drawable>) (region <region-union>)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (do-regions (lambda (region) (draw-design region drawable))
             region))

(defmethod draw-design
    ((drawable <drawable>) (region <region-intersection>)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  ;---*** Should draw the intersection, but I dunno how to do that in general
)

(defmethod draw-design
    ((drawable <drawable>) (region <region-difference>)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  ;---*** Should draw the difference, but I dunno how to do that in general
)


;/ Simple figures

(defmethod draw-design
    ((drawable <drawable>) (point <standard-point>)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (multiple-value-bind (x y) (point-position point))
  (draw-point drawable x y))

(defmethod draw-design
    ((drawable <drawable>) (line <standard-line>)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (multiple-value-bind (x1 y1) (line-start-position line))
  (multiple-value-bind (x2 y2) (line-end-position line))
  (draw-line drawable x1 y1 x2 y2))

(defmethod draw-design
    ((drawable <drawable>) (rectangle <standard-rectangle>)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (multiple-value-bind (x1 y1 x2 y2) (rectangle-edges rectangle))
  (draw-rectangle drawable x1 y1 x2 y2 :filled? t))

(defmethod draw-design
    ((drawable <drawable>) (polygon <standard-polygon>)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (let ((coords (polygon-coordinates polygon))))
  (draw-polygon drawable coords :closed? t :filled? t))

(defmethod draw-design
    ((drawable <drawable>) (polyline <standard-polyline>)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (let ((coords (polygon-coordinates polyline))))
  (draw-polygon drawable coords :closed? nil :filled? nil))

(defmethod draw-design
    ((drawable <drawable>) (ellipse <standard-ellipse>)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (multiple-value-bind (center-x center-y) (ellipse-center-position ellipse))
  (multiple-value-bind (radius-1-dx radius-1-dy radius-2-dx radius-2-dy) (ellipse-radii ellipse))
  (draw-ellipse drawable
               center-x center-y
               radius-1-dx radius-1-dy radius-2-dx radius-2-dy
               :start-angle (ellipse-start-angle ellipse)
               :end-angle (ellipse-end-angle ellipse)
               :filled? t))

(defmethod draw-design
    ((drawable <drawable>) (arc <standard-elliptical-arc>)) (declare (dylan-modifiers sealed)) (declare (dylan-results record))
  (multiple-value-bind (center-x center-y) (ellipse-center-position arc))
  (multiple-value-bind (radius-1-dx radius-1-dy radius-2-dx radius-2-dy) (ellipse-radii arc))
  (draw-ellipse drawable
               center-x center-y
               radius-1-dx radius-1-dy radius-2-dx radius-2-dy
               :start-angle (ellipse-start-angle arc)
               :end-angle (ellipse-end-angle arc)
               :filled? nil))
