;;; Module:       duim-extended-geometry-internals
;;; Synopsis:     DUIM extended geometry
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Region class-based graphics

(in-package #:cluim)

(defgeneric draw-design (drawable design)
  (:documentation "Draw DESIGN on a medium or a sheet undergoing painting.
Composite fills sample pixel centers. An unbounded design needs a painting sheet."))

;; A sheet has a medium only during painting. Keep the association local
;; to this call, including when a display function paints another sheet.
(defvar *painting-media* nil)

(defmethod paint-sheet :around ((sheet sheet) (medium medium) region)
  (declare (ignore region))
  (let ((*painting-media* (acons sheet medium *painting-media*)))
    (call-next-method)))

(defun painting-medium (sheet)
  (or (cdr (assoc sheet *painting-media*))
      (error "No active drawing medium for ~S." sheet)))

(defmethod draw-design ((sheet sheet) (region region))
  (draw-design (painting-medium sheet) region))


;/ Easy cases

(defmethod draw-design
    ((sheet sheet) (region everywhere))
  ; Just fill with the foreground color
  (multiple-value-bind (left top right bottom) (box-edges (sheet-region sheet))
    (let ((medium (painting-medium sheet)))
      (with-drawing-options (medium :brush +foreground+)
        (draw-rectangle medium left top right bottom :filled t)))))

(defmethod draw-design
    ((medium medium) (region everywhere))
  (let ((sheet (car (rassoc medium *painting-media*))))
    (unless sheet (error "Drawing everywhere requires a bounded sheet."))
    (draw-design sheet region)))

(defmethod draw-design
    ((drawable sheet) (region nowhere))
  nil)

(defmethod draw-design
    ((drawable medium) (region nowhere))
  nil)


;/ Composite regions

(defmethod draw-design
    ((drawable medium) (region region-union))
  (do-regions (lambda (region) (draw-design drawable region))
              region))

;; Use the region predicates rather than treating an intersection or a
;; difference as a union of its operands. Restrict work to the overlapping
;; bounds, especially when the operands are far apart.
(defun design-bounds (region)
  (typecase region
    (everywhere nil)
    (nowhere '(0 0 0 0))
    (region-difference (design-bounds (elt (region-set-regions region) 0)))
    (region-intersection
     (let (bounds)
       (do-regions
        (lambda (part)
          (let ((box (design-bounds part)))
            (when box
              (setf bounds
                    (if bounds
                        (list (max (first bounds) (first box))
                              (max (second bounds) (second box))
                              (min (third bounds) (third box))
                              (min (fourth bounds) (fourth box)))
                        box)))))
        region)
       bounds))
    (t (multiple-value-list (box-edges region)))))

(defun draw-boolean-design (medium region)
  (destructuring-bind (left top right bottom)
      (or (design-bounds region)
          (let ((sheet (car (rassoc medium *painting-media*))))
            (unless sheet (error "Drawing an unbounded region requires a bounded sheet."))
            (multiple-value-list (box-edges (sheet-region sheet)))))
    (when (< left right)
      (loop for row from top below bottom for y = (+ row 1/2) do
        (let (start)
          (loop for x from left to right do
            (cond ((and (< x right) (region-contains-position-p region (+ x 1/2) y))
                   (unless start (setf start x)))
                  (start
                   (draw-rectangle medium start row x (1+ row) :filled t)
                   (setf start nil)))))))))

(defmethod draw-design
    ((drawable medium) (region region-intersection))
  ;---*** Should draw the intersection, but I dunno how to do that in general
  (draw-boolean-design drawable region))

(defmethod draw-design
    ((drawable medium) (region region-difference))
  ;---*** Should draw the difference, but I dunno how to do that in general
  (draw-boolean-design drawable region))


;/ Simple figures

(defmethod draw-design ((m medium) (r point))
  (multiple-value-bind (x y) (point-position r)
    (draw-rectangle m x y (1+ x) (1+ y) :filled t)))

(defmethod draw-design ((m medium) (r line))
  (multiple-value-call #'draw-line m (line-start-position r) (line-end-position r)))

(defmethod draw-design ((m medium) (r rectangle))
  (multiple-value-call #'draw-rectangle m (rectangle-edges r) :filled t))

(defmethod draw-design ((m medium) (r bounding-box))
  (multiple-value-call #'draw-rectangle m (box-edges r) :filled t))

;; DRAW-POLYGON strokes only. Fill spans between pairs of scanline crossings.
(defmethod draw-design ((m medium) (r polygon))
  (unless (region-empty-p r)
    (loop for row from (box-top r) below (box-bottom r) for y = (+ row 1/2) do
      (let (cuts)
        (do-polygon-segments
         (lambda (x1 y1 x2 y2)
           (when (not (eq (< y y1) (< y y2)))
             (push (+ x1 (/ (* (- x2 x1) (- y y1)) (- y2 y1))) cuts))) r)
        (loop for (left right) on (sort cuts #'<) by #'cddr
              for l = (ceiling (- left 1/2)) for u = (ceiling (- right 1/2))
              when (< l u) do (draw-rectangle m l row u (1+ row) :filled t))))))

(defmethod draw-design ((m medium) (r polyline))
  (unless (region-empty-p r) (draw-polygon m (polygon-coordinates r) :closed (polyline-closed-p r))))

;; Approximate the conic with the same polygon primitives on every medium.
(defun draw-conic (m r filled)
  (unless (region-empty-p r)
    (let* ((span (arc-sweep r)) (start (or (ellipse-start-angle r) 0d0))
           (scale (reduce #'+ (multiple-value-list (ellipse-radii r)) :key #'abs))
           (steps (max 4 (ceiling (* span (sqrt scale)))))
           (coords (make-array 0 :adjustable t :fill-pointer 0)))
      (flet ((add (x y) (vector-push-extend x coords) (vector-push-extend y coords)))
        (when (and filled (< span (* 2 pi)))
          (multiple-value-call #'add (ellipse-center-position r)))
        (loop for i from 0 to steps do
          (multiple-value-call #'add (conic-position r (+ start (* span (/ i steps)))))))
      (draw-design m (if filled (make-polygon coords) (make-polyline coords))))))

(defmethod draw-design
    ((drawable medium) (ellipse ellipse))
  (draw-conic drawable ellipse t))

(defmethod draw-design
    ((drawable medium) (arc elliptical-arc))
  (draw-conic drawable arc nil))
