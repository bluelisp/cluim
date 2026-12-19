;;; Module:       duim-geometry-internals
;;; Synopsis:     DUIM geometry
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim)

(export '(coordinate-sequence-box elliptical-arc-box angle-between-angles-p
          radians->degrees degrees->radians position-close-to-line-p
          position-inside-polygon-p position-inside-ellipse-p position-on-thick-ellipse-p
          singular-value-decomposition-2x2))

;/ Geometry utilities

(defun radians->degrees
    (radians)
  (* radians (/ 180 pi)))

(defun degrees->radians
    (degrees)
  (* degrees (/ pi 180)))

(defun square (x) (* x x))

; This runs when we already know that the point is inside the bounding box.
; By using perpendicular-distance from line instead of slope and intercept
; we don't have to worry about divide by zero in slope and we're also more
; robust against roundoff error.
(defun position-close-to-line-p
    (x y
     from-x from-y to-x to-y
     &key (thickness 1))
  (let ((distance (1+ (ceiling thickness 2)))
        (dx (- to-x from-x))
        (dy (- to-y from-y)))
    (<= (square (- (* (- y from-y) dx) (* (- x from-x) dy)))
        (* (square distance) (+ (square dx) (square dy))))))

; This algorithm counts the number of edge segments that intersect
; the ray from (X,Y) to (+infinity,Y).  If there are an odd number of
; crossings, (X,Y) is considered to be inside the polygon.
(defun position-inside-polygon-p
    (x y position-seq
     &key (closed t))
  (let ((x (float x 1d0))                 ; force floating point computations below
        (y (float y 1d0))
        (crossings 0)
        x1 y1 xi yi)
    (flet ((visit (x2 y2)
             (unless x1 (setf x1 x2 y1 y2))
             (when (and yi (eq (<= y yi) (> y y2)))
               ; Segment crosses ray
               (when (and (/= yi y2)                ; ignore horizontal segment
                          (< x (+ xi (/ (* (- y yi) (- x2 xi)) (- y2 yi)))))
                 (incf crossings)))                ; point is to the left
             (setf xi x2 yi y2)))
      (do-coordinates #'visit position-seq)
      (when (and closed x1)
        (visit x1 y1)))
    (oddp crossings)))

(defun ellipse-metrics (x y a b c d)
  (values (+ (square (- (* d x) (* c y))) (square (- (* a y) (* b x))))
          (abs (- (* a d) (* b c)))))

; Computes whether a point is inside an ellipse whose center is (0,0).
; This calculation is exact.
(defun position-inside-ellipse-p (x y a b c d)
  (multiple-value-bind (distance det) (ellipse-metrics x y a b c d)
    ;; Collinear radii do not define an ellipse. In particular, two zero
    ;; radii would otherwise make every position pass the inequality.
    (and (plusp det) (<= distance (square det)))))

; Computes whether a point is on a stroked ellipse whose center is (0,0).
; This calculation is not exact - the envelope of an ellipse is not an ellipse
; and an "average radius" is used - but it should be ok for thickness small
; compared to radii.  The calculation is exact for circles.
(defun position-on-thick-ellipse-p (x y a b c d &key (thickness 1))
  (multiple-value-bind (distance det) (ellipse-metrics x y a b c d)
    (when (plusp det)
      (let ((delta (* (sqrt (float det 1d0)) thickness)))
        ;; Compare the sample, not the inner bound, against the outer radius.
        ;; A stroke wider than the radius fills the hole instead of reopening it.
        (<= (square (max 0 (- det delta))) distance (square (+ det delta)))))))

; Find the singular value decomposition of a 2 by 2 matrix: M = R1.D.R2
; where R's are rotations and D is diagonal.  The four values returned
; are the first angle, the two diagonal elements, and the second angle.
; Used to convert internal representation of ellipses to various window
; systems' representations.
(defun singular-value-decomposition-2x2 (a b c d)
  "Return two rotation angles surrounding the signed diagonal scales."
  (cond ((= b c 0) (values 0d0 a d 0d0))
        ((= a d 0) (values (/ pi 2) b (- c) 0d0))
        (t
         (let* ((sum (complex (float (+ d a) 1d0) (float (- c b) 1d0)))
                (diff (complex (float (- a d) 1d0) (float (+ c b) 1d0)))
                (sx+sy (abs sum))
                (sx-sy (abs diff))
                (sx (/ (+ sx+sy sx-sy) 2))
                ;; Subtracting nearly equal magnitudes loses the smaller
                ;; scale. The product of the signed scales is the determinant.
                (sy (/ (- (* a d) (* b c)) sx))
                (t1+t2 (if (zerop sum) 0d0 (phase sum)))
                (t1-t2 (if (zerop diff) 0d0 (phase diff)))
                (t1 (/ (+ t1+t2 t1-t2) 2))
                (t2 (/ (- t1+t2 t1-t2) 2)))
           (values t2 sx sy t1)))))

(defun coordinate-sequence-box
    (coordinates &key (thickness 0))
  (let ((min-x +largest-coordinate+)
        (min-y +largest-coordinate+)
        (max-x +smallest-coordinate+)
        (max-y +smallest-coordinate+))
    (flet ((compute-corners (x y)
             (setf min-x (min min-x (floor x))
                   min-y (min min-y (floor y))
                   max-x (max max-x (ceiling x))
                   max-y (max max-y (ceiling y)))))
      (do-coordinates #'compute-corners coordinates))
    (values (- min-x thickness) (- min-y thickness)
            (+ max-x thickness) (+ max-y thickness))))

;; Use exact cardinal endpoints: rounding a tiny positive sin(pi) up, or a
;; tiny negative cos(3*pi/2) down, would enlarge integer bounds by a pixel.
(defun arc-endpoint (angle center-x center-y x-radius y-radius)
  (cond ((zerop angle) (values (+ center-x x-radius) center-y))
        ((= angle (/ pi 2)) (values center-x (+ center-y y-radius)))
        ((= angle pi) (values (- center-x x-radius) center-y))
        ((= angle (* 3/2 pi)) (values center-x (- center-y y-radius)))
        (t (values (+ center-x (* x-radius (cos angle)))
                   (+ center-y (* y-radius (sin angle)))))))

; For a complete ellipse, the box is actually the rectangle that bounds
; the parallelogram that bounds the ellipse.  That means it's a little
; bigger than the tightest possible bounding box when the ellipse is
; not axis-aligned.  It's not worth computing anything tighter because
; the refined highlighting test will be faster than the computation of
; a tighter box.
(defun elliptical-arc-box
    (center-x center-y
     radius-1-dx radius-1-dy
     radius-2-dx radius-2-dy
     &key start-angle end-angle (thickness 0))
  "Return integer bounds. NIL thickness denotes a filled sector including its center."
  (let* ((filled (not thickness))
         (thickness (or thickness 0))
         (lthickness (truncate thickness 2))
         (rthickness (- thickness lthickness)))
    (unless (or start-angle end-angle)
      (let ((dx (+ (abs radius-1-dx) (abs radius-2-dx)))
            (dy (+ (abs radius-1-dy) (abs radius-2-dy))))
        (return-from elliptical-arc-box
          (fix-box (- center-x dx lthickness) (- center-y dy lthickness)
                   (+ center-x dx rthickness) (+ center-y dy rthickness)))))
    (setf start-angle (mod (or start-angle 0d0) (* 2 pi)))
    (setf end-angle (mod (or end-angle 0d0) (* 2 pi)))
    (multiple-value-bind (x-radius y-radius)
        (cond ((= radius-1-dx radius-2-dy 0)
               (values (abs radius-2-dx) (abs radius-1-dy)))
              ((= radius-2-dx radius-1-dy 0)
               (values (abs radius-1-dx) (abs radius-2-dy)))
              (t
               ; Degrade to drawing a rectilinear ellipse
               (values (truncate (abs (complex radius-1-dx radius-1-dy)))
                       (truncate (abs (complex radius-2-dx radius-2-dy))))))
      (multiple-value-bind (x1 y1) (arc-endpoint start-angle center-x center-y x-radius y-radius)
        (multiple-value-bind (x2 y2) (arc-endpoint end-angle center-x center-y x-radius y-radius)
          (let ((left (min x1 x2))
                (top (min y1 y2))
                (right (max x1 x2))
                (bottom (max y1 y2)))
            (when (angle-between-angles-p pi start-angle end-angle)
              (setf left (- center-x x-radius)))
            (when (angle-between-angles-p (* 3/2 pi) start-angle end-angle)
              (setf top (- center-y y-radius)))
            (when (angle-between-angles-p 0 start-angle end-angle)
              (setf right (+ center-x x-radius)))
            (when (angle-between-angles-p (/ pi 2) start-angle end-angle)
              (setf bottom (+ center-y y-radius)))
            (when filled
              (setf left (min left center-x)
                    top (min top center-y)
                    right (max right center-x)
                    bottom (max bottom center-y)))
            (fix-box (- left lthickness) (- top lthickness)
                     (+ right rthickness) (+ bottom rthickness))))))))

(defun angle-between-angles-p
    (theta start-angle end-angle)
  (setf theta (mod theta (* 2 pi))
        start-angle (mod start-angle (* 2 pi))
        end-angle (mod end-angle (* 2 pi)))
  (unless (< start-angle end-angle)
    (incf end-angle (* 2 pi)))
  (unless (< start-angle theta)
    (incf theta (* 2 pi)))
  (< theta end-angle))
