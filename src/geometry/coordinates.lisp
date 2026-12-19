;;; Module:       duim-geometry-internals
;;; Synopsis:     DUIM geometry
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Coordinate hacking

(defconstant $largest-coordinate $maximum-integer (declare (dylan-type $largest-coordinate <integer>)))
(defconstant $smallest-coordinate $minimum-integer (declare (dylan-type $smallest-coordinate <integer>)))

; Coerce a coordinate to an integer
(defun fix-coordinate
    ((x <real>)) (declare (dylan-modifiers inline)) (declare (dylan-results (x <integer>)))
  (truncate x))

(defun fix-box
    ((left <real>) (top <real>) (right <real>) (bottom <real>)) (declare (dylan-modifiers inline))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (values (floor left) (floor top) (ceiling right) (ceiling bottom)))


;/ Transforming positions and distances

; Translate the coordinate pairs by dx/dy
; translate-coordinates!(dx, dy, x1, y1, x2, y2, ...);
(define-macro translate-coordinates!
  (dylan-brace (translate-coordinates! ? dx:expression ? dy:expression))
    => (dylan-brace)
  (dylan-brace (translate-coordinates!
      ? dx:expression ? dy:expression ? x:expression ? y:expression ? more:*))
    => (dylan-brace ? (setf x ?) (+ x ?) dx
         ? (setf y ?) (+ y ?) dy
         (translate-coordinates! ? dx ? dy ? more)))

(defmethod translate-coordinate-sequence!
    (dx dy (coords <sequence>)) (declare (dylan-results (coords <sequence>)))
  (unless (and (zero? dx) (zero? dy))
    (let ((ncoords (size coords))) (declare (dylan-type ncoords <integer>)))
    (without-bounds-checks
      (loop for i :: <integer> from 0 below ncoords by 2 do
        (setf (aref coords (+ i 0)) (+ (aref coords (+ i 0)) dx))
        (setf (aref coords (+ i 1)) (+ (aref coords (+ i 1)) dy)))))
  coords)

(defmethod translate-coordinate-sequence!
    (dx dy (coords <simple-object-vector>)) (declare (dylan-results (coords <simple-object-vector>)))
  (unless (and (zero? dx) (zero? dy))
    (let ((ncoords (size coords))) (declare (dylan-type ncoords <integer>)))
    (without-bounds-checks
      (loop for i :: <integer> from 0 below ncoords by 2 do
        (setf (aref coords (+ i 0)) (+ (aref coords (+ i 0)) dx))
        (setf (aref coords (+ i 1)) (+ (aref coords (+ i 1)) dy)))))
  coords)

(defmethod translate-coordinate-sequence!
    (dx dy (coords <list>)) (declare (dylan-results (coords <list>)))
  (unless (and (zero? dx) (zero? dy))
    (let ((new-coords coords)))
    (loop while (not (empty? new-coords)) do
      (setf (head new-coords) (+ (head new-coords) dx))
      (pop! new-coords)
      (setf (head new-coords) (+ (head new-coords) dy))
      (pop! new-coords)))
  coords)

; Apply a general transformation to the coordinate pairs
; transform-coordinates!(transform, x1, y1, x2, y2, ...);
(define-macro transform-coordinates!
  (dylan-brace (transform-coordinates! ? transform:expression))
    => (dylan-brace)
  (dylan-brace (transform-coordinates!
      ? transform:variable ? x:expression ? y:expression ? more:*))
    => (dylan-brace (equal (let _x _y) (transform-position ? transform ? x ? y))
         ? (setf x _x)
         ? (setf y _y)
         (transform-coordinates! ? transform ? more))
  (dylan-brace (transform-coordinates!
      ? transform:expression ? x:expression ? y:expression ? more:*))
    => (dylan-brace let (equal _transform ?) transform
         (equal (let _x _y) (transform-position _transform ? x ? y))
         ? (setf x _x)
         ? (setf y _y)
         (transform-coordinates! _transform ? more)))

; Apply a general transformation to the dx/dy pairs
; transform-distances!(transform, dx1, dy1, dx2, dy2, ...);
(define-macro transform-distances!
  (dylan-brace (transform-distances! ? transform:expression))
    => (dylan-brace)
  (dylan-brace (transform-distances!
      ? transform:variable ? dx:expression ? dy:expression ? more:*))
    => (dylan-brace (equal (let _dx _dy) (transform-distance ? transform ? dx ? dy))
         ? (setf dx _dx)
         ? (setf dy _dy)
         (transform-distances! ? transform ? more))
  (dylan-brace (transform-distances!
      ? transform:expression ? dx:expression ? dy:expression ? more:*))
    => (dylan-brace let (equal _transform ?) transform
         (equal (let _dx _dy) (transform-distance _transform ? dx ? dy))
         ? (setf dx _dx)
         ? (setf dy _dy)
         (transform-distances! _transform ? more)))


;/ Fixing coordinates and distances

; fix-coordinates!(x1, y1, x2, y2, ...);
; Side-effects x1, y1, ...
(define-macro fix-coordinates!
  (dylan-brace (fix-coordinates! ? x:expression ? y:expression))
    => (dylan-brace ? (setf x (floor ? x))
         ? (setf y (floor ? y)))
  (dylan-brace (fix-coordinates! ? x:expression ? y:expression ? more:*))
    => (dylan-brace ? (setf x (floor ? x))
         ? (setf y (floor ? y))
         (fix-coordinates! ? more)))


;/ Device transformations

; Use this in preference to 'convert-to-device-coordinates!', since it
; the coordinates to device coordinates having tighter type declarations
; with-device-coordinates (transform, x1, y1, x2, y2, ...) body end;
(define-macro with-device-coordinates
  (dylan-brace (with-device-coordinates ? transform:expression
      ? : body))
    => (dylan-brace ? body)
  (dylan-brace (with-device-coordinates ? transform:expression ? x:name ? y:name ? more:*
      ? : body))
    => (dylan-brace (progn
           (multiple-value-bind (? (x <integer>) ? (y <integer>)) (cond ((values ? (eq transform $identity-transform))        (funcall ; for speed...
                 values (floor ? x) (floor ? y)))
               (t
                 (multiple-value-bind (_x _y) (transform-position ? transform ? x ? y))
                 (values (floor _x) (floor _y)))))
           (with-device-coordinates ? transform ? more
             ? body))))

; with-device-distances (transform, dx1, dy1, dx2, dy2, ...) body end;
(define-macro with-device-distances
  (dylan-brace (with-device-distances ? transform:expression
      ? : body))
    => (dylan-brace ? body)
  (dylan-brace (with-device-distances ? transform:expression ? dx:name ? dy:name ? more:*
      ? : body))
    => (dylan-brace (progn
           (multiple-value-bind (? (dx <integer>) ? (dy <integer>)) (cond ((values ? (eq transform $identity-transform))        (funcall ; for speed...
                 values (floor ? dx) (floor ? dy)))
               (t
                 (multiple-value-bind (_dx _dy) (transform-distance ? transform ? dx ? dy))
                 (values (floor _dx) (floor _dy)))))
           (with-device-distances ? transform ? more
             ? body))))


; convert-to-device-coordinates!(transform, x1, y1, x2, y2, ...);
(define-macro convert-to-device-coordinates!
  (dylan-brace (convert-to-device-coordinates! ? transform:expression))
    => (dylan-brace)
  (dylan-brace (convert-to-device-coordinates!
      ? transform:expression ? x:expression ? y:expression ? more:*))
    => (dylan-brace (equal (let _x _y) (transform-position ? transform ? x ? y))
         ? (setf x (floor _x))
         ? (setf y (floor _y))
         (convert-to-device-coordinates! ? transform ? more)))

; convert-to-device-distances!(transform, dx1, dy1, dx2, dy2, ...);
(define-macro convert-to-device-distances!
  (dylan-brace (convert-to-device-distances! ? transform:expression))
    => (dylan-brace)
  (dylan-brace (convert-to-device-distances!
      ? transform:expression ? dx:expression ? dy:expression ? more:*))
    => (dylan-brace (equal (let _dx _dy) (transform-distance ? transform ? dx ? dy))
         ? (setf dx (floor _dx))
         ? (setf dy (floor _dy))
         (convert-to-device-distances! ? transform ? more)))


;/ Mapping over coordinate sequences

(defmethod do-coordinates
    ((function <function>) (coordinates <sequence>)) (declare (dylan-results))
  (dynamic-extent function)
  (let ((ncoords (size coordinates))) (declare (dylan-type ncoords <integer>)))
  (without-bounds-checks
    (loop for i :: <integer> = 0 then i + 2 ,
         :until i >= ncoords do
      (function (aref coordinates i) (aref coordinates (+ i 1))))))

(defmethod do-coordinates
    ((function <function>) (coordinates <simple-object-vector>)) (declare (dylan-results))
  (dynamic-extent function)
  (let ((ncoords (size coordinates))) (declare (dylan-type ncoords <integer>)))
  (without-bounds-checks
    (loop for i :: <integer> = 0 then i + 2 ,
         :until i >= ncoords do
      (function (aref coordinates i) (aref coordinates (+ i 1))))))

(defmethod do-coordinates
    ((function <function>) (coordinates <list>)) (declare (dylan-results))
  (dynamic-extent function)
  (loop until (empty? coordinates) do
    (let ((x (pop! coordinates))))
    (let ((y (pop! coordinates))))
    (function x y)))


(defmethod do-endpoint-coordinates
    ((function <function>) (coordinates <vector>)) (declare (dylan-results))
  (dynamic-extent function)
  (let ((ncoords (size coordinates))) (declare (dylan-type ncoords <integer>)))
  (without-bounds-checks
    (loop for i :: <integer> = 0 then i + 4 ,
         :until i >= ncoords do
      (function (aref coordinates i) (aref coordinates (+ i 1))
               (aref coordinates (+ i 2)) (aref coordinates (+ i 3))))))

(defmethod do-endpoint-coordinates
    ((function <function>) (coordinates <simple-object-vector>)) (declare (dylan-results))
  (dynamic-extent function)
  (let ((ncoords (size coordinates))) (declare (dylan-type ncoords <integer>)))
  (without-bounds-checks
    (loop for i :: <integer> = 0 then i + 4 ,
         :until i >= ncoords do
      (function (aref coordinates i) (aref coordinates (+ i 1))
               (aref coordinates (+ i 2)) (aref coordinates (+ i 3))))))

(defmethod do-endpoint-coordinates
    ((function <function>) (coordinates <list>)) (declare (dylan-results))
  (dynamic-extent function)
  (loop until (empty? coordinates) do
    (let ((x1 (pop! coordinates))))
    (let ((y1 (pop! coordinates))))
    (let ((x2 (pop! coordinates))))
    (let ((y2 (pop! coordinates))))
    (function x1 y1 x2 y2)))


(defmethod spread-point-sequence
    ((sequence <sequence>)) (declare (dylan-results (coords <simple-object-vector>)))
  (let ((length (size sequence))))
  (let ((result (make <simple-vector> :size (* 2 length)))) (declare (dylan-type result <simple-object-vector>)))
  (let ((i -1)) (declare (dylan-type i <integer>)))
  (without-bounds-checks
    (loop for point :: <standard-point> in sequence do
      (setf (aref result (inc! i)) (point-x point))
      (setf (aref result (inc! i)) (point-y point))))
  result)
