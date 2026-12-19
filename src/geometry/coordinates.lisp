;;; Module:       duim-geometry-internals
;;; Synopsis:     DUIM geometry
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim)

(export '(+largest-coordinate+ +smallest-coordinate+ fix-coordinate fix-box
          do-coordinates do-endpoint-coordinates spread-point-sequence translate-coordinate-sequence!
          transform-coordinates! transform-distances! translate-coordinates!
          fix-coordinates! with-device-coordinates with-device-distances
          convert-to-device-coordinates! convert-to-device-distances!))

;/ Coordinate hacking

(defconstant +largest-coordinate+ most-positive-fixnum)
(defconstant +smallest-coordinate+ most-negative-fixnum)

; Coerce a coordinate to an integer
(declaim (inline fix-coordinate fix-box))
(defun fix-coordinate
    (x)
  (values (truncate x)))

(defun fix-box
    (left top right bottom)
  (values (floor left) (floor top) (ceiling right) (ceiling bottom)))


;/ Transforming positions and distances

(defun coordinate-count (sequence &optional (stride 2))
  (let ((n (length sequence)))
    (unless (zerop (mod n stride)) (error "Expected groups of ~D coordinates; got ~D." stride n))
    n))

;;; Coordinate macros operate on pairs of SETF places. Capture subforms once,
;;; and read both original values before writing either member of a pair.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun expand-coordinate-pairs (operation transform places floorp environment)
    (unless (evenp (length places)) (error "Expected pairs of coordinate places."))
    (unless places (return-from expand-coordinate-pairs '(values)))
    ;; TRANSFORM-* binds a compound expression once; CONVERT-TO-DEVICE-*
    ;; evaluates it for each pair, just before reading the two places.
    (let* ((once (and (not floorp) (not (symbolp transform))))
           (tr (if once (gensym "TRANSFORM") transform)))
      `(let (,@(when once `((,tr ,transform))))
         ,@(loop for (x y) on places by #'cddr collect
             (multiple-value-bind (xt xv xs xwrite xread) (get-setf-expansion x environment)
               (multiple-value-bind (yt yv ys ywrite yread) (get-setf-expansion y environment)
                 (unless (= 1 (length xs) (length ys)) (error "Expected single-valued places."))
                 (let ((map (gensym "TRANSFORM")) (old-x (gensym "X")))
                   `(let* ((,map ,tr)
                           ,@(mapcar #'list xt xv) (,old-x ,xread)
                           ,@(mapcar #'list yt yv))
                      (multiple-value-bind (,@xs ,@ys) (,operation ,map ,old-x ,yread)
                        ,@(when floorp `((setq ,(car xs) (floor ,(car xs)))))
                        ,xwrite
                        ,@(when floorp `((setq ,(car ys) (floor ,(car ys)))))
                        ,ywrite))))))
         (values)))))

; Translate the coordinate pairs by dx/dy
; translate-coordinates!(dx, dy, x1, y1, x2, y2, ...);
(defmacro translate-coordinates! (dx dy &rest places)
  (unless (evenp (length places)) (error "Expected pairs of coordinate places."))
  `(progn ,@(loop for (x y) on places by #'cddr
                  append `((incf ,x ,dx) (incf ,y ,dy)))
          (values)))

(defgeneric translate-coordinate-sequence! (dx dy coords))

(defmethod translate-coordinate-sequence!
    (dx dy (coords sequence))
  (unless (and (zerop dx) (zerop dy))
    (let ((ncoords (coordinate-count coords)))
      (loop for i from 0 below ncoords by 2 do
        (incf (elt coords i) dx)
        (incf (elt coords (+ i 1)) dy))))
  coords)

;; SIMPLE-VECTOR is a type, not a portable CLOS specializer. AREF works
;; for simple and specialized vectors; LENGTH respects fill pointers.
(defmethod translate-coordinate-sequence!
    (dx dy (coords vector))
  (unless (and (zerop dx) (zerop dy))
    (let ((ncoords (coordinate-count coords)))
      (loop for i from 0 below ncoords by 2 do
        (incf (aref coords i) dx)
        (incf (aref coords (+ i 1)) dy))))
  coords)

(defmethod translate-coordinate-sequence!
    (dx dy (coords list))
  (unless (and (zerop dx) (zerop dy))
    (coordinate-count coords)
    (loop for new-coords on coords by #'cddr do
      (incf (car new-coords) dx)
      (incf (cadr new-coords) dy)))
  coords)

; Apply a general transformation to the coordinate pairs
; transform-coordinates!(transform, x1, y1, x2, y2, ...);
(defmacro transform-coordinates! (transform &rest places &environment env)
  (expand-coordinate-pairs 'transform-position transform places nil env))

; Apply a general transformation to the dx/dy pairs
; transform-distances!(transform, dx1, dy1, dx2, dy2, ...);
(defmacro transform-distances! (transform &rest places &environment env)
  (expand-coordinate-pairs 'transform-distance transform places nil env))


;/ Fixing coordinates and distances

; fix-coordinates!(x1, y1, x2, y2, ...);
; Side-effects x1, y1, ...
(defmacro fix-coordinates! (&rest places)
  (unless (and places (evenp (length places))) (error "Expected pairs of coordinates."))
  `(progn ,@(loop for place in places collect `(floor-coordinate! ,place))))

(define-modify-macro floor-coordinate! () floor)


;/ Device transformations

; Use this in preference to 'convert-to-device-coordinates!', since it
; the coordinates to device coordinates having tighter type declarations
; with-device-coordinates (transform, x1, y1, x2, y2, ...) body end;
(defmacro with-device-coordinates ((transform &rest names) &body body)
  (unless (and (evenp (length names)) (every #'symbolp names))
    (error "Expected pairs of coordinate names."))
  (if (null names)
      `(locally ,@body)
      (destructuring-bind (x y &rest more) names
        `(multiple-value-bind (,x ,y)
             (if (eq ,transform +identity-transform+)        ; for speed...
                 (values (floor ,x) (floor ,y))
                 (multiple-value-bind (u v) (transform-position ,transform ,x ,y)
                   (values (floor u) (floor v))))
           (declare (type integer ,x ,y))
           (with-device-coordinates (,transform ,@more) ,@body)))))

; with-device-distances (transform, dx1, dy1, dx2, dy2, ...) body end;
(defmacro with-device-distances ((transform &rest names) &body body)
  (unless (and (evenp (length names)) (every #'symbolp names))
    (error "Expected pairs of coordinate names."))
  (if (null names)
      `(locally ,@body)
      (destructuring-bind (x y &rest more) names
        `(multiple-value-bind (,x ,y)
             (if (eq ,transform +identity-transform+)        ; for speed...
                 (values (floor ,x) (floor ,y))
                 (multiple-value-bind (u v) (transform-distance ,transform ,x ,y)
                   (values (floor u) (floor v))))
           (declare (type integer ,x ,y))
           (with-device-distances (,transform ,@more) ,@body)))))


; convert-to-device-coordinates!(transform, x1, y1, x2, y2, ...);
(defmacro convert-to-device-coordinates! (transform &rest places &environment env)
  (expand-coordinate-pairs 'transform-position transform places t env))

; convert-to-device-distances!(transform, dx1, dy1, dx2, dy2, ...);
(defmacro convert-to-device-distances! (transform &rest places &environment env)
  (expand-coordinate-pairs 'transform-distance transform places t env))


;/ Mapping over coordinate sequences

(defgeneric do-coordinates (function coordinates))

(defmethod do-coordinates
    ((function function) (coordinates sequence))
  (declare (dynamic-extent function))
  (let ((ncoords (coordinate-count coordinates 2)))
    (loop for i from 0 below ncoords by 2 do
      (funcall function (elt coordinates i) (elt coordinates (+ i 1)))))
  (values))

(defmethod do-coordinates
    ((function function) (coordinates vector))
  (declare (dynamic-extent function))
  (let ((ncoords (coordinate-count coordinates 2)))
    (loop for i from 0 below ncoords by 2 do
      (funcall function (aref coordinates i) (aref coordinates (+ i 1)))))
  (values))

(defmethod do-coordinates
    ((function function) (coordinates list))
  (declare (dynamic-extent function))
  (coordinate-count coordinates 2)
  (loop for (x y) on coordinates by #'cddr do
    (funcall function x y))
  (values))


(defgeneric do-endpoint-coordinates (function coordinates))

(defmethod do-endpoint-coordinates
    ((function function) (coordinates vector))
  (declare (dynamic-extent function))
  (let ((ncoords (coordinate-count coordinates 4)))
    (loop for i from 0 below ncoords by 4 do
      (funcall function (aref coordinates i) (aref coordinates (+ i 1))
               (aref coordinates (+ i 2)) (aref coordinates (+ i 3)))))
  (values))

(defmethod do-endpoint-coordinates
    ((function function) (coordinates list))
  (declare (dynamic-extent function))
  (coordinate-count coordinates 4)
  (loop for (x1 y1 x2 y2) on coordinates by #'cddddr do
    (funcall function x1 y1 x2 y2))
  (values))


;; The point readers are supplied by the subsequent regions component.
(declaim (ftype function point-x point-y))
(defgeneric spread-point-sequence (sequence))
(defmethod spread-point-sequence
    ((sequence sequence))
  (let* ((length (length sequence))
         (result (make-array (* 2 length)))
         (point-class (and (plusp length) (find-class 'standard-point)))
         (i -1))
    (map nil (lambda (point)
               (unless (typep point point-class)
                 (error 'type-error :datum point :expected-type 'standard-point))
               (setf (aref result (incf i)) (point-x point))
               (setf (aref result (incf i)) (point-y point)))
         sequence)
    result))
