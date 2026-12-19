;;; Module:       duim-graphics-internals
;;; Synopsis:     DUIM graphics
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(export '(start-path end-path close-path abort-path stroke-path fill-path
          clip-from-path save-clipping-region restore-clipping-region
          move-to move-to* line-to line-to* arc-to arc-to* curve-to curve-to*))

;; The backend owns the path and clipping stack. Coordinates are in the
;; drawable's user space; an arc follows the two supplied radius vectors.
;/ Path-based Graphics

; API level functions


;/ START-PATH

(defgeneric start-path (drawable))
(define-sheet-graphics-method start-path ())


;/ END-PATH

(defgeneric end-path (drawable))
(define-sheet-graphics-method end-path ())


;/ ABORT-PATH

(defgeneric abort-path (drawable))
(define-sheet-graphics-method abort-path ())


;/ CLOSE-PATH

(defgeneric close-path (drawable))
(define-sheet-graphics-method close-path ())


;/ STROKE-PATH

(defgeneric stroke-path (drawable &key filled))
(define-sheet-graphics-method stroke-path () t)


;/ FILL-PATH

(defgeneric fill-path (drawable))
(define-sheet-graphics-method fill-path ())


;/ CLIP-FROM-PATH

(defgeneric clip-from-path (drawable &key function))
(define-sheet-graphics-method clip-from-path () t)


;/ SAVE-CLIPPING-REGION

(defgeneric save-clipping-region (drawable))
(define-sheet-graphics-method save-clipping-region ())


;/ RESTORE-CLIPPING-REGION

(defgeneric restore-clipping-region (drawable))
(define-sheet-graphics-method restore-clipping-region ())


;/ MOVE-TO

(defgeneric move-to (drawable x y))
(define-sheet-graphics-method move-to (x y))

(defun move-to* (drawable point)
  (move-to drawable (point-x point) (point-y point)))


;/ LINE-TO

(defgeneric line-to (drawable x y))
(define-sheet-graphics-method line-to (x y))

(defun line-to* (drawable point)
  (line-to drawable (point-x point) (point-y point)))


;/ ARC-TO

(defgeneric arc-to (drawable cx cy ax ay bx by &key start-angle end-angle))
(define-sheet-graphics-method arc-to (cx cy ax ay bx by) t)

(defun arc-to* (drawable center ax ay bx by &rest options)
  (apply #'arc-to drawable (point-x center) (point-y center) ax ay bx by options))


;/ CURVE-TO

(defgeneric curve-to (drawable x1 y1 x2 y2 x3 y3))
(define-sheet-graphics-method curve-to (x1 y1 x2 y2 x3 y3))

(defun curve-to* (drawable p1 p2 p3)
  (curve-to drawable (point-x p1) (point-y p1) (point-x p2) (point-y p2)
            (point-x p3) (point-y p3)))
