;;; Module:       duim-graphics-internals
;;; Synopsis:     DUIM graphics
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Path-based Graphics

(define-protocol <<path-graphics-protocol>>
  ; API level functions
  function (start-path drawable :: <drawable>) (=> record)
  function (end-path drawable :: <drawable>) (=> record)
  function (close-path drawable :: <drawable>) (=> record)
  function (abort-path drawable :: <drawable>) (=> record)
  function (stroke-path drawable :: <drawable> &key filled?) (=> record)
  function (fill-path drawable :: <drawable>) (=> record)
  function (clip-from-path drawable :: <drawable> &key function) (=> record)
  function (save-clipping-region drawable :: <drawable>) (=> record)
  function (restore-clipping-region drawable :: <drawable>) (=> record)
  function (move-to drawable :: <drawable> x y) (=> record)
  function (line-to drawable :: <drawable> x y) (=> record)
  function (arc-to drawable :: <drawable> center-x center-y
                   radius-1-dx radius-1-dy radius-2-dx radius-2-dy
                   &key start-angle end-angle) (=> record)
  function (curve-to drawable :: <drawable> x1 y1 x2 y2 x3 y3) (=> record))


;/ START-PATH

(defmethod start-path
    ((sheet <basic-sheet>)) (declare (dylan-results record))
  (with-sheet-medium (equal medium sheet)
    (start-path medium)))

(defmethod start-path
    ((sheet <permanent-medium-mixin>)) (declare (dylan-results record))
  (start-path (sheet-medium sheet)))


;/ END-PATH

(defmethod end-path
    ((sheet <basic-sheet>)) (declare (dylan-results record))
  (with-sheet-medium (equal medium sheet)
    (end-path medium)))

(defmethod end-path
    ((sheet <permanent-medium-mixin>)) (declare (dylan-results record))
  (end-path (sheet-medium sheet)))


;/ ABORT-PATH

(defmethod abort-path
    ((sheet <basic-sheet>)) (declare (dylan-results record))
  (with-sheet-medium (equal medium sheet)
    (abort-path medium)))

(defmethod abort-path
    ((sheet <permanent-medium-mixin>)) (declare (dylan-results record))
  (abort-path (sheet-medium sheet)))


;/ CLOSE-PATH

(defmethod close-path
    ((sheet <basic-sheet>)) (declare (dylan-results record))
  (with-sheet-medium (equal medium sheet)
    (close-path medium)))

(defmethod close-path
    ((sheet <permanent-medium-mixin>)) (declare (dylan-results record))
  (close-path (sheet-medium sheet)))


;/ STROKE-PATH

(defmethod stroke-path
    ((sheet <basic-sheet>) &key filled?) (declare (dylan-results record))
  (with-sheet-medium (equal medium sheet)
    (stroke-path medium :filled? filled?)))

(defmethod stroke-path
    ((sheet <permanent-medium-mixin>) &key filled?) (declare (dylan-results record))
  (stroke-path (sheet-medium sheet) :filled? filled?))


;/ FILL-PATH

(defmethod fill-path
    ((sheet <basic-sheet>)) (declare (dylan-results record))
  (with-sheet-medium (equal medium sheet)
    (fill-path medium)))

(defmethod fill-path
    ((sheet <permanent-medium-mixin>)) (declare (dylan-results record))
  (fill-path (sheet-medium sheet)))


;/ CLIP-FROM-PATH

(defmethod clip-from-path
    ((sheet <basic-sheet>) &key (function $boole-and)) (declare (dylan-results record))
  (with-sheet-medium (equal medium sheet)
    (clip-from-path medium :function function)))

(defmethod clip-from-path
    ((sheet <permanent-medium-mixin>) &key (function $boole-and)) (declare (dylan-results record))
  (clip-from-path (sheet-medium sheet) :function function))


;/ SAVE-CLIPPING-REGION

(defmethod save-clipping-region
    ((sheet <basic-sheet>)) (declare (dylan-results record))
  (with-sheet-medium (equal medium sheet)
    (save-clipping-region medium)))

(defmethod save-clipping-region
    ((sheet <permanent-medium-mixin>)) (declare (dylan-results record))
  (save-clipping-region (sheet-medium sheet)))


;/ RESTORE-CLIPPING-REGION

(defmethod restore-clipping-region
    ((sheet <basic-sheet>)) (declare (dylan-results record))
  (with-sheet-medium (equal medium sheet)
    (restore-clipping-region medium)))

(defmethod restore-clipping-region
    ((sheet <permanent-medium-mixin>)) (declare (dylan-results record))
  (restore-clipping-region (sheet-medium sheet)))


;/ MOVE-TO

(defmethod move-to
    ((sheet <basic-sheet>) x y) (declare (dylan-results record))
  (with-sheet-medium (equal medium sheet)
    (move-to medium x y)))

(defmethod move-to
    ((sheet <permanent-medium-mixin>) x y) (declare (dylan-results record))
  (move-to (sheet-medium sheet) x y))

(defun move-to*
    ((medium <drawable>) (point <standard-point>)) (declare (dylan-results record))
  (move-to medium (point-x point) (point-y point)))


;/ LINE-TO

(defmethod line-to
    ((sheet <basic-sheet>) x y) (declare (dylan-results record))
  (with-sheet-medium (equal medium sheet)
    (line-to medium x y)))

(defmethod line-to
    ((sheet <permanent-medium-mixin>) x y) (declare (dylan-results record))
  (line-to (sheet-medium sheet) x y))

(defun line-to*
    ((medium <drawable>) (point <standard-point>)) (declare (dylan-results record))
  (line-to medium (point-x point) (point-y point)))


;/ ARC-TO

(defmethod arc-to
    ((sheet <basic-sheet>) center-x center-y
     radius-1-dx radius-1-dy radius-2-dx radius-2-dy
     &rest keys &key start-angle end-angle) (declare (dylan-results record))
  (dynamic-extent keys)
  (ignore start-angle end-angle)
  (with-sheet-medium (equal medium sheet)
    (apply arc-to medium center-x center-y
          radius-1-dx radius-1-dy radius-2-dx radius-2-dy keys)))

(defmethod arc-to
    ((sheet <permanent-medium-mixin>) center-x center-y
     radius-1-dx radius-1-dy radius-2-dx radius-2-dy
     &rest keys &key start-angle end-angle) (declare (dylan-results record))
  (dynamic-extent keys)
  (ignore start-angle end-angle)
  (apply arc-to (sheet-medium sheet) center-x center-y
        radius-1-dx radius-1-dy radius-2-dx radius-2-dy keys))

(defun arc-to*
    ((medium <drawable>) (center <standard-point>)
     radius-1-dx radius-1-dy radius-2-dx radius-2-dy
     &rest keys &key start-angle end-angle) (declare (dylan-results record))
  (dynamic-extent keys)
  (ignore start-angle end-angle)
  (apply arc-to medium (point-x center) (point-y center)
        radius-1-dx radius-1-dy radius-2-dx radius-2-dy keys))


;/ CURVE-TO

(defmethod curve-to
    ((sheet <basic-sheet>) x1 y1 x2 y2 x3 y3) (declare (dylan-results record))
  (with-sheet-medium (equal medium sheet)
    (curve-to medium x1 y1 x2 y2 x3 y3)))

(defmethod curve-to
    ((sheet <permanent-medium-mixin>) x1 y1 x2 y2 x3 y3) (declare (dylan-results record))
  (curve-to (sheet-medium sheet) x1 y1 x2 y2 x3 y3))

(defun curve-to*
    ((medium <drawable>)
     (p1 <standard-point>) (p2 <standard-point>) (p3 <standard-point>)) (declare (dylan-results record))
  (curve-to medium (point-x p1) (point-y p1)
                   (point-x p2) (point-y p2)
                   (point-x p3) (point-y p3)))
