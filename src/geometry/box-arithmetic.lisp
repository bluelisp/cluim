;;; Module:       duim-geometry-internals
;;; Synopsis:     DUIM geometry
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Arithmetic on simple regions and region sets

;/ General region union

(defclass <region-union> (<region-set>) ((dylan-slot
  sealed constant slot %regions :: <vector> ,
    :required-init-keyword :regions)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<region-union>))
(define-domain initialize sealed <region-union>)

(defun make-region-union
    (&rest regions) (declare (dylan-modifiers inline)) (declare (dylan-results (region <region-union>)))
  (make <region-union> :regions (as <simple-vector> regions)))

(defmethod region-set-function
    ((region <region-union>)) (declare (dylan-modifiers sealed)) (declare (dylan-results function))
  union)

(defmethod region-set-regions
    ((region <region-union>) &key normalize?) (declare (dylan-modifiers sealed)) (declare (dylan-results (regions <vector>)))
  (ignore normalize?)
  (%regions region))

(defmethod transform-region
    ((transform <transform>) (region-set <region-union>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (region <region-union>)))
  (let ((regions (make <stretchy-vector>))) (declare (dylan-type regions <stretchy-object-vector>)))
  (local (local-method do-transform (region) (declare (dylan-results))
          (add! regions (transform-region transform region))))
  (do-regions do-transform region-set)
  (make <region-union> :regions regions))

(defmethod region-union
    ((region <region>) (nowhere <nowhere>)) (declare (dylan-results (region <region>)))
  region)

(defmethod region-union
    ((nowhere <nowhere>) (region <region>)) (declare (dylan-results (region <region>)))
  region)

(defmethod region-union
    ((everywhere <everywhere>) (region <region>)) (declare (dylan-results (region <everywhere>)))
  $everywhere)

(defmethod region-union
    ((region <region>) (everywhere <everywhere>)) (declare (dylan-results (region <everywhere>)))
  $everywhere)

; Take the region of maximum dimensionality
(defmethod region-union
    ((point <point>) (path <path>)) (declare (dylan-results (region <path>)))
  path)

(defmethod region-union
    ((path <path>) (point <point>)) (declare (dylan-results (region <path>)))
  path)

(defmethod region-union
    ((point <point>) (area <area>)) (declare (dylan-results (region <area>)))
  area)

(defmethod region-union
    ((area <area>) (point <point>)) (declare (dylan-results (region <area>)))
  area)

(defmethod region-union
    ((path <path>) (area <area>)) (declare (dylan-results (region <area>)))
  area)

(defmethod region-union
    ((area <area>) (path <path>)) (declare (dylan-results (region <area>)))
  area)

(defmethod region-union
    ((point1 <point>) (point2 <point>)) (declare (dylan-results (region <region>)))
  (cond ((region-equal point1 point2)
    point1)
  (t
    (make-region-union point1 point2))))

(defmethod region-union
    ((path1 <path>) (path2 <path>)) (declare (dylan-results (region <region>)))
  (dylan-case
    (region-contains-region? path1 path2) => path1
    (region-contains-region? path2 path1) => path2
    otherwise => (make-region-union path1 path2)))

(defmethod region-union
    ((area1 <area>) (area2 <area>)) (declare (dylan-results (region <region>)))
  (dylan-case
    (region-contains-region? area1 area2) => area1
    (region-contains-region? area2 area1) => area2
    otherwise => (make-region-union area1 area2)))

(defmethod region-union
    ((region1 <region>) (region2 <region>)) (declare (dylan-results (region <region-union>)))
  (make-region-union region1 region2))

(defmethod region-union
    ((region <region>) (union <region-union>)) (declare (dylan-results (region <region-union>)))
  (apply make-region-union region (%regions union)))

(defmethod region-union
    ((union <region-union>) (region <region>)) (declare (dylan-results (region <region-union>)))
  (apply make-region-union region (%regions union)))

(defmethod region-union
    ((region1 <region-union>) (region2 <region-union>))
 (declare (dylan-results (region <region-union>)))
  (apply make-region-union (concatenate (%regions region1) (%regions region2))))


;/ General region intersection

(defclass <region-intersection> (<region-set>) ((dylan-slot
  sealed constant slot %regions :: <vector> ,
    :required-init-keyword :regions)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<region-intersection>))
(define-domain initialize sealed <region-intersection>)

(defun make-region-intersection
    (&rest regions) (declare (dylan-modifiers inline)) (declare (dylan-results (region <region-intersection>)))
  (make <region-intersection> :regions (as <simple-vector> regions)))

(defmethod region-set-function
    ((region <region-intersection>)) (declare (dylan-modifiers sealed)) (declare (dylan-results function))
  intersection)

(defmethod region-set-regions
    ((region <region-intersection>) &key normalize?) (declare (dylan-modifiers sealed)) (declare (dylan-results (regions <vector>)))
  (ignore normalize?)
  (%regions region))

(defmethod transform-region
    ((transform <transform>) (region-set <region-intersection>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (region <region-intersection>)))
  (let ((regions (make <stretchy-vector>))) (declare (dylan-type regions <stretchy-object-vector>)))
  (local (local-method do-transform (region) (declare (dylan-results))
          (add! regions (transform-region transform region))))
  (do-regions do-transform region-set)
  (make <region-intersection> :regions regions))

(defmethod region-intersection
    ((region <region>) (nowhere <nowhere>)) (declare (dylan-results (region <nowhere>)))
  $nowhere)

(defmethod region-intersection
    ((nowhere <nowhere>) (region <region>)) (declare (dylan-results (region <nowhere>)))
  $nowhere)

(defmethod region-intersection
    ((everywhere <everywhere>) (region <region>)) (declare (dylan-results (region <region>)))
  region)

(defmethod region-intersection
    ((region <region>) (everywhere <everywhere>)) (declare (dylan-results (region <region>)))
  region)

; Take the region of minumum dimensionality
(defmethod region-intersection
    ((point <point>) (path <path>)) (declare (dylan-results (region <region>)))
  (cond ((region-intersects-region? point path)
    point)
  (t
    $nowhere)))

(defmethod region-intersection
    ((path <path>) (point <point>)) (declare (dylan-results (region <region>)))
  (cond ((region-intersects-region? point path)
    point)
  (t
    $nowhere)))

(defmethod region-intersection
    ((point <point>) (area <area>)) (declare (dylan-results (region <region>)))
  (cond ((region-intersects-region? point area)
    point)
  (t
    $nowhere)))

(defmethod region-intersection
    ((area <area>) (point <point>)) (declare (dylan-results (region <region>)))
  (cond ((region-intersects-region? point area)
    point)
  (t
    $nowhere)))

(defmethod region-intersection
    ((path <path>) (area <area>)) (declare (dylan-results (region <region>)))
  (cond ((region-intersects-region? path area)
    path)
  (t
    $nowhere)))

(defmethod region-intersection
    ((area <area>) (path <path>)) (declare (dylan-results (region <region>)))
  (cond ((region-intersects-region? path area)
    path)
  (t
    $nowhere)))

(defmethod region-intersection
    ((point1 <point>) (point2 <point>)) (declare (dylan-results (region <region>)))
  (cond ((region-equal point1 point2)
    point1)
  (t
    $nowhere)))

; This catches paths and areas, too
(defmethod region-intersection
    ((region1 <region>) (region2 <region>)) (declare (dylan-results (region <region>)))
  (cond ((region-intersects-region? region1 region2)
    (make-region-intersection region1 region2))
  (t
    $nowhere)))

(defmethod region-intersection
    ((region <region>) (intersection <region-intersection>)) (declare (dylan-results (region <region-intersection>)))
  (apply make-region-intersection region (%regions intersection)))

(defmethod region-intersection
    ((intersection <region-intersection>) (region <region>)) (declare (dylan-results (region <region-intersection>)))
  (apply make-region-intersection region (%regions intersection)))

(defmethod region-intersection
    ((region1 <region-intersection>) (region2 <region-intersection>))
 (declare (dylan-results (region <region-intersection>)))
  (apply make-region-intersection (concatenate (%regions region1) (%regions region2))))


;/ General region difference

(defclass <region-difference> (<region-set>) ((dylan-slot
  sealed constant slot %region1 :: <region> ,
    :required-init-keyword :region1) (dylan-slot
  sealed constant slot %region2 :: <region> ,
    :required-init-keyword :region2) (dylan-slot
  sealed slot %regions :: false-or (<vector>) = nil)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<region-difference>))
(define-domain initialize sealed <region-difference>)

(defun make-region-difference
    (region1 region2) (declare (dylan-modifiers inline)) (declare (dylan-results (region <region-difference>)))
  (make <region-difference> :region1 region1 :region2 region2))

(defmethod region-set-function
    ((region <region-difference>)) (declare (dylan-modifiers sealed)) (declare (dylan-results function))
  difference)

(defmethod region-set-regions
    ((region <region-difference>) &key normalize?) (declare (dylan-modifiers sealed)) (declare (dylan-results (regions <vector>)))
  (ignore normalize?)
  (or (%regions region)
  (setf (%regions region) (vector (%region1 region) (%region2 region)))))

(defmethod do-regions
    ((function <function>) (region <region-difference>) &key normalize?) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore normalize?)
  (function (%region1 region))
  (function (%region2 region)))

(defmethod transform-region
    ((transform <transform>) (region-set <region-difference>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (region <region-difference>)))
  (make-region-difference
    (transform-region transform (%region1 region-set))
     (transform-region transform (%region2 region-set))))

(defmethod region-difference
    ((nowhere <nowhere>) (region <region>)) (declare (dylan-results (region <nowhere>)))
  $nowhere)

(defmethod region-difference
    ((region <region>) (nowhere <nowhere>)) (declare (dylan-results (region <region>)))
  region)

(defmethod region-difference
    ((region <region>) (everywhere <everywhere>)) (declare (dylan-results (region <nowhere>)))
  $nowhere)

; For the case where the first region has higher dimensionality, the
; first region is the result.
(defmethod region-difference
    ((path <path>) (point <point>)) (declare (dylan-results (region <path>)))
  path)

(defmethod region-difference
    ((area <area>) (point <point>)) (declare (dylan-results (region <area>)))
  area)

(defmethod region-difference
    ((area <area>) (path <path>)) (declare (dylan-results (region <area>)))
  area)

(defmethod region-difference
    ((region1 <region>) (region2 <region>)) (declare (dylan-results (region <region-difference>)))
  (make-region-difference region1 region2))


;/ Simple box (LTRB) arithmetic
;/ These operate only on <integer>'s, so be careful!

;--- Should we really allow zero-sized LTRBs?
(defun ltrb-well-formed?
    ((left <integer>) (top <integer>) (right <integer>) (bottom <integer>)) (declare (dylan-modifiers inline))
 (declare (dylan-results (true? <boolean>)))
  (and (>= right left) (>= bottom top)))

(defun ltrb-equals-ltrb?
    ((left1 <integer>) (top1 <integer>) (right1 <integer>) (bottom1 <integer>)
     (left2 <integer>) (top2 <integer>) (right2 <integer>) (bottom2 <integer>)) (declare (dylan-modifiers inline))
 (declare (dylan-results (true? <boolean>)))
  (and (and (and (equal left1 left2) (equal top1 top2))
  (equal right1 right2)) (equal bottom1 bottom2)))

(defun ltrb-size-equal?
    ((left1 <integer>) (top1 <integer>) (right1 <integer>) (bottom1 <integer>)
     (left2 <integer>) (top2 <integer>) (right2 <integer>) (bottom2 <integer>)) (declare (dylan-modifiers inline))
 (declare (dylan-results (true? <boolean>)))
  (and (equal (- right1 left1) (- right2 left2))
  (equal (- bottom1 top1) (- bottom2 top2))))

(defun ltrb-contains-position?
    ((left <integer>) (top <integer>) (right <integer>) (bottom <integer>)
     (x <integer>) (y <integer>)) (declare (dylan-modifiers inline))
 (declare (dylan-results (true? <boolean>)))
  (and (and (and (<= left x) (<= top y))
  (>= right x)) (>= bottom y)))

; Returns #t iff LTRB1 wholly contains LTRB2
(defun ltrb-contains-ltrb?
    ((left1 <integer>) (top1 <integer>) (right1 <integer>) (bottom1 <integer>)
     (left2 <integer>) (top2 <integer>) (right2 <integer>) (bottom2 <integer>)) (declare (dylan-modifiers inline))
 (declare (dylan-results (true? <boolean>)))
  (and (and (and (<= left1 left2) (<= top1 top2))
  (>= right1 right2)) (>= bottom1 bottom2)))

(defun ltrb-intersects-ltrb?
    ((left1 <integer>) (top1 <integer>) (right1 <integer>) (bottom1 <integer>)
     (left2 <integer>) (top2 <integer>) (right2 <integer>) (bottom2 <integer>))
 (declare (dylan-results (valid? <boolean>)
     (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (let ((left (max left1 left2))))
  (let ((top (max top1 top2))))
  (let ((right (min right1 right2))))
  (let ((bottom (min bottom1 bottom2))))
  (cond ((ltrb-well-formed? left top right bottom)
    (values t left top right bottom))
  (t
    (values nil 0 0 0 0))))

; Returns a sequence of bounding boxes that represent the union
(defmethod ltrb-union
    ((left1 <integer>) (top1 <integer>) (right1 <integer>) (bottom1 <integer>)
     (left2 <integer>) (top2 <integer>) (right2 <integer>) (bottom2 <integer>)
     &key (banding :|x-banding|)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (boxes <vector>)))
  (dylan-case
    (ltrb-contains-ltrb? left1 top1 right1 bottom1
                        left2 top2 right2 bottom2) =>
      (vector (make-bounding-box left1 top1 right1 bottom1))
    (ltrb-contains-ltrb? left2 top2 right2 bottom2
                        left1 top1 right1 bottom1) =>
      (vector (make-bounding-box left2 top2 right2 bottom2))
    (not (ltrb-intersects-ltrb? left1 top1 right1 bottom1
                           left2 top2 right2 bottom2)) =>
      (vector (make-bounding-box left1 top1 right1 bottom1)
             (make-bounding-box left2 top2 right2 bottom2))
    otherwise =>
      (dylan-select banding
        :|x-banding| =>
          (when (< (abs left2) (abs left1))
            (swap! left1 left2)
            (swap! top1 top2)
            (swap! right1 right2)
            (swap! bottom1 bottom2))
          (let ((result (make <stretchy-vector>))) (declare (dylan-type result <stretchy-object-vector>)))
          (when (< top1 top2)
            (add! result (make-bounding-box left1 top1 right1 top2)))
          (when (> bottom2 bottom1)
            (add! result (make-bounding-box left2 bottom2 right2 bottom1)))
          (when (< left1 left2)
            (let ((top (max top1 top2))))
            (let ((bottom (min bottom1 bottom2))))
            (when (> bottom top)
              (add! result (make-bounding-box left1 top right2 bottom))))
          (when (> right1 right2)
            (let ((top (min bottom1 bottom2))))
            (let ((bottom (max top1 top2))))
            (when (> bottom top)
              (add! result (make-bounding-box left2 top right1 bottom))))
          result
        :|y-banding| =>
          (when (< (abs top2) (abs top1))
            (swap! left1 left2)
            (swap! top1 top2)
            (swap! right1 right2)
            (swap! bottom1 bottom2))
          (let ((result (make <stretchy-vector>))) (declare (dylan-type result <stretchy-object-vector>)))
          (when (< left1 left2)
            (add! result (make-bounding-box left1 top1 left2 bottom1)))
          (when (> right2 right1)
            (add! result (make-bounding-box right1 top2 right2 bottom2)))
          (when (< top1 top2)
            (let ((left (max left1 left2))))
            (let ((right (min right1 right2))))
            (when (> right left)
              (add! result (make-bounding-box left top1 right bottom2))))
          (when (> bottom1 bottom2)
            (let ((left (min right1 right2))))
            (let ((right (max left1 left2))))
            (when (> right left)
              (add! result (make-bounding-box left top2 right bottom1))))
          result
        nil =>
          (vector (make-bounding-box left1 top1 right1 bottom1)
                 (make-bounding-box left2 top2 right2 bottom2)))))

; Returns a single bounding box that represents the intersection, or #f.
(defmethod ltrb-intersection
    ((left1 <integer>) (top1 <integer>) (right1 <integer>) (bottom1 <integer>)
     (left2 <integer>) (top2 <integer>) (right2 <integer>) (bottom2 <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (box (false-or <bounding-box>))))
  (multiple-value-bind (valid? left top right bottom) (ltrb-intersects-ltrb? left1 top1 right1 bottom1
                             left2 top2 right2 bottom2))
  (when valid?
    (make-bounding-box left top right bottom)))

; Returns a sequence of bounding boxes that represent the difference, or #f.
; Diagrams of box differences:
;
;     111111111111111111
;     1aaaaaaaaaaaaaaaa1
;     1aaaaaaaaaaaaaaaa1
;     1aaaaaaaaaaaaaaaa1
;     1aaaaaaaaaaaaaaaa1
;     1cccccc222222222232222222222
;     1cccccc2         1         2
;     1cccccc2         1         2
;     1cccccc2         1         2
;     111111131111111111         2
;            2                   2
;            2                   2
;            222222222222222222222
;
;
;     111111111111111111
;     1aaaaaaaaaaaaaaaa1
;     1aaaaaaaaaaaaaaaa1
;     1aaaaaaaaaaaaaaaa1
;     1aaaaaaaaaaaaaaaa1
; 2222322222222222222dd1
; 2   1             2dd1
; 2   1             2dd1
; 2   1             2dd1
; 2   1             2dd1
; 2   1             2dd1
; 2   1             2dd1
; 2222322222222222222dd1
;     1bbbbbbbbbbbbbbbb1
;     1bbbbbbbbbbbbbbbb1
;     111111111111111111
(defmethod ltrb-difference
    ((left1 <integer>) (top1 <integer>) (right1 <integer>) (bottom1 <integer>)
     (left2 <integer>) (top2 <integer>) (right2 <integer>) (bottom2 <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (box (false-or <vector>))))
  ; If the second ltrb contains the first ltrb, the difference is #f
  (unless (ltrb-contains-ltrb? left2 top2 right2 bottom2
                              left1 top1 right1 bottom1)
    (cond ((not (ltrb-intersects-ltrb? left1 top1 right1 bottom1
                               left2 top2 right2 bottom2))
      (vector (make-bounding-box left1 top1 right1 bottom1)))
    (t
      (let ((result (make <stretchy-vector>))) (declare (dylan-type result <stretchy-object-vector>)))
      (when (< top1 top2)
        (funcall ; Area A above
        add! result (make-bounding-box left1 top1 right1 top2)))
      (when (> bottom1 bottom2)
        (funcall ; Area B above
        add! result (make-bounding-box left1 bottom2 right1 bottom1)))
      (when (< left1 left2)
        ; Area C above
        (let ((top (max top1 top2))))
        (let ((bottom (min bottom1 bottom2))))
        (when (> bottom top)
          (add! result (make-bounding-box left1 top left2 bottom))))
      (when (> right1 right2)
        ; Area D above
        (let ((top (max top1 top2))))
        (let ((bottom (min bottom1 bottom2))))
        (when (> bottom top)
          (add! result (make-bounding-box right2 top right1 bottom))))
      (cond ((empty? result)
        nil)
      (t
        result))))))


;/ Special cases for sets of boxes

(defclass <box-set> (<region-set>) ((dylan-slot
  sealed constant slot %left :: <integer> ,
    :required-init-keyword :left) (dylan-slot
  sealed constant slot %top :: <integer> ,
    :required-init-keyword :top) (dylan-slot
  sealed constant slot %right :: <integer> ,
    :required-init-keyword :right) (dylan-slot
  sealed constant slot %bottom :: <integer> ,
    :required-init-keyword :bottom) (dylan-slot
  sealed slot box-set-boxes :: <vector> ,
    :required-init-keyword :boxes) (dylan-slot
  sealed slot %x-banded-boxes :: false-or (<vector>) = nil) (dylan-slot
  sealed slot %y-banded-boxes :: false-or (<vector>) = nil)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<box-set>))
(define-domain initialize sealed <box-set>)

(defmethod make-box-set
    (&rest boxes) (declare (dylan-results (boxes <box-set>)))
  (let ((left $largest-coordinate)) (declare (dylan-type left <integer>)))
  (let ((top $largest-coordinate)) (declare (dylan-type top <integer>)))
  (let ((right $smallest-coordinate)) (declare (dylan-type right <integer>)))
  (let ((bottom $smallest-coordinate)) (declare (dylan-type bottom <integer>)))
  (loop for box in boxes do
    (multiple-value-bind (rl rt rr rb) (box-edges box))
    (min! left rl)
    (min! top rt)
    (max! right rr)
    (max! bottom rb))
  (make <box-set>
       :boxes (as <simple-vector> boxes)
       :left left :top top :right right :bottom bottom))

(defmethod box-edges
    ((box <box-set>)) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (values (%left box) (%top box) (%right box) (%bottom box)))

(defmethod transform-region
    ((transform <transform>) (set <box-set>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (boxes <box-set>)))
  (local (local-method do-transform (box) (declare (dylan-results))
          (transform-region transform box)))
  (apply make-box-set (map-as <simple-vector> do-transform (box-set-boxes set))))

(defmethod region-set-function ((region <box-set>)) (declare (dylan-modifiers sealed)) (declare (dylan-results function))
  union)

(defmethod region-set-regions
    ((region <box-set>) &key normalize?) (declare (dylan-modifiers sealed)) (declare (dylan-results (regions <vector>)))
  (dylan-select normalize?
    nil => (box-set-boxes region)
    :|x-banding| => (region-set-x-banded-boxes region)
    :|y-banding| => (region-set-y-banded-boxes region)))

(defmethod region-set-x-banded-boxes
    ((region <box-set>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (regions <vector>)))
  (or (%x-banded-boxes region)
  (progn
      (let ((boxes (normalize-box-set region :|x-banding|))))
      (setf (%x-banded-boxes region) boxes)
      boxes)))

(defmethod region-set-y-banded-boxes
    ((region <box-set>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (regions <vector>)))
  (or (%y-banded-boxes region)
  (progn
      (let ((boxes (normalize-box-set region :|y-banding|))))
      (setf (%y-banded-boxes region) boxes)
      boxes)))

(defmethod region-union
    ((box1 <bounding-box>) (box2 <bounding-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (region <region>)))
  (multiple-value-bind (left1 top1 right1 bottom1) (box-edges box1))
  (multiple-value-bind (left2 top2 right2 bottom2) (box-edges box2))
  (let ((new-boxes (ltrb-union left1 top1 right1 bottom1
                             left2 top2 right2 bottom2))))
  (cond ((equal (size new-boxes) 1)
    (aref new-boxes 0))
  (t
    (apply make-box-set new-boxes))))

(defmethod region-union
    ((box <bounding-box>) (set <box-set>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (region <box-set>)))
  (apply make-box-set box (box-set-boxes set)))

(defmethod region-union
    ((set <box-set>) (box <bounding-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (region <box-set>)))
  (apply make-box-set box (box-set-boxes set)))

(defmethod region-union
    ((set1 <box-set>) (set2 <box-set>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (region <box-set>)))
  (apply make-box-set (concatenate (box-set-boxes set1) (box-set-boxes set2))))

(defmethod region-intersection
    ((box1 <bounding-box>) (box2 <bounding-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (region <region>)))
  (multiple-value-bind (left1 top1 right1 bottom1) (box-edges box1))
  (multiple-value-bind (left2 top2 right2 bottom2) (box-edges box2))
  (let ((box (ltrb-intersection left1 top1 right1 bottom1
                              left2 top2 right2 bottom2))))
  (or box $nowhere))

(defmethod region-intersection
    ((box <bounding-box>) (set <box-set>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (region <region>)))
  (let ((new-boxes (make <stretchy-vector>))) (declare (dylan-type new-boxes <stretchy-object-vector>)))
  (multiple-value-bind (left1 top1 right1 bottom1) (box-edges box))
  (local (local-method do-intersection (b) (declare (dylan-results))
          (multiple-value-bind (left2 top2 right2 bottom2) (box-edges b))
          (let ((new (ltrb-intersection left1 top1 right1 bottom1
                                      left2 top2 right2 bottom2))))
          (when new
            (add! new-boxes new))))
  (do-regions do-intersection set)
  (cond ((empty? new-boxes)
    $nowhere)
  (t
    (apply make-box-set new-boxes))))

(defmethod region-intersection
    ((set <box-set>) (box <bounding-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (region <region>)))
  (let ((new-boxes (make <stretchy-vector>))) (declare (dylan-type new-boxes <stretchy-object-vector>)))
  (multiple-value-bind (left2 top2 right2 bottom2) (box-edges box))
  (local (local-method do-intersection (b) (declare (dylan-results))
          (multiple-value-bind (left1 top1 right1 bottom1) (box-edges b))
          (let ((new (ltrb-intersection left1 top1 right1 bottom1
                                      left2 top2 right2 bottom2))))
          (when new
            (add! new-boxes new))))
  (do-regions do-intersection set)
  (cond ((empty? new-boxes)
    $nowhere)
  (t
    (apply make-box-set new-boxes))))

(defmethod region-intersection
    ((set1 <box-set>) (set2 <box-set>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (region <region>)))
  (let ((new-boxes (make <stretchy-vector>))) (declare (dylan-type new-boxes <stretchy-object-vector>)))
  (do-regions
    (lambda (box1)
       (do-regions
         (lambda (box2)
            (multiple-value-bind (left1 top1 right1 bottom1) (box-edges box1))
            (multiple-value-bind (left2 top2 right2 bottom2) (box-edges box2))
            (let ((new (ltrb-intersection left1 top1 right1 bottom1
                                        left2 top2 right2 bottom2))))
            (when new
              (add! new-boxes new)))
          set2))
     set1)
  (cond ((empty? new-boxes)
    $nowhere)
  (t
    (apply make-box-set new-boxes))))

(defmethod region-difference
    ((box1 <bounding-box>) (box2 <bounding-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (region <region>)))
  (multiple-value-bind (left1 top1 right1 bottom1) (box-edges box1))
  (multiple-value-bind (left2 top2 right2 bottom2) (box-edges box2))
  (let ((new-boxes (ltrb-difference left1 top1 right1 bottom1
                                  left2 top2 right2 bottom2))))
  (cond ((empty? new-boxes)
    $nowhere)
  (t
    (cond ((equal (size new-boxes) 1)
      (aref new-boxes 0))
    (t
      (apply make-box-set new-boxes))))))

(defmethod region-difference
    ((box <bounding-box>) (set <box-set>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (region <region>)))
  (let ((new-boxes (make <stretchy-vector>))) (declare (dylan-type new-boxes <stretchy-object-vector>)))
  (multiple-value-bind (left1 top1 right1 bottom1) (box-edges box))
  (local (local-method do-difference (b) (declare (dylan-results))
          (multiple-value-bind (left2 top2 right2 bottom2) (box-edges b))
          (let ((new (ltrb-difference left1 top1 right1 bottom1
                                    left2 top2 right2 bottom2))))
          (when new
            (add! new-boxes new))))
  (do-regions do-difference set)
  (cond (new-boxes
    (apply make-box-set new-boxes))
  (t
    $nowhere)))

(defmethod region-difference
    ((set <box-set>) (box <bounding-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (region <region>)))
  (let ((new-boxes (make <stretchy-vector>))) (declare (dylan-type new-boxes <stretchy-object-vector>)))
  (multiple-value-bind (left2 top2 right2 bottom2) (box-edges box))
  (local (local-method do-difference (b) (declare (dylan-results))
          (multiple-value-bind (left1 top1 right1 bottom1) (box-edges b))
          (let ((new (ltrb-difference left1 top1 right1 bottom1
                                    left2 top2 right2 bottom2))))
          (when new
            (add! new-boxes new))))
    (do-regions do-difference set)
  (cond ((empty? new-boxes)
    $nowhere)
  (t
    (apply make-box-set new-boxes))))

(defmethod region-difference
    ((set1 <box-set>) (set2 <box-set>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (region <region>)))
  (let ((new-boxes (make <stretchy-vector>))) (declare (dylan-type new-boxes <stretchy-object-vector>)))
  (do-regions
    (lambda (box1)
       (do-regions
         (lambda (box2)
            (multiple-value-bind (left1 top1 right1 bottom1) (box-edges box1))
            (multiple-value-bind (left2 top2 right2 bottom2) (box-edges box2))
            (let ((new (ltrb-difference left1 top1 right1 bottom1
                                      left2 top2 right2 bottom2))))
            (when new
              (add! new-boxes new)))
          set2))
     set1)
  (cond ((empty? new-boxes)
    $nowhere)
  (t
    (apply make-box-set new-boxes))))

(defmethod region-empty?
    ((set <box-set>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  (every? region-empty? (box-set-boxes set)))

(defmethod normalize-box-set
    ((set <box-set>) banding) (declare (dylan-modifiers sealed)) (declare (dylan-results (boxes <vector>)))
  (local (local-method collect-boxes (region) (declare (dylan-results boxes))
          (dylan-select region by instance?
            <box-set> =>
              (apply concatenate-as <list> (map collect-boxes (box-set-boxes region)))
            <bounding-box> => (list region)
            <everywhere> => (list region)))
        (local-method reduce-boxes (pending-boxes processed-boxes) (declare (dylan-results boxes))
          (dylan-case
            (empty? pending-boxes) =>
              processed-boxes
            (region-empty? (head pending-boxes)) =>
              (reduce-boxes (tail pending-boxes) processed-boxes)
            otherwise =>
              (let ((intersecting-region (progn
                    (local (local-method intersects? (box) (declare (dylan-results (intersects <boolean>)))
                            (region-intersects-region? box (head pending-boxes))))
                    (find-element (tail pending-boxes) intersects?)))))
              (cond ((empty? intersecting-region)
                (reduce-boxes
                  (tail pending-boxes) (pair (head pending-boxes) processed-boxes)))
              (t
                (reduce-boxes
                  (concatenate!
                     (reduce-box-pair (head pending-boxes) intersecting-region)
                      (remove! (tail pending-boxes) intersecting-region))
                   processed-boxes)))))
        (local-method reduce-box-pair (box1 box2) (declare (dylan-results boxes))
          ; Don't use 'region-union', because we are only prepared
          ; to deal with bounding boxes
          (multiple-value-bind (left1 top1 right1 bottom1) (box-edges box1))
          (multiple-value-bind (left2 top2 right2 bottom2) (box-edges box2))
          (remove! (ltrb-union left1 top1 right1 bottom1
                             left2 top2 right2 bottom2
                             :banding banding)
                  nil
                  :test (lambda (_x _y) (ignore _y) (region-empty? _x)))))
  (as <simple-vector> (reduce-boxes (collect-boxes set) (list))))
