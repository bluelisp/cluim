;;; Module:       duim-geometry-internals
;;; Synopsis:     DUIM geometry
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ The basic region protocol

(define-protocol <<region-protocol>>
  ; Basic protocol
  function (region-empty?
    region :: <region>) (=> true? :: <boolean>)
  function (region-equal
    region1 :: <region> region2 :: <region>)
 (=> true? :: <boolean>)
  function (region-contains-position?
    region :: <region> x :: <real> y :: <real>)
 (=> true? :: <boolean>)
  function (region-contains-region?
    region1 :: <region> region2 :: <region>)
 (=> true? :: <boolean>)
  function (region-intersects-region?
    region1 :: <region> region2 :: <region>)
 (=> true? :: <boolean>)
  function (region-union
    region1 :: <region> region2 :: <region>)
 (=> region :: <region>)
  function (region-intersection
    region1 :: <region> region2 :: <region>)
 (=> region :: <region>)
  function (region-difference
    region1 :: <region> region2 :: <region>)
 (=> region :: <region>)
  ; Compound regions
  function (do-regions
    function :: <function> region :: <region> &key normalize?) (=>)
  function (region-set-function
    region :: <region>) (=> function)
  function (region-set-regions
    region :: <region> &key normalize?) (=> regions :: <sequence>)
  ; Regions meet transforms
  function (transform-region
    transform :: <transform> region :: <region>)
 (=> region :: <region>)
  function (untransform-region
    transform :: <transform> region :: <region>)
 (=> region :: <region>)
  function (transform-region!
    transform :: <transform> region :: <region>)
 (=> region :: <region>)
  function (untransform-region!
    transform :: <transform> region :: <region>)
 (=> region :: <region>))


;/ The basic region classes

(defmethod untransform-region
    ((transform <transform>) (region <region>)) (declare (dylan-results (region <region>)))
  (transform-region (invert-transform transform) region))

; The default method creates a new region
(defmethod transform-region!
    ((transform <transform>) (region <region>)) (declare (dylan-results (region <region>)))
  (transform-region transform region))

; The default method creates a new region
(defmethod untransform-region!
    ((transform <transform>) (region <region>)) (declare (dylan-results (region <region>)))
  (transform-region! (invert-transform transform) region))

(defmethod =
    ((region1 <region>) (region2 <region>)) (declare (dylan-results (true? <boolean>)))
  (or (eq region1 region2)
  (region-equal region1 region2)))


;/ General cases of region arithmetic

; Exclude the general case of 'region-equal'
(defmethod region-equal
    ((region1 <region>) (region2 <region>)) (declare (dylan-results (true? <boolean>)))
  nil)

; Exclude the general case of 'region-contains-position?'
(defmethod region-contains-position?
    ((region <region>) (x <real>) (y <real>)) (declare (dylan-results (true? <boolean>)))
  nil)

; Exclude the general case of 'region-contains-region?'
(defmethod region-contains-region?
    ((region1 <region>) (region2 <region>)) (declare (dylan-results (true? <boolean>)))
  nil)

; Exclude the general case of 'region-intersects-region?'
(defmethod region-intersects-region?
    ((region1 <region>) (region2 <region>)) (declare (dylan-results (true? <boolean>)))
  nil)

(defmethod region-empty? ((region <region>)) (declare (dylan-results (true? <boolean>)))
  nil)


;/ Nowhere

(defclass <nowhere> (<region>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<nowhere>))
(define-domain initialize sealed <nowhere>)

(defconstant $nowhere (make <nowhere>) (declare (dylan-type $nowhere <nowhere>)))

(defmethod region-equal
    ((nowhere1 <nowhere>) (nowhere2 <nowhere>)) (declare (dylan-results (true? <boolean>)))
  t)

(defmethod region-contains-region?
    ((region <region>) (nowhere <nowhere>)) (declare (dylan-results (true? <boolean>)))
  t)

(defmethod region-contains-region?
    ((nowhere <nowhere>) (region <region>)) (declare (dylan-results (true? <boolean>)))
  nil)

(defmethod region-contains-region?
    ((nowhere1 <nowhere>) (nowhere2 <nowhere>)) (declare (dylan-results (true? <boolean>)))
  nil)

(defmethod region-empty? ((region <nowhere>)) (declare (dylan-results (true? <boolean>)))
  t)

(defmethod transform-region
    ((transform <transform>) (region <nowhere>)) (declare (dylan-results (region <region>)))
  region)


;/ Everywhere

(defclass <everywhere> (<region>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<everywhere>))
(define-domain initialize sealed <everywhere>)

(defconstant $everywhere (make <everywhere>) (declare (dylan-type $everywhere <everywhere>)))

(defun everywhere? (region) (declare (dylan-modifiers inline)) (declare (dylan-results (true? <boolean>)))
  (eq region $everywhere))

(defmethod region-equal
    ((everywhere1 <everywhere>) (everywhere2 <everywhere>)) (declare (dylan-results (true? <boolean>)))
  t)

(defmethod region-contains-position?
    ((everywhere <everywhere>) (x <real>) (y <real>)) (declare (dylan-results (true? <boolean>)))
  t)

(defmethod region-contains-region?
    ((region <region>) (everywhere <everywhere>)) (declare (dylan-results (true? <boolean>)))
  nil)

(defmethod region-contains-region?
    ((everywhere <everywhere>) (region <region>)) (declare (dylan-results (true? <boolean>)))
  t)

(defmethod region-contains-region?
    ((everywhere1 <everywhere>) (everywhere2 <everywhere>)) (declare (dylan-results (true? <boolean>)))
  t)

(defmethod region-intersects-region?
    ((everywhere <everywhere>) (region <region>)) (declare (dylan-results (true? <boolean>)))
  (not (eq region $nowhere)))

(defmethod region-intersects-region?
    ((region <region>) (everywhere <everywhere>)) (declare (dylan-results (true? <boolean>)))
  (not (eq region $nowhere)))

(defmethod region-intersects-region?
    ((everywhere1 <everywhere>) (everywhere2 <everywhere>)) (declare (dylan-results (true? <boolean>)))
  t)

(defmethod region-empty? ((region <everywhere>)) (declare (dylan-results (true? <boolean>)))
  nil)

(defmethod transform-region
    ((transform <transform>) (region <everywhere>)) (declare (dylan-results (region <region>)))
  region)


;/ Points

(define-protocol <<point-protocol>> <<region-protocol>>
  function (point-position
    point :: <point>) (=> x :: <real> y :: <real>)
  getter (point-x
    point :: <point>) (=> x :: <real>)
  getter (point-y
    point :: <point>) (=> y :: <real>))

(defclass <standard-point> (<point>) ((dylan-slot
  sealed slot point-x :: <real> ,
    :required-init-keyword :x) (dylan-slot
  sealed slot point-y :: <real> ,
    :required-init-keyword :y)) (declare (dylan-modifiers sealed)))

(defun make-point
    ((x <real>) (y <real>)) (declare (dylan-modifiers inline)) (declare (dylan-results (point <standard-point>)))
  (make <standard-point> :x x :y y))

(defmethod make
    ((class (eql <point>)) &key x y) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (point <standard-point>)))
  (make-point x y))

(define-domain make sealed singleton (<standard-point>))
(define-domain initialize sealed <standard-point>)

(defmethod point-position
    ((point <standard-point>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (x <real>) (y <real>)))
  (values (point-x point) (point-y point)))

(defmethod region-equal
    ((point1 <standard-point>) (point2 <standard-point>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  (and (equal (point-x point1) (point-x point2))
  (equal (point-y point1) (point-y point2))))

(defmethod transform-region
    ((transform <transform>) (point <standard-point>)) (declare (dylan-results (point <standard-point>)))
  (multiple-value-bind (x y) (transform-position transform (point-x point) (point-y point)))
  (make-point x y))

(defmethod box-edges
    ((point <standard-point>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (fix-box (point-x point) (point-y point)
          (+ (point-x point) 1) (+ (point-y point) 1)))

(defmethod region-contains-position?
    ((point <standard-point>) (x <real>) (y <real>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  (and (equal (point-x point) x)
  (equal (point-y point) y)))

(defmethod region-contains-region?
    ((point1 <standard-point>) (point2 <standard-point>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  (and (equal (point-x point1) (point-x point2))
  (equal (point-y point1) (point-y point2))))

(defmethod region-contains-region?
    ((region <region>) (point <standard-point>)) (declare (dylan-results (true? <boolean>)))
  (region-contains-position? region (point-x point) (point-y point)))

(defmethod region-intersects-region?
    ((point1 <standard-point>) (point2 <standard-point>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  (and (equal (point-x point1) (point-x point2))
  (equal (point-y point1) (point-y point2))))

(defmethod region-intersects-region?
    ((point <standard-point>) (region <region>)) (declare (dylan-results (true? <boolean>)))
  (region-contains-position? region (point-x point) (point-y point)))

(defmethod region-intersects-region?
    ((region <region>) (point <standard-point>)) (declare (dylan-results (true? <boolean>)))
  (region-contains-position? region (point-x point) (point-y point)))

(defmethod region-intersection
    ((point1 <standard-point>) (point2 <standard-point>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (region <region>)))
  (cond ((and (equal (point-x point1) (point-x point2))
      (equal (point-y point1) (point-y point2)))
    point1)
  (t
    $nowhere)))


;/ Region Sets

(defmethod region-set-function ((region <region>)) (declare (dylan-results function))
  union)

(defmethod region-set-regions
    ((region <region>) &key normalize?) (declare (dylan-results (regions <vector>)))
  (ignore normalize?)
  (vector region))

(defmethod do-regions
    ((function <function>) (region <region>) &key normalize?) (declare (dylan-results))
  (ignore normalize?)
  (function region))

(defmethod do-regions
    ((function <function>) (region <region-set>) &rest args &key normalize?) (declare (dylan-results))
  (dynamic-extent args)
  (ignore normalize?)
  (do function (apply region-set-regions region args)))

(defmethod region-contains-position?
    ((region-set <region-set>) (x <real>) (y <real>)) (declare (dylan-results (true? <boolean>)))
  (block return
    (local (local-method contains-position? (region) (declare (dylan-results))
            (when (region-contains-position? region x y)
              (return t))))
    (do-regions contains-position? region-set)
    nil))

(defmethod region-contains-region?
    ((region-set <region-set>) (other-region <region>)) (declare (dylan-results (true? <boolean>)))
  (block return
    (local (local-method contains-region? (region) (declare (dylan-results))
            (when (region-contains-region? region other-region)
              (return t))))
    (do-regions contains-region? region-set)
    nil))

(defmethod box-edges
    ((region-set <region-set>))
 (declare (dylan-results (left <integer>) (top <integer>) (right <integer>) (bottom <integer>)))
  (let ((left $largest-coordinate)) (declare (dylan-type left <integer>)))
  (let ((top $largest-coordinate)) (declare (dylan-type top <integer>)))
  (let ((right $smallest-coordinate)) (declare (dylan-type right <integer>)))
  (let ((bottom $smallest-coordinate)) (declare (dylan-type bottom <integer>)))
  (local (local-method add-region (region) (declare (dylan-results))
          (multiple-value-bind (rl rt rr rb) (box-edges region))
          (min! left rl)
          (min! top rt)
          (max! right rr)
          (max! bottom rb)))
  (do-regions add-region region-set)
  (values left top right bottom))
