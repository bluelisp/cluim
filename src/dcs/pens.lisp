;;; Module:       duim-dcs-internals
;;; Synopsis:     DUIM display device contexts
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Pens

(defconstant <pen-unit> (one-of :|normal| :|point| :|device|))

(defconstant <pen-joint-shape> (one-of :|miter| :|bevel| :|round| :|none|))

(defconstant <pen-cap-shape> (one-of :|butt| :|square| :|round| :|no-end-point|))

(define-protocol <<pen-protocol>>
  getter (pen-width
    pen :: <pen>) (=> width :: <integer>)
  getter (pen-units
    pen :: <pen>) (=> units :: <pen-unit>)
  getter (pen-dashes
    pen :: <pen>) (=> dashes :: (type-union <boolean> <sequence>))
  getter (pen-joint-shape
    pen :: <pen>) (=> joint-shape :: <pen-joint-shape>)
  getter (pen-cap-shape
    pen :: <pen>) (=> cap-shape :: <pen-cap-shape>))


;--- Do we need to scale the pen width by the medium transform?
(defclass <standard-pen> (<pen>) ((dylan-slot
  sealed constant slot pen-width :: <integer> = 1 ,
    :init-keyword :width) (dylan-slot
  sealed constant slot pen-units :: <pen-unit> = :|normal| ,
    :init-keyword :units) (dylan-slot
  sealed constant slot pen-dashes :: type-union (<boolean> , <sequence>) = nil ,
    :init-keyword :dashes) (dylan-slot
  sealed constant slot pen-joint-shape :: <pen-joint-shape> = :|miter| ,
    :init-keyword :joint-shape) (dylan-slot
  sealed constant slot pen-cap-shape :: <pen-cap-shape> = :|butt| ,
    :init-keyword :cap-shape)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<standard-pen>))
(define-domain initialize sealed <standard-pen>)

(defmethod =
    ((pen1 <standard-pen>) (pen2 <standard-pen>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  (or (eq pen1 pen2)
  (progn
      (and (and (and (and (equal (pen-width pen1) (pen-width pen2))
      (eq (pen-units pen1) (pen-units pen2)))
      (eq (pen-dashes pen1) (pen-dashes pen2)))
      (eq (pen-joint-shape pen1) (pen-joint-shape pen2)))
      (eq (pen-cap-shape pen1) (pen-cap-shape pen2))))))


; Windows-like "stock" pens
(defconstant $solid-pen (make <standard-pen> :width 1 :dashes nil) (declare (dylan-type $solid-pen <standard-pen>)))
(defconstant $dashed-pen (make <standard-pen> :width 1 :dashes t) (declare (dylan-type $dashed-pen <standard-pen>)))
(defconstant $dotted-pen (make <standard-pen> :width 1 :dashes (vector 1 1)) (declare (dylan-type $dotted-pen <standard-pen>)))
(defconstant $dash-dot-pen (make <standard-pen> :width 1 :dashes (vector 4 1 1 1)) (declare (dylan-type $dash-dot-pen <standard-pen>)))
(defconstant $dash-dot-dot-pen (make <standard-pen> :width 1 :dashes (vector 4 1 1 1 1 1)) (declare (dylan-type $dash-dot-dot-pen <standard-pen>)))

(defconstant $solid-pens (vector (make <standard-pen> :width 0 :dashes nil)
             $solid-pen                (funcall ; width: 1, dashes: #f
             make <standard-pen> :width 2 :dashes nil)
             (make <standard-pen> :width 3 :dashes nil)
             (make <standard-pen> :width 4 :dashes nil)) (declare (dylan-type $solid-pens <simple-object-vector>)))

(defconstant $dashed-pens (vector (make <standard-pen> :width 0 :dashes t)
             $dashed-pen                (funcall ; width: 1, dashes: #t
             make <standard-pen> :width 2 :dashes t)
             (make <standard-pen> :width 3 :dashes t)
             (make <standard-pen> :width 4 :dashes t)) (declare (dylan-type $dashed-pens <simple-object-vector>)))

(defmethod make
    ((class (eql <pen>))
     &key (width 1) (units :|normal|) dashes
          (joint-shape :|miter|) (cap-shape :|butt|)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (pen <standard-pen>)))
  (cond ((and (and (and (and (and (integral? width)
      (and (<= 0 width) (<= width 4)))
      (eq units :|normal|))
      (or (eq dashes t) (eq dashes nil)))
      (eq joint-shape :|miter|))
      (eq cap-shape :|butt|))
    (aref ; Cache the common case when only DASHES: and WIDTH: are provided
    (cond (dashes $dashed-pens) (t $solid-pens)) width))
  (t
    (make <standard-pen>
         :width width :units units :dashes dashes
         :joint-shape joint-shape :cap-shape cap-shape))))


;/ Contrasting dash patterns

(defconstant $dash-pattern-grain-size 3 (declare (dylan-type $dash-pattern-grain-size <integer>)))

(defconstant $contrasting-dash-patterns (vector
        (vector 1 1)                                                ; 2
         (vector 2 1) (vector 1 2)                                        ; 3
         (vector 3 1) (vector 2 2)                                        ; 4
         (vector 2 3) (vector 1 4) (vector 2 1 1 1) (vector 1 2 1 1)        ; 5
         (vector 4 2) (vector 3 3) (vector 2 4) (vector 3 1 1 1) (vector 2 2 1 1) (vector 3 2 1 1)
         (vector 3 1 2 1)) (declare (dylan-type $contrasting-dash-patterns <simple-object-vector>)))

(defmethod make-contrasting-dash-patterns
    ((n <integer>) &key (k $unsupplied)) (declare (dylan-modifiers sealed)) (declare (dylan-results dashes))
  (check-type n (limited <integer> :min 2 :max 16))
  (local (local-method make-dash-pattern (index) (declare (dylan-results (pattern <vector>)))
          (let ((known (aref $contrasting-dash-patterns index))))
          (let ((pattern (make <simple-vector> :size (size known)))) (declare (dylan-type pattern <simple-object-vector>)))
          (loop for i :: <integer> from 0 below size (known) do
            (setf (aref pattern i) (* (aref pattern i) $dash-pattern-grain-size)))
          pattern))
  (cond ((unsupplied? k)
    (let ((patterns (make <simple-vector> :size n))) (declare (dylan-type patterns <simple-object-vector>)))
    (without-bounds-checks
      (loop for i :: <integer> from 0 below n do
        (setf (aref patterns i) (make-dash-pattern i))))
    patterns)
  (t
    (assert (< k n)
           "The index %d must be smaller than the count %d" k n)
    (make-dash-pattern k))))

(defmethod contrasting-dash-patterns-limit
    (_port) (declare (dylan-results (limit <integer>)))
  16)
