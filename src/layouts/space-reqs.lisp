;;; Module:       duim-layouts-internals
;;; Synopsis:     DUIM layouts
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Space requirements

(define-protocol-class space-requirement <object>)

(define-protocol <<space-requirement>>
  function (space-requirement-width
    sheet :: <abstract-sheet> space-req :: <space-requirement>)
 (=> width :: (false-or <integer>))
  function (space-requirement-min-width
    sheet :: <abstract-sheet> space-req :: <space-requirement>)
 (=> min-width :: (false-or <integer>))
  function (space-requirement-max-width
    sheet :: <abstract-sheet> space-req :: <space-requirement>)
 (=> max-width :: (false-or <integer>))
  function (space-requirement-height
    sheet :: <abstract-sheet> space-req :: <space-requirement>)
 (=> height :: (false-or <integer>))
  function (space-requirement-min-height
    sheet :: <abstract-sheet> space-req :: <space-requirement>)
 (=> min-height :: (false-or <integer>))
  function (space-requirement-max-height
    sheet :: <abstract-sheet> space-req :: <space-requirement>)
 (=> max-height :: (false-or <integer>))
  function (space-requirement-components
    sheet :: <abstract-sheet> space-req :: <space-requirement>)
 (=> width :: (false-or <integer>)
     min-width :: (false-or <integer>)
     max-width :: (false-or <integer>)
     height :: (false-or <integer>)
     min-height :: (false-or <integer>)
     max-height :: (false-or <integer>)))

; This is the size we use for a "fill" component, the idea being that
; we should be able sum up at least 100 $fill's without overflowing
; into bignums (that is, fit into the 28 bits required by Dylan)
; 'floor(10 ^ floor(logn($maximum-integer, 10)) / 100)'
(defconstant $fill 100000 (declare (dylan-type $fill <integer>)))


;/ Simple space requirement classes

(defclass <null-space-requirement> (<space-requirement>) () (declare (dylan-modifiers sealed)))

(defmethod space-requirement-components
    ((sheet <sheet>) (space-req <null-space-requirement>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (width <integer>)
     (min-width <integer>)
     (max-width <integer>)
     (height <integer>)
     (min-height <integer>)
     (max-height <integer>)))
  (values 0 0 0 0 0 0))

(defmethod space-requirement-width
    ((sheet <sheet>) (sr <null-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (width <integer>)))
  0)

(defmethod space-requirement-min-width
    ((sheet <sheet>) (sr <null-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (min-width <integer>)))
  0)

(defmethod space-requirement-max-width
    ((sheet <sheet>) (sr <null-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (max-width <integer>)))
  0)

(defmethod space-requirement-height
    ((sheet <sheet>) (sr <null-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (height <integer>)))
  0)

(defmethod space-requirement-min-height
    ((sheet <sheet>) (sr <null-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (min-height <integer>)))
  0)

(defmethod space-requirement-max-height
    ((sheet <sheet>) (sr <null-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (max-height <integer>)))
  0)

(defparameter $null-space-requirement (make <null-space-requirement>) (declare (dylan-type $null-space-requirement <null-space-requirement>)))


(defclass <fixed-space-requirement> (<space-requirement>) ((dylan-slot
  sealed constant slot %width :: false-or (<integer>) ,
    :required-init-keyword :width) (dylan-slot
  sealed constant slot %height :: false-or (<integer>) ,
    :required-init-keyword :height)) (declare (dylan-modifiers sealed)))

(defmethod space-requirement-components
    ((sheet <sheet>) (space-req <fixed-space-requirement>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (width (false-or <integer>))
     (min-width (false-or <integer>))
     (max-width (false-or <integer>))
     (height (false-or <integer>))
     (min-height (false-or <integer>))
     (max-height (false-or <integer>))))
  (let ((width (%width space-req))))
  (let ((height (%height space-req))))
  (values width width width height height height))

(defmethod space-requirement-width
    ((sheet <sheet>) (sr <fixed-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (width (false-or <integer>))))
  (%width sr))

(defmethod space-requirement-min-width
    ((sheet <sheet>) (sr <fixed-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (min-width (false-or <integer>))))
  (%width sr))

(defmethod space-requirement-max-width
    ((sheet <sheet>) (sr <fixed-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (max-width (false-or <integer>))))
  (%width sr))

(defmethod space-requirement-height
    ((sheet <sheet>) (sr <fixed-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (height (false-or <integer>))))
  (%height sr))

(defmethod space-requirement-min-height
    ((sheet <sheet>) (sr <fixed-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (min-height (false-or <integer>))))
  (%height sr))

(defmethod space-requirement-max-height
    ((sheet <sheet>) (sr <fixed-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (max-height (false-or <integer>))))
  (%height sr))


(defclass <unbounded-space-requirement> (<space-requirement>) ((dylan-slot
  sealed constant slot %width :: false-or (<integer>) ,
    :required-init-keyword :width) (dylan-slot
  sealed constant slot %height :: false-or (<integer>) ,
    :required-init-keyword :height)) (declare (dylan-modifiers sealed)))

(defmethod space-requirement-components
    ((sheet <sheet>) (space-req <unbounded-space-requirement>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (width (false-or <integer>))
     (min-width <integer>)
     (max-width <integer>)
     (height (false-or <integer>))
     (min-height <integer>)
     (max-height <integer>)))
  (values (%width space-req) 0 $fill
         (%height space-req) 0 $fill))

(defmethod space-requirement-width
    ((sheet <sheet>) (sr <unbounded-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (width (false-or <integer>))))
  (%width sr))

(defmethod space-requirement-min-width
    ((sheet <sheet>) (sr <unbounded-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (min-width <integer>)))
  0)

(defmethod space-requirement-max-width
    ((sheet <sheet>) (sr <unbounded-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (max-width <integer>)))
  $fill)

(defmethod space-requirement-height
    ((sheet <sheet>) (sr <unbounded-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (height (false-or <integer>))))
  (%height sr))

(defmethod space-requirement-min-height
    ((sheet <sheet>) (sr <unbounded-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (min-height <integer>)))
  0)

(defmethod space-requirement-max-height
    ((sheet <sheet>) (sr <unbounded-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (max-height <integer>)))
  $fill)


(defclass <general-space-requirement> (<space-requirement>) ((dylan-slot
  sealed constant slot %width :: false-or (<integer>) ,
    :required-init-keyword :width) (dylan-slot
  sealed constant slot %min-width :: false-or (<integer>) ,
    :required-init-keyword :min-width) (dylan-slot
  sealed constant slot %max-width :: false-or (<integer>) ,
    :required-init-keyword :max-width) (dylan-slot
  sealed constant slot %height :: false-or (<integer>) ,
    :required-init-keyword :height) (dylan-slot
  sealed constant slot %min-height :: false-or (<integer>) ,
    :required-init-keyword :min-height) (dylan-slot
  sealed constant slot %max-height :: false-or (<integer>) ,
    :required-init-keyword :max-height)) (declare (dylan-modifiers sealed)))

(defmethod space-requirement-components
    ((sheet <sheet>) (space-req <general-space-requirement>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (width (false-or <integer>))
     (min-width (false-or <integer>))
     (max-width (false-or <integer>))
     (height (false-or <integer>))
     (min-height (false-or <integer>))
     (max-height (false-or <integer>))))
  (values (%width space-req) (%min-width space-req) (%max-width space-req)
         (%height space-req) (%min-height space-req) (%max-height space-req)))

(defmethod space-requirement-width
    ((sheet <sheet>) (sr <general-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (width (false-or <integer>))))
  (%width sr))

(defmethod space-requirement-min-width
    ((sheet <sheet>) (sr <general-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (min-width (false-or <integer>))))
  (%min-width sr))

(defmethod space-requirement-max-width
    ((sheet <sheet>) (sr <general-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (max-width (false-or <integer>))))
  (%max-width sr))

(defmethod space-requirement-height
    ((sheet <sheet>) (sr <general-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (height (false-or <integer>))))
  (%height sr))

(defmethod space-requirement-min-height
    ((sheet <sheet>) (sr <general-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (min-height (false-or <integer>))))
  (%min-height sr))

(defmethod space-requirement-max-height
    ((sheet <sheet>) (sr <general-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (max-height (false-or <integer>))))
  (%max-height sr))


;/ Complex space requirement classes

; A space requirement that allocates enough room to hold the given label
(defclass <label-space-requirement> (<space-requirement>) ((dylan-slot
  sealed constant slot %label :: type-union (<string> , <image>) ,
    :required-init-keyword :label) (dylan-slot
  sealed constant slot %min-width :: false-or (<integer>) = nil ,
    :init-keyword :min-width) (dylan-slot
  sealed constant slot %max-width :: false-or (<integer>) = nil ,
    :init-keyword :max-width) (dylan-slot
  sealed constant slot %min-height :: false-or (<integer>) = nil ,
    :init-keyword :min-height) (dylan-slot
  sealed constant slot %max-height :: false-or (<integer>) = nil ,
    :init-keyword :max-height)) (declare (dylan-modifiers sealed)))

(defmethod space-requirement-components
    ((sheet <sheet>) (space-req <label-space-requirement>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (width <integer>)
     (min-width <integer>)
     (max-width <integer>)
     (height <integer>)
     (min-height <integer>)
     (max-height <integer>)))
  (multiple-value-bind (width height) (space-requirement-label-size sheet space-req))
  (values width (or (%min-width space-req) width) (or (%max-width space-req) width)
         height (or (%min-height space-req) height) (or (%max-height space-req) height)))

(defmethod space-requirement-label-size
    ((sheet <sheet>) (sr <label-space-requirement>))
 (declare (dylan-results (width <integer>) (height <integer>)))
  (let ((label (%label sr))))
  (dylan-select label by instance?
    <string> =>
      (let ((_port (port sheet))))
      (let ((text-style (get-default-text-style _port sheet))))
      (funcall ; Use the computed width of the label, but the height of the font
      ; Add a few pixels in each direction to keep the label from being squeezed
      values (+ (ceiling (text-size _port label        ;--- what about tabs and newlines?
                               :text-style text-style)) 2)
             (+ (ceiling (font-height text-style _port)) 2))
    <image> =>
      (values (image-width label) (image-height label))))

(defmethod space-requirement-width
    ((sheet <sheet>) (sr <label-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (width <integer>)))
  (multiple-value-bind (width height) (space-requirement-label-size sheet sr))
  (ignore height)
  width)

(defmethod space-requirement-min-width
    ((sheet <sheet>) (sr <label-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (min-width <integer>)))
  (or (%min-width sr)
  (progn
      (multiple-value-bind (width height) (space-requirement-label-size sheet sr))
      (ignore height)
      width)))

(defmethod space-requirement-max-width
    ((sheet <sheet>) (sr <label-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (max-width <integer>)))
  (or (%max-width sr)
  (progn
      (multiple-value-bind (width height) (space-requirement-label-size sheet sr))
      (ignore height)
      width)))

(defmethod space-requirement-height
    ((sheet <sheet>) (sr <label-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (height <integer>)))
  (multiple-value-bind (width height) (space-requirement-label-size sheet sr))
  (ignore width)
  height)

(defmethod space-requirement-min-height
    ((sheet <sheet>) (sr <label-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (min-height <integer>)))
  (or (%min-height sr)
  (progn
      (multiple-value-bind (width height) (space-requirement-label-size sheet sr))
      (ignore width)
      height)))

(defmethod space-requirement-max-height
    ((sheet <sheet>) (sr <label-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (max-height <integer>)))
  (or (%max-height sr)
  (progn
      (multiple-value-bind (width height) (space-requirement-label-size sheet sr))
      (ignore width)
      height)))


; A space requirement that calls a function to get the requirements
;--- Maybe we should have a "one-shot" functional space requirement
;--- that only computes its value once and caches the result?
(defclass <functional-space-requirement> (<space-requirement>) ((dylan-slot
  sealed constant slot %function :: <function> ,
    :required-init-keyword :function)) (declare (dylan-modifiers sealed)))

(defmethod space-requirement-components
    ((sheet <sheet>) (space-req <functional-space-requirement>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (width <integer>)
     (min-width <integer>)
     (max-width <integer>)
     (height <integer>)
     (min-height <integer>)
     (max-height <integer>)))
  (%function space-req sheet))

(defmethod space-requirement-width
    ((sheet <sheet>) (sr <functional-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (width <integer>)))
  (multiple-value-bind (w w- w+ h h- h+) (%function sr sheet))
  (ignore w- w+ h h- h+)
  w)

(defmethod space-requirement-min-width
    ((sheet <sheet>) (sr <functional-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (min-width <integer>)))
  (multiple-value-bind (w w- w+ h h- h+) (%function sr sheet))
  (ignore w w+ h h- h+)
  w-)

(defmethod space-requirement-max-width
    ((sheet <sheet>) (sr <functional-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (max-width <integer>)))
  (multiple-value-bind (w w- w+ h h- h+) (%function sr sheet))
  (ignore w w- h h- h+)
  w+)

(defmethod space-requirement-height
    ((sheet <sheet>) (sr <functional-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (height <integer>)))
  (multiple-value-bind (w w- w+ h h- h+) (%function sr sheet))
  (ignore w w- w+ h- h+)
  h)

(defmethod space-requirement-min-height
    ((sheet <sheet>) (sr <functional-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (min-height <integer>)))
  (multiple-value-bind (w w- w+ h h- h+) (%function sr sheet))
  (ignore w w- w+ h h+)
  h-)

(defmethod space-requirement-max-height
    ((sheet <sheet>) (sr <functional-space-requirement>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (max-height <integer>)))
  (multiple-value-bind (w w- w+ h h- h+) (%function sr sheet))
  (ignore w w- w+ h h-)
  h+)


;/ Space requirement constructors

(defmethod make
    ((class (eql <space-requirement>))
     &rest initargs
     &key label function
          (width 0) (min-width width) (max-width width)
          (height 0) (min-height height) (max-height height)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (space-req <space-requirement>)))
  (dylan-case
    label =>
      (apply make <label-space-requirement>
            :label label initargs)
    function =>
      (apply make <functional-space-requirement>
            :function function initargs)
    (and (and (and (eq width min-width)
    (eq width max-width))
    (eq height min-height))
    (eq height max-height)) =>
      ; Compare with '==' to avoid blowout if width or height is #"compute"
      (cond ((and (eq width 0) (eq height 0))
        $null-space-requirement)
      (t
        (make <fixed-space-requirement>
             :width width :height height)))
    (and (and (and (eq min-width 0)
    (>= max-width $fill))
    (eq min-height 0))
    (>= max-height $fill)) =>
      (make <unbounded-space-requirement>
           :width width :height height)
    otherwise =>
      (make <general-space-requirement>
           :width width :min-width min-width :max-width max-width
           :height height :min-height min-height :max-height max-height)))

; Seal the constructors and initializers for all space requirements
(define-domain make sealed subclass (<space-requirement>))
(define-domain initialize sealed <space-requirement>)


;/ Space requirements arithmetic

(defmethod space-requirement-combine
    ((sheet <sheet>) (function <function>)
     (sr1 <space-requirement>) (sr2 <space-requirement>))
 (declare (dylan-results (space-req <space-requirement>)))
  (multiple-value-bind (w1 w1- w1+ h1 h1- h1+) (space-requirement-components sheet sr1))
  (multiple-value-bind (w2 w2- w2+ h2 h2- h2+) (space-requirement-components sheet sr2))
  (make <space-requirement>
       :width (function w1 w2)
       :min-width (function w1- w2-)
       :max-width (function w1+ w2+)
       :height (function h1 h2)
       :min-height (function h1- h2-)
       :max-height (function h1+ h2+)))

; Add two space requirements
(defun space-requirement+*
    ((sheet <sheet>) (sr1 <space-requirement>) (sr2 <space-requirement>)) (declare (dylan-modifiers inline))
 (declare (dylan-results (space-req <space-requirement>)))
  (space-requirement-combine sheet + sr1 sr2))

; The "spread" version of the above...
(defmethod space-requirement+
    ((sheet <sheet>) (space-req <space-requirement>)
     &key (width <integer> 0)
               (min-width <integer> width)
          (max-width <integer> width)
          (height <integer> 0)
          (min-height <integer> height)
          (max-height <integer> height))
 (declare (dylan-results (space-req <space-requirement>)))
  (multiple-value-bind ((w <integer>) (w- <integer>) (w+ <integer>)
       (h <integer>) (h- <integer>) (h+ <integer>)) (space-requirement-components sheet space-req))
  (make <space-requirement>
       :width (+ w width)
       :min-width (+ w- min-width)
       :max-width (+ w+ max-width)
       :height (+ h height)
       :min-height (+ h- min-height)
       :max-height (+ h+ max-height)))
