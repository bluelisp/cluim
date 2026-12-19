;;; Module:       duim-dcs-internals
;;; Synopsis:     DUIM display device contexts
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Brushes

(define-protocol <<brush-protocol>>
  getter (brush-foreground
    brush :: <brush>) (=> foreground :: <ink>)
  getter (brush-background
    brush :: <brush>) (=> background :: <ink>)
  getter (brush-mode
    brush :: <brush>) (=> mode :: <integer>)
  getter (brush-fill-style
    brush :: <brush>) (=> fill-style)
  getter (brush-fill-rule
    brush :: <brush>) (=> fill-rule)
  getter (brush-tile
    brush :: <brush>) (=> image)
  getter (brush-stipple
    brush :: <brush>) (=> stipple)
  getter (brush-ts-x
    brush :: <brush>) (=> x :: (false-or <integer>))
  getter (brush-ts-y
    brush :: <brush>) (=> y :: (false-or <integer>))
  getter (brush-stretch-mode
    brush :: <brush>) (=> stretch-mode))


; Drawing "functions"...
(defconstant $boole-clr 0 (declare (dylan-type $boole-clr <integer>)))
(defconstant $boole-set 1 (declare (dylan-type $boole-set <integer>)))
(defconstant $boole-1 2 (declare (dylan-type $boole-1 <integer>)))
(defconstant $boole-2 3 (declare (dylan-type $boole-2 <integer>)))
(defconstant $boole-c1 4 (declare (dylan-type $boole-c1 <integer>)))
(defconstant $boole-c2 5 (declare (dylan-type $boole-c2 <integer>)))
(defconstant $boole-and 6 (declare (dylan-type $boole-and <integer>)))
(defconstant $boole-ior 7 (declare (dylan-type $boole-ior <integer>)))
(defconstant $boole-xor 8 (declare (dylan-type $boole-xor <integer>)))
(defconstant $boole-eqv 9 (declare (dylan-type $boole-eqv <integer>)))
(defconstant $boole-nand 10 (declare (dylan-type $boole-nand <integer>)))
(defconstant $boole-nor 11 (declare (dylan-type $boole-nor <integer>)))
(defconstant $boole-andc1 12 (declare (dylan-type $boole-andc1 <integer>)))
(defconstant $boole-andc2 13 (declare (dylan-type $boole-andc2 <integer>)))
(defconstant $boole-orc1 14 (declare (dylan-type $boole-orc1 <integer>)))
(defconstant $boole-orc2 15 (declare (dylan-type $boole-orc2 <integer>)))


;--- What about other Windows arguments?
;--- What about X plane-mask, arc-mode, clip-x/y, clip-ordering?
(defclass <standard-brush> (<brush>) ((dylan-slot
  sealed constant slot brush-foreground :: <ink> = $foreground ,
    :init-keyword :foreground) (dylan-slot
  sealed constant slot brush-background :: <ink> = $background ,
    :init-keyword :background) (dylan-slot
  sealed constant slot brush-mode :: <integer> = $boole-1 ,
    :init-keyword :mode) (dylan-slot
  sealed constant slot brush-fill-style = nil ,
    :init-keyword :fill-style) (dylan-slot
  sealed constant slot brush-fill-rule = nil ,
    :init-keyword :fill-rule) (dylan-slot
  sealed constant slot brush-tile = nil ,
    :init-keyword :tile) (dylan-slot
  sealed constant slot brush-stipple = nil ,
    :init-keyword :stipple) (dylan-slot
  sealed constant slot brush-ts-x :: false-or (<integer>) = nil ,
    :init-keyword :ts-x) (dylan-slot
  sealed constant slot brush-ts-y :: false-or (<integer>) = nil ,
    :init-keyword :ts-y) (dylan-slot
  sealed constant slot brush-stretch-mode = nil ,
    :init-keyword :stretch-mode)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<standard-brush>))
(define-domain initialize sealed <standard-brush>)

(defmethod =
    ((brush1 <standard-brush>) (brush2 <standard-brush>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  (or (eq brush1 brush2)
  (progn
      (and (and (and (and (and (and (and (and (and (equal (brush-foreground brush1) (brush-foreground brush2))
      (equal (brush-background brush1) (brush-background brush2)))
      (eq (brush-mode brush1) (brush-mode brush2)))
      (eq (brush-fill-style brush1) (brush-fill-style brush2)))
      (eq (brush-fill-rule brush1) (brush-fill-rule brush2)))
      (equal (brush-tile brush1) (brush-tile brush2)))
      (equal (brush-stipple brush1) (brush-stipple brush2)))
      (eq (brush-ts-x brush1) (brush-ts-x brush2)))
      (eq (brush-ts-y brush1) (brush-ts-y brush2)))
      (eq (brush-stretch-mode brush1) (brush-stretch-mode brush2))))))

(defmethod make
    ((class (eql <brush>))
     &key (foreground $foreground) (background $background)
          (mode $boole-1) fill-style fill-rule tile stipple ts-x ts-y) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (brush <standard-brush>)))
  (make <standard-brush>
       :foreground foreground :background background :mode mode
       :fill-style fill-style :fill-rule fill-rule
       :tile tile :stipple stipple :ts-x ts-x :ts-y ts-y))


; This one is pretty useful...
(defconstant $xor-brush (make <standard-brush> :mode $boole-xor) (declare (dylan-type $xor-brush <standard-brush>)))

