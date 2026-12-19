;;; Module:       duim-dcs-internals
;;; Synopsis:     DUIM display device contexts
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

;/ Brushes

(defgeneric brush-foreground (brush))
(defgeneric brush-background (brush))
(defgeneric brush-mode (brush))
(defgeneric brush-fill-style (brush))
(defgeneric brush-fill-rule (brush))
(defgeneric brush-tile (brush))
(defgeneric brush-stipple (brush))
(defgeneric brush-ts-x (brush))
(defgeneric brush-ts-y (brush))
(defgeneric brush-stretch-mode (brush))


; Drawing "functions"...
(defconstant +boole-clr+ 0)
(defconstant +boole-set+ 1)
(defconstant +boole-1+ 2)
(defconstant +boole-2+ 3)
(defconstant +boole-c1+ 4)
(defconstant +boole-c2+ 5)
(defconstant +boole-and+ 6)
(defconstant +boole-ior+ 7)
(defconstant +boole-xor+ 8)
(defconstant +boole-eqv+ 9)
(defconstant +boole-nand+ 10)
(defconstant +boole-nor+ 11)
(defconstant +boole-andc1+ 12)
(defconstant +boole-andc2+ 13)
(defconstant +boole-orc1+ 14)
(defconstant +boole-orc2+ 15)


;--- What about other Windows arguments?
;--- What about X plane-mask, arc-mode, clip-x/y, clip-ordering?
(defclass standard-brush (brush)
  ((brush-foreground :reader brush-foreground :initform +foreground+
    :initarg :foreground)
   (brush-background :reader brush-background :initform +background+
    :initarg :background)
   (brush-mode :reader brush-mode :initform +boole-1+
    :initarg :mode)
   (brush-fill-style :reader brush-fill-style :initform nil
    :initarg :fill-style)
   (brush-fill-rule :reader brush-fill-rule :initform nil
    :initarg :fill-rule)
   (brush-tile :reader brush-tile :initform nil
    :initarg :tile)
   (brush-stipple :reader brush-stipple :initform nil
    :initarg :stipple)
   (brush-ts-x :reader brush-ts-x :initform nil
    :initarg :ts-x)
   (brush-ts-y :reader brush-ts-y :initform nil
    :initarg :ts-y)
   (brush-stretch-mode :reader brush-stretch-mode :initform nil
    :initarg :stretch-mode)))

(defun ink-equal (a b)
  (if (and (color-p a) (color-p b)) (color-equal a b) (equalp a b)))

(defun brush-equal
    (brush1 brush2)
  (or (eq brush1 brush2)
      (and (ink-equal (brush-foreground brush1) (brush-foreground brush2))
           (ink-equal (brush-background brush1) (brush-background brush2))
           (eql (brush-mode brush1) (brush-mode brush2))
           (eql (brush-fill-style brush1) (brush-fill-style brush2))
           (eql (brush-fill-rule brush1) (brush-fill-rule brush2))
           (equal (brush-tile brush1) (brush-tile brush2))
           (equalp (brush-stipple brush1) (brush-stipple brush2))
           (eql (brush-ts-x brush1) (brush-ts-x brush2))
           (eql (brush-ts-y brush1) (brush-ts-y brush2))
           (eql (brush-stretch-mode brush1) (brush-stretch-mode brush2)))))

(defun make-brush
    (&key (foreground +foreground+) (background +background+)
          (mode +boole-1+) fill-style fill-rule tile stipple ts-x ts-y stretch-mode)
  (make-instance 'standard-brush
       :foreground foreground :background background :mode mode
       :fill-style fill-style :fill-rule fill-rule
       :tile tile :stipple stipple :ts-x ts-x :ts-y ts-y :stretch-mode stretch-mode))


; This one is pretty useful...
(defparameter +xor-brush+ (make-instance 'standard-brush :mode +boole-xor+))

(defun color-pixel (ink)
  "Convert a solid brush, opaque color or packed RGB to the backend's #xRRGGBB."
  (etypecase ink
    ((unsigned-byte 24) ink)
    (foreground (color-pixel +default-foreground+))
    (background (color-pixel +default-background+))
    (brush
     (unless (and (= (brush-mode ink) +boole-1+) (not (brush-tile ink))
                  (not (brush-stipple ink)) (not (brush-fill-style ink)))
       (error "RGB drawing requires a solid copy brush."))
     (color-pixel (brush-foreground ink)))
    (color
     (multiple-value-bind (r g b alpha) (color-rgb ink)
       (unless (= alpha 1) (error "RGB drawing requires an opaque color."))
       (+ (ash (round (* 255 r)) 16) (ash (round (* 255 g)) 8) (round (* 255 b)))))))
