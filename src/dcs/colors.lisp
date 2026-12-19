;;; Module:       duim-dcs-internals
;;; Synopsis:     DUIM display device contexts
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

;/ Colors

(defgeneric color-rgb (color)
  (:documentation "Return red, green, blue and opacity in the range [0,1]."))
(defgeneric color-opacity (color))
(defmethod color-opacity ((color color)) (nth-value 3 (color-rgb color)))
(defgeneric color-ihs (color))
(defgeneric color-luminosity (color))


;/ RGB <-> IHS conversions

(defconstant $ihs-rgb-c1 0.4082483)        ; sqrt(1/6)
(defconstant $ihs-rgb-c2 0.7071068)        ; sqrt(1/2)
(defconstant $ihs-rgb-c3 0.5773503)        ; sqrt(1/3)

(defconstant $sqrt3 1.732051)        ; sqrt(3)

(defun ihs->rgb
    (intensity hue saturation)
  (let* ((hh (- (* (mod (- hue 0.5) 1.0) (float (* 2 pi) 1.0)) (float pi 1.0)))
         (c3 (cos saturation))
         (s3 (sin saturation))
         (cos-hh (cos hh))
         (sin-hh (sin hh))
         (x (* $ihs-rgb-c1 s3 cos-hh intensity))
         (y (* $ihs-rgb-c2 s3 sin-hh intensity))
         (z (* $ihs-rgb-c3 c3 intensity)))
    (values (max 0.0 (min 1.0 (+ (+ x x) z)))
            (max 0.0 (min 1.0 (+ (+ y z) (- x))))
            (max 0.0 (min 1.0 (- (- z x) y))))))

(defun rgb->ihs
    (red green blue)
  (let* ((x (* $ihs-rgb-c1 (- (- (+ red red) blue) green)))
         (y (* $ihs-rgb-c2 (- green blue)))
         (z (* $ihs-rgb-c3 (+ (+ red green) blue)))
         (q (+ (* x x) (* y y)))
         (intensity (sqrt (+ q (* z z)))))        ; == sqrt(r^2 + g^2 + b^2) !
    (cond ((zerop q)
           (values ; A totally unsaturated color
            intensity 0.0 0.0))
          (t
           (let* ((hue (mod (/ (atan y x) (float (* 2 pi) 1.0)) 1.0))
                  (f1 (/ z intensity))
                  (f2 (sqrt (max 0.0 (- 1.0 (* f1 f1)))))
                  (saturation (atan f2 f1)))
             (values intensity hue saturation))))))

; From Foley and Van Dam, page 613 (discussion of YIQ color model)...
(defun rgb->luminosity
    (r g b)
  (+ (+ (* 0.299 r) (* 0.587 g)) (* 0.114 b)))


;/ RGB Colors

(defclass rgb-color (color)
  ((%red :reader %red :type single-float
    :initarg :red)
   (%green :reader %green :type single-float
    :initarg :green)
   (%blue :reader %blue :type single-float
    :initarg :blue)
   (color-opacity :reader color-opacity :type single-float :initform 1.0
    :initarg :opacity)))

(defgeneric color-equal (color1 color2))
(defmethod color-equal
    ((color1 color) (color2 color))
  (or (eq color1 color2)
      (multiple-value-bind (r1 g1 b1 o1) (color-rgb color1)
        (multiple-value-bind (r2 g2 b2 o2) (color-rgb color2)
          (and (= r1 r2) (= g1 g2) (= b1 b2) (= o1 o2))))))

; A faster method for two rgb colors...
(defmethod color-equal
    ((color1 rgb-color) (color2 rgb-color))
  (or (eq color1 color2)
      (and (= (%red color1) (%red color2))
           (= (%green color1) (%green color2))
           (= (%blue color1) (%blue color2))
           (= (color-opacity color1) (color-opacity color2)))))


(declaim (special +black+ +white+))
(declaim (ftype function make-rgb-color make-ihs-color))
(defun make-color
    (&key red green blue intensity hue saturation (opacity 1.0))
  (cond ((or red green blue)
         (make-rgb-color red green blue :opacity opacity))
        (t
         (make-ihs-color intensity hue saturation :opacity opacity))))

(defun make-rgb-color
    (red green blue &key (opacity 1.0))
  ;; Correct the original upper-bound checks, which compared 0 to 1.
  (flet ((channel (value)
           (check-type value (real 0 1))
           (float value 1f0)))
    (make-instance 'rgb-color
       :red (channel red)
       :green (channel green)
       :blue (channel blue)
       :opacity (channel opacity))))

(defun make-ihs-color
    (intensity hue saturation
     &key (opacity 1.0))
  (assert (<= 0 intensity $sqrt3) (intensity)
         "The intensity value ~S is not a number between 0 and sqrt(3)" intensity)
  (check-type hue (real 0 1))
  (check-type saturation (real 0 1))
  (cond ((and (zerop intensity) (= opacity 1))
         +black+)
        (t
         (multiple-value-bind (red green blue) (ihs->rgb (float intensity 1.0)
                   (float hue 1.0)
                   (float saturation 1.0))
           (make-rgb-color red green blue :opacity opacity)))))

(defun make-gray-color
    (luminosity &key (opacity 1.0))
  (check-type luminosity (real 0 1))
  (cond ((and (= luminosity 0) (= opacity 1.0))
         +black+)
        ((and (= luminosity 1) (= opacity 1.0))
         +white+)
        (t
         (make-rgb-color luminosity luminosity luminosity :opacity opacity))))


; The primary colors, constant across all platforms
(defparameter +black+ (make-rgb-color 0 0 0))
(defparameter +red+ (make-rgb-color 1 0 0))
(defparameter +green+ (make-rgb-color 0 1 0))
(defparameter +blue+ (make-rgb-color 0 0 1))
(defparameter +cyan+ (make-rgb-color 0 1 1))
(defparameter +magenta+ (make-rgb-color 1 0 1))
(defparameter +yellow+ (make-rgb-color 1 1 0))
(defparameter +white+ (make-rgb-color 1 1 1))


(defmethod color-rgb
    ((color rgb-color))
  (values (%red color) (%green color) (%blue color) (color-opacity color)))

(defmethod color-ihs
    ((color rgb-color))
  (multiple-value-bind (intensity hue saturation) (rgb->ihs (%red color) (%green color) (%blue color))
    (values intensity hue saturation (color-opacity color))))

(defmethod color-luminosity
    ((color rgb-color))
  (rgb->luminosity (%red color) (%green color) (%blue color)))


;/ Foreground and background (indirect) inks

(defclass foreground (ink) ())

(defparameter +foreground+ (make-instance 'foreground))

; The default defaults, if no others can be found anywhere
(defparameter +default-foreground+ +black+)


(defclass background (ink) ())

(defparameter +background+ (make-instance 'background))

(defparameter +default-background+ +white+)


;/ Contrasting colors

(defclass contrasting-color (color)
  ((%how-many :reader %how-many :type integer
    :initarg :how-many)
   (%which-one :reader %which-one :type integer
    :initarg :which-one)))

;--- 8 is pretty small
(defconstant $contrasting-colors-count 8)

(defun make-contrasting-colors
    (n &key (k nil supplied-p))
  (check-type n (integer 2 8))
  (cond ((not supplied-p)
         (let ((result (make-array n)))
           (loop for k from 0 below n do
             (setf (aref result k) (make-instance 'contrasting-color :which-one k :how-many n)))
           result))
        (t
         (assert (and (integerp k) (<= 0 k) (< k n)) (k)
           "The index ~D must be smaller than the count ~D" k n)
         (make-instance 'contrasting-color :which-one k :how-many n))))

(defgeneric contrasting-colors-limit (port))
(defmethod contrasting-colors-limit
    (port)
  (declare (ignore port))
  $contrasting-colors-count)

(defun contrasting-color-index
    (color)
  (values (%which-one color) (%how-many color)))

(defparameter $contrasting-colors (vector +red+ +blue+ +green+ +yellow+ +cyan+ +magenta+ +black+ +white+))

(defun contrasting-color->color
    (color)
  (aref $contrasting-colors (%which-one color)))


(defmethod color-rgb
    ((color contrasting-color))
  (color-rgb (contrasting-color->color color)))

(defmethod color-ihs
    ((color contrasting-color))
  (color-ihs (contrasting-color->color color)))

(defmethod color-luminosity
    ((color contrasting-color))
  (color-luminosity (contrasting-color->color color)))
