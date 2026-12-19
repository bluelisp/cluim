;;; Module:       duim-dcs-internals
;;; Synopsis:     DUIM display device contexts
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Colors

(define-protocol <<color-protocol>>
  function (color-rgb
    color :: <color>)
 (=> red :: <real> green :: <real> blue :: <real> opacity :: <real>)
  function (color-ihs
    color :: <color>)
 (=> intensity :: <real> hue :: <real> saturation :: <real> opacity :: <real>)
  getter (color-luminosity color :: <color>)
 (=> value :: <real>))


;/ RGB <-> IHS conversions

(defconstant $ihs-rgb-c1 0.4082483 (declare (dylan-type $ihs-rgb-c1 <single-float>)))        ; sqrt(1/6)
(defconstant $ihs-rgb-c2 0.7071068 (declare (dylan-type $ihs-rgb-c2 <single-float>)))        ; sqrt(1/2)
(defconstant $ihs-rgb-c3 0.5773503 (declare (dylan-type $ihs-rgb-c3 <single-float>)))        ; sqrt(1/3)

(defconstant $sqrt3 1.732051 (declare (dylan-type $sqrt3 <single-float>)))        ; sqrt(3)

(defun ihs->rgb
    ((intensity <single-float>) (hue <single-float>) (saturation <single-float>))
 (declare (dylan-results (red <single-float>) (green <single-float>) (blue <single-float>)))
  (let ((hh (- (* (modulo (- hue 0.5) 1.0) $2pi) $pi))))
  (let ((c3 (cos saturation))))
  (let ((s3 (sin saturation))))
  (let ((cos-hh (cos hh))))
  (let ((sin-hh (sin hh))))
  (let ((x (* (* (* $ihs-rgb-c1 s3) cos-hh) intensity))))
  (let ((y (* (* (* $ihs-rgb-c2 s3) sin-hh) intensity))))
  (let ((z (* (* $ihs-rgb-c3 c3) intensity))))
  (values (max 0.0 (min 1.0 (+ (+ x x) z)))
         (max 0.0 (min 1.0 (+ (+ y z) (- x))))
         (max 0.0 (min 1.0 (- (- z x) y)))))

(defun rgb->ihs
    ((red <single-float>) (green <single-float>) (blue <single-float>))
 (declare (dylan-results (intensity <single-float>) (hue <single-float>) (saturation <single-float>)))
  (let ((x (* $ihs-rgb-c1 (- (- (+ red red) blue) green)))))
  (let ((y (* $ihs-rgb-c2 (- green blue)))))
  (let ((z (* $ihs-rgb-c3 (+ (+ red green) blue)))))
  (let ((q (+ (* x x) (* y y)))))
  (let ((intensity (sqrt (+ q (* z z))))))        ; == sqrt(r^2 + g^2 + b^2) !
  (cond ((zero? q)
    (funcall ; A totally unsaturated color
    values intensity 0.0 0.0))
  (t
    (let ((hue (modulo (/ (atan2 y x) $2pi) 1.0))))
    (let ((f1 (/ z intensity))))
    (let ((f2 (sqrt (- 1.0 (* f1 f1))))))
    (let ((saturation (atan2 f2 f1))))
    (values intensity hue saturation))))

; From Foley and Van Dam, page 613 (discussion of YIQ color model)...
(defun rgb->luminosity
    ((r <single-float>) (g <single-float>) (b <single-float>)) (declare (dylan-modifiers inline))
 (declare (dylan-results (luminosity <single-float>)))
  (+ (+ (* 0.299 r) (* 0.587 g)) (* 0.114 b)))


;/ RGB Colors

(defclass <rgb-color> (<color>) ((dylan-slot
  sealed constant slot %red :: <single-float> ,
    :required-init-keyword :red) (dylan-slot
  sealed constant slot %green :: <single-float> ,
    :required-init-keyword :green) (dylan-slot
  sealed constant slot %blue :: <single-float> ,
    :required-init-keyword :blue) (dylan-slot
  sealed constant slot color-opacity :: <single-float> = 1.0 ,
    :init-keyword :opacity)) (declare (dylan-modifiers sealed)))

(defmethod =
    ((color1 <color>) (color2 <color>)) (declare (dylan-results (true? <boolean>)))
  (or (eq color1 color2)
  (progn
      (multiple-value-bind (r1 g1 b1 o1) (color-rgb color1))
      (multiple-value-bind (r2 g2 b2 o2) (color-rgb color2))
      (and (and (and (equal r1 r2) (equal g1 g2)) (equal b1 b2)) (equal o1 o2)))))

; A faster method for two rgb colors...
(defmethod =
    ((color1 <rgb-color>) (color2 <rgb-color>)) (declare (dylan-results (true? <boolean>)))
  (or (eq color1 color2)
  (and (and (and (equal (%red color1) (%red color2))
     (equal (%green color1) (%green color2)))
     (equal (%blue color1) (%blue color2)))
     (equal (color-opacity color1) (color-opacity color2)))))


(defmethod make
    ((class (eql <color>))
     &key red green blue intensity hue saturation (opacity 1.0)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (color <rgb-color>)))
  (cond ((or (or red green) blue)
    (make-rgb-color red green blue :opacity opacity))
  (t
    (make-ihs-color intensity hue saturation :opacity opacity))))

(define-domain make sealed singleton (<rgb-color>))
(define-domain initialize sealed <rgb-color>)

(defun make-rgb-color
    ((red <real>) (green <real>) (blue <real>) &key (opacity 1.0))
 (declare (dylan-results (color <rgb-color>)))
  (assert (and (<= 0 red) (<= 0 1))
         "The red value %= is not a number between 0 and 1" red)
  (assert (and (<= 0 green) (<= 0 1))
         "The green value %= is not a number between 0 and 1" green)
  (assert (and (<= 0 blue) (<= 0 1))
         "The blue value %= is not a number between 0 and 1" blue)
  (make <rgb-color>
       :red (as <single-float> red)
       :green (as <single-float> green)
       :blue (as <single-float> blue)
       :opacity (as <single-float> opacity)))

(defun make-ihs-color
    ((intensity <real>) (hue <real>) (saturation <real>)
     &key (opacity 1.0))
 (declare (dylan-results (color <rgb-color>)))
  (assert (and (<= 0 intensity) (<= 0 $sqrt3))
         "The intensity value %= is not a number between 0 and sqrt(3)" intensity)
  (assert (and (<= 0 hue) (<= 0 1))
         "The hue value %= is not a number between 0 and 1" hue)
  (assert (and (<= 0 saturation) (<= 0 1))
         "The saturation value %= is not a number between 0 and 1" saturation)
  (dylan-case
    (equal intensity 0) =>
      $black
    otherwise =>
      (multiple-value-bind (red green blue) (ihs->rgb (as <single-float> intensity)
                   (as <single-float> hue)
                   (as <single-float> saturation)))
      (make <rgb-color>
           :red red
           :green green
           :blue blue
           :opacity (as <single-float> opacity))))

(defun make-gray-color
    ((luminosity <real>) &key (opacity 1.0))
 (declare (dylan-results (color <rgb-color>)))
  (assert (and (<= 0 luminosity) (<= 0 1))
         "The luminosity %= is not a number between 0 and 1" luminosity)
  (dylan-case
    (and (equal luminosity 0) (equal opacity 1.0)) =>
      $black
    (and (equal luminosity 1) (equal opacity 1.0)) =>
      $white
    otherwise =>
      (let ((luminosity (as <single-float> luminosity))))
      (make <rgb-color>
           :red luminosity
           :green luminosity
           :blue luminosity
           :opacity (as <single-float> opacity))))


; The primary colors, constant across all platforms
(defconstant $black (make-rgb-color 0 0 0) (declare (dylan-type $black <rgb-color>)))
(defconstant $red (make-rgb-color 1 0 0) (declare (dylan-type $red <rgb-color>)))
(defconstant $green (make-rgb-color 0 1 0) (declare (dylan-type $green <rgb-color>)))
(defconstant $blue (make-rgb-color 0 0 1) (declare (dylan-type $blue <rgb-color>)))
(defconstant $cyan (make-rgb-color 0 1 1) (declare (dylan-type $cyan <rgb-color>)))
(defconstant $magenta (make-rgb-color 1 0 1) (declare (dylan-type $magenta <rgb-color>)))
(defconstant $yellow (make-rgb-color 1 1 0) (declare (dylan-type $yellow <rgb-color>)))
(defconstant $white (make-rgb-color 1 1 1) (declare (dylan-type $white <rgb-color>)))


(defmethod color-rgb
    ((color <rgb-color>)) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (red <single-float>) (green <single-float>) (blue <single-float>)
     (opacity <single-float>)))
  (values (%red color) (%green color) (%blue color) (color-opacity color)))

(defmethod color-ihs
    ((color <rgb-color>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (intensity <single-float>) (hue <single-float>) (saturation <single-float>)
     (opacity <single-float>)))
  (multiple-value-bind (intensity hue saturation) (rgb->ihs (%red color) (%green color) (%blue color)))
  (values intensity hue saturation (color-opacity color)))

(defmethod color-luminosity
    ((color <rgb-color>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (luminosity <single-float>)))
  (rgb->luminosity (%red color) (%green color) (%blue color)))


;/ Foreground and background (indirect) inks

(defclass <foreground> (<ink>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<foreground>))
(define-domain initialize sealed <foreground>)

(defconstant $foreground (make <foreground>) (declare (dylan-type $foreground <foreground>)))

; The default defaults, if no others can be found anywhere
(defconstant $default-foreground $black (declare (dylan-type $default-foreground <rgb-color>)))


(defclass <background> (<ink>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<background>))
(define-domain initialize sealed <background>)

(defconstant $background (make <background>) (declare (dylan-type $background <background>)))

(defconstant $default-background $white (declare (dylan-type $default-background <rgb-color>)))


;/ Contrasting colors

(defclass <contrasting-color> (<color>) ((dylan-slot
  sealed constant slot %how-many :: <integer> ,
    :required-init-keyword :how-many) (dylan-slot
  sealed constant slot %which-one :: <integer> ,
    :required-init-keyword :which-one)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<contrasting-color>))
(define-domain initialize sealed <contrasting-color>)

;--- 8 is pretty small
(defconstant $contrasting-colors-count 8 (declare (dylan-type $contrasting-colors-count <integer>)))

(defmethod make-contrasting-colors
    ((n <integer>) &key (k $unsupplied)) (declare (dylan-modifiers sealed)) (declare (dylan-results colors))
  (check-type n (limited <integer> :min 2 :max $contrasting-colors-count))
  (cond ((unsupplied? k)
    (let ((result (make <simple-vector> :size n))) (declare (dylan-type result <simple-object-vector>)))
    (without-bounds-checks
      (loop for k :: <integer> from 0 below n do
        (setf (aref result k) (make <contrasting-color> :which-one k :how-many n))))
    result)
  (t
    (assert (< k n)
           "The index %d must be smaller than the count %d" k n)
    (make <contrasting-color> :which-one k :how-many n))))

(defmethod contrasting-colors-limit
    (port) (declare (dylan-results (limit <integer>)))
  $contrasting-colors-count)

(defmethod contrasting-color-index
    ((color <contrasting-color>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (which <integer>) (how-many <integer>)))
  (values (%which-one color) (%how-many color)))

(defconstant $contrasting-colors (vector $red $blue $green $yellow $cyan $magenta $black $white) (declare (dylan-type $contrasting-colors <simple-object-vector>)))

(defmethod contrasting-color->color
    ((color <contrasting-color>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (color <rgb-color>)))
  (aref $contrasting-colors (%which-one color)))


(defmethod color-rgb
    ((color <contrasting-color>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (red <single-float>) (green <single-float>) (blue <single-float>)
     (opacity <single-float>)))
  (color-rgb (contrasting-color->color color)))

(defmethod color-ihs
    ((color <contrasting-color>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (intensity <single-float>) (hue <single-float>) (saturation <single-float>)
     (opacity <single-float>)))
  (color-ihs (contrasting-color->color color)))

(defmethod color-luminosity
    ((color <contrasting-color>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (luminosity <single-float>)))
  (color-luminosity (contrasting-color->color color)))
