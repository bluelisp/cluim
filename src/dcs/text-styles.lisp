;;; Module:       duim-dcs-internals
;;; Synopsis:     DUIM display device contexts
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Text style protocol

(defconstant <text-style-weight> (one-of nil :|normal| :|condensed| :|thin| :|extra-light| :|light|
             :|medium| :|demibold| :|bold| :|extra-bold| :|black|))

(defconstant <text-style-slant> (one-of nil :|roman| :|italic| :|oblique|))

(define-protocol <<text-style-protocol>>
  ; Components
  function (text-style-components
    style :: <text-style>)
 (=> family name :: (false-or <string>) weight :: <text-style-weight>
     slant :: <text-style-slant> size underline? :: <boolean>
     strikeout? :: <boolean>)
  getter (text-style-family
    style :: <text-style>) (=> family)
  getter (text-style-name
    style :: <text-style>) (=> name :: (false-or <string>))
  getter (text-style-weight
    style :: <text-style>) (=> weight :: <text-style-weight>)
  getter (text-style-slant
    style :: <text-style>) (=> slant :: <text-style-slant>)
  getter (text-style-size
    style :: <text-style>) (=> size)
  getter (text-style-underline?
    style :: <text-style>) (=> underline? :: <boolean>)
  getter (text-style-strikeout?
    style :: <text-style>) (=> strikeout? :: <boolean>)
  ; Merging
  function (merge-text-styles
    style :: <text-style> default :: <text-style>)
 (=> style :: <text-style>)
  function (fully-merged-text-style?
    style :: <text-style>) (=> true? :: <boolean>))


;/ Text styles

(defclass <standard-text-style> (<text-style>) ((dylan-slot
  sealed constant slot text-style-family = nil ,
    :init-keyword :family) (dylan-slot
  sealed constant slot text-style-name :: false-or (<string>) = nil ,
    :init-keyword :name) (dylan-slot
  ; Encodes weight, slant, underline, and strikeout
  sealed slot text-style-face-code :: <integer> = 0 ,
    :init-keyword :face-code) (dylan-slot
  sealed constant slot text-style-size = nil ,
    :init-keyword :size)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<standard-text-style>))
(define-domain initialize sealed <standard-text-style>)

; Bits 0..5 are the weight
(defconstant %weight_shift 0 (declare (dylan-type %weight_shift <integer>)))
(defconstant %weight_mask #o077 (declare (dylan-type %weight_mask <integer>)))
; define constant %weight_false       = #o000;                // must be zero!
; define constant %weight_normal      = #o001;
; define constant %weight_condensed   = #o002;
; define constant %weight_thin        = #o003;
; define constant %weight_extra_light = #o004;
; define constant %weight_light       = #o005;
; define constant %weight_medium      = #o006;
; define constant %weight_demibold    = #o007;
; define constant %weight_bold        = #o010;
; define constant %weight_extra_bold  = #o011;
; define constant %weight_black       = #o012;

(defconstant $text-style-weights (vector nil :|normal| :|condensed| :|thin| :|extra-light| :|light|
        :|medium| :|demibold| :|bold| :|extra-bold| :|black|) (declare (dylan-type $text-style-weights <simple-object-vector>)))

(assert (eq (aref $text-style-weights 0) nil)
       "Zero'th text style weight must be #f")

; Bits 6..8 are the slant
(defconstant %slant_shift 6 (declare (dylan-type %slant_shift <integer>)))
(defconstant %slant_mask #o700 (declare (dylan-type %slant_mask <integer>)))
; define constant %slant_false   = #o000;                // must be zero!
; define constant %slant_roman   = #o100;
; define constant %slant_italic  = #o200;
; define constant %slant_oblique = #o300;

(defconstant $text-style-slants (vector nil :|roman| :|italic| :|oblique|) (declare (dylan-type $text-style-slants <simple-object-vector>)))

(assert (eq (aref $text-style-slants 0) nil)
       "Zero'th text style slant must be #f")

; Bits 9 and 10 are the underline and strikeout flags
(defconstant %underline_style #o1000 (declare (dylan-type %underline_style <integer>)))
(defconstant %strikeout_style #o2000 (declare (dylan-type %strikeout_style <integer>)))

(defun compute-face-code
    (weight slant underline? strikeout?) (declare (dylan-modifiers inline)) (declare (dylan-results (face-code <integer>)))
  (let ((weight-index (or (position $text-style-weights weight) 0))))
  (let ((slant-index (or (position $text-style-slants slant) 0))))
  (+ (+ (+ (ash weight-index %weight_shift)
  (ash slant-index %slant_shift))
  (cond (underline? %underline_style) (t 0)))
  (cond (strikeout? %strikeout_style) (t 0))))

(defmethod initialize
    ((style <standard-text-style>)
     &key (weight :|normal|) (slant :|roman|) (underline? nil) (strikeout? nil)) (declare (dylan-modifiers sealed))
  (next-method)
  (setf (text-style-face-code style)
    (compute-face-code weight slant underline? strikeout?)))

(defmethod =
    ((style1 <standard-text-style>) (style2 <standard-text-style>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  (or (eq ; Note that text-style-name is compared for equality (\=) rather than
  ; identity (\==), since it can be a <string>
  style1 style2)
  (and (and (and (eq (text-style-family style1) (text-style-family style2))
     (equal (text-style-name style1) (text-style-name style2)))
     (eq (text-style-face-code style1) (text-style-face-code style2)))
     (eq (text-style-size style1) (text-style-size style2)))))

(defmethod text-style-weight
    ((style <standard-text-style>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (weight <text-style-weight>)))
  (let ((index (ash (logand (text-style-face-code style) %weight_mask)
                  -% weight_shift))))
  (aref $text-style-weights index))

(defmethod text-style-slant
    ((style <standard-text-style>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (slant <text-style-slant>)))
  (let ((index (ash (logand (text-style-face-code style) %slant_mask)
                  -% slant_shift))))
  (aref $text-style-slants index))

(defmethod text-style-underline?
    ((style <standard-text-style>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (underline? <boolean>)))
  (equal (logand (text-style-face-code style) %underline_style) %underline_style))

(defmethod text-style-strikeout?
    ((style <standard-text-style>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (strikeout? <boolean>)))
  (equal (logand (text-style-face-code style) %strikeout_style) %strikeout_style))

(defmethod text-style-components
    ((style <standard-text-style>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results family (name (false-or <string>)) (weight <text-style-weight>)
     (slant <text-style-slant>) size (underline? <boolean>)
     (strikeout? <boolean>)))
  (values (text-style-family style)
         (text-style-name style)
         (text-style-weight style)
         (text-style-slant style)
         (text-style-size style)
         (text-style-underline? style)
         (text-style-strikeout? style)))

(defparameter $text-family-table (make <table>) (declare (dylan-type $text-family-table <object-table>)))

(defmethod make
    ((class (eql <text-style>))
     &key family name weight slant size (underline? nil) (strikeout? nil)) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (text-style <standard-text-style>)))
  (make-text-style family name weight slant size
                  :underline? underline? :strikeout? strikeout?))

(defmethod make-text-style
    (family name weight slant size &key (underline? nil) (strikeout? nil)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (text-style <standard-text-style>)))
  (let ((family-table $text-family-table)))
  (let ((name-table (gethash family-table family))))
  (unless name-table
    (setf name-table (make <string-or-object-table>))
    (setf (gethash family-table family) name-table))
  (let ((face-table (gethash name-table name))))
  (let ((face (compute-face-code weight slant underline? strikeout?))))
  (unless face-table
    (setf face-table (make <table>))
    (setf (gethash name-table name) face-table))
  (let ((size-table (gethash face-table face))))
  (unless size-table
    (setf size-table (make <table>))
    (setf (gethash face-table face) size-table))
  (let ((text-style (gethash size-table size))))
  (unless text-style
    (setf text-style
      (make <standard-text-style>
              :family family :name name :weight weight :slant slant :size size
              :underline? underline? :strikeout? strikeout?))
    (setf (gethash size-table size) text-style))
  text-style)


;/ Text style merging

(defmethod fully-merged-text-style?
    ((style <standard-text-style>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  (and (and (and (and (text-style-family style)
  (text-style-name style))
  (progn
      (let ((code (text-style-face-code style))))
      (and (not (zero? (logand code %weight_mask))) (not (zero? (logand code %slant_mask))))))
  (progn
      (let ((size (text-style-size style))))
      (and (and size (not (eq size :|larger|))) (not (eq size :|smaller|)))))
  t))

(defmethod merge-text-styles
    ((style <standard-text-style>) (default <standard-text-style>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (text-style <standard-text-style>)))
  (multiple-value-bind (family1 name1 weight1 slant1 size1 underline? strikeout?) (text-style-components style))
  (cond ((and (and (and (and family1 name1) weight1) slant1)
      (and (and size1 (not (eq size1 :|larger|))) (not (eq size1 :|smaller|))))
    style)
  (t
    (multiple-value-bind (family2 name2 weight2 slant2 size2) (text-style-components default))
    (make-text-style
      (or family1 family2)
       (or name1 name2)
       (or weight1 weight2)
       (or slant1 slant2)
       (merge-text-style-sizes size1 size2)
       :underline? underline? :strikeout? strikeout?))))

(defconstant $text-style-sizes (vector :|tiny| :|very-small| :|small| :|normal| :|large| :|very-large| :|huge|) (declare (dylan-type $text-style-sizes <simple-object-vector>)))

(defun merge-text-style-sizes
    (size1 size2) (declare (dylan-results new-size))
  (let ((max-larger-size 24)))                ; limits for #"larger" and #"smaller"
  (let ((min-smaller-size 4)))
  (dylan-select size1
    :|larger| =>
      (dylan-case
        (instance? size2 <number>) => (min (+ size2 2) max-larger-size)
        (eq size2 :|smaller|) => nil        ; let a higher level decide...
        otherwise =>
          (let ((index (position $text-style-sizes size2))))
          (cond (index
            (or (aref $text-style-sizes (+ index 1)) :|huge|))
          (t
            size1)))
    :|smaller| =>
      (dylan-case
        (instance? size2 <number>) => (max (- size2 2) min-smaller-size)
        (eq size2 :|larger|) => nil        ; let a higher level decide...
        otherwise =>
          (let ((index (position $text-style-sizes size2))))
          (cond (index
            (cond ((zero? index)
              :|tiny|)
            (t
              (aref $text-style-sizes (- index 1)))))
          (t
            size1)))
    otherwise =>
      (or size1 size2)))


;/ Device fonts

(defclass <device-font> (<text-style>) ((dylan-slot
  sealed constant slot device-font-port ,
    :required-init-keyword :port) (dylan-slot
  sealed constant slot device-font-font ,
    :required-init-keyword :font)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<device-font>))
(define-domain initialize sealed <device-font>)

(defmethod make-device-font
    (port font) (declare (dylan-results (device-font <device-font>)))
  (make <device-font> :port port :font font))

; Device fonts can't be merged against anything.
(defmethod merge-text-styles
    ((style <device-font>) (default <standard-text-style>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (style <device-font>)))
  (ignore default)
  style)

(defmethod merge-text-styles
    ((style <standard-text-style>) (default <device-font>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (style <device-font>)))
  (ignore style)
  default)

(defmethod fully-merged-text-style? ((style <device-font>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  t)


;/ Initializations

; Not really used yet...
(defparameter $standard-character-set nil)

(defparameter $null-text-style (make <text-style>
           :family nil :name nil :weight nil :slant nil :size nil) (declare (dylan-type $null-text-style <standard-text-style>)))

(defparameter $undefined-text-style (make <text-style>
           :family :|undefined| :name nil :weight :|normal| :slant :|roman|
           :size :|normal|) (declare (dylan-type $undefined-text-style <standard-text-style>)))

; The default default, if no other can be found anywhere
(defparameter $default-text-style (make <text-style>
           :family :|fix| :name nil :weight :|normal| :slant :|roman|
           :size :|normal|) (declare (dylan-type $default-text-style <standard-text-style>)))
