;;; Module:       duim-dcs-internals
;;; Synopsis:     DUIM display device contexts
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

;/ Text style protocol

(deftype text-style-weight () '(member nil :normal :condensed :thin :extra-light :light
             :medium :demibold :bold :extra-bold :black))

(deftype text-style-slant () '(member nil :roman :italic :oblique))

(progn
  ; Components
  (defgeneric text-style-components (style))
  (defgeneric text-style-family (style))
  (defgeneric text-style-name (style))
  (defgeneric text-style-weight (style))
  (defgeneric text-style-slant (style))
  (defgeneric text-style-size (style))
  (defgeneric text-style-underline-p (style))
  (defgeneric text-style-strikeout-p (style))
  ; Merging
  (defgeneric merge-text-styles (style default))
  (defgeneric fully-merged-text-style-p (style)))


;/ Text styles

(defclass standard-text-style (text-style)
  ((text-style-family :reader text-style-family :initform nil
    :initarg :family)
   (text-style-name :reader text-style-name :initform nil
    :initarg :name)
  ; Encodes weight, slant, underline, and strikeout
   (text-style-face-code :accessor text-style-face-code :initform 0
    :initarg :face-code)
   (text-style-size :reader text-style-size :initform nil
    :initarg :size)))

; Bits 0..5 are the weight
(defconstant %weight_shift 0)
(defconstant %weight_mask #o077)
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

(defparameter $text-style-weights (vector nil :normal :condensed :thin :extra-light :light
        :medium :demibold :bold :extra-bold :black))

(assert (eq (aref $text-style-weights 0) nil) ()
       "Zero'th text style weight must be #f")

; Bits 6..8 are the slant
(defconstant %slant_shift 6)
(defconstant %slant_mask #o700)
; define constant %slant_false   = #o000;                // must be zero!
; define constant %slant_roman   = #o100;
; define constant %slant_italic  = #o200;
; define constant %slant_oblique = #o300;

(defparameter $text-style-slants (vector nil :roman :italic :oblique))

(assert (eq (aref $text-style-slants 0) nil) ()
       "Zero'th text style slant must be #f")

; Bits 9 and 10 are the underline and strikeout flags
(defconstant %underline_style #o1000)
(defconstant %strikeout_style #o2000)

(defun compute-face-code
    (weight slant underline strikeout)
  (let ((weight-index (or (position weight $text-style-weights) 0))
        (slant-index (or (position slant $text-style-slants) 0)))
    (+ (ash weight-index %weight_shift)
       (ash slant-index %slant_shift)
       (if underline %underline_style 0)
       (if strikeout %strikeout_style 0))))

(defmethod initialize-instance :after
    ((style standard-text-style)
     &key (weight :normal) (slant :roman) (underline nil) (strikeout nil))
  (setf (text-style-face-code style)
    (compute-face-code weight slant underline strikeout)))

(defun text-style-equal
    (style1 style2)
  (or (eq ; Note that text-style-name is compared for equality (\=) rather than
  ; identity (\==), since it can be a <string>
       style1 style2)
      (and (eq (text-style-family style1) (text-style-family style2))
           (equal (text-style-name style1) (text-style-name style2))
           (= (text-style-face-code style1) (text-style-face-code style2))
           (eql (text-style-size style1) (text-style-size style2)))))

(defmethod text-style-weight
    ((style standard-text-style))
  (let ((index (ash (logand (text-style-face-code style) %weight_mask)
                    (- %weight_shift))))
    (aref $text-style-weights index)))

(defmethod text-style-slant
    ((style standard-text-style))
  (let ((index (ash (logand (text-style-face-code style) %slant_mask)
                    (- %slant_shift))))
    (aref $text-style-slants index)))

(defmethod text-style-underline-p
    ((style standard-text-style))
  (= (logand (text-style-face-code style) %underline_style) %underline_style))

(defmethod text-style-strikeout-p
    ((style standard-text-style))
  (= (logand (text-style-face-code style) %strikeout_style) %strikeout_style))

(defmethod text-style-components
    ((style standard-text-style))
  (values (text-style-family style)
          (text-style-name style)
          (text-style-weight style)
          (text-style-slant style)
          (text-style-size style)
          (text-style-underline-p style)
          (text-style-strikeout-p style)))

(defparameter $text-family-table (make-hash-table :test 'eq))

;; The CL keyword factory combines make(<text-style>) and make-text-style.
(defun make-text-style
    (&key family name weight slant size (underline nil) (strikeout nil))
  (check-type name (or null string))
  (check-type weight text-style-weight)
  (check-type slant text-style-slant)
  (let* ((family-table $text-family-table)
         (name-table (or (gethash family family-table)
                         (setf (gethash family family-table) (make-hash-table :test 'equal))))
         (face-table (or (gethash name name-table)
                         (setf (gethash (copy-seq name) name-table) (make-hash-table))))
         (face (compute-face-code weight slant underline strikeout))
         (size-table (or (gethash face face-table)
                         (setf (gethash face face-table) (make-hash-table)))))
    (or (gethash size size-table)
        (setf (gethash size size-table)
              (make-instance 'standard-text-style
                :family family :name (copy-seq name) :weight weight :slant slant :size size
                :underline underline :strikeout strikeout)))))


;/ Text style merging

(defmethod fully-merged-text-style-p
    ((style standard-text-style))
  (and (text-style-family style)
       (text-style-name style)
       (let ((code (text-style-face-code style)))
         (and (not (zerop (logand code %weight_mask))) (not (zerop (logand code %slant_mask)))))
       (let ((size (text-style-size style)))
         (and size (not (eq size :larger)) (not (eq size :smaller))))
       t))

(declaim (ftype function merge-text-style-sizes))
(defmethod merge-text-styles
    ((style standard-text-style) (default standard-text-style))
  (multiple-value-bind (family1 name1 weight1 slant1 size1 underline strikeout) (text-style-components style)
    (cond ((fully-merged-text-style-p style)
           style)
          (t
           (multiple-value-bind (family2 name2 weight2 slant2 size2) (text-style-components default)
             (make-text-style
               :family (or family1 family2)
               :name (or name1 name2)
               :weight (or weight1 weight2)
               :slant (or slant1 slant2)
               :size (merge-text-style-sizes size1 size2)
               :underline underline :strikeout strikeout))))))

(defmethod merge-text-styles ((style null) default) default)
(defmethod merge-text-styles ((style text-style) (default null)) style)

(defparameter $text-style-sizes (vector :tiny :very-small :small :normal :large :very-large :huge))

(defun merge-text-style-sizes
    (size1 size2)
  (let ((max-larger-size 24)                ; limits for #"larger" and #"smaller"
        (min-smaller-size 4))
    (case size1
      (:larger
       (cond
         ((realp size2) (min (+ size2 2) max-larger-size))
         ((eq size2 :smaller) nil)        ; let a higher level decide...
         (t
          (let ((index (position size2 $text-style-sizes)))
            (cond (index
                   (aref $text-style-sizes (min (1- (length $text-style-sizes)) (+ index 1))))
                  (t
                   size1))))))
      (:smaller
       (cond
         ((realp size2) (max (- size2 2) min-smaller-size))
         ((eq size2 :larger) nil)        ; let a higher level decide...
         (t
          (let ((index (position size2 $text-style-sizes)))
            (cond (index
                   (cond ((zerop index)
                          :tiny)
                         (t
                          (aref $text-style-sizes (- index 1)))))
                  (t
                   size1))))))
      (otherwise
       (or size1 size2)))))


;/ Device fonts

(defclass device-font (text-style)
  ((device-font-port :reader device-font-port
    :initarg :port)
   (device-font-font :reader device-font-font
    :initarg :font)))

(defun make-device-font
    (port font)
  (make-instance 'device-font :port port :font font))

; Device fonts can't be merged against anything.
(defmethod merge-text-styles
    ((style device-font) (default standard-text-style))
  style)

(defmethod merge-text-styles
    ((style standard-text-style) (default device-font))
  default)

(defmethod merge-text-styles ((style device-font) (default device-font))
  style)

(defmethod fully-merged-text-style-p ((style device-font))
  t)


;/ Initializations

; Not really used yet...
(defparameter +standard-character-set+ nil)

(defparameter +null-text-style+ (make-text-style
           :family nil :name nil :weight nil :slant nil :size nil))

(defparameter +undefined-text-style+ (make-text-style
           :family :undefined :name nil :weight :normal :slant :roman
           :size :normal))

; The default default, if no other can be found anywhere
(defparameter +default-text-style+ (make-text-style
           :family :fix :name nil :weight :normal :slant :roman
           :size :normal))
