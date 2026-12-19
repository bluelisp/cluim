;;; Module:       duim-layouts-internals
;;; Synopsis:     DUIM layouts
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Space requirements

(in-package #:cluim)

(defclass space-requirement () ())
(defun space-requirement-p (object) (typep object 'space-requirement))

(defgeneric space-requirement-width (sheet space-req))
(defgeneric space-requirement-min-width (sheet space-req))
(defgeneric space-requirement-max-width (sheet space-req))
(defgeneric space-requirement-height (sheet space-req))
(defgeneric space-requirement-min-height (sheet space-req))
(defgeneric space-requirement-max-height (sheet space-req))
(defgeneric space-requirement-components (sheet space-req))

; This is the size we use for a "fill" component, the idea being that
; we should be able sum up at least 100 $fill's without overflowing
; into bignums (that is, fit into the 28 bits required by Dylan)
; 'floor(10 ^ floor(logn($maximum-integer, 10)) / 100)'
(defconstant $fill 100000)
(defconstant +fill+ $fill)


;/ Simple space requirement classes

(defclass null-space-requirement (space-requirement)
  ())

(defmethod space-requirement-components
    ((sheet sheet) (space-req null-space-requirement))
  (values 0 0 0 0 0 0))

(defmethod space-requirement-width
    ((sheet sheet) (sr null-space-requirement))
  0)

(defmethod space-requirement-min-width
    ((sheet sheet) (sr null-space-requirement))
  0)

(defmethod space-requirement-max-width
    ((sheet sheet) (sr null-space-requirement))
  0)

(defmethod space-requirement-height
    ((sheet sheet) (sr null-space-requirement))
  0)

(defmethod space-requirement-min-height
    ((sheet sheet) (sr null-space-requirement))
  0)

(defmethod space-requirement-max-height
    ((sheet sheet) (sr null-space-requirement))
  0)

(defparameter $null-space-requirement (make-instance 'null-space-requirement))


(defclass fixed-space-requirement (space-requirement)
  ((width :initarg :width)
   (height :initarg :height)))

(defmethod space-requirement-components
    ((sheet sheet) (space-req fixed-space-requirement))
  (with-slots (width height) space-req
    (values width width width height height height)))

(defmethod space-requirement-width
    ((sheet sheet) (sr fixed-space-requirement))
  (slot-value sr 'width))

(defmethod space-requirement-min-width
    ((sheet sheet) (sr fixed-space-requirement))
  (slot-value sr 'width))

(defmethod space-requirement-max-width
    ((sheet sheet) (sr fixed-space-requirement))
  (slot-value sr 'width))

(defmethod space-requirement-height
    ((sheet sheet) (sr fixed-space-requirement))
  (slot-value sr 'height))

(defmethod space-requirement-min-height
    ((sheet sheet) (sr fixed-space-requirement))
  (slot-value sr 'height))

(defmethod space-requirement-max-height
    ((sheet sheet) (sr fixed-space-requirement))
  (slot-value sr 'height))


(defclass unbounded-space-requirement (space-requirement)
  ((width :initarg :width)
   (height :initarg :height)))

(defmethod space-requirement-components
    ((sheet sheet) (space-req unbounded-space-requirement))
  (values (slot-value space-req 'width) 0 $fill
         (slot-value space-req 'height) 0 $fill))

(defmethod space-requirement-width
    ((sheet sheet) (sr unbounded-space-requirement))
  (slot-value sr 'width))

(defmethod space-requirement-min-width
    ((sheet sheet) (sr unbounded-space-requirement))
  0)

(defmethod space-requirement-max-width
    ((sheet sheet) (sr unbounded-space-requirement))
  $fill)

(defmethod space-requirement-height
    ((sheet sheet) (sr unbounded-space-requirement))
  (slot-value sr 'height))

(defmethod space-requirement-min-height
    ((sheet sheet) (sr unbounded-space-requirement))
  0)

(defmethod space-requirement-max-height
    ((sheet sheet) (sr unbounded-space-requirement))
  $fill)


(defclass general-space-requirement (space-requirement)
  ((width :initarg :width)
   (min-width :initarg :min-width)
   (max-width :initarg :max-width)
   (height :initarg :height)
   (min-height :initarg :min-height)
   (max-height :initarg :max-height)))

(defmethod space-requirement-components
    ((sheet sheet) (space-req general-space-requirement))
  (values (slot-value space-req 'width) (slot-value space-req 'min-width) (slot-value space-req 'max-width)
         (slot-value space-req 'height) (slot-value space-req 'min-height) (slot-value space-req 'max-height)))

(defmethod space-requirement-width
    ((sheet sheet) (sr general-space-requirement))
  (slot-value sr 'width))

(defmethod space-requirement-min-width
    ((sheet sheet) (sr general-space-requirement))
  (slot-value sr 'min-width))

(defmethod space-requirement-max-width
    ((sheet sheet) (sr general-space-requirement))
  (slot-value sr 'max-width))

(defmethod space-requirement-height
    ((sheet sheet) (sr general-space-requirement))
  (slot-value sr 'height))

(defmethod space-requirement-min-height
    ((sheet sheet) (sr general-space-requirement))
  (slot-value sr 'min-height))

(defmethod space-requirement-max-height
    ((sheet sheet) (sr general-space-requirement))
  (slot-value sr 'max-height))


;/ Complex space requirement classes

; A space requirement that allocates enough room to hold the given label
(defclass label-space-requirement (space-requirement)
  ((label :initarg :label)
   (metrics :initarg :metrics :initform nil)
   (min-width :initarg :min-width :initform nil)
   (max-width :initarg :max-width :initform nil)
   (min-height :initarg :min-height :initform nil)
   (max-height :initarg :max-height :initform nil)))

(defmethod space-requirement-components
    ((sheet sheet) (space-req label-space-requirement))
  (multiple-value-bind (width height) (space-requirement-label-size sheet space-req)
    (with-slots (min-width max-width min-height max-height) space-req
      (values width (or min-width width) (or max-width width)
              height (or min-height height) (or max-height height)))))

(defmethod space-requirement-label-size
    ((sheet sheet) (sr label-space-requirement))
  (with-slots (label metrics) sr
    (etypecase label
      (string
       ; Use the computed width of the label, but the height of the font
       ; Add a few pixels in each direction to keep the label from being squeezed
       (if metrics
           ;; An explicit measurement medium can supply both dimensions without a port.
           (multiple-value-bind (width height) (text-size metrics label)
             (values (+ (ceiling width) 2) (+ (ceiling height) 2)))
           (let* ((port (port sheet))
                  (text-style (get-default-text-style port sheet)))
             (values (+ (ceiling (text-size port label :text-style text-style)) 2)
                     ;--- what about tabs and newlines?
                     (+ (ceiling (font-height text-style port)) 2)))))
      (image (values (image-width label) (image-height label))))))

(defmethod space-requirement-width
    ((sheet sheet) (sr label-space-requirement))
  (nth-value 0 (space-requirement-label-size sheet sr)))

(defmethod space-requirement-min-width
    ((sheet sheet) (sr label-space-requirement))
  (or (slot-value sr 'min-width) (space-requirement-width sheet sr)))

(defmethod space-requirement-max-width
    ((sheet sheet) (sr label-space-requirement))
  (or (slot-value sr 'max-width) (space-requirement-width sheet sr)))

(defmethod space-requirement-height
    ((sheet sheet) (sr label-space-requirement))
  (nth-value 1 (space-requirement-label-size sheet sr)))

(defmethod space-requirement-min-height
    ((sheet sheet) (sr label-space-requirement))
  (or (slot-value sr 'min-height) (space-requirement-height sheet sr)))

(defmethod space-requirement-max-height
    ((sheet sheet) (sr label-space-requirement))
  (or (slot-value sr 'max-height) (space-requirement-height sheet sr)))


; A space requirement that calls a function to get the requirements
;--- Maybe we should have a "one-shot" functional space requirement
;--- that only computes its value once and caches the result?
(defclass functional-space-requirement (space-requirement)
  ((function :initarg :function)))

(defmethod space-requirement-components
    ((sheet sheet) (space-req functional-space-requirement))
  (funcall (slot-value space-req 'function) sheet))

(defmethod space-requirement-width
    ((sheet sheet) (sr functional-space-requirement))
  (nth-value 0 (space-requirement-components sheet sr)))

(defmethod space-requirement-min-width
    ((sheet sheet) (sr functional-space-requirement))
  (nth-value 1 (space-requirement-components sheet sr)))

(defmethod space-requirement-max-width
    ((sheet sheet) (sr functional-space-requirement))
  (nth-value 2 (space-requirement-components sheet sr)))

(defmethod space-requirement-height
    ((sheet sheet) (sr functional-space-requirement))
  (nth-value 3 (space-requirement-components sheet sr)))

(defmethod space-requirement-min-height
    ((sheet sheet) (sr functional-space-requirement))
  (nth-value 4 (space-requirement-components sheet sr)))

(defmethod space-requirement-max-height
    ((sheet sheet) (sr functional-space-requirement))
  (nth-value 5 (space-requirement-components sheet sr)))


;/ Space requirement constructors

(defun make-space-requirement
    (&rest initargs &key label function metrics
          (width 0) (min-width width) (max-width width)
          (height 0) (min-height height) (max-height height))
  (declare (ignore metrics))
  (cond
    (label
     (apply #'make-instance 'label-space-requirement :allow-other-keys t initargs))
    (function
     (make-instance 'functional-space-requirement :function function))
    ((and (eql width min-width) (eql width max-width)
          (eql height min-height) (eql height max-height))
     ; Compare with '==' to avoid blowout if width or height is #"compute"
     (if (and (eql width 0) (eql height 0))
         $null-space-requirement
         (make-instance 'fixed-space-requirement
                        :width width :height height)))
    ((and (eql min-width 0) max-width (>= max-width $fill)
          (eql min-height 0) max-height (>= max-height $fill))
     (make-instance 'unbounded-space-requirement
                    :width width :height height))
    (t
     (make-instance 'general-space-requirement
                    :width width :min-width min-width :max-width max-width
                    :height height :min-height min-height :max-height max-height))))

; Seal the constructors and initializers for all space requirements
;; CL has no portable sealing. Route construction through the same factory.
(defmethod make-instance ((class (eql 'space-requirement)) &rest initargs)
  (apply #'make-space-requirement initargs))

;; Compiled calls may resolve the class name to its class object.
(defmethod make-instance ((class (eql (find-class 'space-requirement))) &rest initargs)
  (apply #'make-space-requirement initargs))


;/ Space requirements arithmetic

(defmethod space-requirement-combine
    ((sheet sheet) function (sr1 space-requirement) (sr2 space-requirement))
  (multiple-value-bind (w1 w1- w1+ h1 h1- h1+) (space-requirement-components sheet sr1)
    (multiple-value-bind (w2 w2- w2+ h2 h2- h2+) (space-requirement-components sheet sr2)
      (make-space-requirement
       :width (funcall function w1 w2)
       :min-width (funcall function w1- w2-)
       :max-width (funcall function w1+ w2+)
       :height (funcall function h1 h2)
       :min-height (funcall function h1- h2-)
       :max-height (funcall function h1+ h2+)))))

; Add two space requirements
(declaim (inline space-requirement+*))
(defun space-requirement+* (sheet sr1 sr2)
  (space-requirement-combine sheet #'+ sr1 sr2))

; The "spread" version of the above...
(defmethod space-requirement+
    ((sheet sheet) (space-req space-requirement)
     &key (width 0) (min-width width) (max-width width)
          (height 0) (min-height height) (max-height height))
  (multiple-value-bind (w w- w+ h h- h+) (space-requirement-components sheet space-req)
    (make-space-requirement
     :width (+ w width)
     :min-width (+ w- min-width)
     :max-width (+ w+ max-width)
     :height (+ h height)
     :min-height (+ h- min-height)
     :max-height (+ h+ max-height))))
