;;; Module:       duim-dcs-internals
;;; Synopsis:     DUIM display device contexts
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

;/ Pens

(deftype pen-unit () '(member :normal :point :device))

(deftype pen-joint-shape () '(member :miter :bevel :round :none))

(deftype pen-cap-shape () '(member :butt :square :round :no-end-point))

(defgeneric pen-width (pen))
(defgeneric pen-units (pen))
(defgeneric pen-dashes (pen))
(defgeneric pen-joint-shape (pen))
(defgeneric pen-cap-shape (pen))


;--- Do we need to scale the pen width by the medium transform?
(defclass standard-pen (pen)
  ((pen-width :reader pen-width :initform 1
    :initarg :width)
   (pen-units :reader pen-units :initform :normal
    :initarg :units)
   (pen-dashes :reader pen-dashes :initform nil
    :initarg :dashes)
   (pen-joint-shape :reader pen-joint-shape :initform :miter
    :initarg :joint-shape)
   (pen-cap-shape :reader pen-cap-shape :initform :butt
    :initarg :cap-shape)))

(defun pen-equal
    (pen1 pen2)
  (or (eq pen1 pen2)
      (and (= (pen-width pen1) (pen-width pen2))
           (eq (pen-units pen1) (pen-units pen2))
           (equalp (pen-dashes pen1) (pen-dashes pen2))
           (eq (pen-joint-shape pen1) (pen-joint-shape pen2))
           (eq (pen-cap-shape pen1) (pen-cap-shape pen2)))))


; Windows-like "stock" pens
(defparameter +solid-pen+ (make-instance 'standard-pen :width 1 :dashes nil))
(defparameter +dashed-pen+ (make-instance 'standard-pen :width 1 :dashes t))
(defparameter +dotted-pen+ (make-instance 'standard-pen :width 1 :dashes '(1 1)))
(defparameter +dash-dot-pen+ (make-instance 'standard-pen :width 1 :dashes (vector 4 1 1 1)))
(defparameter +dash-dot-dot-pen+ (make-instance 'standard-pen :width 1 :dashes (vector 4 1 1 1 1 1)))

(defparameter $solid-pens (vector (make-instance 'standard-pen :width 0 :dashes nil)
             +solid-pen+                ; width: 1, dashes: #f
             (make-instance 'standard-pen :width 2 :dashes nil)
             (make-instance 'standard-pen :width 3 :dashes nil)
             (make-instance 'standard-pen :width 4 :dashes nil)))

(defparameter $dashed-pens (vector (make-instance 'standard-pen :width 0 :dashes t)
             +dashed-pen+                ; width: 1, dashes: #t
             (make-instance 'standard-pen :width 2 :dashes t)
             (make-instance 'standard-pen :width 3 :dashes t)
             (make-instance 'standard-pen :width 4 :dashes t)))

(defun make-pen
    (&key (width 1) (units :normal) dashes
          (joint-shape :miter) (cap-shape :butt))
  (check-type width (real 0 *))
  (check-type units pen-unit)
  (check-type joint-shape pen-joint-shape)
  (check-type cap-shape pen-cap-shape)
  (cond ((and (integerp width)
              (<= 0 width 4)
              (eq units :normal)
              (typep dashes 'boolean)
              (eq joint-shape :miter)
              (eq cap-shape :butt))
         (aref ; Cache the common case when only DASHES: and WIDTH: are provided
          (if dashes $dashed-pens $solid-pens) width))
        (t
         (unless (eq dashes t)
           (map nil (lambda (n) (check-type n (real (0) *))) dashes))
         (make-instance 'standard-pen
           :width width :units units :dashes (if (eq dashes t) t (copy-seq dashes))
           :joint-shape joint-shape :cap-shape cap-shape))))


;/ Contrasting dash patterns

(defconstant $dash-pattern-grain-size 3)

(defparameter $contrasting-dash-patterns (vector
        (vector 1 1)                                                ; 2
         (vector 2 1) (vector 1 2)                                        ; 3
         (vector 3 1) (vector 2 2)                                        ; 4
         (vector 2 3) (vector 1 4) (vector 2 1 1 1) (vector 1 2 1 1)        ; 5
         (vector 4 2) (vector 3 3) (vector 2 4) (vector 3 1 1 1) (vector 2 2 1 1) (vector 3 2 1 1)
         (vector 3 1 2 1)))

(defun make-contrasting-dash-patterns
    (n &key (k nil supplied-p))
  (check-type n (integer 2 16))
  (flet ((make-dash-pattern (index)
           (let* ((known (aref $contrasting-dash-patterns index))
                  (pattern (make-array (length known))))
             (loop for i from 0 below (length known) do
               ;; Scale the source, not the uninitialized destination.
               (setf (aref pattern i) (* (aref known i) $dash-pattern-grain-size)))
             pattern)))
    (cond ((not supplied-p)
           (let ((patterns (make-array n)))
             (loop for i from 0 below n do
               (setf (aref patterns i) (make-dash-pattern i)))
             patterns))
          (t
           (assert (and (integerp k) (<= 0 k) (< k n)) (k)
             "The index ~D must be smaller than the count ~D" k n)
           (make-dash-pattern k)))))

(defgeneric contrasting-dash-patterns-limit (port))
(defmethod contrasting-dash-patterns-limit
    (_port)
  (declare (ignore _port))
  16)
