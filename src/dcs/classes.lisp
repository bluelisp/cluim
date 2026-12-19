;;; Module:       duim-dcs-internals
;;; Synopsis:     DUIM display device contexts
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

;/ Drawing context protocol classes

(defclass ink () ())
(defun ink-p (object) (typep object 'ink))

(defclass color (ink) ())
(defun color-p (object) (typep object 'color))

; Subclasses might be <gif-image>, <xbm-image>, and so forth
(defclass image (ink) ())
(defun image-p (object) (typep object 'image))

(defclass palette () ())
(defun palette-p (object) (typep object 'palette))

(defclass pen () ())
(defun pen-p (object) (typep object 'pen))

(defclass brush () ())
(defun brush-p (object) (typep object 'brush))

(defclass text-style () ())
(defun text-style-p (object) (typep object 'text-style))
