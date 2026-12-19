;;; Module:       duim-dcs-internals
;;; Synopsis:     DUIM display device contexts
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

;/ Style descriptors

(defgeneric default-foreground (object))
(defgeneric (setf default-foreground) (ink object))

(defgeneric default-background (object))
(defgeneric (setf default-background) (ink object))

(defgeneric default-text-style (object))
(defgeneric (setf default-text-style) (text-style object))


(defclass style-descriptor ()
  ; Default these to #f so that the port can fill them in appropriately
  ((foreground :accessor default-foreground :initform nil :initarg :foreground)
   (background :accessor default-background :initform nil :initarg :background)
   (text-style :accessor default-text-style :initform nil :initarg :text-style)))

(defun make-style-descriptor (&key foreground background text-style)
  (make-instance 'style-descriptor :foreground foreground :background background
                                   :text-style text-style))
