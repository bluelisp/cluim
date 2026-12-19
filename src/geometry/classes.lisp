;;; Module:       duim-geometry-internals
;;; Synopsis:     DUIM geometry
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Basic protocol classes

(in-package #:cluim)

(export '(region region-set point path area transform bounding-box))


;/ Regions

(defclass region () ())

(defclass region-set (region) ())


;/ Points, paths, and areas

(defclass point (region) ())

(defclass path (region) ())

(defclass area (region) ())


;/ Transforms

(defclass transform () ()
  (:documentation "Affine transformation. Subclasses need only implement TRANSFORM-COMPONENTS."))


;/ Bounding boxes

; Note well that bounding boxes are not the same thing as rectangles!
(defclass box-region (region) ())

(defclass bounding-box (box-region) ())
