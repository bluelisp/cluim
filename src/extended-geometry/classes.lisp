;;; Module:       duim-extended-geometry-internals
;;; Synopsis:     DUIM extended geometry
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Extended region protocol classes

(in-package #:cluim)

(defclass polyline (path) ())

(defclass polygon (area) ())

(defclass line (path) ())

;; RECTANGLE is already an AREA in geometry: box arithmetic needs it
;; before extended geometry loads. RECTANGLES adds its standard subclass.

(defclass elliptical-arc (path) ())

(defclass ellipse (area) ())
