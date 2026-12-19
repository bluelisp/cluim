;;; Module:       Dylan-User
;;; Synopsis:     DUIM extended geometry
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(publish-interface
 '(
  ; Complex transforms
  reflection-underspecified
  transform-underspecified
  make-3-point-transform make-3-point-transform*

  ; Complex regions
  ellipse
  elliptical-arc
  line
  polygon
  polyline
  rectangle
  do-polygon-coordinates
  do-polygon-segments
  ellipse-center-position
  ellipse-center-point
  ellipse-end-angle
  ellipse-radii
  ellipse-start-angle
  ellipse-p
  elliptical-arc-p
  line-end-position
  line-end-point
  line-start-position
  line-start-point
  line-p
  make-ellipse make-ellipse*
  make-elliptical-arc make-elliptical-arc*
  make-line make-line*
  make-polygon make-polygon*
  make-polyline make-polyline*
  make-rectangle make-rectangle*
  polygon-coordinates
  polygon-points
  polygon-p
  polyline-closed-p
  polyline-p
  rectangle-edges
  rectangle-height
  rectangle-max-point
  rectangle-max-position
  rectangle-min-point
  rectangle-min-position
  rectangle-size
  rectangle-width
  rectangle-p

  ; Region-based graphics
  draw-design)
 :cluim :cluim.extended-geometry :cluim.extended-geometry-internals)

(publish-interface
 '(
  ; Complex transforms
  general-transform

  ; Complex regions
  standard-ellipse
  standard-elliptical-arc
  standard-line
  standard-polygon
  standard-polyline
  standard-rectangle)
 :cluim.internals :cluim.extended-geometry-internals)
