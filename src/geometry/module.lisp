;;; Module:       Dylan-User
;;; Synopsis:     DUIM geometry
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(publish-interface
 '(; Coordinates
   +largest-coordinate+
   +smallest-coordinate+
   do-coordinates
   do-endpoint-coordinates
   fix-coordinate

   ; Boxes
   bounding-box
   bounding-box-p
   box-edges set-box-edges
   box-position set-box-position
   box-size set-box-size
   box-left
   box-top
   box-right
   box-bottom
   box-width
   box-height
   make-bounding-box

   ; Simple regions
   +everywhere+
   +nowhere+
   area
   path
   point
   region-set
   region
   standard-point
   area-p
   do-regions
   make-point
   path-p
   point-position
   point-x
   point-y
   point-p
   region-contains-position-p
   region-contains-region-p
   region-difference
   region-empty-p
   region-equal
   region-intersection
   region-intersects-region-p
   region-set-function
   region-set-regions
   region-set-p
   region-union
   region-p
   transform-region
   untransform-region

   ; Transforms
   +identity-transform+
   singular-transform
   transform-error
   transform
   compose-rotation-with-transform
   compose-scaling-with-transform
   compose-transform-with-rotation
   compose-transform-with-scaling
   compose-transform-with-translation
   compose-transforms
   compose-translation-with-transform
   even-scaling-transform-p
   identity-transform-p
   invert-transform
   invertible-transform-p
   make-reflection-transform make-reflection-transform*
   make-rotation-transform make-rotation-transform*
   make-scaling-transform make-scaling-transform*
   make-transform
   make-translation-transform
   rectilinear-transform-p
   reflection-transform-p
   rigid-transform-p
   scaling-transform-p
   transform-angles
   transform-box
   transform-coordinates!
   transform-coordinate-sequence
   transform-distance
   transform-distances!
   transform-equal
   transform-position
   transform-p
   translation-transform-p
   untransform-angles
   untransform-box
   untransform-distance
   untransform-position)
 :cluim :cluim.geometry :cluim.geometry-internals)

(publish-interface
        '(; Coordinates
          convert-to-device-coordinates!
          convert-to-device-distances!
          fix-box
          fix-coordinates!
          spread-point-sequence
          translate-coordinates!
          translate-coordinate-sequence!
          with-device-coordinates
          with-device-distances

          ; Boxes
          general-box
          simple-box
          box-center box-center*
          box-invalidated-p
          invalidate-box!
          box-edges-equal
          box-position-difference
          box-positions-equal
          box-sizes-equal
          position-difference
          shift-box-position

          ; LTRBs
          ltrb-contains-ltrb-p
          ltrb-contains-position-p
          ltrb-difference
          ltrb-equals-ltrb-p
          ltrb-intersection
          ltrb-intersects-ltrb-p
          ltrb-size-equal-p
          ltrb-union
          ltrb-well-formed-p

          ; Random geometry hacking
          radians->degrees
          degrees->radians
          position-close-to-line-p
          position-inside-polygon-p
          position-inside-ellipse-p
          position-on-thick-ellipse-p
          singular-value-decomposition-2x2
          coordinate-sequence-box
          elliptical-arc-box
          angle-between-angles-p

          ; Simple regions
          everywhere
          nowhere
          region-difference
          region-intersection
          region-union
          everywhere-p
          point-x
          point-y
          transform-region!
          untransform-region!

          ; Transforms
          integer-translation-transform
          float-translation-transform
          identity-transform
          translation-transform
          transform-components

          ; Mutable translation transforms
          mutable-translation-transform
          compose-transform-into!
          compose-translation-into!
          make-translation-transform-into!)
 :cluim.internals :cluim.geometry-internals)
