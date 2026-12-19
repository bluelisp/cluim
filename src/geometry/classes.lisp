;;; Module:       duim-geometry-internals
;;; Synopsis:     DUIM geometry
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Basic protocol classes


;/ Regions

(define-protocol-class region <object>)

(define-protocol-class region-set <region>)


;/ Points, paths, and areas

(define-protocol-class point <region>)

(define-protocol-class path <region>)

(define-protocol-class area <region>)


;/ Transforms

(define-protocol-class transform <object>)


;/ Bounding boxes

; Note well that bounding boxes are not the same thing as rectangles!
(define-protocol-class bounding-box <region>)
