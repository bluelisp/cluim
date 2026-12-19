;;; Module:       duim-examples
;;; Author:       Andy Armstrong, Scott McKay
;;; Synopsis:     DUIM example code
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.examples)

;/ Group box handling

(define-frame group-box-frame (simple-frame)
  (:pane (first-layout frame)
    (vertically (:spacing 4)
      (labelling ("Color Type:")
        (make-instance 'check-box-pane :items #("Color" "Monochrome")))
      (labelling ("Color:")
        (make-instance 'check-box-pane :items #("Red" "Green" "Blue")))))
  (:pane (second-layout frame)
    (labelling ("Text:")
      (make-instance 'text-field)))
  (:pane (main-layout frame)
    (vertically (:spacing 5)
      (grouping ("Colors:") (first-layout frame))
      (grouping ("Text:")   (second-layout frame))))
  (:layout (frame) (main-layout frame)))

(install-example 'group-box-frame "Group Boxes")
