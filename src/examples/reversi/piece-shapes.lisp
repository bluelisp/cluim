;;; Module:       reversi
;;; Author:       Jonathon Lee
;;; Synopsis:     Reversi game extensions (1)
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.reversi)

; this file contains the first incremental change to the reversi example.
; It adds the functionality that allows the user to change the shape of the
; players pieces.

(defgeneric draw-piece (square medium shape))

(defmethod draw-piece ((square reversi-square) (medium medium) (shape (eql :circle)))
  (multiple-value-bind (cx cy xr yr color) (square-geometry square)
    (with-drawing-options (medium :brush color)
      (draw-ellipse medium cx cy xr 0 0 yr :filled t))))

(defmethod draw-piece ((square reversi-square) (medium medium) (shape (eql :square)))
  (multiple-value-bind (cx cy xr yr color) (square-geometry square)
    (draw-rectangle medium (- cx xr) (- cy yr) (+ cx xr) (+ cy yr) :color color :filled t)))

(defmethod draw-piece ((square reversi-square) (medium medium) (shape (eql :triangle)))
  (multiple-value-bind (cx cy xr yr color) (square-geometry square)
    (draw-triangle medium (- cx xr) (+ cy yr) (+ cx xr) (+ cy yr) cx (- cy yr)
                   :color color :filled t)))

(defun set-shape (frame shape)
  (setf (reversi-piece-shape frame) shape)
  (update-reversi-frame frame))
