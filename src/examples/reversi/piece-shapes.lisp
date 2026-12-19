;;; Module:       reversi
;;; Author:       Jonathon Lee
;;; Synopsis:     Reversi game extensions (1)
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(setf ; this file contains the first incremental change to the reversi example.
; It adds the functionality that allows the user to change the shape of the
; players pieces.

*changed?* t)


(defmethod draw-piece
    ((sheet <reversi-square>) (medium <medium>) (shape (eql :|circle|))) (declare (dylan-results))
  (when (square-piece sheet)
    (multiple-value-bind (cx cy xr yr color) (square-geometry sheet))
    (with-drawing-options medium :brush color
      (draw-ellipse medium
                   cx cy xr 0 0 yr
                   :filled? t))))

(defmethod draw-piece
    ((sheet <reversi-square>) (medium <medium>) (shape (eql :|square|))) (declare (dylan-results))
  (when (square-piece sheet)
    (multiple-value-bind (cx cy xr yr color) (square-geometry sheet))
    (with-drawing-options medium :brush color
      (draw-rectangle medium
                     (- cx xr) (- cy yr) (+ cx xr) (+ cy yr)
                     :filled? t))))

(defmethod draw-piece
    ((sheet <reversi-square>) (medium <medium>) (shape (eql :|triangle|))) (declare (dylan-results))
  (when (square-piece sheet)
    (multiple-value-bind (cx cy xr yr color) (square-geometry sheet))
    (with-drawing-options medium :brush color
      (draw-triangle medium
                    (- cx xr) (+ cy yr)
                    (+ cx xr) (+ cy yr)
                    cx (- cy yr)
                    :filled? t))))


(defmethod set-shape
    ((frame <reversi-frame>) new-shape) (declare (dylan-results))
  (let ((game (reversi-frame-game frame))))
  (setf *reversi-piece-shape* new-shape)
  (repaint-sheet (reversi-frame-table-pane frame) $everywhere))
