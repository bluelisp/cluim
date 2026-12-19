;;; Module:       life
;;; Author:       Carl Gay
;;; Synopsis:     The game of Life
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.life)

; -------------------------------------
; Game logic
; -------------------------------------

; Do-n-generations is called by the Life application to update the
; state of the life "world".  This is about the most naive
; implementation possible.  It simply uses a big array to represent
; the life world and traverses the entire array each time it is
; called.  As it traverses the array it updates a second copy of the
; array with the new state of the world.  The two arrays are then
; swapped and the process starts over again.

; Parameters:
;   n: the number of generations to run.
;   board: an array containing the current state of the world.
;   buffer-board: an array that contain the state of the world upon exit.
;   cell-displayer: a function that can be used to display a life cell.
(defun do-n-generations (generations board buffer-board &key cell-displayer)
  (with-board-size (board rows columns)
    (let ((changed-p nil)
          (cell-count-delta 0)
          (any-alive-p (some #'alive-p (board-contents board))))
      (flet ((neighbors (row column)
               (loop for dy from -1 to 1
                     sum (loop for dx from -1 to 1
                               count (and (or (/= dx 0) (/= dy 0))
                                          (alive-p (get-cell board (mod (+ row dy) rows)
                                                             (mod (+ column dx) columns))))))))
        (dotimes (generation generations)
          (setf any-alive-p nil)
          ; For each cell in the array, implement the Life rules
          ; and store the result in the new array.
          (dotimes (row rows)
            (dotimes (column columns)
              (let* ((was-alive-p (alive-p (get-cell board row column)))
                     (count (neighbors row column))
                     (alive-p (or (= count 3) (and was-alive-p (= count 2))))
                     (modified-p (not (eql was-alive-p alive-p)))
                     (value (set-modified (set-alive 0 alive-p) modified-p)))
                (set-cell buffer-board value row column)
                (when alive-p (setf any-alive-p t))
                (when modified-p
                  (setf changed-p t)
                  (incf cell-count-delta (if alive-p 1 -1))
                  (when cell-displayer (funcall cell-displayer row column value))))))
          (rotatef board buffer-board)))
      (values board cell-count-delta any-alive-p changed-p buffer-board))))
