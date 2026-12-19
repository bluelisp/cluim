;;; Module:       life
;;; Author:       Carl Gay
;;; Synopsis:     The game of Life
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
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
(defmethod do-n-generations
    ((generations <integer>) (board <board>) (buffer-board <board>)
     &key cell-displayer)
 (declare (dylan-results (new-current <board>) (cell-delta <integer>) (any-alive? <boolean>)
     (any-changed? <boolean>)))
  (let ((rows (board-rows board))) (declare (dylan-type rows <integer>)))
  (let ((cols (board-columns board))) (declare (dylan-type cols <integer>)))
  (let ((max-row (- rows 1))) (declare (dylan-type max-row <integer>)))
  (let ((max-col (- cols 1))) (declare (dylan-type max-col <integer>)))
  (let ((any-changed? nil)) (declare (dylan-type any-changed? <boolean>)))
  (let ((cell-count-delta 0)) (declare (dylan-type cell-count-delta <integer>)))
  (let ((any-alive? nil)) (declare (dylan-type any-alive? <boolean>)))
  (local
    (local-method index ((index <integer>) (max <integer>)) (declare (dylan-results (index <integer>)))
      (cond ((< index 0) max) ((> index max) 0) (t index)))
    (local-method get-neighbors ((r <integer>) (c <integer>) (old-vec <intvector>))
     (declare (dylan-results (index <integer>)))
      (let ((top (index (- r 1) max-row))))
      (let ((bot (index (+ r 1) max-row))))
      (let ((left (index (- c 1) max-col))))
      (let ((right (index (+ c 1) max-col))))
      (let ((bot*cols (* bot cols))))
      (let ((top*cols (* top cols))))
      (+ (+ (+ (+ (+ (+ (+ (cond ((alive? (aref old-vec (+ top*cols left))) 1) (t 0))
        (cond ((alive? (aref old-vec (+ top*cols c))) 1) (t 0)))
        (cond ((alive? (aref old-vec (+ top*cols right))) 1) (t 0)))
        (cond ((alive? (aref old-vec (+ (* r cols) left))) 1) (t 0)))
        (cond ((alive? (aref old-vec (+ (* r cols) right))) 1) (t 0)))
        (cond ((alive? (aref old-vec (+ bot*cols left))) 1) (t 0)))
        (cond ((alive? (aref old-vec (+ bot*cols c))) 1) (t 0)))
        (cond ((alive? (aref old-vec (+ bot*cols right))) 1) (t 0))))
    (local-method update ((row <integer>) (col <integer>) new-value (new-vec <intvector>))
     (declare (dylan-results))
      (setf (aref new-vec (+ (* row cols) col)) new-value)
      (setf any-changed? t)
      (setf cell-count-delta (+ cell-count-delta (cond ((alive? new-value) 1) (t -1))))
      (cond (cell-displayer
        (cell-displayer row col new-value)))))
  (loop while (> generations 0) do
    (let ((old-vec (board-contents board))) (declare (dylan-type old-vec <intvector>)))
    (let ((new-vec (board-contents buffer-board))) (declare (dylan-type new-vec <intvector>)))
    (let ((dead+mod (set-modified (set-alive 0 nil) t))))
    (let ((alive+mod (set-modified (set-alive 0 t) t))))
    (with-lock $board-lock
      ; For each cell in the array, implement the Life rules
      ; and store the result in the new array.
      (loop for row :: <integer> from 0 below rows do
        (loop for col :: <integer> from 0 below cols do
          (let ((neighbors (get-neighbors row col old-vec))) (declare (dylan-type neighbors <integer>)))
          (let ((old-val (aref old-vec (+ (* row cols) col)))))
          (cond ((alive? old-val)
            (cond ((or (< neighbors 2) (> neighbors 3))
              (update row col dead+mod new-vec))
            (t
              (setf (aref ; Just copy the cell over.  No need to mark it modified.
              new-vec (+ (* row cols) col)) old-val)
              (setf any-alive? t))))
          (t
            (cond ((eq neighbors 3)
              (update row col alive+mod new-vec)
              (setf any-alive? t))
            (t
              (setf (aref new-vec (+ (* row cols) col)) old-val))  ; just copy over
            ))))))
    (setf generations (- generations 1))
    (let ((temp board)))                (setf ; swap(board, buffer-board)
    board buffer-board)
    (setf buffer-board temp))
  (values board cell-count-delta any-alive? any-changed?))
