;;; Module:       life
;;; Author:       Carl Gay
;;; Synopsis:     The game of Life
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;
; On-screen pattern editing + event handling
;

; The <life-sheet> class supports double-buffering, and on-screen
; pattern editing.
(defclass <life-sheet> (<drawing-pane>) ((dylan-slot
  ; These slots are used to implement the on-screen pattern editing.
  slot saved-row :: <integer> = -1) (dylan-slot
  slot saved-col :: <integer> = -1) (dylan-slot
  slot saved-val :: <integer> = set-modified (set-alive (0 , nil) , nil))))


; This is called when the window becomes (partially) unobscured.
; Copy the contents of the offscreen-buffer onto the screen.
(defmethod handle-repaint
    ((sheet <life-sheet>) (medium <medium>) (region <region>))
 (declare (dylan-results))
  (display-board (sheet-frame sheet)))


(defmethod handler-helper               ; get it?
    ((sheet <life-sheet>) (x <integer>) (y <integer>)
     (dragging? <boolean>))
 (declare (dylan-results))
  (let ((frame (sheet-frame sheet))))
  (ensure-board frame)
  (let ((board (current-board frame))))
  (let ((rows (board-rows board))))    ;dimension(board, 0);
  (let ((cols (board-columns board)))) ;dimension(board, 1);
  ; Convert from sheet coordinates to an index into the board array.
  ; This works for both rows and columns since the board is aligned
  ; to the upper-left corner of the sheet.
  (local (local-method coord-to-index ((n <integer>))
          (floor/ n (cell-size frame))))
  (let ((row (coord-to-index y))))
  (let ((col (coord-to-index x))))
  (cond ((and (and (and (>= row 0) (< row rows)) (>= col 0)) (< col cols))
    (let ((old-val (get-cell board row col))) (declare (dylan-type old-val <integer>)))
    (let ((was-alive? (alive? old-val))) (declare (dylan-type was-alive? <boolean>)))
    (let ((val (cond (dragging?
                (saved-val sheet))
              (t
                (cond (was-alive?
                  (set-alive 0 nil))
                (t
                  (set-alive 0 t))))))))
    (cond ((or (or (not dragging?)
          (not (eq saved-row row)))
          (not (eq saved-col col)))
      (set-cell board val row col)
      (cond ((not (eq (alive? val) (alive? old-val)))
        (setf (live-cell-count frame)
          (+ (live-cell-count frame) (cond (was-alive? -1) (t 1))))))
      (display-live-cell-count frame)
      (display-one-cell frame sheet row col)
      (setf (saved-row sheet) row)
      (setf (saved-col sheet) col)
      (setf (saved-val sheet) val))))))


(defmethod handle-button-event
    ((sheet <life-sheet>) (event <button-press-event>) (b (eql $left-button)))
 (declare (dylan-results))
  ; Only allow pattern editing while the display-thread is stopped.
  (cond ((eq (command (sheet-frame sheet)) :|stop|)
    (handler-helper sheet (event-x event) (event-y event) nil)
    (clear-status-bar (sheet-frame sheet)))))


(defmethod handle-button-event
    ((sheet <life-sheet>) (event <pointer-drag-event>) (b (eql $left-button)))
 (declare (dylan-results))
  ; Only allow pattern editing while the display-thread is stopped.
  (cond ((eq (command (sheet-frame sheet)) :|stop|)
    (handler-helper sheet (event-x event) (event-y event) t))))
