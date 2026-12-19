;;; Module:       life
;;; Author:       Carl Gay
;;; Synopsis:     The game of Life
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.life)

; On-screen pattern editing + event handling

; The <life-sheet> class supports double-buffering, and on-screen
; pattern editing.
(defclass life-sheet (drawing-pane)
  ((saved-row :initform nil :accessor saved-row)
   (saved-column :initform nil :accessor saved-column)
   (saved-value :initform nil :accessor saved-value)))

; This is called when the window becomes (partially) unobscured.
; Barium provides the offscreen canvas used for repainting.
(defmethod paint-sheet ((sheet life-sheet) (medium medium) region)
  (declare (ignore region))
  (display-board (sheet-frame sheet) medium))


(defun handler-helper                    ; get it?
    (sheet x y dragging-p)
  (let* ((frame (sheet-frame sheet))
         (board (ensure-board frame))
         ;; Convert sheet coordinates to board indices from the upper left.
         (row (floor y (cell-size frame)))
         (column (floor x (cell-size frame))))
    (when (and (<= 0 row (1- (board-rows board)))
               (<= 0 column (1- (board-columns board)))
               (or (not dragging-p) (saved-value sheet))
               (or (not dragging-p)
                   (not (and (eql (saved-row sheet) row) (eql (saved-column sheet) column)))))
      (let* ((old (get-cell board row column))
             (value (if dragging-p (saved-value sheet)
                        (set-alive 0 (not (alive-p old))))))
        (set-cell board value row column)
        (unless (eql (alive-p old) (alive-p value))
          (update-live-cell-count frame (if (alive-p value) 1 -1)))
        (setf (saved-row sheet) row (saved-column sheet) column (saved-value sheet) value)
        (repaint sheet)
        t))))

(defmethod handle-event ((sheet life-sheet) (event button-press-event))
  ;; Only allow pattern editing while the simulation is stopped.
  (when (and (= (cluim::button-mask (event-button event)) +left-button+)
             (not (logic-timer (sheet-frame sheet))))
    (handler-helper sheet (event-x event) (event-y event) nil)
    (clear-status-bar (sheet-frame sheet))
    t))

(defmethod handle-event ((sheet life-sheet) (event pointer-drag-event))
  (when (not (logic-timer (sheet-frame sheet)))
    (handler-helper sheet (event-x event) (event-y event) t)))

(defmethod handle-event ((sheet life-sheet) (event button-release-event))
  (when (= (cluim::button-mask (event-button event)) +left-button+)
    (setf (saved-value sheet) nil)
    t))
