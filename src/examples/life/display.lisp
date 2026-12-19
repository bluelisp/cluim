;;; Module:       life
;;; Author:       Carl Gay
;;; Synopsis:     The game of Life
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.life)

; This is the top-level loop of the thread that computes the next
; generation of the life world.  It calls do-n-generations to get
; the new world and then sends an event to the main event loop
; (via call-in-frame) telling it to do redisplay.  This is necessary
; because only the thread that created a window is allowed to draw
; on that window.
;
; This thread also watches frame.command to see whether the user
; has clicked on Start, Stop, Step, etc.
;
;; In CL the timer callback runs one generation on the port thread. This
;; keeps the board edit, generation swap and redisplay on the same thread.
(defun life-logic-loop (frame)
  (let ((board (ensure-board frame))
        (start (get-internal-real-time)))
    (multiple-value-bind (next delta live-p changed-p buffer)
        (do-n-generations 1 board (buffer-board frame))
      (update-time frame (- (get-internal-real-time) start))
      (setf (current-board frame) next (buffer-board frame) buffer)
      (incf (current-generation frame))
      (incf (live-cell-count frame) delta)
      (display-all frame)
      (when (or (not live-p) (not changed-p))
        (format-to-status-bar frame "~A" (if live-p "Stable pattern" "No live cells")))
      (and live-p changed-p))))

(defparameter *colors* (vector +red+ +blue+ +green+ +yellow+ +cyan+ +magenta+ +black+))

(defun current-color (frame)
  (or (cell-color frame) (aref *colors* (mod (current-generation frame) (length *colors*)))))

; Display a single cell in the life world.
(defun display-one-cell (frame medium row column color)
  (let* ((size (cell-size frame))
         (x (* column size))
         (y (* row size)))
    (draw-rectangle medium x y (+ x (1- size)) (+ y (1- size)) :filled t :color color)))

; Display the entire life grid.  It's faster to clear it first
; and then only draw the live cells than to draw dead cells too.
(defun display-board (frame medium)
  (when (and frame (current-board frame))
    (let ((board (current-board frame))
          (color (current-color frame)))
      (with-board-size (board rows columns)
        (dotimes (row rows)
          (dotimes (column columns)
            (when (alive-p (get-cell board row column))
              (display-one-cell frame medium row column color))))))))

; This is called by various commands to make sure that the board
; array has been created (at least), if not initialized with a pattern.
(defun ensure-board (frame &key force-init-p pattern)
  (unless (current-board frame)
    (multiple-value-bind (width height) (sheet-size (display-sheet frame))
      (let ((rows (max 1 (floor (if (plusp height) height 400) (cell-size frame))))
            (columns (max 1 (floor (if (plusp width) width 540) (cell-size frame)))))
        (setf (current-board frame) (make-instance 'board :rows rows :columns columns)
              (buffer-board frame) (make-instance 'board :rows rows :columns columns)))))
  (when force-init-p
    (initialize-game frame pattern))
  (current-board frame))
