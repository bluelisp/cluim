;;; Module:       life
;;; Author:       Carl Gay
;;; Synopsis:     The game of Life
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;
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

(defmethod life-logic-loop ((frame <life-frame>)) (declare (dylan-results))
  (ensure-board frame)
  (loop while (not (eq (command frame) :|exit|)) do
    (block
      ; Note that this lock isn't strictly necessary from a resource-sharing
      ; point of view.  It is simply using the notification facility to get
      ; the equivalent of wait-with-timeout so that we don't spin while waiting
      ; for frame.command to change from #"stop" to something else.  The thread
      ; scheduler can do a better job of it than we can.  Note that the call
      ; to wait-for atomically releases the lock frame.lock and starts blocking,
      ; waiting for another thread to release the notification.
      (with-lock (lock frame)
        (cond ((eq (command frame) :|stop|)
          (wait-for (user-input-received frame)))))
      (cond ((not (eq (command frame) :|exit|))
        (clear-status-bar frame)))
      (loop while (eq (command frame) :|run|) do
        (with-sheet-medium (equal medium (display-sheet frame))
          (let ((new-board nil)))
          (let ((cell-delta 0)) (declare (dylan-type cell-delta <integer>)))
          (let ((alive? nil)))
          (let ((any-changed? nil)))
          (multiple-value-bind ((sec <integer>) (usec <integer>)) (timing
                ; need multiple-value-setq...
                (multiple-value-bind (a b c d) (do-n-generations (step-size frame)
                                                    (current-board frame)
                                                    (buffer-board frame)))
                (setf new-board a) (setf cell-delta b) (setf alive? c)
                (setf any-changed? d)))
          (update-time frame sec usec)
          (update-live-cell-count frame cell-delta)

          ; new-board contains the new current board.  swap if necessary.
          (cond ((not (eq new-board (current-board frame)))
            (setf (buffer-board frame) (current-board frame))
            (setf (current-board frame) new-board)))
          (call-in-frame frame display-changed-cells frame (current-board frame))
          ; Wait for the redisplay to complete before letting this thread
          ; continue, else it may be possible for this thread to swamp the
          ; main thread with events, making it hard for the user to interact
          ; with the application (e.g., click the Stop button).
          (with-lock (lock frame)
            (wait-for (display-done frame)))
          (setf (current-generation frame) (+ (current-generation frame) (step-size frame)))
          (display-current-generation frame)
          (setf (generations-to-go frame) (- (generations-to-go frame) 1))
          (cond ((eq (generations-to-go frame) 0)
            (setf (command frame) :|stop|)))
          (cond ((sleep-interval frame)
            (sleep (sleep-interval frame))))
          (cond ((not alive?)
            (format-to-status-bar frame "They're dead, Jim.")  (setf (command ; humor
            frame) :|stop|))
          ((not any-changed?)
            (format-to-status-bar frame "Stasis reached.")
            (setf (command frame) :|stop|)))
          (funcall ; Both X and Windows buffer drawing requests.  This forces them
          ; to be drawn immediately.  (Once per generation seems enough.)
          force-display (port medium))))
    (dylan-exception <abort>
      (setf (command ; handle abort restarts by stoping the display loop
      frame) :|stop|)))))

(defconstant $colors (vector $red $blue $green $yellow $cyan $magenta $black) (declare (dylan-type $colors <simple-object-vector>)))

(defparameter *color-index* 0 (declare (dylan-type *color-index* <integer>)))

(defmethod current-color ((frame <life-frame>)) (declare (dylan-results (color <color>)))
  (or (cell-color frame)
  (progn
      (setf *color-index* (modulo (+ *color-index* 1) (size $colors)))
      (element $colors *color-index*))))

; Display a single cell in the life world.
(defmethod display-one-cell ((frame <life-frame>) (sheet <life-sheet>)
                                (row <integer>) (col <integer>)
                                &key value)
 (declare (dylan-results))
  (with-sheet-medium (equal medium sheet)
    (display-one-cell frame medium row col :value value)))

(defmethod display-one-cell ((frame <life-frame>) (medium <medium>)
                                (row <integer>) (col <integer>)
                                &key value)
 (declare (dylan-results))
  (setf value (or value (get-cell (current-board frame) row col)))
  (with-drawing-options medium
                        :brush (cond ((alive? value)
                                 (current-color frame))
                               (t
                                 $background))
    (let ((cell-size (cell-size frame))))
    (let ((x1 (* col cell-size))))
    (let ((y1 (* row cell-size))))
    (draw-rectangle medium x1 y1 (- (+ x1 cell-size) 1) (- (+ y1 cell-size) 1))))

; Display the entire life grid.  It's faster to clear it first
; and then only draw the live cells than to draw dead cells too.
(defmethod display-board ((frame <life-frame>)) (declare (dylan-results))
  (funcall ;ensure-board(frame);
  clear-display-sheet frame)
  (let ((sheet (display-sheet frame))))
  (let ((board (current-board frame))))
  (with-sheet-medium (equal medium sheet)
    (loop for row :: <integer> from 0 below board-rows (board) do
      (loop for col :: <integer> from 0 below board-columns (board) do
        (let ((cell (get-cell board row col))))
        (cond ((alive? cell)
          (display-one-cell frame medium row col :value cell)))))))

; Display only those cells that have been modified.
; Assume the board is initialized.
; Try to be fast.
; This method is called in the main thread UI thread.
(defmethod display-changed-cells ((frame <life-frame>) (board <board>)) (declare (dylan-results))
  (let ((v (board-contents board))) (declare (dylan-type v <intvector>)))
  (let ((cell-size (cell-size frame))))
  (let ((cols (board-columns board))))
  (with-sheet-medium (equal medium (display-sheet frame))
    (with-lock $board-lock
      (loop for row :: <integer> from 0 below board-rows (board) do
        (loop for col :: <integer> from 0 below cols do
          (let ((cell (aref v (+ (* row cols) col)))))
          (cond ((modified? cell)
            (with-drawing-options medium :brush (cond ((alive? cell)
                                                   (current-color frame))
                                                 (t
                                                   $background))
              (let ((x1 (* col cell-size))))
              (let ((y1 (* row cell-size))))
              (draw-rectangle medium x1 y1 (- (+ x1 cell-size) 1) (- (+ y1 cell-size) 1)))
            (setf (aref v (+ (* row cols) col)) (set-modified cell nil))))))))
  (with-lock (lock frame)
    (release (display-done frame))))


; This is called by various commands to make sure that the board
; array has been created (at least), if not initialized with a pattern.
(defmethod ensure-board ((frame <life-frame>) &key force-init? pattern)
  (multiple-value-bind (left top right bottom) (sheet-edges (display-sheet frame)))
  ; Setup the board to be the right size to fit in the display sheet.
  (let ((cols (floor/ (- right left) (cell-size frame)))) (declare (dylan-type cols <integer>)))
  (let ((rows (floor/ (- bottom top) (cell-size frame)))) (declare (dylan-type rows <integer>)))
  (cond ((or (not (eq (board-rows (current-board frame)) rows))
      (not (eq (board-columns (current-board frame)) cols)))
    (setf (current-board frame) (make <board> :rows rows :columns cols))
    (setf (buffer-board frame) (make <board> :rows rows :columns cols))
    (initialize-game frame :pattern pattern))
  ((or force-init? pattern)
    (initialize-game frame :pattern pattern))))

(defmethod clear-display-sheet ((frame <life-frame>)) (declare (dylan-modifiers inline)) (declare (dylan-results))
  (clear-box* (display-sheet frame) $everywhere))
