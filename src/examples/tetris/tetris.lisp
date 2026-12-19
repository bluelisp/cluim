;;; Module:       tetris
;;; Synopsis:     DUIM implementation of the game Tetris
;;; Author:       Richard Tucker
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.tetris)

; this is the main body of the program

; The tick loop sends one tick at a time. The interval between ticks
; is board.speed. Scheduling the next tick after completing the current
; one prevents a backlog when the frame thread is busy.
(defun start-tick-timer (frame)
  (unless (or (tick-timer frame) (finished-p (game frame)))
    (setf (tick-timer frame)
          (call-after-port-delay (frame-port frame) (tick-interval (game frame))
                                 (lambda ()
                                   (setf (tick-timer frame) nil)
                                   (act (game-pane frame) :tick)
                                   (start-tick-timer frame))))))

(defmethod handle-event ((frame game-frame) (event cluim::frame-mapped-event))
  (declare (ignore event))
  (start-tick-timer frame))

(defmethod cluim::note-frame-unmapped :before (manager (frame game-frame))
  (declare (ignore manager))
  (when (tick-timer frame)
    (funcall (tick-timer frame))
    (setf (tick-timer frame) nil)))

(defun main (&key port)
  ; create a game of tetris
  (let* ((board (make-instance 'board :width 10 :height 30))
         ; and a frame to display it
         (frame (make-instance 'game-frame :game board)))
    (if port (start-frame frame :port port) (start-frame frame))
    frame))

;; Invoke MAIN explicitly from the launcher or REPL.
