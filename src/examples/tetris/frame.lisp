;;; Module:       tetris
;;; Synopsis:     DUIM implementation of the game Tetris
;;; Author:       Richard Tucker
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.tetris)

; This file defines the user interface for the game of tetris.

; A game-pane is a rectangular pane displaying the game board.
; cell-size    the size of each board square
; game         the tetris game associated with this pane

(defclass game-pane (drawing-pane)
  ((cell-size :initarg :cell-size :reader cell-size)
   (game :initarg :game :reader game))
  (:default-initargs :accepts-focus-p t))

; The width and height of the game-pane can only be calculated
; once we know both the cell-size and the dimensions of the
; game board.

(defun make-game-pane (&key cell-size game)
  (make-instance 'game-pane :cell-size cell-size :game game
                 :width (* (width game) cell-size) :height (* (height game) cell-size)))

; Make a button with a specified label that, when pressed, sends a
; specified action to the game-pane.

(defun make-action-button (frame action label)
  (make-instance 'push-button :label label :width 52 :accepts-focus-p nil
                 :activate-callback (lambda (button)
                                      (declare (ignore button))
                                      (act (game-pane frame) action))))

; The frame for a game of tetris contains:
; - File and Help menu
; - Action buttons for the player actions
; - A <game-pane> to display the board
; - A status bar to display the score
; and it has the following slots:
; game            the associated game of tetris
; cell-size       (as for <game-pane>)
;; The CL port keeps one pending tick on the event loop.

(define-frame game-frame (simple-frame)
  (game :initarg :game :reader game)
  (cell-size :initarg :cell-size :initform 16 :reader cell-size)
  (tick-timer :initform nil :accessor tick-timer)
  (:pane (exit-button frame)
    (make-instance 'push-menu-button :label "E&xit"
                   :accelerator '(:alt :f4)
                   :activate-callback (lambda (button) (declare (ignore button)) (exit-frame frame))))
  (:pane (controls frame)
    (make-instance 'row-layout :spacing 2
                   :children (list (make-action-button frame :left "L")
                                   (make-action-button frame :turn "T")
                                   (make-action-button frame :right "R")
                                   (make-action-button frame :drop "Drop"))))
  (:pane (game-pane frame)
    (make-game-pane :cell-size (cell-size frame) :game (game frame)))
  (:pane (status frame)
    (make-instance 'label :label "Score: 0"))
  (:pane (main-layout frame)
    (make-instance 'column-layout :spacing 2 :x-alignment :center
                   :children (list (controls frame) (game-pane frame) (status frame))))
  (:menu-bar (frame)
    (make-instance 'menu-bar
                   :children
                   (vector (make-instance 'menu :label "&File"
                                          :children (vector (make-instance 'menu-button :label "&New Game"
                                                                           :accelerator '(:control #\n)
                                                                           :activate-callback (lambda (button)
                                                                                                (declare (ignore button))
                                                                                                (new-game frame)))
                                                            (exit-button frame)))
                           (make-instance 'menu :label "&Help"
                                          :children (vector (make-instance 'menu-button :label "&About Tetris"
                                                                           :accelerator :f1
                                                                           :activate-callback (lambda (button)
                                                                                                (declare (ignore button))
                                                                                                (about-display frame))))))))
  (:layout (frame) (main-layout frame))
  ;; We want user key-presses to control the pieces, so the game-pane
  ;; gets the input focus.
  (:input-focus (frame) (game-pane frame))
  (:default-initargs :title "Tetris" :resizable-p nil))

; Set the status bar message to report the score

(defun update-score (frame)
  (setf (gadget-label (status frame))
        (format nil "Score: ~D~:[~;   Game over~]"
                (score (game frame)) (finished-p (game frame)))))


; Redraw the game pane.
; If this routine were clever, it might work out which parts of the
; board intersected the <region> paramter, and only redraw them. Instead,
; it always redraws every square in the board.

(defmethod paint-sheet ((pane game-pane) (medium medium) region)
  (declare (ignore region))
  (let ((board (game pane)) (size (cell-size pane)))
    (flet ((paint-cell (x y color)
             (draw-rectangle medium (* x size) (* y size) (* (1+ x) size) (* (1+ y) size)
                             :color color :filled t)))
      (dotimes (y (height board))
        (dotimes (x (width board))
          (paint-cell x y (cond ((aref (full-rows board) y) (full-row-colour board))
                                ((aref (wall board) x y))
                                (t (back-colour board))))))
      (dolist (piece (pieces board))
        (loop for cell across (cells piece (location piece))
              do (paint-cell (coord-x-coord cell) (coord-y-coord cell) (colour piece)))))))


; Translate key-press events into tetris actions.

(defun event-action (event)
  (case (event-key-name event)
    (:left :left)
    (:right :right)
    ((:up :down) :turn)
    (:space :drop)
    (otherwise :none)))

; Handle a key-press event, by translating it to a tetris action,
; then acting on it.

(defmethod handle-event ((pane game-pane) (event key-press-event))
  (let ((action (event-action event)))
    (unless (eq action :none)
      (act pane action)
      t)))

; Process an action, by:
; - ignoring #"none" actions (these correspond to irrelevant key-presses)
; - passing other actions on to the game,
; - updating the score,
; - redrawing the board

(defmethod act ((pane game-pane) action)
  (unless (eq action :none)
    (act (game pane) action)
    (update-score (sheet-frame pane))
    (repaint pane)))

; Start a new game, by restarting the game, updating the score display,
; and redrawing the display.

(defun new-game (frame)
  (restart-game (game frame))
  (repaint (game-pane frame))
  (update-score frame)
  (start-tick-timer frame))

; Display a simple about message

(defun about-display (frame)
  (notify-user (format nil "~A~%~%Use arrow keys to move and space to drop, or click on the buttons."
                       (application-full-name))
               :owner frame))
