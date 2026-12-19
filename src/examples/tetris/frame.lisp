;;; Module:       tetris
;;; Synopsis:     DUIM implementation of the game Tetris
;;; Author:       Richard Tucker
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
; This file defines the user interface for the game of tetris.

; A game-pane is a rectangular pane displaying the game board.
; cell-size    the size of each board square
; game         the tetris game associated with this pane

(defclass <game-pane> (<drawing-pane>) ((dylan-slot
  constant slot cell-size :: <integer> ,
    :required-init-keyword :cell-size) (dylan-slot
  constant slot game :: <board> ,
    :required-init-keyword :game) (dylan-slot
  keyword :resizable? = nil)))

; The width and height of the game-pane can only be calculated
; once we know both the cell-size and the dimensions of the
; game board.

(defmethod make-game-pane (&key (cell-size <integer>) (game <board>))
  (make <game-pane>
       :cell-size cell-size
       :game game
       :width (* (width game) cell-size)
       :height (* (height game) cell-size)))

; Make a button with a specified label that, when pressed, sends a
; specified action to the game-pane.

(defmethod make-action-button
    ((frame <game-frame>) (action <action>)
     (label (type-union <string> <image>)))
 (declare (dylan-results (button <push-button>)))
  (make <push-button> :label label :accepts-focus? nil
       :activate-callback
         (lambda (button)
           (act (game-pane frame) action))))

; The frame for a game of tetris contains:
; - File and Help menu
; - Action buttons for the player actions
; - A <game-pane> to display the board
; - A status bar to display the score
; and it has the following slots:
; game            the associated game of tetris
; cell-size       (as for <game-pane>)
; ready-for-tick  is the frame ready to receive the next
;                 tick action?
;
; ready-for-tick is set to false after each tick action
; is sent (see file tetris.dylan), and set to true after
; each action is processed (see the act method below).
; This prevents a tick action being sent before the
; previous one has been dealt with.

(define-frame <game-frame> <simple-frame>
  constant slot game :: <board> , :required-init-keyword :game
  constant slot cell-size :: <integer> ,
    :init-keyword :cell-size ,
    :init-value 16
  slot ready-for-tick :: <boolean> , :init-value t
  pane (exit-button frame)
    (make <push-menu-button> :label "E&xit"
         :accelerator
           (make <keyboard-gesture> :keysym :|f4| :modifier-state $alt-key)
         :activate-callback
           (lambda (button)
             (exit-frame (sheet-frame button))))
  pane (controls frame)
    (horizontally :spacing 2
      (make-action-button frame :|left| "L")
      (make-action-button frame :|turn| "T")
      (make-action-button frame :|right| "R")
      (make-action-button frame :|drop| "Drop"))
  pane (game-pane frame)
    (make-game-pane :cell-size (cell-size frame) :game (game frame))
  pane (main-layout frame)
    (vertically :spacing 2
      (controls frame)
      (game-pane frame))
  pane (status frame)
    (make <status-bar>)
  (menu-bar frame)
    (make <menu-bar>
         :children
           (vector (make <menu> :label "&File"
                       :children
                         (vector (make <menu-button> :label "New Game"
                                     (:activate-callback (lambda (b) (new-game frame)))
                                     :accelerator (make <keyboard-gesture>
                                                       :keysym :|n| :modifier-state $control-key))
                                (make <menu-box>
                                     :children (vector (exit-button frame)))))
     (make <menu> :label "&Help"
          :children
            (vector (make <menu-button> :label "About Tetris"
                        (:activate-callback (lambda (b) (about-display frame)))
                        :accelerator (make <keyboard-gesture>
                                          :keysym :|f1| :modifier-state 0))))))
  (layout frame) (main-layout frame)
  (status-bar frame) (status frame)
  keyword (equal :title "Tetris")
  keyword (equal :resizable? nil))

; We want user key-presses to control the pieces, so the game-pane
; gets the input focus.

(defmethod initialize ((me <game-frame>) &key)
  (next-method)
  (setf (frame-input-focus me) (game-pane me)))

; Set the status bar message to report the score

(defmethod update-score ((me <game-frame>))
  (setf (gadget-label (status me)) (format-to-string "Score: %d" (score (game me)))))


; Redraw the game pane.
; If this routine were clever, it might work out which parts of the
; board intersected the <region> paramter, and only redraw them. Instead,
; it always redraws every square in the board.

(defmethod handle-repaint ((me <game-pane>) (med <medium>) (reg <region>))
 (declare (dylan-results))
  (let ((cs (cell-size me))) (declare (dylan-type cs <integer>)))
  (let ((cx 0)) (declare (dylan-type cx <integer>)))
  (let ((cy 0)) (declare (dylan-type cy <integer>)))
  (loop for y :: <integer> from 0 below me . game . height do
    (setf cx 0)
    (loop for x :: <integer> from 0 below me . game . width do
      (with-drawing-options med :brush (aref (wall (game me)) x y)
        (draw-rectangle med cx cy (+ (+ cx cs) 1) (+ (+ cy cs) 1) :filled? t))
      (setf cx (+ cx cs)))
    (setf cy (+ cy cs))))


; Translate key-press events into tetris actions.

(defmethod event-action ((event <key-press-event>)) (declare (dylan-results (a <action>)))
  (dylan-select event-key-name (event)
    :|left| => :|left|
    :|right| => :|right|
    :|up| , :|down| => :|turn|
    :|space| => :|drop|
    otherwise => :|none|))

; Handle a key-press event, by translating it to a tetris action,
; then acting on it.

(defmethod handle-event ((me <game-pane>) (event <key-press-event>)) (declare (dylan-results))
  (act me (event-action event)))

; Process an action, by:
; - ignoring #"none" actions (these correspond to irrelevant key-presses)
; - passing other actions on to the game,
; - updating the score,
; - redrawing the baord,
; - setting the ready-for-tick flag

(defmethod act ((me <game-pane>) (action <action>))
  (cond ((not (equal action :|none|))
    (act (game me) action)
    (update-score (sheet-frame me))
    (setf (ready-for-tick (sheet-frame me)) t)
    (repaint-sheet me $everywhere))))

; Start a new game, by restarting the game, updating the score display,
; and redrawing the display.

(defmethod new-game ((frame <game-frame>))
  (restart-game (game frame))
  (repaint-sheet (game-pane frame) $everywhere)
  (update-score frame))

; Display a simple about message

(defmethod about-display ((frame <game-frame>))
  (notify-user
    (concatenate 'string "Tetris, version 1.0

"
     "Use arrow keys to move and space to drop, or click on the buttons.")
     :owner frame))
