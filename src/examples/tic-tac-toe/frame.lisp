;;; Module:       tic-tac-toe
;;; Author:       Jonathon Lee
;;; Synopsis:     The classic game
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(defconstant $application-name "Open Dylan Tic-Tac-Toe")
(defconstant $application-version "version 1.0")

(defconstant $ttt-square-color $red)
(defconstant $ttt-edge-color $black)
(defconstant $tic-tac-toe-pen (make <pen> :width 3 :cap-shape :|round|))

(defconstant $ttt-square-size 40)
(defconstant $ttt-square-rows 3)
(defconstant $ttt-square-columns 3)
(defconstant $max-number-of-moves (* $ttt-square-rows $ttt-square-columns))

(defconstant <square-occupied> (false-or (limited <integer> :min 1 :max 2)))

(defclass <ttt-square> (<simple-pane>) ((dylan-slot
  slot square-coordinates :: <vector> , :init-keyword :square-coordinates) (dylan-slot
  slot square-occupied :: <square-occupied> = nil)))

(defmethod ttt-square-setter
    ((square <ttt-square>) (player <square-occupied>)) (declare (dylan-results))
  (setf (square-occupied square) player)
  (cond ((sheet-mapped? square)
    (repaint-sheet square $everywhere))))

(defmethod draw-ttt-piece
    ((ttt-square <ttt-square>) (medium <medium>)) (declare (dylan-results))
  (when (square-occupied ttt-square)
    (multiple-value-bind (left top right bottom) (box-edges ttt-square))
    (let ((half-width (floor/ (- right left) 2))))
    (let ((half-height (floor/ (- bottom top) 2))))
    (let ((x-radius (floor/ (- right left) 3))))
    (let ((y-radius (floor/ (- bottom top) 3))))
    (let ((x-center (+ left half-width))))
    (let ((y-center (+ top half-height))))
    (let ((color (dylan-select square-occupied (ttt-square)
                  1 => $white
                  2 => $black))))
    (with-drawing-options medium :brush color :pen $tic-tac-toe-pen
      (cond ((equal (square-occupied ttt-square) 2)
        (draw-ellipse medium x-center y-center
                     x-radius 0 0 y-radius :filled? nil))
      (t
        (draw-line medium
                  (- x-center x-radius) (- y-center y-radius)
                  (+ x-center x-radius) (+ y-center y-radius))
        (draw-line medium
                  (- x-center x-radius) (+ y-center y-radius)
                  (+ x-center x-radius) (- y-center y-radius))))
      (force-display medium))))

(defmethod handle-repaint
    ((ttt-square <ttt-square>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (multiple-value-bind (left top right bottom) (box-edges ttt-square))
  (with-drawing-options medium :brush $ttt-square-color
    (draw-rectangle medium left top right bottom :filled? t))
  (with-drawing-options medium :brush $ttt-edge-color
    (draw-rectangle medium left top right bottom :filled? nil))
  (cond ((square-occupied ttt-square)
    (draw-ttt-piece ttt-square medium))))

(defmethod display-message
    ((frame <frame>) (message <string>) &key (beep? nil))
 (declare (dylan-results))
  (setf (frame-status-message frame) message)
  (when beep? (beep frame)))

(defmethod handle-event
    ((ttt-square <ttt-square>) (event <button-release-event>)) (declare (dylan-results))
  (let ((frame (sheet-frame ttt-square))))
  (cond (frame
    (cond ((and (eq (event-button event) $left-button)
          (not (square-occupied ttt-square)))
      (dylan-select frame . game . turn
        3 => (display-message frame "Game is over")
        *computer-player* => (display-message frame "Its not your turn" :beep? t)
        otherwise => (add-ttt-piece ttt-square frame)))))))

(define-frame <ttt-frame> <simple-frame>
  constant slot game :: (equal <ttt-game> (make <ttt-game>)) ,
    :init-keyword :game
  pane (ttt-frame-table-pane frame)
    (make <grid-layout>
         :contents (ttt-frame-squares frame)
         :cell-space-requirement (make <space-requirement>
                                      :width $ttt-square-size
                                      :height $ttt-square-size)
         :spacing 0)
  pane (buttons frame)
    (make <push-button>
         :label "New game"
         :activate-callback (lambda (button)
                              (new-game (sheet-frame button))))
  pane (status frame)
    (make <status-bar>)
  pane (main-layout frame)
    (vertically :spacing 10
      (horizontally :spacing 2 :x-alignment :|center|
        (buttons frame))
      (make <drawing-pane>
           :children (vector (ttt-frame-table-pane frame))
           :foreground $ttt-square-color))
  pane (exit-button frame)
    (make <push-menu-button>
         :label "E&xit"
         :activate-callback (lambda (button)
                              (exit-frame (sheet-frame button))))
  pane (file-menu frame)
    (make <menu>
         :label "&File"
         :children
           (vector (make <menu-button>
                       :label "New Game"
                       :activate-callback (lambda (button)
                                            (new-game (sheet-frame button))))
                  (make <push-menu-box>
                       :children (vector (exit-button frame)))))
  pane (options-menu frame)
    (make <menu>
         :label "&Options"
         :children
           (vector (make <radio-menu-box>
                       :items (list (list "Play &X" :|x|)
                                (list "Play &Y" :|o|)
                                (list "&Two Players" :|two-players|))
                       :label-key first
                       :value-key second
                       :value-changed-callback
                         (lambda (b)
                           (ttt-set-players (sheet-frame b) (gadget-value b))))))
  pane (help-menu frame)
    (make <menu>
         :label "Help"
         :children
           (vector (make <push-menu-button>
                       :label (format-to-string "About %s" $application-name)
                       :activate-callback
                         (lambda (button)
                           (about-ttt (sheet-frame button))))))
  (menu-bar frame)
    (make <menu-bar>
         :children (vector (file-menu frame)
                          (options-menu frame)
                          (help-menu frame)))
  (layout frame) (main-layout frame)
  (status-bar frame) (status frame)
  keyword (equal :title $application-name))

; Return something useful for the contents: init arg of <grid-pane>.
(defmethod ttt-frame-squares
    ((frame <ttt-frame>)) (declare (dylan-results))
  (let ((array (or (ttt-board (game frame))
                (progn
                    (setf (ttt-board (game frame)) (make-ttt-board)))))))
  (map-as <vector>
         (lambda (row)
           (map-as <vector>
                  (lambda (col) (aref array row col))
                  (range :from 0 :below (dimension array 1))))
         (range :from 0 :below (dimension array 0))))

(defmethod add-ttt-piece
    ((ttt-square <ttt-square>) (frame <ttt-frame>)) (declare (dylan-results))
  (let ((game (game frame))))
  (cond ((or (equal (turn game) *human-player1*) (equal (turn game) *human-player2*))
    (ttt-square-setter ttt-square (turn game))
    (setf (moves game) (+ (moves game) 1))
    (let ((over (over? game ttt-square))))
    (cond (over
      (display-winner frame over (turn game)))
      ;game.turn := 3;
    (t
      (setf (turn game) (+ (modulo (turn game) 2) 1))
      (cond ((equal (turn game) *computer-player*)
        (computers-turn frame))))))))

(defmethod frame-play-computers-move
    ((frame <ttt-frame>)) (declare (dylan-results (row <integer>) (col <integer>)))
  (let ((game (game frame))))
  (game-play-computers-move game))

(defmethod computers-turn
    ((frame <ttt-frame>))
  (multiple-value-bind (i j) (frame-play-computers-move frame))
  (let ((game (game frame))))
  (let ((over (game-computers-turn game i j))))

  (cond (over
    (display-winner frame over *computer-player*))
    ; game.turn := 3;
  (t
    (setf (turn game) (+ (modulo (turn game) 2) 1)))))

(defmethod new-game ((frame <ttt-frame>))
  (display-message frame "")
  (let ((game (game frame))))
  (setf (turn game) 1)
  (setf (moves game) 0)
  (loop for i from 0 below $ttt-square-rows do
    (loop for j from 0 below $ttt-square-columns do
      (ttt-square-setter (aref (ttt-board game) i j) nil)))
  (cond ((equal *computer-player* (turn game))
    (computers-turn frame))))


(defmethod choose-players
    ((frame <ttt-frame>) (type (one-of :|x| :|o| :|two-players|)))
 (declare (dylan-results))
  (dylan-select type
    :|x| =>
      (setf *human-player1* 1)
      (setf *human-player2* 1)
      (setf *computer-player* 2)
    :|o| =>
      (setf *human-player1* 2)
      (setf *human-player2* 2)
      (setf *computer-player* 1)
    :|two-players| =>
      (setf *human-player1* 1)
      (setf *human-player2* 2)
      (setf *computer-player* 5))
  (new-game frame))

(defmethod ttt-set-players
    ((frame <ttt-frame>) new-players) (declare (dylan-results))
  (choose-players frame new-players))


(defmethod display-winner
    ((frame <ttt-frame>)
     (outcome (one-of :|win| :|draw|))
     (winner <integer>))
 (declare (dylan-results))
  (dylan-select outcome
    :|win| =>
      (dylan-select winner
        1 => (display-message frame "X wins!")
        2 => (display-message frame "O wins!"))
    :|draw| =>
      (display-message frame "A draw.")))

(defmethod about-ttt ((frame <ttt-frame>)) (declare (dylan-results))
  (notify-user (format-to-string "%s %s" $application-name $application-version)
              :owner frame))

(defmethod play-tic-tac-toe () (declare (dylan-results))
  (start-frame (make <ttt-frame>)))


