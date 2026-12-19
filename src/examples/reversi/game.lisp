;;; Module:       reversi
;;; Author:       Andy Armstrong
;;; Synopsis:     Reversi game
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(defparameter *changed?* nil (declare (dylan-type *changed?* <boolean>)))
(defparameter *changed2?* nil (declare (dylan-type *changed2?* <boolean>)))

;/ Player protocol

(defconstant <player> (one-of :|black| :|white|))
(defconstant <piece> (false-or <player>))

(defmethod name-for-player
    ((player <player>)) (declare (dylan-results (name <string>)))
  (dylan-select player
    :|white| => "White"
    :|black| => "Black"))

(defmethod other-player
    ((player <player>)) (declare (dylan-results (other-player <player>)))
  (dylan-select player
    :|white| => :|black|
    :|black| => :|white|))

;/ Algorithm protocol

(defconstant <algorithm> <symbol>)

(defgeneric choose-move-for-player
    ((algorithm <algorithm>) (board <reversi-board>)
     (player <player>) (all-moves <sequence>)))
 (=> move :: (false-or <sequence>))

;/ Reversi board

(defconstant $default-board-size 8)

(defclass <reversi-board> (<object>) ((dylan-slot
  constant slot reversi-board-size :: <integer> = $default-board-size ,
    :init-keyword :size) (dylan-slot
  slot reversi-board-squares :: <sequence> = #[])))

(defmethod reversi-board-no-of-squares
    ((board <reversi-board>)) (declare (dylan-results (no-of-squares <integer>)))
  (let ((size (reversi-board-size board))))
  (* size size))

(defmethod initialize ((board <reversi-board>) &key) (declare (dylan-results))
  (next-method)
  (setf (reversi-board-squares board)
    (make <vector> :size (reversi-board-no-of-squares board))))

(defmethod initial-pieces
    ((board <reversi-board>)) (declare (dylan-results (pieces <sequence>)))
  (let ((last-pos (floor/ (reversi-board-size board) 2))))
  (let ((first-pos (- last-pos 1))))
  (vector
    (vector (coordinate-to-square-number board first-pos first-pos) :|white|)
     (vector (coordinate-to-square-number board last-pos last-pos) :|white|)
     (vector (coordinate-to-square-number board last-pos first-pos) :|black|)
     (vector (coordinate-to-square-number board first-pos last-pos) :|black|)))

(defmethod initialize-board ((board <reversi-board>)) (declare (dylan-results))
  (let ((squares (reversi-board-squares board))))
  (loop for square from 0 below size (squares) do
    (setf (aref squares square) nil))
  (loop for piece in initial-pieces (board) do
    (let ((square (aref piece 0))))
    (setf (aref squares square) (aref piece 1))))

(defmethod square-number-to-coordinate
    ((board <reversi-board>) (coordinate <integer>))
 (declare (dylan-results (x <integer>) (y <integer>)))
  (multiple-value-bind (y x) (floor/ coordinate (reversi-board-size board)))
  (values x y))

(defmethod coordinate-to-square-number
    ((board <reversi-board>) (x <integer>) (y <integer>))
 (declare (dylan-results (coordinate <integer>)))
  (let ((size (reversi-board-size board))))
  (+ x (* size y)))

(defmethod copy-board
    ((new-board <reversi-board>) (old-board <reversi-board>))
 (declare (dylan-results (new-board <reversi-board>)))
  (let ((new-squares (reversi-board-squares new-board))))
  (let ((old-squares (reversi-board-squares old-board))))
  (loop for i from 0 below size (old-squares) do
    (setf (aref new-squares i) (aref old-squares i)))
  new-board)

(defmethod perform-move
    ((board <reversi-board>) (player <player>) (move <sequence>)) (declare (dylan-results))
  (let ((squares (reversi-board-squares board))))
  (loop for square in move do
    (setf (aref squares square) player)))

(defmethod corner-square?
    ((board <reversi-board>) (square <integer>)) (declare (dylan-results (corner? <boolean>)))
  (let ((size (reversi-board-size board))))
  (let ((no-of-squares (* size size))))
  (or (or (or (equal square 0)
    (equal square (- size 1)))
    (equal square (- no-of-squares 1)))
    (equal square (- no-of-squares size))))

(defmethod in-corner-region?
    ((board <reversi-board>) (square <integer>))
 (declare (dylan-results (corner-region? <boolean>)))
  (multiple-value-bind (x y) (square-number-to-coordinate board square))
  (let ((size (reversi-board-size board))))
  (dylan-case
    (or (< x 2) (> x (- size 3))) => t
    (or (< y 2) (> y (- size 3))) => t
    otherwise => nil))

(defmethod next-to-corner-square?
    ((board <reversi-board>) (square <integer>))
 (declare (dylan-results (next-to-corner? <boolean>)))
  (and (in-corner-region? board square)
   (not (corner-square? board square))))

(defmethod nearest-corner
    ((board <reversi-board>) (square <integer>)) (declare (dylan-results (square <integer>)))
  (let ((size (reversi-board-size board))))
  (let ((half-size (floor/ size 2))))
  (multiple-value-bind (x y) (square-number-to-coordinate board square))
  (coordinate-to-square-number
    board
     (cond ((< x half-size) 0) (t (- size 1)))
     (cond ((< y half-size) 0) (t (- size 1)))))

(defmethod next-to-untaken-corner-square?
    ((board <reversi-board>) (player <player>) (square <integer>))
 (declare (dylan-results (next-to-untaken-corner? <boolean>)))
  (let ((squares (reversi-board-squares board))))
  (and (next-to-corner-square? board square)
    (not (equal (aref squares (nearest-corner board square)) player))))

(defmethod all-corner-moves
    ((board <reversi-board>) (all-moves <sequence>))
 (declare (dylan-results (corner-moves <sequence>)))
  (choose (lambda (move)
           (corner-square? board (aref move 0)))
         all-moves))

(defmethod all-but-next-to-untaken-corner-moves
    ((board <reversi-board>) (player <player>) (all-moves <sequence>))
 (declare (dylan-results (moves <sequence>)))
  (choose (lambda (move)
          (not (next-to-untaken-corner-square? board player (aref move 0))))
         all-moves))

(defmethod map-over-squares-in-direction
    ((procedure <function>) (board <reversi-board>) (start <integer>)
     (x-offset <integer>) (y-offset <integer>))
 (declare (dylan-results))
  (let ((size (reversi-board-size board))))
  (multiple-value-bind (row col) (square-number-to-coordinate board start))
  (loop for x from row + x-offset by x-offset ,
       y from col + y-offset by y-offset ,
       :while x >= 0 & x < size & y >= 0 & y < size do
    (let ((square (coordinate-to-square-number board x y))))
    (procedure square)))

(defmethod squares-to-take-in-direction?
    ((board <reversi-board>) (player <player>) (square <integer>)
     (x-offset <integer>) (y-offset <integer>))
 (declare (dylan-results (squares-to-take? <boolean>)))
  (let ((squares (reversi-board-squares board))))
  (let ((found-opposing-piece? nil)))
  (let ((other-player (other-player player))))
  (block return
    (map-over-squares-in-direction
      (lambda (square)
         (dylan-select squares [square]
           nil => (return nil)
           player => (return found-opposing-piece?)
           other-player => nil)
         (setf found-opposing-piece? t))
       board square x-offset y-offset)))

(defmethod squares-to-take-in-direction
    ((board <reversi-board>) (player <player>) (square <integer>)
     (x-offset <integer>) (y-offset <integer>))
 (declare (dylan-results (squares-to-take <sequence>)))
  (let ((squares (reversi-board-squares board))))
  (let ((squares-to-take (make <stretchy-vector>))))
  (let ((other-player (other-player player))))
  (block return
    (map-over-squares-in-direction
      (lambda (square)
         (dylan-select squares [square]
           nil => (return (vector))
           player => (return squares-to-take)
           other-player => nil)
         (add! squares-to-take square))
       board square x-offset y-offset)
    (vector)))

(defconstant $reversi-directions (vector (vector -1 -1) (vector 0 -1) (vector 1 -1)
      (vector -1 0) (vector 1 0)
      (vector -1 1) (vector 0 1) (vector 1 1)))

(defmethod squares-to-take
    ((board <reversi-board>) (player <player>) (square <integer>))
 (declare (dylan-results (squares-to-take <sequence>)))
  (let ((squares (reversi-board-squares board))))
  (or (unless (aref squares square)
    (let ((squares-to-take (make <stretchy-vector>))))
    (loop for direction in $reversi-directions do
      (let ((new-squares-to-take (squares-to-take-in-direction
            board player square (aref direction 0) (aref direction 1)))))
      (loop for square in new-squares-to-take do
        (add! squares-to-take square)))
    (unless (empty? squares-to-take)
      (add! squares-to-take square)
      (reverse! squares-to-take)))
  (vector)))

(defmethod squares-to-take?
    ((board <reversi-board>) (player <player>) (square <integer>))
 (declare (dylan-results (squares? <boolean>)))
  (let ((squares (reversi-board-squares board))))
  (and (equal (aref squares square) nil)
    (any? (lambda (direction)
             (squares-to-take-in-direction? board player square
                                           (aref direction 0) (aref direction 1)))
           $reversi-directions)))

(defmethod all-possible-moves-for-player
    ((board <reversi-board>) (player <player>)) (declare (dylan-results (moves <sequence>)))
  (let ((all-moves (make <stretchy-vector>))))
  (loop for square from 0 below reversi-board-no-of-squares (board) do
    (let ((squares-to-take (squares-to-take board player square))))
    (unless (empty? squares-to-take)
      (add! all-moves squares-to-take)))
  all-moves)

(defmethod number-of-possible-moves-for-player
    ((board <reversi-board>) (player <player>))
 (declare (dylan-results (no-of-moves <integer>)))
  (let ((no-of-moves 0)))
  (loop for square from 0 below reversi-board-no-of-squares (board) do
    (cond ((squares-to-take? board player square)
      (setf no-of-moves (+ no-of-moves 1)))))
  no-of-moves)

(defmethod any-moves-for-player?
    ((board <reversi-board>) (player <player>))
 (declare (dylan-results (any-moves? <boolean>)))
  (block return
    (loop for square from 0 below reversi-board-no-of-squares (board) do
      (cond ((squares-to-take? board player square)
        (return t))))
    nil))

(defmethod game-over?
    ((board <reversi-board>)) (declare (dylan-results (game-over? <boolean>)))
  (let ((squares (reversi-board-squares board))))
  (every? (lambda (square)
           (or (aref squares square)
           (and (not (squares-to-take? board :|white| square))
              (not (squares-to-take? board :|black| square)))))
         (range :from 0 :below (reversi-board-no-of-squares board))))

(defmethod score-for-player
    ((board <reversi-board>) (player <player>)) (declare (dylan-results (score <integer>)))
  (let ((score 0)))
  (loop for piece in board . reversi-board-squares do
    (cond ((equal piece player)
      (setf score (+ score 1)))))
  score)

(defmethod display-board ((board <reversi-board>)) (declare (dylan-results))
  (let ((squares (reversi-board-squares board))))
  (let ((size (reversi-board-size board))))
  (format-out "
")
  (loop for y from 0 below size do
    (loop for x from 0 below size do
      (let ((piece (aref squares (coordinate-to-square-number board x y)))))
      (format-out (dylan-select piece
                   :|white| => "x"
                   :|black| => "o"
                   otherwise => "-")))
    (format-out "
")))

;/ Reversi game

(defclass <reversi-game> (<object>) ((dylan-slot
  constant slot reversi-game-board :: <reversi-board> = make (<reversi-board>)) (dylan-slot
  slot %player :: <player> = :|black| ,
    :init-keyword :player) (dylan-slot
  slot %players :: <integer> = 1 ,
    :init-keyword :players) (dylan-slot
  constant slot black-algorithm :: <algorithm> = default-algorithm-for-player (:|black|) ,
    :init-keyword :black-algorithm) (dylan-slot
  constant slot white-algorithm :: <algorithm> = default-algorithm-for-player (:|white|) ,
    :init-keyword :white-algorithm) (dylan-slot
  constant slot reversi-game-update-callback :: <function> = always (nil) ,
    :init-keyword :update-callback) (dylan-slot
  constant slot reversi-game-message-function :: false-or (<function>) = nil ,
    :init-keyword :message-function)))

(defmethod reversi-game-size
    ((game <reversi-game>)) (declare (dylan-results (size <integer>)))
  (reversi-board-size (reversi-game-board game)))

#|
define method reversi-game-size-setter
    (size :: <integer>, game :: <reversi-game>)
 => (size :: <integer>)
  reversi-game-board(game) := make(<reversi-board>, size: size);
  new-game(game);
  size
end method reversi-game-size-setter;
|#
(defmethod new-game ((game <reversi-game>)) (declare (dylan-results))
  (let ((players (%players game))))
  (initialize-board (reversi-game-board game))
  (note-game-updated game)
  (dylan-select players
    0 =>
      (play-both-players game)
    1 =>
      (cond ((equal (%player game) :|white|)
        (play-moves-for-player game :|black| :|white|)))
    2 =>
      (setf (%player game) :|black|)))

(defmethod note-game-updated ((game <reversi-game>)) (declare (dylan-results))
  (reversi-game-update-callback game game)
  (display-score game))

(defmethod game-over?
    ((game <reversi-game>)) (declare (dylan-results (game-over? <boolean>)))
  (game-over? (reversi-game-board game)))

(defmethod algorithm-for-player
    ((game <reversi-game>) (player <player>))
 (declare (dylan-results (algorithm <algorithm>)))
  (dylan-select player
    :|white| => (white-algorithm game)
    :|black| => (black-algorithm game)))

#|
define method algorithm-for-player-setter
    (algorithm :: <algorithm>, game :: <reversi-game>, player :: <player>)
 => (algorithm :: <algorithm>)
  select (player)
    #"white" => game.white-algorithm := algorithm;
    #"black" => game.black-algorithm := algorithm;
  end
end method algorithm-for-player-setter;
|#

(defmethod play-move-for-player
    ((game <reversi-game>) (player <player>)) (declare (dylan-results))
  (let ((board (reversi-game-board game))))
  (let ((algorithm (algorithm-for-player game player))))
  (let ((all-moves (all-possible-moves-for-player board player))))
  (let ((squares-to-take (choose-move-for-player algorithm board player all-moves))))
  (cond ((and squares-to-take (not (empty? squares-to-take)))
    (let ((squares (reversi-board-squares board))))
    (loop for square in squares-to-take do
      (setf (aref squares square) player))
    (note-game-updated game))))

(defmethod play-moves-for-player
    ((game <reversi-game>) (player <player>) (other-player <player>))
 (declare (dylan-results))
  (let ((board (reversi-game-board game))))
  (play-move-for-player game player)
  (loop while (and (not (any-moves-for-player? board other-player))
           (any-moves-for-player? board player)) do
    (play-move-for-player game player)))


;/ Play the piece the player requests

(defmethod reversi-game-play-square
    ((game <reversi-game>) (square <integer>))
 (declare (dylan-results (played-square? <boolean>)))
  (let ((board (reversi-game-board game))))
  (let ((player (%player game))))
  (let ((players (%players game))))
  (let ((squares-to-take (squares-to-take board player square))))
  (let ((other-player (other-player player))))
  (cond ((not (empty? squares-to-take))
    (let ((squares (reversi-board-squares board))))
    (loop for square in squares-to-take do
      (setf (aref squares square) player))
    (note-game-updated game)
    (dylan-select players
      2 => (setf (%player game) other-player)
      otherwise => (play-moves-for-player game other-player player))
    t)))

(defmethod play-both-players ((game <reversi-game>)) (declare (dylan-results))
  (let ((player (%player game))))
  (let ((other-player (other-player player))))
  (loop until (game-over? game) do
    (play-moves-for-player game player other-player)
    (play-moves-for-player game other-player player)))

(defmethod choose-players
    ((game <reversi-game>)
     (type (one-of :|white| :|black| :|computers| :|two-players|)))
 (declare (dylan-results))
  (let ((game-over? (game-over? game))))
  (let ((player (%player game))))
  (dylan-select type
    :|white| , :|black| =>
      (setf (%players game) 1)
      (unless (equal player type)
        (setf (%player game) type)
        (play-moves-for-player game (other-player type) type))
    :|computers| =>
      (setf (%players game) 0)
      (cond (game-over?
        (new-game game))
      (t
        (play-both-players game)))
      (setf game-over? nil)
    :|two-players| =>
      (setf (%players game) 2))
  (cond (game-over?
    (new-game game))))

(defmethod display-board ((game <reversi-game>)) (declare (dylan-results))
  (display-board (reversi-game-board game)))

(defmethod display-message
    ((game <reversi-game>) (message <string>) &rest message-args) (declare (dylan-results))
  (let ((message-function (reversi-game-message-function game))))
  (dylan-case
    message-function =>
      (apply message-function message message-args)
    otherwise =>
      (apply format-out message message-args)
      (format-out "
")))


;/ Score handling

(defmethod score-for-player
    ((game <reversi-game>) (player <player>)) (declare (dylan-results (score <integer>)))
  (score-for-player (reversi-game-board game) player))

(defmethod display-current-score ((game <reversi-game>)) (declare (dylan-results))
  (display-message game
                  "%s: %d, %s: %d"
                  (name-for-player :|white|)
                  (score-for-player game :|white|)
                  (name-for-player :|black|)
                  (score-for-player game :|black|)))

(defmethod display-final-score ((game <reversi-game>)) (declare (dylan-results))
  (let ((white-score (score-for-player game :|white|))))
  (let ((black-score (score-for-player game :|black|))))
  (dylan-case
    (equal white-score black-score) =>
      (display-message game "Game drawn: %d pieces each" white-score)
    otherwise =>
      (let ((winner (cond ((> white-score black-score)
            :|white|)
          (t
            :|black|)))))
      (display-message game "%s has won: %d to %d"
                      (name-for-player winner)
                      (score-for-player game winner)
                      (score-for-player game (other-player winner)))))

(defmethod display-score ((game <reversi-game>)) (declare (dylan-results))
  (dylan-case
    (game-over? game) => (display-final-score game)
    otherwise => (display-current-score game)))

