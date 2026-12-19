;;; Module:       tic-tac-toe
;;; Author:       Jonathon Lee
;;; Synopsis:     The classic game
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(defparameter *computer-player* 2 (declare (dylan-type *computer-player* <integer>)))
(defparameter *human-player1* 1 (declare (dylan-type *human-player1* <integer>)))
(defparameter *human-player2* 1 (declare (dylan-type *human-player2* <integer>)))

(defconstant <game-status> (type-union (singleton nil) (singleton :|win|) (singleton :|draw|)))

(defclass <tree> (<collection>) ((dylan-slot
  constant slot game :: false-or (<ttt-game>) = nil ,
    :init-keyword :game) (dylan-slot
  slot value :: false-or (<integer>) = nil ,
    :init-keyword :value) (dylan-slot
  slot children :: <array>)))

(defmethod initialize ((tree <tree>) &key) (declare (dylan-results))
  (next-method)
  (setf (children tree) (make <array> :dimensions (list 3 3) :of (false-or <tree>)))
  (loop for i from 0 below 3 do
    (loop for j from 0 below 3 do
      (setf (aref (children tree) i j) nil))))

(defconstant <ttt-board> (limited <array>
            :dimensions (list $ttt-square-rows $ttt-square-columns)
            :of (false-or <ttt-square>)))

(defclass <ttt-game> (<object>) ((dylan-slot
  slot ttt-board :: false-or (<ttt-board>) = nil ,
    :init-keyword :ttt-squares) (dylan-slot
  slot turn :: limited (<integer> , :min 1 , :max 2) = 1 ,
    :init-keyword :turn) (dylan-slot
  slot moves :: limited (<integer> , :min 0 , :max 9) = 0 ,
    :init-keyword :moves)))

(defmethod make-ttt-board () (declare (dylan-results (squares <ttt-board>)))
  (let ((squares (make <ttt-board>
                     :dimensions (list $ttt-square-rows $ttt-square-columns)
                     :fill nil))))
  (loop for i from 0 below $ttt-square-rows do
    (loop for j from 0 below $ttt-square-columns do
      (setf (aref squares i j) (make <ttt-square>
                            :square-coordinates (vector i j)))))
  squares)

(defmethod heuristic
    ((board <ttt-board>) (moves <integer>) (game-status <game-status>)
     (player <integer>))
  (cond ((equal game-status :|win|)
    (cond ((equal player *computer-player*)
      1)
    (t
      -1)))
  ((equal game-status :|draw|)
    0)
  (t
    (debug-message "hahahaha"))))

(defmethod move
    ((board <ttt-board>) (position <vector>) (player <integer>)) (declare (dylan-results))
  (let ((i (aref position 0))))
  (let ((j (aref position 1))))
  (setf (square-occupied (aref board i j)) player))

(defmethod undo-move
    ((board <ttt-board>) (position <vector>)) (declare (dylan-results))
  (let ((i (aref position 0))))
  (let ((j (aref position 1))))
  (setf (square-occupied (aref board i j)) nil))

(defmethod copy-game
    ((old <ttt-board>)) (declare (dylan-results (new <ttt-board>)))
  (let ((temp (make <ttt-board>
                  :dimensions (list $ttt-square-rows $ttt-square-columns)
                  :fill nil))))
  (setf temp (make-ttt-board))
  (loop for i from 0 below 3 do
    (loop for j from 0 below 3 do
      (setf (square-occupied (aref temp i j)) (square-occupied (aref old i j)))
      (setf (square-coordinates (aref temp i j)) (square-coordinates (aref old i j)))))
  temp)

(defmethod get-max-child-value
    ((tree <tree>)) (declare (dylan-results (value <integer>)))
  (let ((max -10000000)))
  (loop for i from 0 below 3 do
    (loop for j from 0 below 3 do
      (let ((child (aref (children tree) i j))))
      (cond (child
        (cond ((> (value child) max)
          (setf max (value child))))))))
  max)

(defmethod get-min-child-value
    ((tree <tree>)) (declare (dylan-results (value <integer>)))
  (let ((min 10000000)))
  (loop for i from 0 below 3 do
    (loop for j from 0 below 3 do
      (let ((child (aref (children tree) i j))))
      (cond (child
        (cond ((< (value child) min)
          (setf min (value child))))))))
  min)

(defmethod find-winner
    ((board <ttt-board>) (p <integer>)) (declare (dylan-results (winner? <boolean>)))
  (let ((ans nil)) (declare (dylan-type ans <boolean>)))
  (let ((i 0)))
  (let ((j 0)))

  (loop while (and (< i 3) (not ans)) do
    (setf ans (row-winner? board (vector i 0) p))
    (setf i (+ i 1)))

  (loop while (and (< j 3) (not ans)) do
    (setf ans (col-winner? board (vector 0 j) p))
    (setf j (+ j 1)))

  (cond ((not ans)
    (setf ans (up-diagonal-winner? board (vector 2 0) p))))

  (cond ((not ans)
    (setf ans (down-diagonal-winner? board (vector 0 0) p))))
  ans)

(defmethod end-state?
    ((board <ttt-board>) (moves <integer>) (player <integer>))
 (declare (dylan-results (game-status <game-status>)))
  (dylan-case
    (find-winner board player) => :|win|
    (equal moves $max-number-of-moves) => :|draw|
    otherwise => nil))

(defmethod build-tree
    ((board <ttt-board>) (player <integer>) (moves <integer>))
 (declare (dylan-results (game-tree <tree>)))
  (let ((root (make <tree> :game (copy-game board)))))
  (let ((other-player (dylan-select player
                       1 => 2
                       2 => 1))))
  (let ((over (end-state? (ttt-board (game root)) moves other-player))))
  (cond (over
    (setf (value root) (heuristic (ttt-board (game root)) moves over other-player)))
  (t
    (loop for i from 0 below $ttt-square-rows do
      (loop for j from 0 below $ttt-square-columns do
        (cond ((not (square-occupied (aref board i j)))
          (move (ttt-board (game root)) (vector i j) player)
          (setf (aref (children root) i j) (build-tree (ttt-board (game root))
                                            other-player (+ moves 1)))
          (undo-move (ttt-board (game root)) (vector i j))))))

    (cond ((equal player *computer-player*)
      (setf (value root) (get-max-child-value root)))
    (t
      (setf (value root) (get-min-child-value root))))))
  (values root))

(defmethod find-good-move
    ((tree <tree>)) (declare (dylan-results (i <integer>) (j <integer>)))
  (let ((loopx 0)))
  (let ((loopy 0)))
  (let ((equal nil)))
  (let ((my-value (value tree))))
  (let ((good (vector 0 0))))
  (loop while (and (< loopx 3) (not equal)) do
    (loop while (and (< loopy 3) (not equal)) do
      (let ((this-child (aref (children tree) loopx loopy))))
      (cond (this-child
        (cond ((equal (value this-child) my-value)
          (cond ((not equal)
            (setf (aref good 0) loopx)
            (setf (aref good 1) loopy)
            (setf equal t)))))))
      (cond ((not equal)
        (setf loopy (+ loopy 1)))))
    (cond ((not equal)
      (setf loopy 0)
      (setf loopx (+ loopx 1)))))
  (values (aref good 0) (aref good 1)))

(defmethod tie-game? ((moves <integer>)) (declare (dylan-results (tie <boolean>)))
  (equal moves $max-number-of-moves))

(defmethod on-down-diagonal? ((move <vector>)) (declare (dylan-results (b <boolean>)))
  (let ((row (first move))))
  (let ((col (second move))))
  (equal row col))

(defmethod on-up-diagonal? ((move <vector>)) (declare (dylan-results (b <boolean>)))
  (let ((row (first move))))
  (let ((col (second move))))
  (equal (+ row col) 2))

(defmethod down-diagonal-winner?
    ((board <ttt-board>) (move <vector>) (player <integer>))
 (declare (dylan-results (winner? <boolean>)))
  (and (and (equal (square-occupied (aref board 0 0)) (square-occupied (aref board 1 1)))
    (equal (square-occupied (aref board 1 1)) (square-occupied (aref board 2 2))))
    (equal (square-occupied (aref board 2 2)) player)))

(defmethod up-diagonal-winner?
    ((board <ttt-board>) (move <vector>) (player <integer>))
 (declare (dylan-results (winner? <boolean>)))
  (and (and (equal (square-occupied (aref board 0 2)) (square-occupied (aref board 1 1)))
    (equal (square-occupied (aref board 1 1)) (square-occupied (aref board 2 0))))
    (equal (square-occupied (aref board 2 0)) player)))

(defmethod row-winner?
    ((board <ttt-board>) (move <vector>) (player <integer>))
 (declare (dylan-results (winner? <boolean>)))
  (let ((row (aref move 0))))
  (and (and (equal (square-occupied (aref board row 0)) (square-occupied (aref board row 1)))
    (equal (square-occupied (aref board row 1)) (square-occupied (aref board row 2))))
    (equal (square-occupied (aref board row 2)) player)))

(defmethod col-winner?
    ((board <ttt-board>) (move <vector>) (player <integer>))
 (declare (dylan-results (winner? <boolean>)))
  (let ((col (aref move 1))))
  (and (and (equal (square-occupied (aref board 0 col)) (square-occupied (aref board 1 col)))
    (equal (square-occupied (aref board 1 col)) (square-occupied (aref board 2 col))))
    (equal (square-occupied (aref board 2 col)) player)))

(defmethod winning-move?
    ((b <ttt-board>) (s <ttt-square>))
 (declare (dylan-results (won <boolean>)))
  (let ((last-move (square-coordinates s))))
  (let ((player (square-occupied s))))
  (cond ((on-up-diagonal? last-move)
    (cond ((up-diagonal-winner? b last-move player)
      t)
    ((on-down-diagonal? last-move)
      (cond ((down-diagonal-winner? b last-move player)
        t)
      (t
        (or (row-winner? b last-move player)
           (col-winner? b last-move player)))))
    (t
      (or (row-winner? b last-move player)
         (col-winner? b last-move player)))))
  ((on-down-diagonal? last-move)
    (cond ((down-diagonal-winner? b last-move player)
      t)
    (t
      (or (row-winner? b last-move player)
        (col-winner? b last-move player)))))
  (t
    (or (row-winner? b last-move player)
      (col-winner? b last-move player)))))

(defmethod over? ((g <ttt-game>) (square <ttt-square>))
 (declare (dylan-results (type (one-of nil :|win| :|draw|))))
  (cond ((winning-move? (ttt-board g) square)
    :|win|)
  ((tie-game? (moves g))
    :|draw|)
  (t
    nil)))

(defmethod game-computers-turn
    ((game <ttt-game>) (i <integer>) (j <integer>))
 (declare (dylan-results (type (one-of nil :|win| :|draw|))))
  (ttt-square-setter (aref (ttt-board game) i j) (turn game))
  (setf (moves game) (+ (moves game) 1))
  (let ((over (over? game (aref (ttt-board game) i j)))))
  over)

(defmethod game-play-computers-move
    ((game <ttt-game>)) (declare (dylan-results (row <integer>) (col <integer>)))
  (let ((moves (moves game))))
  (cond ((equal moves 0)
    (values 1 1))
  ((equal moves 1)
    (cond ((square-occupied (aref (ttt-board game) 1 1))
      (values 0 0))
    (t
      (values 1 1))))
  ((equal moves 2)
    (cond ((square-occupied (aref (ttt-board game) 0 0))
      (values 0 2))
    (t
      (values 0 0))))
  (t
    (let ((tree (build-tree (ttt-board game) *computer-player* moves))))
    (multiple-value-bind (i j) (find-good-move tree))
    (values i j))))

