;;; Module:       reversi
;;; Author:       Andy Armstrong
;;; Synopsis:     Reversi game
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Algorithms

(defconstant $algorithms (make <table>))

(defmethod install-algorithm
    ((algorithm <algorithm>) (title <string>)) (declare (dylan-results))
  (setf (aref $algorithms algorithm) title))

(defconstant $default-algorithm :|minimize-opponents-choices-aware-of-corners|)
(defconstant $default-white-algorithm $default-algorithm)
(defconstant $default-black-algorithm $default-algorithm)

(defmethod default-algorithm-for-player
    ((player <player>)) (declare (dylan-results (algorithm <algorithm>)))
  (dylan-select player
    :|white| => $default-white-algorithm
    :|black| => $default-black-algorithm))


(funcall ;/ Random player

install-algorithm :|random| "Random")

(defmethod choose-move-for-player
    ((algorithm (eql :|random|))
     (board <reversi-board>) (player <player>) (all-moves <sequence>))
 (declare (dylan-results (move (false-or <sequence>))))
  (ignore player)
  (let ((no-of-moves (size all-moves))))
  (cond ((> no-of-moves 0)
    (aref all-moves (random no-of-moves)))))


(funcall ;/ 'Most pieces' player

install-algorithm :|most-pieces| "Most Pieces")

(defmethod choose-move-for-player
    ((algorithm (eql :|most-pieces|))
     (board <reversi-board>) (player <player>) (all-moves <sequence>))
 (declare (dylan-results (move (false-or <sequence>))))
  (let ((best-length (max-size all-moves))))
  (let ((best-moves (choose (lambda (move)
               (equal (size move) best-length))
             all-moves))))
  (choose-move-for-player :|random| board player best-moves))

(defmethod max-size
    ((sequence <sequence>)) (declare (dylan-results (max-size <integer>)))
  (reduce (lambda (total x)
           (max total (size x)))
         0 sequence))


(funcall ;/ 'Least pieces' player

install-algorithm :|least-pieces| "Least Pieces")

(defmethod choose-move-for-player
    ((algorithm (eql :|least-pieces|))
     (board <reversi-board>) (player <player>) (all-moves <sequence>))
 (declare (dylan-results (move (false-or <sequence>))))
  (let ((worst-length (min-size all-moves))))
  (let ((best-moves (choose (lambda (move)
               (equal (size move) worst-length))
             all-moves))))
  (choose-move-for-player :|random| board player best-moves))

(defmethod min-size
    ((sequence <sequence>)) (declare (dylan-results (min-size <integer>)))
  (reduce (lambda (total x)
           (cond (total
             (min total (size x)))
           (t
             (size x))))
         nil sequence))


(funcall ;/ 'Minimize opponents choices' player

install-algorithm :|minimize-opponents-choices| "Minimize Opponents Choices")

(defmethod choose-move-for-player
    ((algorithm (eql :|minimize-opponents-choices|))
     (board <reversi-board>) (player <player>) (all-moves <sequence>))
 (declare (dylan-results (move (false-or <sequence>))))
  (let ((temp-board (make <reversi-board> :size (reversi-board-size board)))))
  (let ((other-player (other-player player))))
  (let ((no-of-squares (reversi-board-no-of-squares board))))
  (let ((minimum-choices no-of-squares)))
  (let ((best-moves (make <stretchy-vector>))))
  (loop for move in all-moves do
    (copy-board temp-board board)
    (perform-move temp-board player move)
    (let ((no-of-moves (number-of-possible-moves-for-player temp-board other-player))))
    (cond ((< no-of-moves minimum-choices)
      (setf (size best-moves) 0)
      (setf minimum-choices no-of-moves)))
    (cond ((equal no-of-moves minimum-choices)
      (setf best-moves (add! best-moves move)))))
  (choose-move-for-player :|random| board player best-moves))


;/ 'Corner aware algorithm' players

(defmethod play-algorithm-aware-of-corners
    ((algorithm <algorithm>) (board <reversi-board>) (player <player>)
     (all-moves <sequence>))
 (declare (dylan-results (move (false-or <sequence>))))
  (or (or (choose-move-for-player algorithm board player
                         (all-corner-moves board all-moves))
    (choose-move-for-player algorithm board player
                             (all-but-next-to-untaken-corner-moves
                               board player all-moves)))
    (choose-move-for-player algorithm board player all-moves)))

(install-algorithm :|most-pieces-aware-of-corners|
                  "Most Pieces Aware Of Corners")
(install-algorithm :|least-pieces-aware-of-corners|
                  "Least Pieces Aware Of Corners")
(install-algorithm :|minimize-opponents-choices-aware-of-corners|
                  "Minimize Opponents Choices Aware Of Corners")

(defmethod choose-move-for-player
    ((algorithm (eql :|most-pieces-aware-of-corners|))
     (board <reversi-board>) (player <player>) (all-moves <sequence>))
 (declare (dylan-results (move (false-or <sequence>))))
  (play-algorithm-aware-of-corners :|most-pieces| board player all-moves))

(defmethod choose-move-for-player
    ((algorithm (eql :|least-pieces-aware-of-corners|))
     (board <reversi-board>) (player <player>) (all-moves <sequence>))
 (declare (dylan-results (move (false-or <sequence>))))
  (play-algorithm-aware-of-corners :|least-pieces| board player all-moves))

(defmethod choose-move-for-player
    ((algorithm (eql :|minimize-opponents-choices-aware-of-corners|))
     (board <reversi-board>) (player <player>) (all-moves <sequence>))
 (declare (dylan-results (move (false-or <sequence>))))
  (play-algorithm-aware-of-corners
    :|minimize-opponents-choices| board player all-moves))
