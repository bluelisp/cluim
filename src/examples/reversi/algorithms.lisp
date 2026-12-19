;;; Module:       reversi
;;; Author:       Andy Armstrong
;;; Synopsis:     Reversi game
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.reversi)

;/ Algorithms

(defparameter *algorithms* (make-hash-table))

(defun install-algorithm (algorithm title)
  (setf (gethash algorithm *algorithms*) title))

(defconstant +default-algorithm+ :minimize-opponents-choices-aware-of-corners)

(defun default-algorithm-for-player (player)
  (declare (ignore player))
  +default-algorithm+)


;/ Random player

(install-algorithm :random "Random")

(defmethod choose-move-for-player ((algorithm (eql :random)) board player all-moves)
  (declare (ignore board player))
  (when all-moves (nth (random (length all-moves)) all-moves)))


;/ 'Most pieces' and 'Least pieces' players

(install-algorithm :most-pieces "Most Pieces")
(install-algorithm :least-pieces "Least Pieces")

(defun moves-with-best-score (moves prefer score)
  (when moves
    (let ((best-score (funcall score (first moves)))
          (best-moves nil))
      (dolist (move moves best-moves)
        (let ((value (funcall score move)))
          (when (funcall prefer value best-score)
            (setf best-score value best-moves nil))
          (when (= value best-score)
            (push move best-moves)))))))

(defmethod choose-move-for-player ((algorithm (eql :most-pieces)) board player all-moves)
  (choose-move-for-player :random board player (moves-with-best-score all-moves #'> #'length)))

(defmethod choose-move-for-player ((algorithm (eql :least-pieces)) board player all-moves)
  (choose-move-for-player :random board player (moves-with-best-score all-moves #'< #'length)))


;/ 'Minimize opponents choices' player

(install-algorithm :minimize-opponents-choices "Minimize Opponents Choices")

(defmethod choose-move-for-player ((algorithm (eql :minimize-opponents-choices)) board player all-moves)
  (let ((temp-board (make-instance 'reversi-board :size (reversi-board-size board)))
        (opponent (other-player player)))
    (flet ((choices (move)
             (copy-board temp-board board)
             (perform-move temp-board player move)
             (number-of-possible-moves-for-player temp-board opponent)))
      (choose-move-for-player :random board player (moves-with-best-score all-moves #'< #'choices)))))


;/ 'Corner aware algorithm' players

(defun play-algorithm-aware-of-corners (algorithm board player all-moves)
  (choose-move-for-player algorithm board player
                          (or (all-corner-moves board all-moves)
                              (all-but-next-to-untaken-corner-moves board player all-moves)
                              all-moves)))

(install-algorithm :most-pieces-aware-of-corners "Most Pieces Aware Of Corners")
(install-algorithm :least-pieces-aware-of-corners "Least Pieces Aware Of Corners")
(install-algorithm :minimize-opponents-choices-aware-of-corners "Minimize Opponents Choices Aware Of Corners")

(defmethod choose-move-for-player ((algorithm (eql :most-pieces-aware-of-corners)) board player all-moves)
  (play-algorithm-aware-of-corners :most-pieces board player all-moves))

(defmethod choose-move-for-player ((algorithm (eql :least-pieces-aware-of-corners)) board player all-moves)
  (play-algorithm-aware-of-corners :least-pieces board player all-moves))

(defmethod choose-move-for-player ((algorithm (eql :minimize-opponents-choices-aware-of-corners))
                                   board player all-moves)
  (play-algorithm-aware-of-corners :minimize-opponents-choices board player all-moves))
