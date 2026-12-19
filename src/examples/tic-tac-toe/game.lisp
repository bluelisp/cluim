;;; Module:       tic-tac-toe
;;; Author:       Jonathon Lee
;;; Synopsis:     The classic game
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.tic-tac-toe)

(deftype game-status () '(member nil :win :draw))

(defconstant +ttt-square-size+ 40)
(defconstant +ttt-square-rows+ 3)
(defconstant +ttt-square-columns+ 3)
(defconstant +max-number-of-moves+ (* +ttt-square-rows+ +ttt-square-columns+))

(defclass ttt-game ()
  ((board :initarg :ttt-squares :initform (make-ttt-board) :reader ttt-board)
   (turn :initarg :turn :initform 1 :accessor turn)
   (moves :initarg :moves :initform 0 :accessor moves)
   (computer-player :initarg :computer-player :initform 2 :accessor computer-player)
   (outcome :initform nil :type game-status :accessor outcome)))

(defun make-ttt-board ()
  (make-array (list +ttt-square-rows+ +ttt-square-columns+) :initial-element nil))

(defun heuristic (game-status player computer-player)
  (ecase game-status
    (:win (if (= player computer-player) 1 -1))
    (:draw 0)))

(defun move (board row column player)
  (setf (aref board row column) player))

(defun undo-move (board row column)
  (move board row column nil))

(defun copy-game (board)
  (let ((copy (make-ttt-board)))
    (dotimes (index (array-total-size board) copy)
      (setf (row-major-aref copy index) (row-major-aref board index)))))

(defun find-winner (board player)
  (or (loop for index below +ttt-square-rows+
            thereis (row-winner-p board index player))
      (loop for index below +ttt-square-columns+
            thereis (col-winner-p board index player))
      (up-diagonal-winner-p board player)
      (down-diagonal-winner-p board player)))

(defun end-state (board moves player)
  (cond ((find-winner board player) :win)
        ((tie-game-p moves) :draw)))

;; The Dylan tree searches to terminal boards. Return the best value and
;; move directly, using a private board and undoing each simulated move.
(defun find-good-move (board player moves computer)
  (labels ((search-moves (turn count)
             (let* ((other (- 3 turn))
                    (result (end-state board count other))
                    (maximizing (= turn computer))
                    (best (if maximizing -2 2))
                    (best-row nil)
                    (best-column nil))
               (when result
                 (return-from search-moves (heuristic result other computer)))
               (dotimes (row +ttt-square-rows+)
                 (dotimes (column +ttt-square-columns+)
                   (unless (aref board row column)
                     (move board row column turn)
                     (let ((value (search-moves other (1+ count))))
                       (undo-move board row column)
                       (when (if maximizing (> value best) (< value best))
                         (setf best value best-row row best-column column))))))
               (values best best-row best-column))))
    (search-moves player moves)))

(defun tie-game-p (moves)
  (= moves +max-number-of-moves+))

(defun on-down-diagonal-p (row column)
  (= row column))

(defun on-up-diagonal-p (row column)
  (= (+ row column) 2))

(defun down-diagonal-winner-p (board player)
  (loop for index below 3 always (eql player (aref board index index))))

(defun up-diagonal-winner-p (board player)
  (loop for index below 3 always (eql player (aref board index (- 2 index)))))

(defun row-winner-p (board row player)
  (loop for column below 3 always (eql player (aref board row column))))

(defun col-winner-p (board column player)
  (loop for row below 3 always (eql player (aref board row column))))

(defun winning-move-p (board row column player)
  (or (row-winner-p board row player)
      (col-winner-p board column player)
      (and (on-up-diagonal-p row column) (up-diagonal-winner-p board player))
      (and (on-down-diagonal-p row column) (down-diagonal-winner-p board player))))

(defun over (game row column)
  (cond ((winning-move-p (ttt-board game) row column (turn game)) :win)
        ((tie-game-p (moves game)) :draw)))

(defun game-computers-turn (game row column)
  (move (ttt-board game) row column (turn game))
  (incf (moves game))
  (over game row column))

(defun game-play-computers-move (game)
  (multiple-value-bind (value row column)
      (find-good-move (copy-game (ttt-board game)) (turn game) (moves game) (computer-player game))
    (declare (ignore value))
    (values row column)))
