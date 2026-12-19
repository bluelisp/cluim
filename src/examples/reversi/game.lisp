;;; Module:       reversi
;;; Author:       Andy Armstrong
;;; Synopsis:     Reversi game
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.reversi)

;/ Player protocol

(deftype player () '(member :black :white))
(deftype piece () '(or null player))

(defun name-for-player (player)
  (ecase player (:black "Black") (:white "White")))

(defun other-player (player)
  (ecase player (:black :white) (:white :black)))


;/ Algorithm protocol

(defgeneric choose-move-for-player (algorithm board player all-moves))


;/ Reversi board

(defconstant +default-board-size+ 8)

(defclass reversi-board ()
  ((size :initarg :size :initform +default-board-size+ :reader reversi-board-size)
   (squares :reader reversi-board-squares)))

(defun reversi-board-no-of-squares (board)
  (expt (reversi-board-size board) 2))

(defmethod initialize-instance :after ((board reversi-board) &key)
  (let ((size (reversi-board-size board)))
    (unless (and (typep size '(integer 4 24)) (evenp size))
      (error "Reversi board size must be an even integer between 4 and 24, got ~S." size)))
  (setf (slot-value board 'squares)
        (make-array (reversi-board-no-of-squares board) :initial-element nil)))

(defun initial-pieces (board)
  (let* ((last-position (floor (reversi-board-size board) 2))
         (first-position (1- last-position)))
    (flet ((square (x y) (coordinate-to-square-number board x y)))
      (list (cons (square first-position first-position) :white)
            (cons (square last-position last-position) :white)
            (cons (square last-position first-position) :black)
            (cons (square first-position last-position) :black)))))

(defun initialize-board (board)
  (let ((squares (reversi-board-squares board)))
    (fill squares nil)
    (loop for (square . piece) in (initial-pieces board)
          do (setf (aref squares square) piece))))

(defun square-number-to-coordinate (board coordinate)
  (multiple-value-bind (y x) (floor coordinate (reversi-board-size board))
    (values x y)))

(defun coordinate-to-square-number (board x y)
  (+ x (* (reversi-board-size board) y)))

(defun copy-board (new-board old-board)
  (replace (reversi-board-squares new-board) (reversi-board-squares old-board))
  new-board)

(defun perform-move (board player move)
  (dolist (square move)
    (setf (aref (reversi-board-squares board) square) player)))

(defun corner-square-p (board square)
  (multiple-value-bind (x y) (square-number-to-coordinate board square)
    (let ((last (1- (reversi-board-size board))))
      (and (or (= x 0) (= x last)) (or (= y 0) (= y last))))))

(defun in-corner-region-p (board square)
  (multiple-value-bind (x y) (square-number-to-coordinate board square)
    (let ((last (1- (reversi-board-size board))))
      (and (or (<= x 1) (>= x (1- last))) (or (<= y 1) (>= y (1- last)))))))

(defun next-to-corner-square-p (board square)
  (and (in-corner-region-p board square) (not (corner-square-p board square))))

(defun nearest-corner (board square)
  (let* ((size (reversi-board-size board))
         (last (1- size)))
    (multiple-value-bind (x y) (square-number-to-coordinate board square)
      (coordinate-to-square-number board
                                   (if (< x (floor size 2)) 0 last)
                                   (if (< y (floor size 2)) 0 last)))))

(defun next-to-untaken-corner-square-p (board player square)
  (and (next-to-corner-square-p board square)
       (not (eq player (aref (reversi-board-squares board) (nearest-corner board square))))))

(defun all-corner-moves (board moves)
  (remove-if-not (lambda (move) (corner-square-p board (first move))) moves))

(defun all-but-next-to-untaken-corner-moves (board player moves)
  (remove-if (lambda (move) (next-to-untaken-corner-square-p board player (first move))) moves))

(defun squares-to-take-in-direction (board player square dx dy)
  (let ((size (reversi-board-size board))
        (squares (reversi-board-squares board))
        (opponent (other-player player)))
    (multiple-value-bind (x y) (square-number-to-coordinate board square)
      (loop with taken = nil
            for column = (+ x dx) then (+ column dx)
            for row = (+ y dy) then (+ row dy)
            while (and (<= 0 column (1- size)) (<= 0 row (1- size)))
            do (let* ((index (coordinate-to-square-number board column row))
                      (piece (aref squares index)))
                 (cond ((eq piece opponent) (push index taken))
                       ((eq piece player) (return taken))
                       (t (return nil))))))))

(defparameter *reversi-directions*
  '((-1 -1) (0 -1) (1 -1) (-1 0) (1 0) (-1 1) (0 1) (1 1)))

(defun squares-to-take (board player square)
  (when (and (<= 0 square (1- (reversi-board-no-of-squares board)))
             (null (aref (reversi-board-squares board) square)))
    (let ((taken (loop for (dx dy) in *reversi-directions*
                       append (squares-to-take-in-direction board player square dx dy))))
      (when taken (cons square taken)))))

(defun all-possible-moves-for-player (board player)
  (loop for square below (reversi-board-no-of-squares board)
        for move = (squares-to-take board player square)
        when move collect move))

(defun number-of-possible-moves-for-player (board player)
  (length (all-possible-moves-for-player board player)))

(defun any-moves-for-player-p (board player)
  (loop for square below (reversi-board-no-of-squares board)
        thereis (squares-to-take board player square)))

(defgeneric game-over-p (game))

(defmethod game-over-p ((board reversi-board))
  (not (or (any-moves-for-player-p board :black) (any-moves-for-player-p board :white))))

(defgeneric score-for-player (game player))

(defmethod score-for-player ((board reversi-board) player)
  (count player (reversi-board-squares board)))

(defgeneric display-board (game &optional stream))

(defmethod display-board ((board reversi-board) &optional (stream *standard-output*))
  (loop for piece across (reversi-board-squares board)
        for index from 1
        do (write-char (ecase piece (:black #\B) (:white #\W) ((nil) #\.)) stream)
        when (zerop (mod index (reversi-board-size board))) do (terpri stream)))


;/ Reversi game

(defclass reversi-game ()
  ((board :initarg :board :initform (make-instance 'reversi-board) :reader reversi-game-board)
   (player :initarg :player :initform :black :accessor game-player)
   (players :initarg :players :initform 1 :accessor game-players)
   (human :initarg :human :initform :black :accessor human-player)
   (black-algorithm :initarg :black-algorithm :initform (default-algorithm-for-player :black)
                    :reader black-algorithm)
   (white-algorithm :initarg :white-algorithm :initform (default-algorithm-for-player :white)
                    :reader white-algorithm)
   (update-callback :initarg :update-callback :initform nil :reader reversi-game-update-callback)
   (message-function :initarg :message-function :initform nil :reader reversi-game-message-function)))

(defun reversi-game-size (game)
  (reversi-board-size (reversi-game-board game)))

(defun new-game (game)
  (initialize-board (reversi-game-board game))
  (setf (game-player game) :black)
  (when (and (= (game-players game) 1) (eq (human-player game) :white))
    (play-moves-for-player game))
  (note-game-updated game))

(defun note-game-updated (game)
  (when (reversi-game-update-callback game)
    (funcall (reversi-game-update-callback game) game))
  (display-score game))

(defmethod game-over-p ((game reversi-game))
  (game-over-p (reversi-game-board game)))

(defun algorithm-for-player (game player)
  (ecase player
    (:white (white-algorithm game))
    (:black (black-algorithm game))))

(defun advance-player (game)
  (let ((next (other-player (game-player game))))
    (when (any-moves-for-player-p (reversi-game-board game) next)
      (setf (game-player game) next))))

(defun play-move-for-player (game)
  (let* ((board (reversi-game-board game))
         (player (game-player game))
         (moves (all-possible-moves-for-player board player))
         (move (choose-move-for-player (algorithm-for-player game player) board player moves)))
    (when move
      (perform-move board player move)
      (advance-player game)
      (note-game-updated game)
      t)))

(defun play-moves-for-player (game)
  (loop until (or (game-over-p game) (eq (game-player game) (human-player game)))
        while (play-move-for-player game)))


;/ Play the piece the player requests

(defun reversi-game-play-square (game square)
  (let* ((board (reversi-game-board game))
         (player (game-player game))
         (move (squares-to-take board player square)))
    (when (and move (or (= (game-players game) 2)
                        (and (= (game-players game) 1) (eq player (human-player game)))))
      (perform-move board player move)
      (advance-player game)
      (when (= (game-players game) 1) (play-moves-for-player game))
      (note-game-updated game)
      t)))

(defun play-both-players (game)
  (and (not (game-over-p game)) (play-move-for-player game)))

(defun choose-players (game type)
  (ecase type
    ((:white :black)
     (setf (game-players game) 1 (human-player game) type))
    (:computers (setf (game-players game) 0))
    (:two-players (setf (game-players game) 2)))
  (cond ((game-over-p game) (new-game game))
        ((= (game-players game) 1) (play-moves-for-player game)))
  (note-game-updated game))

(defmethod display-board ((game reversi-game) &optional (stream *standard-output*))
  (display-board (reversi-game-board game) stream))

(defun display-message (game message)
  (when (reversi-game-message-function game)
    (funcall (reversi-game-message-function game) message)))


;/ Score handling

(defmethod score-for-player ((game reversi-game) player)
  (score-for-player (reversi-game-board game) player))

(defun display-current-score (game)
  (display-message game (format nil "~A to move. Black ~D, White ~D"
                                (name-for-player (game-player game))
                                (score-for-player game :black) (score-for-player game :white))))

(defun display-final-score (game)
  (let ((black (score-for-player game :black)) (white (score-for-player game :white)))
    (display-message game (format nil "~A. Black ~D, White ~D"
                                  (cond ((> black white) "Black wins")
                                        ((> white black) "White wins")
                                        (t "Draw"))
                                  black white))))

(defun display-score (game)
  (if (game-over-p game) (display-final-score game) (display-current-score game)))
