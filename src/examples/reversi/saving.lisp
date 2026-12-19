;;; Module:       reversi
;;; Author:       Jonathon Lee
;;; Synopsis:     Reversi game extensions (2)
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.reversi)

; this file contains changes to the reversi example.
; it adds the functionality of saving/loading games.

(defun number-for-piece (piece)
  (ecase piece (:white 1) (:black 2) ((nil) 0)))

(defun piece-for-number (number)
  (ecase number (1 :white) (2 :black) (0 nil)))

(defun reversi-square-write-data (square stream)
  (write-byte (number-for-piece square) stream))

(defun reversi-board-write-data (board stream)
  (map nil (lambda (square) (reversi-square-write-data square stream))
       (reversi-board-squares board)))

(defun reversi-board-read-data (board stream)
  (map-into (reversi-board-squares board) (lambda () (piece-for-number (read-byte stream)))))

(defun reversi-game-encode-players (game stream)
  (write-byte (game-players game) stream)
  (write-byte (number-for-piece (game-player game)) stream))

(defun reversi-game-write-data (game stream)
  (reversi-board-write-data (reversi-game-board game) stream)
  (reversi-game-encode-players game stream))

(defun reversi-game-decode-players (stream)
  (let ((players (read-byte stream))
        (player (piece-for-number (read-byte stream))))
    (check-type players (integer 0 2))
    (check-type player player)
    (values players player)))

(defun reversi-game-read-data (game stream)
  ;; Decode and validate before replacing the current position.
  (let ((board (make-instance 'reversi-board :size (reversi-game-size game))))
    (reversi-board-read-data board stream)
    (multiple-value-bind (players player) (reversi-game-decode-players stream)
      (when (read-byte stream nil)
        (error "The file has extra data or a different board size."))
      (copy-board (reversi-game-board game) board)
      (setf (game-players game) players (game-player game) player (human-player game) player))))

(defun reversi-game-save-game (game file)
  (with-open-file (stream file :direction :output :element-type '(unsigned-byte 8)
                         :if-exists :supersede)
    (reversi-game-write-data game stream)))

(defun reversi-game-load-game (game file)
  (with-open-file (stream file :direction :input :element-type '(unsigned-byte 8))
    (reversi-game-read-data game stream))
  (note-game-updated game))
