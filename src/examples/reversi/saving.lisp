;;; Module:       reversi
;;; Author:       Jonathon Lee
;;; Synopsis:     Reversi game extensions (2)
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(setf ; this file contains changes to the reversi example.
; it adds the functionality of saving/loading games.

*changed2?* t)

(defmethod number-for-piece
    ((piece <piece>)) (declare (dylan-results (int <integer>)))
  (dylan-select piece
    :|white| => 1
    :|black| => 2
    otherwise => 0))

(defmethod piece-for-number
    ((int <integer>)) (declare (dylan-results (piece <piece>)))
  (dylan-select int
    1 => :|white|
    2 => :|black|
    otherwise => nil))

(defmethod reversi-square-write-data
    ((square <piece>) (stream <file-stream>))
 (declare (dylan-results))
  (write-element stream (number-for-piece square)))

(defmethod reversi-board-write-data
    ((board <reversi-board>) (stream <file-stream>))
 (declare (dylan-results))
  (let ((squares (reversi-board-squares board))))
  (loop for square from 0 below size (squares) do
    (reversi-square-write-data (aref squares square) stream)))

(defmethod reversi-board-read-data
    ((board <reversi-board>) (stream <file-stream>))
 (declare (dylan-results))
  (let ((squares (reversi-board-squares board))))
  (loop for square from 0 below size (squares) do
    (let ((this (read-element stream))))
    (setf (aref squares square) (piece-for-number this))))

(defmethod reversi-game-encode-players
    ((game <reversi-game>) (stream <file-stream>)) (declare (dylan-results))
  (let ((players (%players game))))
  (let ((player (%player game))))
  (write-element stream players)
  (write-element stream (number-for-piece player)))

(defmethod reversi-game-write-data
    ((game <reversi-game>) (stream <file-stream>))
 (declare (dylan-results))
  (let ((board (reversi-game-board game))))
  (reversi-board-write-data board stream)
  (reversi-game-encode-players game stream))

(defmethod reversi-game-decode-players
    ((game <reversi-game>) (stream <file-stream>)) (declare (dylan-results))
  (setf (%players game) (read-element stream))
  (setf (%player game) (piece-for-number (read-element stream))))

(defmethod reversi-game-read-data
    ((game <reversi-game>) (stream <file-stream>))
 (declare (dylan-results))
  (let ((board (reversi-game-board game))))
  (reversi-board-read-data board stream)
  (reversi-game-decode-players game stream))

(defmethod reversi-game-save-game
    ((game <reversi-game>) (file <pathname>)) (declare (dylan-results))
  (let ((file-stream (make <file-stream> :locator file :direction :|output|
           :element-type <byte>))))
  (reversi-game-write-data game file-stream)
  (close file-stream))

(defmethod reversi-game-load-game
    ((game <reversi-game>) (file <pathname>)) (declare (dylan-results))
  (let ((file-stream (make <file-stream> :locator file :direction :|input|
                         :element-type <byte>))))
  (reversi-game-read-data game file-stream)
  (close file-stream)
  (note-game-updated game))
