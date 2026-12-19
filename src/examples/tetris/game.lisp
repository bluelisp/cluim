;;; Module:       tetris
;;; Synopsis:     DUIM implementation of the game Tetris
;;; Author:       Richard Tucker
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.tetris)

; This file defines the game of tetris in the abstract, without methods
; for displaying the state of the board, or processing user input.

; Everything that happens in a game of tetris is the result of an action:
; left, right, turn, drop -- player actions
; down                    -- make the pieces fall one square
; tick                    -- a unit of time has passed
; none                    -- dummy action

(deftype action () '(member :left :right :down :drop :turn :tick :none))

; The <coord> class is a convenient way of dealing with
; integer coordinate pairs, with addition and rotation

(defstruct (coord (:constructor xy (x-coord y-coord)))
  (x-coord 0 :type integer :read-only t)
  (y-coord 0 :type integer :read-only t))

(defun coord+ (a b)
  (xy (+ (coord-x-coord a) (coord-x-coord b)) (+ (coord-y-coord a) (coord-y-coord b))))

(defun coord- (a b)
  (xy (- (coord-x-coord a) (coord-x-coord b)) (- (coord-y-coord a) (coord-y-coord b))))

; In a call to the rotate method, R is the coordinate
; that (1, 0) would rotate to.

(defun rotate (c r)
  (xy (- (* (coord-x-coord c) (coord-x-coord r)) (* (coord-y-coord c) (coord-y-coord r)))
      (+ (* (coord-x-coord c) (coord-y-coord r)) (* (coord-y-coord c) (coord-x-coord r)))))

; An object of class <board> represents a game of tetris.
; width           of the board in squares,
; height          of the board in squares,
; wall            the current colour of each fixed square,
; back-colour     the background colour (black by default),
; full-row-colour the colour to use in highlighting full rows,
; pieces          the set of currently falling pieces,
; full-rows       the set of (y-coordinates of) rows that are currently
;                 full, and hence awaiting removal,
; score           the current score,
; time            the number of tick events received so far,
; next-time       the time (in ticks) at which the next piece
;                 should appear,
; piece-frequency the current time (in ticks) between pieces,
; fall-frequency  the time (in ticks) it takes for each piece to
;                 fall by one square,
; speed           the time in seconds between tick events,
; finished-p      true when the game is over
;
; (0,0) is the top left corner of the board

(defclass board ()
  ((width :initarg :width :reader width)
   (height :initarg :height :reader height)
   (wall :accessor wall)
   (back-colour :initform +black+ :reader back-colour)
   (full-row-colour :initform +white+ :reader full-row-colour)
   (pieces :accessor pieces)
   (full-rows :accessor full-rows)
   (score :accessor score)
   (time :accessor game-time)
   (next-time :accessor next-time)
   (piece-frequency :accessor piece-frequency)
   (fall-frequency :accessor fall-frequency)
   (speed :accessor tick-interval)
   (finished-p :accessor finished-p)))

(defmethod initialize-instance :after ((board board) &key)
  (restart-game board))

; Start a new game
; This means resetting the score, times and speeds, and
; clearing the board

(defun restart-game (board)
  (setf (score board) 0 (game-time board) 0 (next-time board) 0
        (piece-frequency board) 30 (fall-frequency board) 2 (tick-interval board) 0.3
        (finished-p board) nil (pieces board) nil
        (wall board) (make-array (list (width board) (height board)) :initial-element nil)
        (full-rows board) (make-array (height board) :initial-element nil))
  (update-pieces board))

; Make the game harder as the score increases, by gradually
; increasing the frequency with which pieces appear. When
; it has reached a maximum, we reset it and speed the whole
; game up slightly

(defun increment-score (board)
  (incf (score board))
  (when (< (decf (piece-frequency board)) 8)
    (setf (piece-frequency board) 30
          (tick-interval board) (* 0.6 (tick-interval board)))))

; A square is vacant if (a) it is within the board and
; (b) it is not part of the wall. We test (a) first to
; avoid invalid array accesses.

(defun vacant-p (board cell)
  (let ((x (coord-x-coord cell))
        (y (coord-y-coord cell)))
    (and (<= 0 x (1- (width board))) (<= 0 y (1- (height board)))
         (null (aref (wall board) x y)))))

; Check to see if all the squares in the specified row
; are part of the wall. If so, highlight the row and add
; it to the set of full rows.

(defun check-row-full (board row)
  (when (and (not (aref (full-rows board) row))
             (loop for x below (width board) always (aref (wall board) x row)))
    (setf (aref (full-rows board) row) t)
    (increment-score board)))

; Remove full rows from the board, copying the rows
; above them.

(defun remove-full-rows (board)
  ; first check to see if there are any full rows
  (when (some #'identity (full-rows board))
    ; Loop over rows from the bottom up. Falling pieces are drawn separately.
    (loop with from = (1- (height board))
          for to downfrom from to 0
          do (loop while (and (>= from 0) (aref (full-rows board) from)) do (decf from))
             (unless (= from to)
               (dotimes (x (width board))
                 (setf (aref (wall board) x to) (when (>= from 0) (aref (wall board) x from)))))
             (decf from))
    (fill (full-rows board) nil)))

; An instance of <piece> represents a falling piece.
; colour       colour (for cosmetic purposes only)
; shape        as a vector of coordinates pairs
; centre       centre of gravity times 2
; location     current position and rotation on the board
;
; The centre of gravity is used when determining how a piece
; should rotate. It is stored times 2 to allow a piece to rotate
; correctly about the corner, edge, or centre of a square.
;
; All the standard tetris pieces have only four squares, and are
; connected, but the definitions here do not rely on these
; properties.

(defclass piece ()
  ((colour :initarg :colour :reader colour)
   (shape :initarg :shape :reader shape)
   (centre :accessor centre)
   (location :accessor location)))

(defmethod initialize-instance :after ((piece piece) &key)
  ; compute the centre of gravity times 2 by adding up all the
  ; coordinates, multiplying by 2, then dividing by the number of
  ; squares in the piece and rounding
  (let* ((shape (shape piece))
         (n (length shape))
         (sum (reduce #'coord+ shape :initial-value (xy 0 0))))
    (setf (centre piece) (xy (round (* 2 (coord-x-coord sum)) n)
                             (round (* 2 (coord-y-coord sum)) n))
          (location piece) (make-position :offset (xy 5 2) :rotation (xy 1 0)))))

; An instance of <position> represent the position of a piece
; on the board, as an (x,y) offset and a rotation vector. The
; offset gives the coordinates of nearest square to the
; centre-of-gravity of the piece.

(defstruct position offset rotation)

; Calculate the set of board squares that a piece would occupy
; were it in a given position.
; The procedure for this is:
; (1) rotate the centre of gravity of the piece and calculate the
; necessary offset to make it appear at the required board square.
; (2) rotate the coordinates of each square of the piece, and
; add the offset calculated in (1).
;
; In (1) we have to be careful: the centre-of-gravity is stored
; multiplied by two, and so must be rotated, then divided by 2,
; then rounded. The choice of rounding function is critical: we
; must ensure that the offset is rounded consistently up or down.
; Otherwise, pieces with order 2 rotational symmetry will
; wiggle back and forth when we rotate them.

(defun cells (piece position)
  (let* ((rotation (position-rotation position))
         (centre (rotate (centre piece) rotation))
         (offset (coord- (position-offset position)
                         (xy (floor (coord-x-coord centre) 2) (floor (coord-y-coord centre) 2)))))
    (map 'vector (lambda (cell) (coord+ (rotate cell rotation) offset)) (shape piece))))

; Would a piece fit on the board in a given position?

(defun fits-p (board piece position)
  (let ((other-cells (loop for other in (pieces board) unless (eq other piece)
                           append (coerce (cells other (location other)) 'list))))
    (every (lambda (cell) (and (vacant-p board cell)
                               (not (member cell other-cells :test #'equalp))))
           (cells piece position))))

; Cause a piece to stick in place, and become part of the
; fixed wall. In doing the, we may cause rows to
; become full, so we also notice the range of rows occupied
; by the piece, and check whether each is now full.
; We also have to remove it from the set of falling pieces.

(defun stick (board piece)
  (let ((cells (cells piece (location piece))))
    (loop for cell across cells
          do (setf (aref (wall board) (coord-x-coord cell) (coord-y-coord cell)) (colour piece)))
    (setf (pieces board) (remove piece (pieces board)))
    (dolist (row (remove-duplicates (map 'list #'coord-y-coord cells)))
      (check-row-full board row))))

; Move a piece left, right, or down, or turn it, if possible.
; Returns true if the attempted move was successful.

(defun move-if-possible (board piece action)
  ; Take a copy of the piece's location
  (let ((position (copy-position (location piece))))
    ; Update the copy of the location according to the action
    (ecase action
      (:left (setf (position-offset position) (coord+ (position-offset position) (xy -1 0))))
      (:right (setf (position-offset position) (coord+ (position-offset position) (xy 1 0))))
      (:down (setf (position-offset position) (coord+ (position-offset position) (xy 0 1))))
      (:turn (setf (position-rotation position) (rotate (position-rotation position) (xy 0 -1)))))
    ; If it would fit, update the piece's location and draw it.
    (when (fits-p board piece position)
      (setf (location piece) position)
      t)))

; Process an action.

(defgeneric act (object action))

(defmethod act ((board board) action)
  ; Don't do anything if the game is over.
  (unless (or (finished-p board) (eq action :none))
    (ecase action
      ; Drop applies only to the first (i.e. lowest) falling piece.
      ; It should move down until it can't any more, and then stick.
      (:drop
       (let ((piece (first (pieces board))))
         (loop while (move-if-possible board piece :down))
         (stick board piece)))
      ; Tick causes full rows to be removed, and every
      ; board.fall-frequency ticks, all the falling pieces
      ; move down one square. A piece that can't move down gets stuck.
      (:tick
       (remove-full-rows board)
       (when (zerop (mod (game-time board) (fall-frequency board)))
         ;; Defer sticking pieces until traversal of the falling list is complete.
         (let ((stuck (loop for piece in (pieces board)
                            unless (move-if-possible board piece :down) collect piece)))
           (dolist (piece stuck) (stick board piece))))
       (incf (game-time board)))
      ; Other actions (left, right, turn) cause all pieces to move, if they can.
      ((:left :right :turn :down)
       (dolist (piece (pieces board)) (move-if-possible board piece action))))
    (update-pieces board)))

; Create a new falling piece, if it is time for one, or if
; there are no pieces currently falling. This method also
; calculates and sets the time at which the next piece should
; appear.

(defun update-pieces (board)
  (when (or (null (pieces board)) (>= (game-time board) (next-time board)))
    (let ((piece (new-piece)))
      (if (fits-p board piece (location piece))
          (setf (pieces board) (append (pieces board) (list piece))
                (next-time board) (+ (game-time board) (piece-frequency board)))
          (setf (finished-p board) t)))))

; Create a new piece, by choosing one of the standard types at random.

(defvar *standard-pieces*)

(defun new-piece ()
  (make-instance (aref *standard-pieces* (random (length *standard-pieces*)))))

(defclass red-piece (piece) ()
  (:default-initargs :colour +red+ :shape (vector (xy 0 0) (xy 1 0) (xy 2 0) (xy 3 0))))

(defclass blue-piece (piece) ()
  (:default-initargs :colour +blue+ :shape (vector (xy 0 0) (xy 1 0) (xy 0 1) (xy 1 1))))

(defclass orange-piece (piece) ()
  (:default-initargs :colour (make-rgb-color 1 0.7 0) :shape (vector (xy 0 0) (xy 1 0) (xy 2 0) (xy 1 1))))

(defclass cyan-piece (piece) ()
  (:default-initargs :colour (make-rgb-color 0 0.8 1) :shape (vector (xy 0 0) (xy 1 0) (xy 1 1) (xy 2 1))))

(defclass green-piece (piece) ()
  (:default-initargs :colour (make-rgb-color 0 1 0.2) :shape (vector (xy 0 1) (xy 1 1) (xy 1 0) (xy 2 0))))

(defclass grey-piece (piece) ()
  (:default-initargs :colour (make-rgb-color 0.7 0.7 0.7) :shape (vector (xy 0 0) (xy 1 0) (xy 2 0) (xy 0 1))))

(defclass purple-piece (piece) ()
  (:default-initargs :colour (make-rgb-color 1 0.2 1) :shape (vector (xy 0 0) (xy 1 0) (xy 2 0) (xy 2 1))))

(defparameter *standard-pieces*
  #(red-piece blue-piece orange-piece purple-piece green-piece grey-piece cyan-piece))
