;;; Module:       tetris
;;; Synopsis:     DUIM implementation of the game Tetris
;;; Author:       Richard Tucker
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
; This file defines the game of tetris in the abstract, without methods
; for displaying the state of the board, or processing user input.

; Everything that happens in a game of tetris is the result of an action,
; which can be:
;
; left, right, turn, drop -- player actions
; down                    -- make the pieces fall one square
; tick                    -- a unit of time has passed
; none                    -- dummy action

(defconstant <action>
 (one-of :|left| :|right| :|down| :|drop| :|turn| :|tick| :|none|))

; The <coord> class is a convenient way of dealing with
; integer coordinate pairs, with addition and rotation

(defclass <coord> (<object>) ((dylan-slot
  slot x-coord :: <integer> , :required-init-keyword :x-coord) (dylan-slot
  slot y-coord :: <integer> , :required-init-keyword :y-coord)))

(defconstant <coord-vector> (limited <vector> :of <coord>))

(defmethod xy ((x <integer>) (y <integer>)) (declare (dylan-results (c <coord>)))
  (make <coord> :x-coord x :y-coord y))

(defmethod + ((a <coord>) (b <coord>)) (declare (dylan-results (c <coord>)))
  (xy (+ (x-coord a) (x-coord b)) (+ (y-coord a) (y-coord b))))

(defmethod - ((a <coord>) (b <coord>)) (declare (dylan-results (c <coord>)))
  (xy (- (x-coord a) (x-coord b)) (- (y-coord a) (y-coord b))))

; In a call to the rotate method, r :: <coord> should be the coordinate
; that (1, 0) would rotate to.

(defmethod rotate ((c <coord>) (r <coord>)) (declare (dylan-results (c <coord>)))
  (xy (- (* (x-coord c) (x-coord r)) (* (y-coord c) (y-coord r)))
     (+ (* (x-coord c) (y-coord r)) (* (y-coord c) (x-coord r)))))

; An object of class <board> represents a game of tetris.
; width           of the board in squares,
; height          of the board in squares,
; wall            the current colour of each square,
; fixed           whether each square is part of the fixed wall,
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
; finished?       true when the game is over
;
; (0,0) is the top left corner of the board

(defclass <board> (<object>) ((dylan-slot
  constant slot width :: <integer> , :required-init-keyword :width) (dylan-slot
  constant slot height :: <integer> , :required-init-keyword :height) (dylan-slot
  slot wall :: <array>) (dylan-slot
  slot fixed :: <array>) (dylan-slot
  constant slot back-colour = make-rgb-color (0 , 0 , 0)) (dylan-slot
  constant slot full-row-colour = make-rgb-color (1 , 1 , 1)) (dylan-slot
  slot pieces :: <deque>) (dylan-slot
  slot full-rows :: <vector>) (dylan-slot
  slot score :: <integer>) (dylan-slot
  slot time :: <integer>) (dylan-slot
  slot next-time :: <integer>) (dylan-slot
  slot piece-frequency :: <integer>) (dylan-slot
  slot fall-frequency :: <integer>) (dylan-slot
  slot speed :: <real>) (dylan-slot
  slot finished? :: <boolean>)))

(defmethod initialize ((board <board>) &key)
  (next-method)
  (restart-game board))

; Start a new game
; This means resetting the score, times and speeds, and
; clearing the board

(defmethod restart-game ((board <board>))
  (setf (score board) 0)
  (setf (time board) 0)
  (setf (next-time board) 0)
  (setf (piece-frequency board) 30)
  (setf (fall-frequency board) 2)
  (setf (speed board) .) 3
  (setf (finished? board) nil)
  (setf (pieces board) (make <deque>))
  (setf (wall board) (make <array>
    :dimensions (vector (width board) (height board)) :fill (back-colour board)))
  (setf (fixed board) (make <array>
    :dimensions (vector (width board) (height board)) :fill nil))
  (update-pieces board)
  (setf (full-rows board) (make <vector> :size (height board) :fill nil)))

; Make the game harder as the score increases, by gradually
; increasing the frequency with which pieces appear. When
; it has reached a maximum, we reset it and speed the whole
; game up slightly

(defmethod increment-score ((board <board>))
  (setf (score board) (+ (score board) 1))
  (setf (piece-frequency board) (- (piece-frequency board) 1))
  (cond ((< (piece-frequency board) 8)
    (setf (piece-frequency board) 30)
    (setf (speed board) (* (speed board) 0.6)))))

; A square is vacant if (a) it is within the board and
; (b) it is not part of the wall. We test (a) first to
; avoid invalid array accesses.

(defmethod vacant? ((board <board>) (c <coord>)) (declare (dylan-results (r <boolean>)))
  (multiple-value-bind (x y) (values (x-coord c) (y-coord c)))
  (cond ((or (or (or (< x 0) (< y 0)) (>= x (width board))) (>= y (height board)))
    nil)
  (t
    (not (aref (fixed board) x y)))))

; Check to see if all the squares in the specified row
; are part of the wall. If so, highlight the row and add
; it to the set of full rows.

(defmethod check-row-full ((board <board>) (row <integer>))
  (block exit
    (cond ((aref (full-rows board) row)
      (exit)))
    (loop for i :: <integer> from 0 below board . width do
      (cond ((not (aref (fixed board) i row))
        (exit))))
    (setf (aref (full-rows board) row) t)
    (loop for i :: <integer> from 0 below board . width do
      (setf (aref (wall board) i row) (full-row-colour board)))
    (increment-score board)))

; Remove full rows from the board, copying the rows
; above them.

(defmethod remove-full-rows ((board <board>))

  ; first check to see if there are any full rows

  (cond ((any? identity (full-rows board))

    (funcall ; if so "undraw" all the pieces from the board

    do (curry unwop board) (pieces board))

    ; loop over the rows, from the bottom up.
    ; to-row is a row in the board, and from-row is the row we
    ; must copy over it. Initially, they are the same, and of
    ; course we won't actually do any copying when from-row = to-row.
    ; Each time round the loop, they are both moved up one row.

    (let ((row (- (height board) 1))))
    (loop for to-row from row to 0 by -1 , from-row from row by -1 do

      ; If from-row is full, decrement it until it isn't.
      ; n.b. if row 0 (the top row) is full,
      ; this may result in from-row becoming -1 or less.

      (loop while (and (>= from-row 0) (aref (full-rows board) from-row)) do
        (setf (aref (full-rows board) from-row) nil)
        (setf from-row (- from-row 1)))

      ; If from-row is < 0, we don't copy, just set to-row to empty.

      (cond ((< from-row 0)
        (loop for i from 0 below board . width do
          (setf (aref (wall board) i to-row) (back-colour board))
          (setf (aref (fixed board) i to-row) nil)))

          ; otherwise copy from-row onto to-row, if they are different

      ((not (equal from-row to-row))
        (loop for i from 0 below board . width do
          (setf (aref (wall board) i to-row) (aref (wall board) i from-row))
          (setf (aref (fixed board) i to-row) (aref (fixed board) i from-row))))))

    (funcall ; all done, so "draw" the pieces again

    do (curry wop board) (pieces board)))))

; An instance of <piece> represent a falling piece. It has the
; following slots:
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

(defclass <piece> (<object>) ((dylan-slot
  constant slot colour :: <color> ,
    :required-init-keyword :colour) (dylan-slot
  constant slot shape :: <coord-vector> ,
    :required-init-keyword :shape) (dylan-slot
  slot centre :: <coord>) (dylan-slot
  slot location :: <position>)))

(defmethod initialize ((me <piece>) &key)
  (next-method)
  (let ((n (aref (dimensions (shape me)) 0))) (declare (dylan-type n <integer>)))

  ; compute the centre of gravity times 2 by adding up all the
  ; coordinates, multiplying by 2, then dividing by the number of
  ; squares in the piece and rounding

  (let ((c (reduce + (xy 0 0) (shape me)))) (declare (dylan-type c <coord>)))
  (setf (centre me) (xy (round/ (* 2 (x-coord c)) n) (round/ (* 2 (y-coord c)) n)))
  (setf (location me) (make <position> :offset (xy 5 2) :rotation (xy 1 0))))

; An instance of <position> represent the position of a piece
; on the board, as an (x,y) offset and a rotation vector. The
; offset gives the coordinates of nearest square to the
; centre-of-gravity of the piece.

(defclass <position> (<object>) ((dylan-slot
  slot offset :: <coord> , :init-keyword :offset) (dylan-slot
  slot rotation :: <coord> , :init-keyword :rotation)))

; Duplicate a position

(defmethod dup ((p <position>)) (declare (dylan-results (q <position>)))
  (let ((q (make <position>))))
  (setf (offset q) (xy (x-coord (offset p)) (y-coord (offset p))))
  (setf (rotation q) (xy (x-coord (rotation p)) (y-coord (rotation p))))
  q)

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

(defmethod cells ((piece <piece>) (pos <position>))
 (declare (dylan-results (r <coord-vector>)))
  (let ((centre (rotate (centre piece) (rotation pos)))))
  (let ((offset (- (offset pos)
    (xy (floor/ (x-coord centre) 2) (floor/ (y-coord centre) 2))))))
  (map-as <coord-vector>
         (lambda ((c <coord>))
           (+ (rotate c (rotation pos)) offset))
         (shape piece)))

; Would a piece fit on the board in a given position?

(defmethod fits? ((board <board>) (piece <piece>) (pos <position>))
  (every? (lambda (c) (vacant? board c)) (cells piece pos)))

; "Draw" a piece. This doesn't really draw it on screen, just
; sets the relevant board squares to the right colour.

(defmethod wop ((board <board>) (piece <piece>))
  (loop for p in cells (piece , piece . location) do
    (setf (aref (wall board) (x-coord p) (y-coord p)) (colour piece))))

; "Undraw" a piece. This doesn't really remove it from the
; screen, just sets the relevant board squares to the
; background colour.

(defmethod unwop ((board <board>) (piece <piece>))
  (loop for p in cells (piece , piece . location) do
    (setf (aref (wall board) (x-coord p) (y-coord p)) (back-colour board))))

; Cause a piece to stick in place, and become part of the
; fixed wall. In doing the, we may cause rows to
; become full, so we also notice the range of rows occupied
; by the piece, and check whether each is now full.
; We also have to remove it from the set of falling pieces.

(defmethod stick ((board <board>) (piece <piece>))
  (let ((miny 0)))
  (let ((maxy (- (height board) 1))))
  (loop for p in cells (piece , piece . location) do
    (setf (aref (fixed board) (x-coord p) (y-coord p)) t)
    (cond ((< (y-coord p) miny)
      (setf miny (y-coord p)))
    ((> (y-coord p) maxy)
      (setf maxy (y-coord p)))))
  (remove! (pieces board) piece)
  (loop for row from miny to maxy do
    (check-row-full board row)))

; Move a piece left, right, or down, or turn it, if possible.
; Returns true if the attempted move was successful.

(defmethod move-if-possible
    ((board <board>) (piece <piece>) (action <action>))
 (declare (dylan-results (r <boolean>)))

  ; Take a copy of the piece's location

  (let ((pos (dup (location piece)))))

  ; Update the copy of the location according to the action

  (dylan-select action
    :|left| => (setf (x-coord (offset pos)) (- (x-coord (offset pos)) 1))
    :|right| => (setf (x-coord (offset pos)) (+ (x-coord (offset pos)) 1))
    :|down| => (setf (y-coord (offset pos)) (+ (y-coord (offset pos)) 1))
    :|turn| => (setf (rotation pos) (rotate (rotation pos) (xy 0 -1))))

  ; If it would fit, update the piece's location and draw it.

  (cond ((fits? board piece pos)
    (unwop board piece)
    (setf (location piece) pos)
    (wop board piece)
    t)))

; Process an action.

(defmethod act ((board <board>) (action <action>))

  ; Don't do anything if the game is over.

  (cond ((not (finished? board))
    (dylan-select action

      ; Drop applies only to the first (i.e. lowest) falling piece
      ; It should move down until it can't any more, and then stick.

      :|drop| =>
        (let ((p (first (pieces board)))))
        (loop while (move-if-possible board p :|down|) do)
        (stick board p)

      ; Tick causes full rows to be removed, and every
      ; board.fall-frequency ticks, all the falling pieces
      ; move down one square. A piece that can't move down gets
      ; stuck.

      ; n.b. We first try to move all the pieces down, _then_ stick
      ; the ones that didn't. If instead we called stick(board, p)
      ; within the first loop, we'd be in trouble, because stick
      ; would modify the set (board.pieces) we are iterating over.

      :|tick| =>
        (remove-full-rows board)
        (cond ((equal (modulo (time board) (fall-frequency board)) 0)
          (let ((stuck (make <deque>))))
          (loop for p in board . pieces do
            (cond ((not (move-if-possible board p :|down|))
              (push stuck p))))
          (loop for p in stuck do
            (stick board p))))
        (setf (time board) (+ (time board) 1))

        ; Other actions (left, right, turn) cause all pieces to
        ; move, if they can.

        otherwise
          (loop for p in board . pieces do
            (move-if-possible board p action)))
    (update-pieces board))))

; Create a new falling piece, if it is time for one, or if
; there are no pieces currently falling. This method also
; calculates and sets the time at which the next piece should
; appear.

(defmethod update-pieces ((board <board>))
  (cond ((or (empty? (pieces board)) (>= (time board) (next-time board)))
    (let ((piece (new-piece))))
    (wop board piece)
    (push-last (pieces board) piece)
    (setf (next-time board) (+ (time board) (piece-frequency board)))
    (cond ((not (fits? board piece (location piece)))
      (setf (finished? board) t))))))

; Create a new piece, by choosing one of the standard types at random.

(defmethod new-piece ()
  (let ((piece-type (element $standard-pieces (random (size $standard-pieces))))))
  (make piece-type))

(defclass <red-piece> (<piece>) ((dylan-slot
  keyword :colour = make-rgb-color (1 , 0 , 0)) (dylan-slot
  keyword :shape = as (<coord-vector> ,
                      vector (xy (0 , 0) , xy (1 , 0) , xy (2 , 0) , xy (3 , 0))))))

(defclass <blue-piece> (<piece>) ((dylan-slot
  keyword :colour = make-rgb-color (0 , 0 , 1)) (dylan-slot
  keyword :shape = as (<coord-vector> ,
                      vector (xy (0 , 0) , xy (1 , 0) , xy (0 , 1) , xy (1 , 1))))))

(defclass <orange-piece> (<piece>) ((dylan-slot
  keyword :colour = make-rgb-color (1 , . 7 , 0)) (dylan-slot
  keyword :shape = as (<coord-vector> ,
                      vector (xy (0 , 0) , xy (1 , 0) , xy (2 , 0) , xy (1 , 1))))))

(defclass <cyan-piece> (<piece>) ((dylan-slot
  keyword :colour = make-rgb-color (0 , . 8 , 1)) (dylan-slot
  keyword :shape = as (<coord-vector> ,
                      vector (xy (0 , 0) , xy (1 , 0) , xy (1 , 1) , xy (2 , 1))))))

(defclass <green-piece> (<piece>) ((dylan-slot
  keyword :colour = make-rgb-color (0 , 1 , . 2)) (dylan-slot
  keyword :shape = as (<coord-vector> ,
                      vector (xy (0 , 1) , xy (1 , 1) , xy (1 , 0) , xy (2 , 0))))))

(defclass <grey-piece> (<piece>) ((dylan-slot
  keyword :colour = make-rgb-color (. 7 , . 7 , . 7)) (dylan-slot
  keyword :shape = as (<coord-vector> ,
                      vector (xy (0 , 0) , xy (1 , 0) , xy (2 , 0) , xy (0 , 1))))))

(defclass <purple-piece> (<piece>) ((dylan-slot
  keyword :colour = make-rgb-color (1 , . 2 , 1)) (dylan-slot
  keyword :shape = as (<coord-vector> ,
                      vector (xy (0 , 0) , xy (1 , 0) , xy (2 , 0) , xy (2 , 1))))))

(defconstant $standard-pieces (vector <red-piece> <blue-piece> <orange-piece>
           <purple-piece> <green-piece>
           <grey-piece> <cyan-piece>))

