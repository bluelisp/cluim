;;; Module:       pente
;;; Author:       James Kirsch
;;; Synopsis:     Pente game
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
; Constants

(defparameter *pente-square-size* 40 (declare (dylan-type *pente-square-size* <integer>)))
(defparameter *rows* 9 (declare (dylan-type *rows* <integer>)))
(defparameter *columns* 9 (declare (dylan-type *columns* <integer>)))

(defconstant $directions (vector (vector -1 -1) (vector 0 -1) (vector 1 -1)
      (vector -1 0) (vector 1 0)
      (vector -1 1) (vector 0 1) (vector 1 1)))

(defconstant $capture-masks
  (progn
    (let ((masks (make <array> :dimensions (list 2)))))
    (setf (aref masks 0) 1221)
    (setf (aref masks 1) 2112)
    masks))

(defconstant $five-in-a-row-masks
  (progn
    (let ((masks (make <array> :dimensions (list 2)))))
    (setf (aref masks 0) 11111)
    (setf (aref masks 1) 22222)
    masks))

; Current player = 1 or 2
(defconstant <turn> (limited <integer> :min 1 :max 2))

(defclass <pente-game> (<object>) ((dylan-slot
  slot pente-board :: false-or (<simple-object-vector>) = nil ,
    :init-keyword :pente-squares) (dylan-slot
  slot turn :: <turn> = 1 ,
    :init-keyword :turn) (dylan-slot
  constant slot captures :: <array> = make (<array> , :dimensions #(2)) ,
    :init-keyword :captures) (dylan-slot
  slot game-over? :: <boolean> = nil)))

(defmethod initialize ((game <pente-game>) &key)
  (next-method)
  (setf (aref (captures game) 0) 0)
  (setf (aref (captures game) 1) 0))

(defconstant <square-occupied> (false-or <turn>))

; Code related to drawing and mainting a single pente square

(defclass <pente-square-pane> (<simple-pane>) ((dylan-slot
  constant slot square-coordinates :: <vector> ,
    :init-keyword :coordinates) (dylan-slot
  slot square-occupied :: <square-occupied> = nil) (dylan-slot
  constant slot square-color :: <color> = $white ,
    :init-keyword :color)))

(defmethod square-value ((square <pente-square-pane>)) (declare (dylan-modifiers inline))
 (declare (dylan-results (piece-value <integer>)))
  (or (square-occupied square) 0))

; Sets a pente square to either blank, player 1, or player 2;

(defmethod pente-square-setter
    ((value <square-occupied>) (square <pente-square-pane>))
 (declare (dylan-results))
  (setf (square-occupied square) value)
  (cond ((sheet-mapped? square)
    (repaint-sheet square $everywhere))))

; Paints a pente piece (on top of the already painted square)

(defmethod draw-pente-piece
    ((pente-square <pente-square-pane>) (medium <medium>))
 (declare (dylan-results))
  (when (square-occupied pente-square)
    (multiple-value-bind (left top right bottom) (box-edges pente-square))
    (let ((half-width (floor/ (- right left) 2))))
    (let ((half-height (floor/ (- bottom top) 2))))
    (let ((x-radius (floor/ (- right left) 3))))
    (let ((y-radius (floor/ (- bottom top) 3))))
    (let ((color (dylan-select square-occupied (pente-square)
                  1 => $red
                  2 => $blue
                  otherwise => $background))))
    (with-drawing-options medium :brush color
      (draw-ellipse medium (+ left half-width) (+ top half-height)
                   x-radius 0 0 y-radius :filled? t)
      ;draw-circle(medium, left + half-width, top + half-height,
        ;          radius, filled: #t)
    )))

; Paints a single pente-square

(defmethod handle-repaint
    ((square <pente-square-pane>) (medium <medium>) (region <region>))
 (declare (dylan-results))
  (debug-message "repainting")
  (multiple-value-bind (left top right bottom) (box-edges square))
  (with-drawing-options medium :brush (default-background square)
    (draw-rectangle medium left top right bottom :filled? t))
  (with-drawing-options medium :brush (square-color square)
    (let ((middlex (floor/ (- right left) 2))))
    (let ((middley (floor/ (- bottom top) 2))))
    (draw-line medium middlex top middley bottom)
    (draw-line medium left middley right middley))
  (cond ((square-occupied square)
    (draw-pente-piece square medium))))


; If someone clicks on the pente board. . .

(defmethod handle-event
    ((pente-square <pente-square-pane>) (event <button-release-event>))
 (declare (dylan-results))
  (let ((frame (sheet-frame pente-square))))
  (cond (frame
    (cond ((game-over? (game frame))
      (beep pente-square))
    ((and (eq (event-button event) $left-button)
              (not (square-occupied pente-square)))
      (add-pente-piece-to-board pente-square frame))))))


; Pente game class - keeps track of board, turn, number of captures

; Pente frame

(define-frame <pente-frame> <simple-frame>
  constant slot game :: (equal (false-or <pente-game>) (make <pente-game>)) ,
    :init-keyword :game

  pane (pente-frame-table-pane frame)
      (make <grid-layout>
           :children (pente-frame-squares frame)
           :cell-space-requirement (make <space-requirement>
                                        :width *pente-square-size*
                                        :height *pente-square-size*)
           :rows *rows*
           :columns *columns*
           :spacing 0)

  pane (buttons frame)
      (make <push-button>
           :label "New game"
           :activate-callback new-game)

  pane (status frame)
    (make <status-bar>)

  pane (main-layout frame)
    (vertically :spacing 10
      (horizontally :spacing 2 :x-alignment :|center|
        (buttons frame))
      (pente-frame-table-pane frame))

  pane (exit-button frame)
    (make <push-menu-button>
         :label "E&xit"
         :activate-callback (lambda (button)
                              (exit-frame (sheet-frame button))))
  pane (game-menu frame)
    (make <menu>
         :label "&Game"
         :children (vector (make <menu-button>
                               :label "New Game"
                               :activate-callback new-game)
                          (make <push-menu-box>
                               :children (vector (exit-button frame)))))
  (menu-bar frame)
    (make <menu-bar>
         :children (vector (game-menu frame)))

  (layout frame)
    (main-layout frame)

  (status-bar frame)
    (status frame))

(defmethod format-to-status-bar
    ((frame <pente-frame>) (format-string <string>) &rest message-args)
 (declare (dylan-results))
  (let ((status-bar (frame-status-bar frame))))
  (let ((message (apply format-to-string format-string message-args))))
  (setf (gadget-label status-bar) message))

(defmethod clear-status-bar ((frame <pente-frame>)) (declare (dylan-modifiers inline))
 (declare (dylan-results))
  (format-to-status-bar frame ""))

(defmethod pente-frame-squares ((frame <pente-frame>))
 (declare (dylan-results (squares <simple-object-vector>)))
  (or (pente-board (game frame))
  (progn
      (setf (pente-board (game frame)) (make-pente-board)))))

(defmethod make-pente-board () (declare (dylan-results (squares <simple-object-vector>)))
  (let ((squares (make <simple-object-vector>
                     :size (* *rows* *columns*)))))
  (let ((half-row (truncate/ *rows* 2))))
  (let ((half-column (truncate/ *columns* 2))))
  (let ((index 0)) (declare (dylan-type index <integer>)))
  (loop for i from 0 below *rows* do
    (loop for j from 0 below *columns* do
      (setf (aref squares index) (make <pente-square-pane>
                             :coordinates (vector i j)
                             :color (cond ((and (eq i half-row) (eq j half-column))
                                      $red)
                                    (t
                                      $white))))
      (setf index (+ index 1))))
  (debug-message "board created")
  squares)

; Adds a players pente piece to the board, then checks for captures or wins

(defmethod add-pente-piece-to-board
    ((square <pente-square-pane>) (frame <pente-frame>))
 (declare (dylan-results))
  (pente-square-setter (turn (game frame)) square)
  (cond ((or (check-five-in-a-row? square frame)
      (check-capture? square frame))
    (setf (game-over? (game frame)) t)
    (format-to-status-bar frame "Game over!"))
  (t
    (setf (turn (game frame)) (+ (modulo (turn (game frame)) 2) 1)))))

(defmethod add-collections ((vector1 <vector>) (vector2 <vector>))
 (declare (dylan-results (result <vector>)))
  (map + vector1 vector2))

(defmethod check-capture?
    ((pente-square <pente-square-pane>) (pente-frame <pente-frame>))
 (declare (dylan-results (win? <boolean>)))
  (let ((turn (- (turn (game pente-frame)) 1))))
  (loop for dir in $directions do
    (cond ((eq (aref $capture-masks turn) (board-mask dir 4 pente-square pente-frame))
      (let ((next-square (find-next-square pente-frame pente-square dir))))
      (pente-square-setter nil next-square)
      (setf next-square (find-next-square pente-frame next-square dir))
      (pente-square-setter nil next-square)
      (setf (aref (captures (game pente-frame)) turn) (+ (aref (captures (game pente-frame)) turn) 1)))))
  (cond ((eq (aref (captures (game pente-frame)) turn) 5)
    t) ; win the game
  (t
    nil)))

(defmethod check-five-in-a-row?
    ((pente-square <pente-square-pane>) (pente-frame <pente-frame>))
 (declare (dylan-results (win? <boolean>)))
  (let ((turn (- (turn (game pente-frame)) 1))))
  (block return
    (loop for direction in $directions do
      (let ((current-square pente-square)))
      (let ((opposite-direction (opposite-direction direction))))
      (loop for unused from 1 to 3 do        ; repeat 3 times
        (cond (current-square
          (cond ((eq (aref $five-in-a-row-masks turn)
                (board-mask direction 5 current-square pente-frame))
            (funcall ;debug-message("five in a row found");
            return t)))
          (setf current-square
            (find-next-square pente-frame current-square opposite-direction))))))
    nil))

(defmethod opposite-direction ((direction <vector>))
 (declare (dylan-results (opposite-direction <vector>)))
  (vector (* -1 (first direction)) (* -1 (second direction))))

(defmethod in-bounds? ((vector <vector>))
 (declare (dylan-results (in-bounds? <boolean>)))
  (cond ((and (and (and (>= (first vector) 0) (< (first vector) *rows*))
      (>= (second vector) 0)) (< (second vector) *columns*))
    t)
  (t
    nil)))

(defmethod find-next-square
    ((frame <pente-frame>) (square <pente-square-pane>)
     (next-coordinates <vector>))
 (declare (dylan-results (square (false-or <pente-square-pane>))))
  (let ((pos (add-collections next-coordinates (square-coordinates square)))))
  (cond ((in-bounds? pos)
    (let ((row (aref pos 0))))
    (let ((col (aref pos 1))))
    (let ((index (+ (* row *columns*) col))))
    (aref (pente-board (game frame)) index))))

; Return an integer that encodes the set of pieces within DISTANCE
; of SQUARE, in direction DIRECTION.
(defmethod board-mask
    ((direction <vector>) (distance <integer>)
     (square <pente-square-pane>) (pente-frame <pente-frame>))
 (declare (dylan-results (mask <integer>)))
  (let ((pos (add-collections direction (square-coordinates square)))))
  (cond ((in-bounds? pos)
    (cond ((eq distance 1)
      (square-value square))
    (t
      (let ((row (aref pos 0))))
      (let ((col (aref pos 1))))
      (let ((index (+ (* row *columns*) col))))
      (+ (square-value square)
        (* 10 (board-mask direction (- distance 1)
                        (aref (pente-board (game pente-frame)) index)
                        pente-frame))))))
  (t
    3)     ; never equals a winning mask value.
  ))

(defmethod new-game (button)
  (let ((frame (sheet-frame button))))
  (setf (game-over? (game frame)) nil)
  (setf (turn (game frame)) 1)
  (setf (aref (captures (game frame)) 0) 0)
  (setf (aref (captures (game frame)) 1) 0)
  (loop for i from 0 below *rows* * *columns* do
    (pente-square-setter nil (aref (pente-board (game frame)) i)))
  (clear-status-bar frame))

(defmethod play-pente ()
  (start-frame (make <pente-frame> :title "Pente")))

