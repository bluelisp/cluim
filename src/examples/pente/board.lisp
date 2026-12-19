;;; Module:       pente
;;; Author:       James Kirsch
;;; Synopsis:     Pente game
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.pente)

; Constants

(defparameter *pente-square-size* 40)
(defparameter *rows* 9)
(defparameter *columns* 9)

(defparameter *directions*
  #(#(-1 -1) #(0 -1) #(1 -1)
    #(-1  0)         #(1  0)
    #(-1  1) #(0  1) #(1  1)))

(defparameter *capture-masks* #(1221 2112))
(defparameter *five-in-a-row-masks* #(11111 22222))

; Current player = 1 or 2
(deftype turn () '(integer 1 2))

(defclass pente-game ()
  ((board :initarg :pente-squares :initform nil :accessor pente-board)
   (turn :initarg :turn :initform 1 :type turn :accessor turn)
   (captures :initarg :captures :initform (vector 0 0) :reader captures)
   (game-over-p :initform nil :accessor game-over-p)))

(deftype square-occupied () '(or null turn))

; Code related to drawing and mainting a single pente square

(defclass pente-square-pane (drawing-pane)
  ((coordinates :initarg :coordinates :reader square-coordinates)
   (occupied :initform nil :type square-occupied :accessor square-occupied)
   (color :initarg :color :initform +white+ :reader square-color))
  (:default-initargs :width *pente-square-size* :height *pente-square-size*
                     :accepts-focus-p nil))

(defun square-value (square)
  (or (square-occupied square) 0))

; Sets a pente square to either blank, player 1, or player 2;

(defun pente-square-setter (value square)
  (setf (square-occupied square) value)
  (repaint square))

; Paints a pente piece (on top of the already painted square)

(defun draw-pente-piece (square medium width height)
  (when (square-occupied square)
    (with-drawing-options (medium :brush (ecase (square-occupied square)
                                          (1 +red+) (2 +blue+)))
      (draw-ellipse medium (floor width 2) (floor height 2)
                    (floor width 3) 0 0 (floor height 3) :filled t))))

; Paints a single pente-square

(defmethod paint-sheet ((square pente-square-pane) (medium medium) region)
  (declare (ignore region))
  (multiple-value-bind (width height) (sheet-size square)
    (draw-rectangle medium 0 0 width height :filled t :color (make-gray-color 0.40))
    (with-drawing-options (medium :brush (square-color square))
      (let ((x (floor width 2)) (y (floor height 2)))
        (draw-line medium x 0 x height)
        (draw-line medium 0 y width y)))
    (draw-pente-piece square medium width height)))


; If someone clicks on the pente board. . .

(defmethod handle-event ((square pente-square-pane) (event button-release-event))
  (let ((frame (sheet-frame square)))
    (when (and frame (= (cluim::button-mask (event-button event)) +left-button+))
      (cond ((game-over-p (game frame)) (cluim::beep square))
            ((not (square-occupied square))
             (add-pente-piece-to-board square frame)))
      t)))


; Pente game class - keeps track of board, turn, number of captures

; Pente frame

(define-frame pente-frame (simple-frame)
  (game :initarg :game :initform (make-instance 'pente-game) :reader game)
  (:pane (pente-frame-table-pane frame)
    (make-instance 'grid-layout :children (pente-frame-squares frame)
                   :cell-space-requirement (make-space-requirement :width *pente-square-size*
                                                                  :height *pente-square-size*)
                   :rows *rows* :columns *columns* :spacing 0))
  (:pane (buttons frame)
    (make-instance 'push-button :label "New game" :activate-callback #'new-game))
  (:pane (status frame)
    (make-instance 'label :label "Red to move"))
  (:pane (main-layout frame)
    (make-instance 'column-layout :spacing 10 :x-alignment :center
                   :children (list (buttons frame) (pente-frame-table-pane frame) (status frame))))
  (:pane (exit-button frame)
    (make-instance 'push-menu-button :label "E&xit"
                   :activate-callback (lambda (button)
                                        (declare (ignore button))
                                        (exit-frame frame))))
  (:pane (game-menu frame)
    (make-instance 'menu :label "&Game"
                   :children (vector (make-instance 'menu-button :label "&New Game"
                                                    :activate-callback #'new-game)
                                     (make-instance 'push-menu-box
                                                    :children (vector (exit-button frame))))))
  (:menu-bar (frame)
    (make-instance 'menu-bar :children (vector (game-menu frame))))
  (:layout (frame) (main-layout frame))
  (:default-initargs :title "Pente"))

(defun format-to-status-bar (frame control &rest arguments)
  (setf (gadget-label (status frame)) (apply #'format nil control arguments)))

(defun clear-status-bar (frame)
  (format-to-status-bar frame "Red to move"))

(defun pente-frame-squares (frame)
  (or (pente-board (game frame))
      (setf (pente-board (game frame)) (make-pente-board))))

(defun make-pente-board ()
  (let ((squares (make-array (* *rows* *columns*)))
        (half-row (floor *rows* 2))
        (half-column (floor *columns* 2)))
    (dotimes (row *rows* squares)
      (dotimes (column *columns*)
        (setf (aref squares (+ (* row *columns*) column))
              (make-instance 'pente-square-pane :coordinates (vector row column)
                             :color (if (and (= row half-row) (= column half-column))
                                        +red+ +white+)))))))

; Adds a players pente piece to the board, then checks for captures or wins

(defun add-pente-piece-to-board (square frame)
  (let ((game (game frame)))
    (pente-square-setter (turn game) square)
    (cond ((or (check-five-in-a-row-p square frame) (check-capture-p square frame))
           (setf (game-over-p game) t)
           (format-to-status-bar frame "~A wins!" (if (= (turn game) 1) "Red" "Blue")))
          ((every #'square-occupied (pente-board game))
           (setf (game-over-p game) t)
           (format-to-status-bar frame "Draw"))
          (t (setf (turn game) (- 3 (turn game)))
             (format-to-status-bar frame "~A to move. Captures ~D–~D"
                                   (if (= (turn game) 1) "Red" "Blue")
                                   (aref (captures game) 0) (aref (captures game) 1))))))

(defun add-collections (vector1 vector2)
  (map 'vector #'+ vector1 vector2))

(defun check-capture-p (square frame)
  (let* ((game (game frame))
         (index (1- (turn game))))
    (loop for direction across *directions*
          when (= (aref *capture-masks* index) (board-mask direction 4 square frame))
            do (let* ((one (find-next-square frame square direction))
                      (two (find-next-square frame one direction)))
                 (pente-square-setter nil one)
                 (pente-square-setter nil two)
                 (incf (aref (captures game) index))))
    (>= (aref (captures game) index) 5))) ; win the game

(defun check-five-in-a-row-p (square frame)
  (let ((mask (aref *five-in-a-row-masks* (1- (turn (game frame))))))
    (some (lambda (direction)
            (let ((opposite (opposite-direction direction)))
              (loop for current = square then (find-next-square frame current opposite)
                    repeat 5 while current
                    thereis (= mask (board-mask direction 5 current frame)))))
          *directions*)))

(defun opposite-direction (direction)
  (map 'vector #'- direction))

(defun in-bounds-p (coordinates)
  (and (<= 0 (aref coordinates 0) (1- *rows*))
       (<= 0 (aref coordinates 1) (1- *columns*))))

(defun find-next-square (frame square direction)
  (let ((position (add-collections direction (square-coordinates square))))
    (when (in-bounds-p position)
      (aref (pente-board (game frame))
            (+ (* (aref position 0) *columns*) (aref position 1))))))

; Return an integer that encodes the set of pieces within DISTANCE
; of SQUARE, in direction DIRECTION.
(defun board-mask (direction distance square frame)
  (cond ((null square) 3) ; never equals a winning mask value.
        ((= distance 1) (square-value square))
        (t (+ (square-value square)
              (* 10 (board-mask direction (1- distance)
                                (find-next-square frame square direction) frame))))))

(defun new-game (button)
  (let* ((frame (sheet-frame button))
         (game (game frame)))
    (setf (game-over-p game) nil
          (turn game) 1)
    (fill (captures game) 0)
    (map nil (lambda (square) (pente-square-setter nil square)) (pente-board game))
    (clear-status-bar frame)))

(defun play-pente (&key port)
  (let ((frame (make-instance 'pente-frame)))
    (if port (start-frame frame :port port) (start-frame frame))
    frame))
