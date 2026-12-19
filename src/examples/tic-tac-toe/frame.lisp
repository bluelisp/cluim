;;; Module:       tic-tac-toe
;;; Author:       Jonathon Lee
;;; Synopsis:     The classic game
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.tic-tac-toe)

(defparameter *application-name* "Tic-Tac-Toe")
(defparameter *application-version* "version 1.0")

(defparameter *ttt-square-color* +red+)
(defparameter *ttt-edge-color* +black+)
(defparameter *tic-tac-toe-pen* (make-pen :width 3 :cap-shape :round))

(defclass ttt-square (drawing-pane)
  ((coordinates :initarg :square-coordinates :reader square-coordinates))
  (:default-initargs :width +ttt-square-size+ :height +ttt-square-size+
                     :accepts-focus-p nil))

(defun square-occupied (square)
  (destructuring-bind (row column) (square-coordinates square)
    (aref (ttt-board (game (sheet-frame square))) row column)))

(defun ttt-square-setter (square player)
  (destructuring-bind (row column) (square-coordinates square)
    (move (ttt-board (game (sheet-frame square))) row column player))
  (repaint square))

(defun draw-ttt-piece (square medium width height)
  (let ((player (square-occupied square)))
    (when player
      (let ((cx (floor width 2)) (cy (floor height 2))
            (rx (floor width 3)) (ry (floor height 3)))
        (with-drawing-options (medium :brush (if (= player 2) +black+ +white+)
                                      :pen *tic-tac-toe-pen*)
          (if (= player 2)
              (draw-ellipse medium cx cy rx 0 0 ry :filled nil)
              (progn
                (draw-line medium (- cx rx) (- cy ry) (+ cx rx) (+ cy ry))
                (draw-line medium (- cx rx) (+ cy ry) (+ cx rx) (- cy ry)))))))))

(defmethod paint-sheet ((square ttt-square) (medium medium) region)
  (declare (ignore region))
  (multiple-value-bind (width height) (sheet-size square)
    (draw-rectangle medium 0 0 width height :filled t :color *ttt-square-color*)
    (draw-rectangle medium 0 0 width height :filled nil :color *ttt-edge-color*)
    (draw-ttt-piece square medium width height)))

(defun display-message (frame message &key beep-p)
  (setf (gadget-label (status frame)) message)
  (when beep-p (cluim::beep frame)))

(defmethod handle-event ((square ttt-square) (event button-release-event))
  (let ((frame (sheet-frame square)))
    (when (and frame (= (cluim::button-mask (event-button event)) +left-button+))
      (let ((game (game frame)))
        (cond ((outcome game) nil)
              ((eql (turn game) (computer-player game))
               (display-message frame "It's not your turn" :beep-p t))
              ((not (square-occupied square)) (add-ttt-piece square frame))))
      t)))

(define-frame ttt-frame (simple-frame)
  (game :initarg :game :initform (make-instance 'ttt-game) :reader game)
  (:pane (ttt-frame-table-pane frame)
    (make-instance 'grid-layout :children (ttt-frame-squares frame)
                   :rows +ttt-square-rows+ :columns +ttt-square-columns+ :spacing 0
                   :cell-space-requirement (make-space-requirement :width +ttt-square-size+
                                                                  :height +ttt-square-size+)))
  (:pane (buttons frame)
    (make-instance 'push-button :label "New game"
                   :activate-callback (lambda (button) (declare (ignore button)) (new-game frame))))
  (:pane (status frame)
    (make-instance 'label :label "X to move"))
  (:pane (main-layout frame)
    (make-instance 'column-layout :spacing 10 :x-alignment :center
                   :children (list (buttons frame) (ttt-frame-table-pane frame) (status frame))))
  (:pane (exit-button frame)
    (make-instance 'push-menu-button :label "E&xit"
                   :activate-callback (lambda (button) (declare (ignore button)) (exit-frame frame))))
  (:pane (file-menu frame)
    (make-instance 'menu :label "&File"
                   :children (vector (make-instance 'menu-button :label "&New Game"
                                                    :activate-callback
                                                    (lambda (button)
                                                      (declare (ignore button))
                                                      (new-game frame)))
                                     (make-instance 'push-menu-box
                                                    :children (vector (exit-button frame))))))
  (:pane (options-menu frame)
    (make-instance 'menu :label "&Options"
                   :children (vector (make-instance 'radio-menu-box
                                                    :items '(("Play &X" :x) ("Play &O" :o)
                                                             ("&Two Players" :two-players))
                                                    :label-key #'first :value-key #'second :value :x
                                                    :value-changed-callback
                                                    (lambda (box)
                                                      (ttt-set-players frame (gadget-value box)))))))
  (:pane (help-menu frame)
    (make-instance 'menu :label "&Help"
                   :children (vector (make-instance 'push-menu-button
                                                    :label "About Tic-Tac-Toe"
                                                    :activate-callback
                                                    (lambda (button)
                                                      (declare (ignore button))
                                                      (about-ttt frame))))))
  (:menu-bar (frame)
    (make-instance 'menu-bar :children (vector (file-menu frame) (options-menu frame) (help-menu frame))))
  (:layout (frame) (main-layout frame))
  (:default-initargs :title *application-name*))

; Return something useful for the contents: init arg of <grid-pane>.
(defun ttt-frame-squares (frame)
  (declare (ignore frame))
  (loop for row below +ttt-square-rows+ append
        (loop for column below +ttt-square-columns+
              collect (make-instance 'ttt-square :square-coordinates (list row column)))))

(defun add-ttt-piece (square frame)
  (let ((game (game frame)))
    (unless (or (outcome game) (square-occupied square))
      (ttt-square-setter square (turn game))
      (incf (moves game))
      (destructuring-bind (row column) (square-coordinates square)
        (let ((over (over game row column)))
          (if over
              (display-winner frame over (turn game))
              (progn
                (setf (turn game) (- 3 (turn game)))
                (if (eql (turn game) (computer-player game))
                    (computers-turn frame)
                    (display-message frame (if (= (turn game) 1) "X to move" "O to move"))))))))))

(defun frame-play-computers-move (frame)
  (game-play-computers-move (game frame)))

(defun computers-turn (frame)
  (multiple-value-bind (row column) (frame-play-computers-move frame)
    (let* ((game (game frame))
           (over (game-computers-turn game row column))
           (square (elt (sheet-children (ttt-frame-table-pane frame))
                        (+ (* row +ttt-square-columns+) column))))
      (repaint square)
      (if over
          (display-winner frame over (turn game))
          (progn
            (setf (turn game) (- 3 (turn game)))
            (display-message frame (if (= (turn game) 1) "X to move" "O to move")))))))

(defun new-game (frame)
  (let ((game (game frame)))
    (setf (turn game) 1 (moves game) 0 (outcome game) nil)
    (dotimes (index +max-number-of-moves+)
      (setf (row-major-aref (ttt-board game) index) nil))
    (map nil #'repaint (sheet-children (ttt-frame-table-pane frame)))
    (display-message frame "X to move")
    (when (eql (computer-player game) 1)
      (computers-turn frame))))

(defun choose-players (frame type)
  (setf (computer-player (game frame)) (ecase type (:x 2) (:o 1) (:two-players nil)))
  (new-game frame))

(defun ttt-set-players (frame new-players)
  (choose-players frame new-players))


(defun display-winner (frame outcome winner)
  (setf (outcome (game frame)) outcome)
  (display-message frame (ecase outcome
                           (:win (if (= winner 1) "X wins!" "O wins!"))
                           (:draw "A draw."))))

(defun about-ttt (frame)
  (notify-user (format nil "~A ~A" *application-name* *application-version*) :owner frame))

(defun play-tic-tac-toe (&key port)
  (let ((frame (make-instance 'ttt-frame)))
    (if port (start-frame frame :port port) (start-frame frame))
    frame))
