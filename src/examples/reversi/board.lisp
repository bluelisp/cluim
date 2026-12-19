;;; Module:       reversi
;;; Author:       Andy Armstrong
;;; Synopsis:     Reversi game
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.reversi)

;----------------------------------------------------------------------------
; Reversi square
;
; This is a sheet that draws itself as a square with an optional
; coloured piece upon it.
;----------------------------------------------------------------------------

(defparameter *reversi-square-color* +red+)
(defparameter *reversi-square-size* 30)
(defparameter *reversi-piece-shape* :circle)

(defclass reversi-square (drawing-pane)
  ((index :initarg :index :reader square-index))
  (:default-initargs :width *reversi-square-size* :height *reversi-square-size*
                     :accepts-focus-p nil))

(defun square-piece (square)
  (let* ((game (reversi-frame-game (sheet-frame square)))
         (board (reversi-game-board game)))
    (aref (reversi-board-squares board) (square-index square))))

(defmethod paint-sheet ((square reversi-square) (medium medium) region)
  (declare (ignore region))
  (let ((frame (sheet-frame square)))
    (multiple-value-bind (width height) (sheet-size square)
      (draw-rectangle medium 0 0 width height :filled t :color (reversi-square-color frame)))
    (when (square-piece square)
      (draw-piece square medium (reversi-piece-shape frame)))))

(defmethod handle-event ((square reversi-square) (event button-release-event))
  (when (= (cluim::button-mask (event-button event)) +left-button+)
    (reversi-frame-press-square (sheet-frame square) (square-index square))
    t))

(defun square-geometry (square)
  (multiple-value-bind (width height) (sheet-size square)
    (values (floor width 2) (floor height 2) (floor width 3) (floor height 3)
            (ecase (square-piece square) (:white +white+) (:black +black+)))))


;----------------------------------------------------------------------------
; Reversi frame
;
; This really is just a presentation of the abstract game defined by
; the class <reversi-game>.
;----------------------------------------------------------------------------

;--- We need to pick up something pretty as the frame background
;--- (in CLOS, we'd use :default-init-keywords (:background ...))
(define-frame reversi-frame (simple-frame)
  (reversi-square-color :initform *reversi-square-color* :initarg :square-color :reader reversi-square-color)
  (game :initarg :game :accessor reversi-frame-game)
  (saved-file-name :initform nil :accessor saved-file-name)
  (piece-shape :initform *reversi-piece-shape* :accessor reversi-piece-shape)
  (computer-timer :initform nil :accessor computer-timer)
  (:pane (buttons frame)
    (make-instance 'push-button :label "New game"
                   :activate-callback (lambda (button)
                                        (declare (ignore button))
                                        (reversi-frame-new-game frame))))
  ;; Changing board size in an existing window was unfinished in Dylan.
  (:pane (reversi-frame-table-pane frame)
    (let ((size (reversi-game-size (reversi-frame-game frame))))
      (make-instance 'grid-layout :children (make-reversi-squares size) :rows size :columns size
                     :spacing 2 :cell-space-requirement
                     (make-space-requirement :width *reversi-square-size* :height *reversi-square-size*))))
  (:pane (status frame)
    (make-instance 'label :label "Black to move"))
  (:pane (main-layout frame)
    (make-instance 'column-layout :spacing 2 :x-alignment :center
                   :children (list (buttons frame) (reversi-frame-table-pane frame) (status frame))))
  (:pane (exit-button frame)
    (make-instance 'push-menu-button :label "E&xit"
                   :activate-callback (lambda (button) (declare (ignore button)) (exit-frame frame))))
  (:pane (file-menu frame)
    (make-instance 'menu :label "&File"
                   :children (vector (reversi-menu-button frame "&New Game" #'reversi-frame-new-game)
                                     (reversi-menu-button frame "&Open..." #'reversi-frame-load-game)
                                     (reversi-menu-button frame "&Save" #'reversi-frame-save-game)
                                     (reversi-menu-button frame "Save &As..."
                                                          (lambda (frame)
                                                            (reversi-frame-save-game frame :save-as-p t)))
                                     (exit-button frame))))
  (:pane (options-menu frame)
    (make-instance 'menu :label "&Options"
                   :children (vector (make-instance 'radio-menu-box
                                                    :items '(("&Black vs Computer" :black)
                                                             ("&White vs Computer" :white)
                                                             ("&Computer vs Computer" :computers)
                                                             ("&Two Players" :two-players))
                                                    :label-key #'first :value-key #'second :value :black
                                                    :value-changed-callback
                                                    (lambda (box)
                                                      (reversi-frame-set-players frame (gadget-value box))))
                                     (make-instance 'radio-menu-box
                                                    :items '(("C&ircles" :circle) ("S&quares" :square)
                                                             ("&Triangles" :triangle))
                                                    :label-key #'first :value-key #'second :value :circle
                                                    :value-changed-callback
                                                    (lambda (box)
                                                      (reversi-frame-set-shape frame (gadget-value box)))))))
  (:pane (help-menu frame)
    (make-instance 'menu :label "&Help"
                   :children (vector (reversi-menu-button frame "&About Reversi" #'about-reversi))))
  (:menu-bar (frame)
    (make-instance 'menu-bar :children (vector (file-menu frame) (options-menu frame) (help-menu frame))))
  (:layout (frame) (main-layout frame))
  (:default-initargs :title "Reversi"))

(defun reversi-menu-button (frame label action)
  (make-instance 'menu-button :label label
                 :activate-callback (lambda (button)
                                      (declare (ignore button))
                                      (funcall action frame))))

(defun reversi-frame-squares (frame)
  (sheet-children (reversi-frame-table-pane frame)))

(defun make-reversi-squares (size)
  (loop for index below (* size size)
        collect (make-instance 'reversi-square :index index)))

(defun reversi-frame-press-square (frame square)
  (or (reversi-game-play-square (reversi-frame-game frame) square)
      (reversi-frame-display-message frame "No legal move on that square")))

(defun reversi-frame-display-message (frame message)
  (setf (gadget-label (status frame)) message))

(defun reversi-frame-make-game (frame size black-algorithm white-algorithm)
  (make-instance 'reversi-game
                 :board (make-instance 'reversi-board :size size)
                 :black-algorithm black-algorithm :white-algorithm white-algorithm
                 :update-callback (lambda (game) (declare (ignore game)) (update-reversi-frame frame))
                 :message-function (lambda (message) (reversi-frame-display-message frame message))))

(defun update-reversi-frame (frame)
  (map nil #'repaint (reversi-frame-squares frame)))

(defun play-reversi (&key port (board-size +default-board-size+)
                          (black-algorithm +default-algorithm+) (white-algorithm +default-algorithm+))
  (let ((frame (make-instance 'reversi-frame)))
    (setf (reversi-frame-game frame)
          (reversi-frame-make-game frame board-size black-algorithm white-algorithm))
    (new-game (reversi-frame-game frame))
    (if port (start-frame frame :port port) (start-frame frame))
    frame))


;/ Callbacks

(defun reversi-frame-save-game (frame &key save-as-p)
  (let ((file (or (and (not save-as-p) (saved-file-name frame))
                  (choose-file :direction :output :owner frame))))
    (when file
      (handler-case
          (progn
            (reversi-game-save-game (reversi-frame-game frame) file)
            (setf (saved-file-name frame) file))
        (error (condition) (notify-user (princ-to-string condition) :owner frame :style :error))))))

(defun reversi-frame-load-game (frame)
  (let ((file (choose-file :direction :input :owner frame)))
    (when file
      (handler-case
          (progn
            (reversi-game-load-game (reversi-frame-game frame) file)
            (setf (saved-file-name frame) file)
            (schedule-computer-game frame))
        (error (condition) (notify-user (princ-to-string condition) :owner frame :style :error))))))

(defun reversi-frame-new-game (frame)
  (setf (saved-file-name frame) nil)
  (new-game (reversi-frame-game frame))
  (schedule-computer-game frame))

(defun reversi-frame-set-players (frame new-players)
  (choose-players (reversi-frame-game frame) new-players)
  (schedule-computer-game frame))

(defun reversi-frame-set-shape (frame shape)
  (set-shape frame shape))

(defun schedule-computer-game (frame)
  (when (computer-timer frame)
    (funcall (computer-timer frame))
    (setf (computer-timer frame) nil))
  (let ((game (reversi-frame-game frame)))
    (when (and (= (game-players game) 0) (not (game-over-p game)))
      (setf (computer-timer frame)
            (call-after-port-delay (frame-port frame) 0.15
                                   (lambda ()
                                     (setf (computer-timer frame) nil)
                                     (when (play-both-players game)
                                       (schedule-computer-game frame))))))))

(defmethod cluim::note-frame-unmapped :before (manager (frame reversi-frame))
  (declare (ignore manager))
  (when (computer-timer frame)
    (funcall (computer-timer frame))
    (setf (computer-timer frame) nil)))

(defun about-reversi (frame)
  (notify-user "Reversi version 1.0" :owner frame))
