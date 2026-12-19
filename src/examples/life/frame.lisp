;;; Module:       life
;;; Author:       Carl Gay
;;; Synopsis:     The game of Life
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.life)

; This file defines the user interface for the game of Life

; Implements the "Exit" command.
(defun frame-exit (frame)
  (com-stop frame)
  (exit-frame frame))

(defun com-start (frame)
  (ensure-board frame)
  (unless (logic-timer frame)
    (start-logic-timer frame)))

(defun com-stop (frame)
  (when (logic-timer frame)
    (funcall (logic-timer frame))
    (setf (logic-timer frame) nil)))

(defun com-step (frame)
  (com-stop frame)
  (life-logic-loop frame))

(defun com-clear (frame)
  (clear-all frame))


; Returns a function that implements a "Color" menu item (e.g., "Red").
(defun make-color-menu-function (frame name color)
  (lambda (button)
    (declare (ignore button))
    (setf (cell-color frame) color)
    (format-to-status-bar frame "Color set to ~A" name)
    (repaint (display-sheet frame))))

;; The upstream Load and Save pattern menu items were disabled.
(defun add-pattern-menu-items (frame)
  (map 'vector (lambda (pattern)
                 (make-instance 'push-menu-button :label (pretty-name pattern)
                                :documentation (pattern-documentation pattern)
                                :activate-callback
                                (lambda (button)
                                  (declare (ignore button))
                                  (com-stop frame)
                                  (ensure-board frame :force-init-p t :pattern pattern))))
       *patterns*))

(defun frame-menu-button (frame label action)
  (make-instance 'push-menu-button :label label
                 :activate-callback (lambda (button)
                                      (declare (ignore button))
                                      (funcall action frame))))

; Number of seconds to sleep between Life generations.
(defparameter *sleep-intervals* #(1 0.75 0.5 0.25 0.17 0.12 0.06 0.03 0.015 0))
(defconstant +initial-speed+ 9)          ; index into *sleep-intervals*

(defun speed->sleep-interval (index)
  (aref *sleep-intervals* index))

(defun display-current-generation (frame)
  (setf (gadget-label (gen-display-pane frame))
        (format nil "~D" (current-generation frame))))

(defun display-live-cell-count (frame)
  (setf (gadget-label (live-cell-count-display-pane frame))
        (format nil "~D" (live-cell-count frame))))

(defun update-live-cell-count (frame delta)
  (incf (live-cell-count frame) delta)
  (display-live-cell-count frame))

; Display the amount of time it takes to calculate a new generation.
; This doesn't include any of the time taken for redisplay, etc., so
; it's a good way to compare different do-n-generations algorithms.
(defun display-time/generation (frame)
  (setf (gadget-label (time-pane frame))
        (format nil "~,2F"
                (/ (* 1000 (elapsed-time frame))
                   (* internal-time-units-per-second (max 1 (current-generation frame)))))))

; Called when the "Clear" button is clicked and when a game is initialized.
(defun clear-all (frame)
  (com-stop frame)
  (clear-board frame)
  (clear-status-bar frame)
  (display-all frame))

(defun display-all (frame)
  (repaint (display-sheet frame))
  (display-time/generation frame)
  (display-current-generation frame)
  (display-live-cell-count frame))

(defun update-time (frame ticks)
  (incf (elapsed-time frame) ticks))

(define-frame life-frame (simple-frame)
  ; Holds current board state, except during do-n-generations.
  (current-board :initform nil :accessor current-board)
  ; Holds temporary board state, used during do-n-generations as a buffer.
  (buffer-board :accessor buffer-board)
  ; Cell size plus 1 (for one pixel of whitespace between cells).
  ; i.e., should not be smaller than 2.
  (cell-size :initform 8 :accessor cell-size)
  ; Seconds to wait between display updates.
  (sleep-interval :initform (speed->sleep-interval +initial-speed+) :accessor sleep-interval)
  ; Color of cells drawn in the life board. NIL = rainbow.
  (cell-color :initform nil :accessor cell-color)
  ;; A cancellable port timer replaces the logic thread and its notifications.
  (logic-timer :initform nil :accessor logic-timer)
  (current-generation :initform 0 :accessor current-generation)
  (live-cell-count :initform 0 :accessor live-cell-count)
  (elapsed-time :initform 0 :accessor elapsed-time)

  (:pane (display-sheet frame)          ; Sheet on which the life board will be drawn.
    (make-instance 'life-sheet :width 540 :height 400))
  (:pane (run-button frame)
    (make-instance 'push-button :label "Play" :documentation "Start"
                   :activate-callback (lambda (button) (declare (ignore button)) (com-start frame))))
  (:pane (stop-button frame)
    (make-instance 'push-button :label "Stop"
                   :activate-callback (lambda (button) (declare (ignore button)) (com-stop frame))))
  (:pane (step-button frame)
    (make-instance 'push-button :label "Step"
                   :activate-callback (lambda (button) (declare (ignore button)) (com-step frame))))
  (:pane (clear-button frame)
    (make-instance 'push-button :label "Erase" :documentation "Clear All"
                   :activate-callback (lambda (button) (declare (ignore button)) (com-clear frame))))
  (:pane (cell-size-pane frame)
    (labelling ("Cell size:")
      (make-instance 'spin-box-pane :items (loop for i from 3 to 20 collect i)
                     :value (cell-size frame) :value-changed-callback #'cell-size-callback)))
  (:pane (speed-pane frame)
    (labelling ("Speed:")
      (make-instance 'spin-box-pane :items (loop for i from 1 to 10 collect i)
                     :value (1+ +initial-speed+) :value-changed-callback #'speed-callback)))
  (:pane (gen-display-pane frame)
    (make-instance 'label :label "0" :width 55))
  (:pane (live-cell-count-display-pane frame)
    (make-instance 'label :label "0" :width 55))
  (:pane (time-pane frame)
    (make-instance 'label :label "0" :width 65))
  (:pane (status-pane frame)
    (make-instance 'label :label ""))
  (:layout (frame)
    (make-instance 'column-layout :spacing 3
                   :children
                   (list (make-instance 'row-layout :spacing 2 :y-alignment :center
                                        :children (list (run-button frame) (step-button frame)
                                                        (stop-button frame) (clear-button frame)
                                                        (cell-size-pane frame) (speed-pane frame)))
                         (make-instance 'row-layout :spacing 3
                                        :children (list (labelling ("Generation:") (gen-display-pane frame))
                                                        (labelling ("Live Cells:") (live-cell-count-display-pane frame))
                                                        (labelling ("msec/gen:") (time-pane frame))))
                         (display-sheet frame) (status-pane frame))))
  (:menu-bar (frame)
    (make-instance 'menu-bar
                   :children
                   (vector (make-instance 'menu :label "&File"
                                          :children (vector (frame-menu-button frame "&Start" #'com-start)
                                                            (frame-menu-button frame "S&top" #'com-stop)
                                                            (frame-menu-button frame "Ste&p" #'com-step)
                                                            (frame-menu-button frame "&Clear All" #'com-clear)
                                                            (frame-menu-button frame "E&xit" #'frame-exit)))
                           (make-instance 'menu :label "&Color"
                                          :children
                                          (map 'vector
                                               (lambda (entry)
                                                 (destructuring-bind (label color) entry
                                                   (make-instance 'push-menu-button :label label
                                                                  :activate-callback
                                                                  (make-color-menu-function frame label color))))
                                               (list (list "Rainbow" nil) (list "Red" +red+)
                                                     (list "Green" +green+) (list "White" +white+)
                                                     (list "Blue" +blue+) (list "Magenta" +magenta+)
                                                     (list "Cyan" +cyan+) (list "Yellow" +yellow+)
                                                     (list "Black" +black+))))
                           (make-instance 'menu :label "&Pattern"
                                          :children (add-pattern-menu-items frame))
                           (make-instance 'menu :label "&Help"
                                          :children (vector (frame-menu-button frame "&Rules..." #'frame-display-rules)
                                                            (frame-menu-button frame "&About Life..." #'about-life))))))
  (:default-initargs :title "Life"))

(defun start-logic-timer (frame)
  (setf (logic-timer frame)
        (call-after-port-delay (frame-port frame)
                               ;; Give native input a chance between fastest steps.
                               (max 0.016 (sleep-interval frame))
                               (lambda ()
                                 (setf (logic-timer frame) nil)
                                 (when (life-logic-loop frame)
                                   (start-logic-timer frame))))))

(defmethod cluim::note-frame-unmapped :before (manager (frame life-frame))
  (declare (ignore manager))
  (com-stop frame))

; Called when the user change the value in the "Speed" gadget.
(defun speed-callback (gadget)
  (let ((frame (sheet-frame gadget)))
    (setf (sleep-interval frame) (speed->sleep-interval (1- (gadget-value gadget))))
    (format-to-status-bar frame "Speed set to ~D" (gadget-value gadget))))

; Called when the user change the value in the "Cell Size" gadget.
(defun cell-size-callback (gadget)
  (let ((frame (sheet-frame gadget)))
    (setf (cell-size frame) (gadget-value gadget))
    (display-all frame)
    (format-to-status-bar frame "Cell size set to ~D" (cell-size frame))))

(defparameter *life-rules*
  (format nil "1. STASIS: With two live neighbours a cell maintains its state.~%~
               2. GROWTH: With three live neighbours a cell becomes alive.~%~
               3. DEATH: With 0, 1 or 4–8 live neighbours a cell becomes dead."))

; Implements the "Rules..." menu item.
(defun frame-display-rules (frame)
  (notify-user *life-rules* :owner frame :title "Rules to the Game of Life"))

(defun about-life (frame)
  (notify-user "\"42\"" :owner frame :title "About Life")) ; humor

(defun format-to-status-bar (frame control &rest arguments)
  (setf (gadget-label (status-pane frame)) (apply #'format nil control arguments)))

(defun clear-status-bar (frame)
  (format-to-status-bar frame ""))

(defun clear-board (frame)
  (let ((board (ensure-board frame)))
    (fill (board-contents board) 0)
    (setf (current-generation frame) 0 (elapsed-time frame) 0 (live-cell-count frame) 0)))

(defun initialize-game (frame pattern)
  (clear-board frame)
  (setf (live-cell-count frame) (funcall (init-function pattern) (current-board frame)))
  (format-to-status-bar frame "~A" (pretty-name pattern))
  (display-all frame))
