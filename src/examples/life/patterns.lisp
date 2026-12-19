;;; Module:       life
;;; Author:       Carl Gay
;;; Synopsis:     The game of Life
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.life)

;
; Some predefined patterns.
;

; Holds all known patterns.  Each pattern must have a unique name.
(defvar *patterns* nil)

(defclass life-pattern ()
  ((name :initarg :name :reader pattern-name)
   (pretty-name :initarg :pretty-name :initform "" :accessor pretty-name)
   (documentation :initarg :documentation :initform "" :reader pattern-documentation)
   ; Each pattern's init-function is responsible for returning the number
   ; of live cells it created, in order to maintain the live-cell-count
   ; display in the UI.
   (init-function :initarg :init-function :reader init-function)))

; Add patterns to *patterns* when they're created.
(defmethod initialize-instance :after ((pattern life-pattern) &key)
  (when (string= (pretty-name pattern) "")
    (setf (pretty-name pattern) (string-capitalize (symbol-name (pattern-name pattern)))))
  ; Remove the pattern if it was already there.
  (setf *patterns* (remove (pattern-name pattern) *patterns* :key #'pattern-name))
  ; Add this pattern to the global list of patterns.
  (setf *patterns* (sort (cons pattern *patterns*) #'string< :key #'pretty-name)))

; Stores the given pattern (pat) in board at the given row and column (col).
(defun initialize-board-from-sequence (board pat &key row col)
  ; pat is a sequence of rows (which are also sequences).
  (with-board-size (board rows columns)
    (if (and (plusp (length pat)) (typep (elt pat 0) 'sequence))
        (let ((start-row (if row (if (minusp row) (+ rows row) row)
                             (- (floor rows 2) (floor (length pat) 2))))
              (start-column (if col (if (minusp col) (+ columns col) col)
                                (- (floor columns 2) (floor (length (elt pat 0)) 2))))
              (live-cells 0))
          (map nil (lambda (pattern-row)
                     (when (<= 0 start-row (1- rows))
                       (let ((column start-column))
                         (map nil (lambda (value)
                                    (when (<= 0 column (1- columns))
                                      (let ((cell (canonicalize-board-element value)))
                                        (set-cell board cell start-row column)
                                        (when (alive-p cell) (incf live-cells))))
                                    (incf column))
                              pattern-row)))
                     (incf start-row))
               pat)
          live-cells)
        0)))

(defmacro define-life-pattern (name &rest options &key rows &allow-other-keys)
  (let ((arguments (copy-list options)))
    (remf arguments :rows)
    ;; Pass along any other key/value pairs to MAKE-INSTANCE.
    `(make-instance 'life-pattern :name ',name ,@arguments
                    ,@(when rows
                        `(:init-function (lambda (board) (initialize-board-from-sequence board ,rows)))))))

;/ ----------------------------------------------
;/ Pattern definitions
;/ ----------------------------------------------

; Random dots on the screen.
(define-life-pattern random
  :pretty-name "Random"
  :documentation "Fill the display with a random pattern"
  :init-function (lambda (board)
                   (with-board-size (board rows columns)
                     (let ((live-cells 0))
                       (dotimes (row rows live-cells)
                         (dotimes (column columns)
                           (let ((alive (<= (random 100) 60)))
                             (set-cell board (canonicalize-board-element alive) row column)
                             (when alive (incf live-cells)))))))))

; I walk the line.
(define-life-pattern walker
  :documentation "A pattern that moves steadily in one direction"
  :rows #(".. " ". ." ".  "))

(define-life-pattern blinker-ship
  :pretty-name "Blinker Ship"
  :documentation "Leaves a trail of blinkers which are eaten by a pattern with not quite a large enough appetite."
  :rows #("           ...."
          "          .   ."
          "      .       ."
          " .......  .  . "
          ".  ... ..      "
          " .......  .  . "
          "      .       ."
          "          .   ."
          "           ...."))

; Walkers that do violence to one another
(define-life-pattern walker-texas-ranger
  :pretty-name "Walker, Texas Ranger"
  :documentation "Walkers that do violence to one another."
  :init-function (lambda (board)
                   (let ((ul #(" . " "  ." "..."))
                         (ur #(" . " ".  " "..."))
                         (ll #("..." "  ." " . "))
                         (lr #("..." ".  " " . ")))
                     (+ (initialize-board-from-sequence board ul :row 0 :col 0)
                        (initialize-board-from-sequence board ur :row 5 :col -6)
                        (initialize-board-from-sequence board ll :row -7 :col 4)
                        (initialize-board-from-sequence board lr :row -3 :col -3)))))
