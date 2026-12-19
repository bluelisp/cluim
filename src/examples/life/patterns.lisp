;;; Module:       life
;;; Author:       Carl Gay
;;; Synopsis:     The game of Life
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;
; Some predefined patterns.
;

; Holds all known patterns.  Each pattern must have a unique name.
(defparameter *patterns* (list))

(defclass <life-pattern> (<object>) ((dylan-slot
  constant slot name :: <symbol> ,
    :required-init-keyword :name) (dylan-slot
  slot pretty-name :: <byte-string> = "" ,
    :init-keyword :pretty-name) (dylan-slot
  constant slot documentation :: <byte-string> = "" ,
    :init-keyword :documentation) (dylan-slot
  ; Each pattern's init-function is responsible for returning the number
  ; of live cells it created, in order to maintain the live-cell-count
  ; display in the UI.  This should really be done by querying the life
  ; "world" for how many live cells it has after initialization, but we
  ; don't yet have first class life "worlds".
  constant slot init-function :: <function> ,
    :required-init-keyword :init-function)))

; Add patterns to *patterns* when they're created.
(defmethod initialize ((p <life-pattern>) &key)
  (next-method)
  (cond ((equal (pretty-name p) "")
    (setf (pretty-name p) (as-lowercase (as <byte-string> (name p))))
    (setf (element (pretty-name p) 0) (as-uppercase (element (pretty-name p) 0)))))
  (setf ; Remove the pattern if it was already there.
  *patterns* (remove *patterns* p
                       :test (lambda ((p1 <life-pattern>) (p2 <life-pattern>))
                               (eq (name p1) (name p2)))))
  (setf ; Add this pattern to the global list of patterns.
  *patterns* (sort (add *patterns* p)
                     :test (lambda ((p1 <life-pattern>) (p2 <life-pattern>))
                             (< (pretty-name p1) (pretty-name p2))))))

; Stores the given pattern (pat) in board at the given row and column (col).
(defun initialize-board-from-sequence (board (pat <sequence>)
                                                &key row col)
 (declare (dylan-results (live-cell-count <integer>)))
  ; pat is a sequence of rows (which are also sequences).
  (cond ((and (> (size pat) 0) (instance? (element pat 0) <sequence>))
    (with-board-size board rows cols
      (cond ((and row (< row 0)) (setf row (+ rows row))))  ; #rows from bottom
      (cond ((and col (< col 0)) (setf col (+ cols col))))  ; #cols from top
      (let ((start-row (or row (- (floor/ rows 2) (floor/ (size pat) 2))))) (declare (dylan-type start-row <integer>)))
      (let ((start-col (or col (- (floor/ cols 2) (floor/ (size (element pat 0)) 2))))) (declare (dylan-type start-col <integer>)))
      (let ((live-cells 0)) (declare (dylan-type live-cells <integer>)))
      (loop for brow :: <integer> from start-row ,
           prow in pat do
        (loop for bcol :: <integer> from start-col ,
             val in prow do
          (cond ((and (and (and (>= brow 0) (< brow rows))
              (>= bcol 0)) (< bcol cols))
            (let ((val2 (canonicalize-board-element val))))
            (set-cell board val2 brow bcol)
            (cond ((alive? val2)
              (setf live-cells (+ live-cells 1))))))))
      live-cells))
  (t
    0)))

(define-macro life-pattern-definer
  (dylan-brace define life-pattern ? pattern-name:name ? options end)
    => (dylan-brace (make <life-pattern> :name ? :|pattern-name| ? options))
  :options
    (dylan-brace) => (dylan-brace)
    (dylan-brace ? option ...) => (dylan-brace ? option ...)
  :option
    (dylan-brace :rows ? val:expression)
      => (dylan-brace :init-function (lambda (board)
                            (initialize-board-from-sequence board ? val)))
    ; Pass along any other key/val pairs to make(<life-pattern> ...)
    (dylan-brace ? x:*) => (dylan-brace ? x))


;/ ----------------------------------------------
;/ Pattern definitions
;/ ----------------------------------------------

; Random dots on the screen.
(define-life-pattern random
  :pretty-name "Random"
  :documentation "Fill the display with a random pattern"
  :init-function (lambda (board)
                   (with-board-size board rows cols
                     (let ((live-cells 0)) (declare (dylan-type live-cells <integer>)))
                     (loop for row :: <integer> from 0 below rows do
                       (loop for col :: <integer> from 0 below cols do
                         (let ((alive (cond ((> (random 100) 60) nil) (t t)))))
                         (set-cell board (canonicalize-board-element alive) row col)
                         (cond (alive
                           (setf live-cells (+ live-cells 1))))))
                     live-cells)))

; I walk the line.
(define-life-pattern walker
  :documentation "A pattern that moves steadily in one direction"
  :rows (list ".. "
          ". ."
          ".  "))

(define-life-pattern blinker-ship
  :pretty-name "Blinker Ship"
  :documentation (concatenate 'string "Leaves a trail of blinkers which are eaten by a pattern"
                 " with not quite a large enough appetite.")
  :rows (list "           ...."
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
                   (let ((ul (list " . " "  ." "..."))))
                   (let ((ur (list " . " ".  " "..."))))
                   (let ((ll (list "..." "  ." " . "))))
                   (let ((lr (list "..." ".  " " . "))))
                   (+ (+ (+ (initialize-board-from-sequence board ul :row 0 :col 0)
                     (initialize-board-from-sequence board ur :row 5 :col -6))
                     (initialize-board-from-sequence board ll :row -7 :col 4))
                     (initialize-board-from-sequence board lr :row -3 :col -3))))

; Something that looks a bit like a frog hopping between two rocks.
(define-life-pattern frogger
  :documentation "A frog hopping between two rocks."
  :init-function (lambda (board)
                   (let ((square (list ".." ".."))))
                   (let ((center (list ".."
                                  ". ."
                                  " ..."
                                  "  ..."
                                  " ..."
                                  ". ."
                                  ".."))))
                   (+ (+ (initialize-board-from-sequence board square :col 2)
                     (initialize-board-from-sequence board center :col 11))
                     (initialize-board-from-sequence board square :col 22))))


; A repeating pattern starts out as two abutting squares.
(define-life-pattern squaresville
  :rows (list "..." "..." "..." "   ..." "   ..." "   ..."))


; Like it sez.
(define-life-pattern undulator
  :rows (list " .. .."
          " .. .."
          "  . ."
          ". . . ."
          ". . . ."
          "..   .."))


(define-life-pattern pulsar
  :rows (list "   .."
          "  .  ."
          " .    ."
          ".      ."
          ".      ."
          " .    ."
          "  .  ."
          "   .."))


(define-life-pattern trapped
  :rows (list "      ."
          "     . ."
          "    . . ."
          "    .   ."
          "  ..  .  .."
          " .    .    ."
          ". . .. .. . ."
          " .    .    ."
          "  ..  .  .."
          "    .   ."
          "    . . ."
          "     . ."
          "      .")
  :pretty-name "Trapped")
