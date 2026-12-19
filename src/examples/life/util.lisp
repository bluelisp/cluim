;;; Module:       life
;;; Author:       Carl Gay
;;; Synopsis:     The game of Life
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ ----------------------------------------------
;/ Utilities
;/ ----------------------------------------------

;
; Each cell in the life board is represented by an integer which encodes
; whether the cell is alive or dead and whether or not it has been modified
; since the last redraw.  Could eventually encode the color in the same
; integer to fix the bug that when the display is redisplayed (e.g., because
; the window is uncovered) the cells are redrawn with different colors.
;

(defconstant $alive?-mask #b01 (declare (dylan-type $alive?-mask <integer>)))

(defconstant $modified?-mask #b10 (declare (dylan-type $modified?-mask <integer>)))

(defun alive?
    ((i <integer>)) (declare (dylan-modifiers inline-only)) (declare (dylan-results (b <boolean>)))
  (not (eq (logand i $alive?-mask) 0)))

(defun modified?
    ((i <integer>)) (declare (dylan-modifiers inline-only)) (declare (dylan-results (b <boolean>)))
  (not (eq (logand i $modified?-mask) 0)))

(defun set-modified
    ((i <integer>) (b <boolean>)) (declare (dylan-modifiers inline-only)) (declare (dylan-results (i <integer>)))
  (cond (b
    (logior i $modified?-mask))
  (t
    (logand i (lognot $modified?-mask)))))

(defun set-alive
    ((i <integer>) (b <boolean>)) (declare (dylan-modifiers inline-only)) (declare (dylan-results (i <integer>)))
  (cond (b
    (logior i $alive?-mask))
  (t
    (logand i (lognot $alive?-mask)))))

;
; Emulate a 2d array with a vector.  In Functional Developer 1.1 this
; can use limited(<array>, of: <integer>), but we'll leave it as is
; for now.
;

(defconstant <intvector> (limited <vector> :of <integer>))

(defclass <board> (<object>) ((dylan-slot
  slot board-contents :: <intvector> ,
    :init-keyword :contents) (dylan-slot
  constant slot board-rows :: <integer> ,
    :required-init-keyword :rows) (dylan-slot
  constant slot board-columns :: <integer> ,
    :required-init-keyword :columns)))

(defmethod initialize ((board <board>) &key)
  (next-method)
  (cond ((not (slot-initialized? board board-contents))
    (setf (board-contents board) (make <intvector>
                                 :size (* (board-rows board) (board-columns board))
                                 :fill (set-modified (set-alive 0 nil) nil))))))

(defmethod get-cell
    ((board <board>) (row <integer>) (col <integer>)) (declare (dylan-results (int <integer>)))
  (let ((index (+ (* row (board-columns board)) col))) (declare (dylan-type index <integer>)))
  (aref (board-contents board) index))

(defmethod set-cell
    ((board <board>) (new-value <integer>) (row <integer>) (col <integer>)) (declare (dylan-results))
  (let ((index (+ (* row (board-columns board)) col))) (declare (dylan-type index <integer>)))
  (setf (aref (board-contents board) index) new-value))

(defconstant $board-lock (make <lock>) (declare (dylan-type $board-lock <simple-lock>)))

(defun canonicalize-board-element
    (elem) (declare (dylan-modifiers inline-only)) (declare (dylan-results (elem <integer>)))
  (cond ((member? elem (vector nil #\0 #\Space 0))
    (set-modified (set-alive 0 nil) t))
  (t
    (set-modified (set-alive 0 t) t))))

(define-macro with-board-size
  (dylan-brace (with-board-size ? board:expression ? rows:name ? cols:name
     ? : body)) => (dylan-brace let (equal board ?) board
         let ? rows :: (equal <integer> (board-rows board))
         let ? cols :: (equal <integer> (board-columns board))
         ? body))
