;;; Module:       life
;;; Author:       Carl Gay
;;; Synopsis:     The game of Life
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.life)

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

(defconstant +alive-mask+ #b01)
(defconstant +modified-mask+ #b10)

(declaim (inline alive-p modified-p set-modified set-alive))

(defun alive-p (cell)
  (logtest cell +alive-mask+))

(defun modified-p (cell)
  (logtest cell +modified-mask+))

(defun set-modified (cell modified-p)
  (if modified-p
      (logior cell +modified-mask+)
      (logandc2 cell +modified-mask+)))

(defun set-alive (cell alive-p)
  (if alive-p
      (logior cell +alive-mask+)
      (logandc2 cell +alive-mask+)))

;
; Emulate a 2d array with a vector.  In Functional Developer 1.1 this
; can use limited(<array>, of: <integer>), but we'll leave it as is
; for now.
;

(defclass board ()
  ((contents :initarg :contents :accessor board-contents)
   (rows :initarg :rows :reader board-rows)
   (columns :initarg :columns :reader board-columns)))

(defmethod initialize-instance :after ((board board) &key)
  (unless (slot-boundp board 'contents)
    (setf (board-contents board)
          (make-array (* (board-rows board) (board-columns board))
                      :element-type '(unsigned-byte 2) :initial-element 0))))

(defun get-cell (board row column)
  (aref (board-contents board) (+ (* row (board-columns board)) column)))

(defun set-cell (board value row column)
  (setf (aref (board-contents board) (+ (* row (board-columns board)) column)) value))

(defun canonicalize-board-element (value)
  (set-modified (set-alive 0 (not (member value '(nil #\0 #\Space 0)))) t))

(defmacro with-board-size ((expression rows columns) &body body)
  (let ((board (gensym "BOARD")))
    `(let* ((,board ,expression)
            (,rows (board-rows ,board))
            (,columns (board-columns ,board)))
       ,@body)))
