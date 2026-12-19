;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce)

;/ Insertion primitives

;/ Note that the insertion primitives don't check for read-only-ness.
;/ That is assumed to have been done at a higher level.

;/ Note that only 'insert!' does anything with the change history,
;/ and the more primitive helper functions do not
;; All edits enter through REPLACE-INTERVAL! so shared sections and
;; moving points are updated together with the undo history.

; Inserts the object after BP, and returns the BP that points after
; the end of the inserted object
(defgeneric insert! (bp object &key))
(defgeneric insert-into-line (line index object &key))

(defmethod insert! :around ((point basic-bp) object &rest keys &key)
  ;; Inserting text at a diagram inserts ordinary text lines before it.
  (if (diagram-line-p (bp-line point))
      (apply #'insert-into-line (bp-line point) (bp-index point) object keys)
      (call-next-method)))

(defmethod insert! ((bp basic-bp) (char character) &key)
  (replace-interval! (make-interval bp bp) (string char)))

(defmethod insert! ((bp basic-bp) (string string) &key (start 0) (end (length string)))
  (replace-interval! (make-interval bp bp) (subseq string start end)))

; Insert a whole interval at the given BP.  This comes up when we
; yank stuff back from the kill ring.
(defmethod insert! ((bp basic-bp) (interval interval) &key)
  (multiple-value-bind (first last) (bounds interval)
    (if (eq (bp-line first) (bp-line last))
        (insert! bp ; Single-line interval, just insert it as a string
                 (interval-text interval))
    ; Otherwise split up the line we're inserting into
        (let ((text (interval-text interval)))
    ; Copy the text of the first and last lines of the interval...
    ; Then copy the rest of the interval in as lines
          ;; Freeze the source before splitting, including for self-insertion.
          (replace-interval! (make-interval bp bp) text)))))

(defmethod insert-into-line ((line text-line) index (char character) &key)
  (insert! (make-bp line index) char))

(defmethod insert-into-line ((line text-line) index (string string)
                             &key (start 0) (end (length string)))
  (insert! (make-bp line index) string :start start :end end))

; By default, inserting into a diagram creates a new line and inserts there
(defmethod insert-into-line ((line diagram-line) index (text string)
                             &key (start 0) (end (length text)))
  (let* ((point (make-bp line index))
         (text (subseq text start end))
         (size (length text)))
    (if (zerop size)
        point
        (let* ((position (bp->char-index point))
               (newline (char= (char text (1- size)) #\Newline)))
          (replace-interval! (make-interval point point)
                             (if newline text (concatenate 'string text (string #\Newline))))
          (char-index->bp (bp-buffer point) (+ position size (if (string= text (string #\Newline)) -1 0)))))))

(defmethod insert-into-line ((line diagram-line) index (character character) &key)
  (insert-into-line line index (string character)))

(defmethod insert-into-line ((line diagram-line) index (text interval) &key)
  (insert-into-line line index (interval-text text)))

(defun insert-moving! (bp object &rest keys &key start end)
  (declare (ignore start end))
  (let ((new-bp (apply #'insert! bp object keys)))
    (move-bp! bp (bp-line new-bp) (bp-index new-bp))))
