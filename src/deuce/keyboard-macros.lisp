;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce)

;/ Keyboard macros

(defstruct keyboard-macro recording-p playing-p items)

(defun start-keyboard-macro (macro)
  (when (or (keyboard-macro-recording-p macro) (keyboard-macro-playing-p macro))
    (error "A keyboard macro is already active."))
  (setf (keyboard-macro-items macro) nil (keyboard-macro-recording-p macro) t))

(defun finish-keyboard-macro (macro)
  (unless (keyboard-macro-recording-p macro)
    (error "No keyboard macro is being recorded."))
  (setf (keyboard-macro-recording-p macro) nil
        (keyboard-macro-items macro) (nreverse (keyboard-macro-items macro))))

(defun abort-keyboard-macro-definition (macro)
  (when (keyboard-macro-recording-p macro)
    (setf (keyboard-macro-recording-p macro) nil (keyboard-macro-items macro) nil)
    t))

(defun record-keyboard-macro-item (macro command arguments)
  (when (keyboard-macro-recording-p macro)
    (push (cons command (mapcar (lambda (value) (if (stringp value) (copy-seq value) value))
                                arguments))
          (keyboard-macro-items macro))))

; NB: Be sure to look at 'execute-command' if you change this!
;; The pane executes the resolved command and its recorded arguments.
(defun replay-keyboard-macro (macro executor &key (count 1))
  "Execute the recorded commands and their original arguments COUNT times."
  (check-type count (integer 0))
  (when (or (keyboard-macro-recording-p macro) (keyboard-macro-playing-p macro))
    (error "Finish the active keyboard macro first."))
  (unless (keyboard-macro-items macro) (error "No keyboard macro is defined."))
  (setf (keyboard-macro-playing-p macro) t)
  (unwind-protect
       (dotimes (index count)
         (dolist (item (keyboard-macro-items macro))
           (apply executor (car item) (cdr item))))
    (setf (keyboard-macro-playing-p macro) nil)))
