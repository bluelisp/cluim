;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce)

;/ Command tables

; A command table maps from "gestures" (that is, a keysym plus a modifier
; state) to either a function that implements the command, or to a nested
; command table in the case of "control-X"-style gestures.

;; Upstream used separate dense and symbolic key tables.
; A vector that's just big enough to the usual keycodes (including the
; ASCII (ISO Latin-1) characters and the Windows characters as well)
; Each entry in the vector is a tuple that encodes the modifier key state, too
; The keysym table is for named keysyms
; Each entry in the table is a tuple that encodes the modifier key state, too
; Note that, in gestures, the character is case sensitive!
; XXX: hardcoded number of modifier bits!
; XXX: hardcoded number of modifier bits!

;; A command table maps a gesture and an optional prefix to an editor
;; command. The DUIM side resolves a command against the receiving pane.
(defclass basic-command-set (command-set)
  ((name :initarg :name :reader command-set-name)
   (bindings :initarg :bindings :accessor command-set-bindings)))

(defvar *command-sets* (make-hash-table))

(defun register-command-set (name bindings)
  (setf (gethash name *command-sets*)
        (make-instance 'basic-command-set :name name :bindings (copy-tree bindings))))

(defun find-command-set (name)
  (etypecase name
    (basic-command-set name)
    (keyword (or (gethash name *command-sets*)
                 (error "Unknown Deuce command set ~S." name)))))

(defun command-set-binding (command-set gesture &optional prefix)
  (cdr (assoc (cons prefix gesture) (command-set-bindings command-set) :test #'equal)))

;/ Gestures
; The kinds of mouse events...

;/ Simple mouse gestures
; The gesture is a <gesture>, a character, or a two-element sequence of
; a character or keysym followed by a modifier state.
; NB: the case of characters is significant!
;; DUIM decodes pointer gesture state in the editor pane's event methods.

;/ Command sets

;; A prefix in the key can be copied without rewiring a table reference.
;--- Kludgy way to fix up the prefix bindings...
(defun copy-command-set (set &key (name (command-set-name (find-command-set set))))
  "Return an independent copy of SET."
  (make-instance 'basic-command-set :name name :bindings (copy-tree (command-set-bindings (find-command-set set)))))

(defmethod (setf command-set-binding) (command (set basic-command-set) gesture &optional prefix)
  (let* ((key (cons prefix gesture))
         (bindings (command-set-bindings set))
         (entry (assoc key bindings :test #'equal)))
    (cond ((null command)
           (setf (command-set-bindings set) (remove key bindings :key #'car :test #'equal)))
          (entry (setf (cdr entry) command))
          (t (push (cons (copy-list key) command) (command-set-bindings set)))))
  command)

(defun do-command-set-bindings (function command-set)
  "Call FUNCTION with the command, gesture and optional prefix in binding order."
  (dolist (entry (command-set-bindings (find-command-set command-set)))
    (destructuring-bind ((prefix . gesture) . command) entry
      (funcall function command (copy-list gesture) prefix))))
