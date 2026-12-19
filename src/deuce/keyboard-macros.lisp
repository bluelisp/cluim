;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Keyboard macros

(defclass <keyboard-macro> (<object>) ((dylan-slot
  sealed slot keyboard-macro-closed? :: <boolean> = nil) (dylan-slot
  sealed slot keyboard-macro-items :: <stretchy-object-vector> = make (<stretchy-vector>))) (declare (dylan-modifiers sealed)))

(defclass <keyboard-macro-item> (<object>) ((dylan-slot
  sealed constant slot %command ,
    :required-init-keyword :command) (dylan-slot
  sealed constant slot %character ,
    :required-init-keyword :character) (dylan-slot
  sealed constant slot %modifiers :: <integer> ,
    :required-init-keyword :modifiers) (dylan-slot
  sealed constant slot %numeric-arg :: <integer> ,
    :required-init-keyword :numeric-arg) (dylan-slot
  sealed constant slot %numeric-arg-state :: <argument-state> ,
    :required-init-keyword :numeric-arg-state)) (declare (dylan-modifiers sealed)))


(define-command start-keyboard-macro frame
    "Start defining a keyboard macro."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((kbdmac (frame-keyboard-macro frame))))
  (cond ((and kbdmac (not (keyboard-macro-closed? kbdmac)))
    (command-error "You are already defining a keyboard macro; cancelled"))
  (t
    (setf (frame-keyboard-macro frame) (make <keyboard-macro>))
    (display-message window "Defining keyboard macro...")))
  (setf (frame-last-command-type frame) :|macro|))

(define-command finish-keyboard-macro frame
    "Finish defining a keyboard macro."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((kbdmac (frame-keyboard-macro frame))))
  (cond ((or (not kbdmac) (keyboard-macro-closed? kbdmac))
    (command-error "You are not defining a keyboard macro"))
  (t
    (setf (keyboard-macro-closed? kbdmac) t)
    (display-message window "Keyboard macro defined")))
  (setf (frame-last-command-type frame) :|macro|))

(defmethod abort-keyboard-macro-definition
    ((frame <editor-state-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (aborted? <boolean>)))
  (let ((kbdmac (frame-keyboard-macro frame))))
  (cond ((and kbdmac (not (keyboard-macro-closed? kbdmac)))
    (setf (frame-keyboard-macro frame) nil)
    t)
  (t
    nil)))

(define-command execute-keyboard-macro frame
    (concatenate 'string "Call the last keyboard macro you defined.
"
    "With a numeric argument, calls the macro that many times.")
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (window-buffer window))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((kbdmac (frame-keyboard-macro frame))))
  (dylan-case
    (not kbdmac) =>
      (command-error "There is no keyboard macro currently defined")
    (not (keyboard-macro-closed? kbdmac)) =>
      (command-error "You can't execute a macro while you are defining it")
    otherwise =>
      (block
        (let ((n (frame-numeric-arg frame))))
        (loop for i :: <integer> from 0 below n do
          (do-execute-keyboard-macro frame kbdmac))
      (dylan-exception e :: <command-error>
        (when (command-error-format-string e)
          (apply display-error-message
                (command-error-window e)
                (command-error-format-string e) (command-error-format-arguments e)))
        nil))
      (let ((section (line-section (bp-line (window-point window))))))
      (let ((history (and buffer (buffer-undo-history buffer :section section)))))
      (when history
        (multiple-value-bind (n-undo n-redo) (undo-history-state history))
        (window-note-undo/redo window (not (equal n-undo 0)) (not (equal n-redo 0))))))

; NB: Be sure to look at 'execute-command' if you change this!
(defmethod do-execute-keyboard-macro
    ((frame <editor-state-mixin>) (kbdmac <keyboard-macro>)) (declare (dylan-results))
  (loop for item :: <keyboard-macro-item> in keyboard-macro-items (kbdmac) do
    (setf (frame-command frame) (%command item))
    (setf (frame-command-character frame) (%character item))
    (setf (frame-command-modifiers frame) (%modifiers item))
    (setf (frame-numeric-arg frame) (%numeric-arg item))
    (setf (frame-numeric-arg-state frame) (%numeric-arg-state item))
    (let ((command (%command item))))
    (command frame)
    (setf (frame-last-command frame) command)
    (setf (frame-command-state frame) (standard-command-table (frame-command-set frame)))
    (unless (eq (frame-last-command-type frame) :|number|)
      (setf (frame-numeric-arg frame) 1)
      (setf (frame-numeric-arg-state frame) nil))
    (unless (eq (frame-last-command-type frame) :|line-motion|)
      (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
      (let ((buffer (window-buffer window))) (declare (dylan-type buffer (false-or <basic-buffer>))))
      (let ((mode (and buffer (buffer-major-mode buffer)))))
      (let ((bp (window-point window))))
      (setf (window-goal-x-position window)
        (cond (mode (index->position (bp-line bp) mode window (bp-index bp)))
           (t 0))))))
