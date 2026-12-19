;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Major modes

(define-protocol <<mode>>
  getter (mode-name
    mode :: <mode>) (=> name :: <string>)
  ; Any side effects done by 'enter-mode' must get undone by 'exit-mode'!
  function (enter-mode
    buffer :: <buffer> mode :: <mode>) (=>)
  function (exit-mode
    buffer :: <buffer> mode :: <mode>) (=>))

(define-protocol <<major-mode>> <<mode>>
  function (initialize-major-mode
    mode :: <major-mode> &key command-set) (=>)
  getter (mode-command-set
    mode :: <major-mode>) (=> command-set :: <command-set>)
  getter (mode-initial-minor-modes
    mode :: <major-mode>) (=> modes :: <sequence>)
  getter (word-syntax-table
    mode :: (type-union <major-mode> <buffer>)) (=> table :: <syntax-table>)
  getter (atom-syntax-table
    mode :: (type-union <major-mode> <buffer>)) (=> table :: <syntax-table>)
  getter (list-syntax-table
    mode :: (type-union <major-mode> <buffer>)) (=> table :: <syntax-table>)
  getter (source-file-type
    mode :: <major-mode>) (=> file-type)
  getter (binary-file-type
    mode :: <major-mode>) (=> file-type)
  ; Command execution is a property of the mode so that major and minor
  ; modes can put a "wrapper" around command execution
  function (execute-command
    mode :: <major-mode> frame :: <editor-frame> command :: <function>) (=>)
  ; Returns a sequence of item sets for the Mouse-Right menu for a buffer
  ; Each item set is a sequence of items, and will be separated from the
  ; other item sets by a divider line
  function (buffer-command-menu-items
    mode :: <major-mode> buffer :: <buffer>) (=> menu-items-sequence :: <sequence>))

; The major mode of a buffer controls the behavior of Deuce on the
; contents of that buffer, for example, by installing different command
; sets and implementing language-specific behavior.
(defclass <major-mode> (<mode>) ((dylan-slot
  slot mode-command-set :: <command-set> = $standard-command-set ,
    :init-keyword :command-set) (dylan-slot
  slot word-syntax-table :: <syntax-table> = $default-word-syntax ,
    :init-keyword :word-syntax) (dylan-slot
  slot atom-syntax-table :: <syntax-table> = $default-atom-syntax ,
    :init-keyword :atom-syntax) (dylan-slot
  slot list-syntax-table :: <syntax-table> = $default-list-syntax ,
    :init-keyword :list-syntax)) (declare (dylan-modifiers open abstract primary)))

(defmethod major-mode?
    ((mode <major-mode>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (major-mode? <boolean>)))
  t)

(defmethod initialize
    ((mode <major-mode>) &key) (declare (dylan-results))
  (next-method)
  (initialize-major-mode mode))

(defmethod initialize-major-mode
    ((mode <major-mode>) &key command-set) (declare (dylan-results))
  (ignore command-set)
  nil)


(defparameter *major-modes* (make <stretchy-vector>) (declare (dylan-type *major-modes* <stretchy-object-vector>)))

; Major modes are interned
(defmethod find-mode
    ((class (subclass <major-mode>))) (declare (dylan-results (mode <major-mode>)))
  (block return
    (loop for mode :: <major-mode> in *major-modes* do
      (when (eq (object-class mode) class)
        (return mode)))
    (let ((mode (make class))))
    (add! *major-modes* mode)
    mode))

(defparameter *keyword->major-mode* (make <table>) (declare (dylan-type *keyword->major-mode* <object-table>)))

(defun find-mode-from-keyword
    ((keyword <symbol>)) (declare (dylan-results (mode <major-mode>)))
  (find-mode (gethash *keyword->major-mode* keyword
                    :default <fundamental-mode>)))

(defparameter *file-type->major-mode* (make <table>) (declare (dylan-type *file-type->major-mode* <object-table>)))

(defun find-mode-from-file-type
    ((file-type (false-or (type-union <symbol> <string>))))
 (declare (dylan-results (mode <major-mode>)))
  (find-mode (gethash *file-type->major-mode* (and file-type (as <symbol> file-type))
                    :default <fundamental-mode>)))

(defun find-mode-from-pathname
    ((pathname <pathname>)) (declare (dylan-results (mode <major-mode>)))
  (let ((locator (as <file-locator> pathname))))
  (let ((extension (locator-extension locator))))
  (find-mode-from-file-type extension))

; Set 'buffer-major-mode' to enter the given major mode, and enter
; any initial minor modes
(defmethod enter-mode
    ((buffer <buffer>) (mode <major-mode>)) (declare (dylan-results))
  (setf (buffer-major-mode buffer) mode)
  ; Enter the initial set of minor modes, too
  (loop for minor-mode :: <minor-mode> in mode-initial-minor-modes (mode) do
    (enter-mode buffer minor-mode)))

; Undo any 'enter-mode' side-effects for the major mode, then exit
; the minor modes as well
; Note that we don't reset 'buffer-major-mode' to an "initial state",
; but instead rely on the next call to 'enter-mode' to do this
(defmethod exit-mode
    ((buffer <buffer>) (mode <major-mode>)) (declare (dylan-results))
  (loop until (empty? (buffer-major-mode-undo-list buffer)) do
    (let ((undo (pop! (buffer-major-mode-undo-list buffer)))))
    (apply (aref undo 0) (aref undo 1)))
  ; Now exit the minor modes
  (loop until (empty? (buffer-minor-modes buffer)) do
    (let ((minor-mode (aref (buffer-minor-modes buffer) 0))) (declare (dylan-type minor-mode <minor-mode>)))
    (exit-mode buffer minor-mode)))

(defmethod mode-initial-minor-modes
    ((mode <major-mode>)) (declare (dylan-results (modes <vector>)))
  (vector))


; Execution of all commands goes through 'execute-command'
; Note that *editor-frame* and *buffer* must be correctly bound
; NB: Be sure to look at 'do-execute-keyboard-macro' if you change this!
;--- This is where we execute "command hooks" for "electric font" mode, etc
(defmethod execute-command
    ((mode <major-mode>) (frame <editor-frame>) (command <function>)) (declare (dylan-results))
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (window-buffer window))) (declare (dylan-type buffer (false-or <basic-buffer>))))
  ; A higher level should have already filtered out disabled commands,
  ; but it's better to be safe than sorry...
  (when (command-enabled? window command)
    (let ((section (line-section (bp-line (window-point window))))))
    (let ((history (and buffer (buffer-undo-history buffer :section section)))))
    (multiple-value-bind (n-undo n-redo) (and history (undo-history-state history)))
    (display-message window "")
    (setf (frame-command frame) command)
    (command frame)
    (setf (frame-last-command frame) command)
    (when history
      (multiple-value-bind (nu nr) (undo-history-state history))
      (when (or (not (equal nu n-undo)) (not (equal nr n-redo)))
        (window-note-undo/redo window (not (equal nu 0)) (not (equal nr 0)))))
    ; If we executed a "real" command, reset the numeric arg state,
    ; but first record into the open keyboard macro, if any
    (unless (eq (frame-last-command-type frame) :|number|)
      (unless (eq (frame-last-command-type frame) :|macro|)
        (let ((kbdmac (frame-keyboard-macro frame))))
        (when (and kbdmac (not (keyboard-macro-closed? kbdmac)))
          (let ((item (make <keyboard-macro-item>
                          :command command
                          :character (frame-command-character frame)
                          :modifiers (frame-command-modifiers frame)
                          :numeric-arg (frame-numeric-arg frame)
                          :numeric-arg-state (frame-numeric-arg-state frame)))))
          (add! (keyboard-macro-items kbdmac) item)))
      (setf (frame-numeric-arg frame) 1)
      (setf (frame-numeric-arg-state frame) nil))
    (setf (funcall ; Once we've executed a command, reset the command reader state
    frame-command-state frame) (standard-command-table (frame-command-set frame)))
    ; Reset the goal X position unless we just did 'next-/previous-line'.
    ; Note that the command may have changed the window or the major mode,
    ; so we first recompute them from the frame.
    (unless (eq (frame-last-command-type frame) :|line-motion|)
      (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
      (let ((buffer (window-buffer window))) (declare (dylan-type buffer (false-or <basic-buffer>))))
      (let ((mode (and buffer (buffer-major-mode buffer)))))
      (let ((bp (window-point window))))
      (setf (window-goal-x-position window)
        (cond (mode (index->position (bp-line bp) mode window (bp-index bp)))
           (t 0))))
    (funcall ; Now do redisplay
    redisplay-window window)))

(defmethod execute-command-in-frame
    ((frame <editor-frame>) (command <function>) &key (handle-errors? t)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (window-buffer window))) (declare (dylan-type buffer (false-or <basic-buffer>))))
  (let ((mode (and buffer (buffer-major-mode buffer)))))
  (cond (mode
    (dynamic-bind (equal *editor-frame* frame)
                  (equal *buffer* buffer)
      (cond (handle-errors?
        (block
          (execute-command mode frame command)
        (dylan-exception e :: <command-error>
          (when (command-error-format-string e)
            (apply display-error-message
                  (command-error-window e)
                  (command-error-format-string e) (command-error-format-arguments e)))
          nil)))
      (t
        (execute-command mode frame command)))))
  (t
    (when window
      (display-error-message window "Can't determine major mode")))))


(defmethod source-file-type
    ((mode <major-mode>)) (declare (dylan-results file-type))
  nil)

(defmethod binary-file-type
    ((mode <major-mode>)) (declare (dylan-results file-type))
  nil)


(defmethod buffer-command-menu-items
    ((mode <major-mode>) (buffer <buffer>))
 (declare (dylan-results (menu-items-vectors <vector>)))
  (vector (vector (vector "Revert Buffer" revert-file)
                (vector "Close Buffer" close-file)
                (vector "Save Buffer" save-file))))


;/ Minor modes

(defclass <minor-mode> (<mode>) () (declare (dylan-modifiers open abstract primary)))

(defmethod major-mode?
    ((mode <minor-mode>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (major-mode? <boolean>)))
  nil)


(defparameter *minor-modes* (make <stretchy-vector>) (declare (dylan-type *minor-modes* <stretchy-object-vector>)))

(defmethod find-mode
    ((class (subclass <minor-mode>))) (declare (dylan-results (mode <minor-mode>)))
  (block return
    (loop for mode :: <minor-mode> in *minor-modes* do
      (when (eq (object-class mode) class)
        (return mode)))
    (let ((mode (make class))))
    (add! *minor-modes* mode)
    mode))


(defmethod enter-mode
    ((buffer <buffer>) (mode <minor-mode>)) (declare (dylan-results))
  (push-last (buffer-minor-modes buffer) mode))

(defmethod exit-mode
    ((buffer <buffer>) (mode <minor-mode>)) (declare (dylan-results))
  (remove! (buffer-minor-modes buffer) mode))


;/ Overwrite mode

(defclass <overwrite-mode> (<minor-mode>) () (declare (dylan-modifiers sealed)))

(defmethod mode-name
    ((mode <overwrite-mode>)) (declare (dylan-results (name <byte-string>)))
  "Overwrite")
