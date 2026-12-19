;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Command tables

(defconstant <command-oid> (false-or (type-union <function> <command-table>)))

(define-protocol <<command-table>>
  getter (command-table-name
    command-table :: <command-table>) (=> name)
  function (add-command!
    command-table :: <command-table> gesture command :: <command-oid>)
 (=> old-command :: <command-oid>)
  function (remove-command!
    command-table :: <command-table> gesture)
 (=> command :: <command-oid>)
  function (find-command
    command-table :: <command-table> gesture)
 (=> command :: <command-oid>))

; A command table maps from "gestures" (that is, a keysym plus a modifier
; state) to either a function that implements the command, or to a nested
; command table in the case of "control-X"-style gestures.
(defclass <standard-command-table> (<command-table>) ((dylan-slot
  sealed slot command-table-name = nil ,
    :init-keyword :name) (dylan-slot
  ; A vector that's just big enough to the usual keycodes (including the
  ; ASCII (ISO Latin-1) characters and the Windows characters as well)
  ; Each entry in the vector is a tuple that encodes the modifier key state, too
  sealed slot %key-table :: <simple-object-vector>
    = make (<simple-object-vector> , :size 256 , :fill #[])) (dylan-slot
  ; The keysym table is for named keysyms
  ; Each entry in the table is a tuple that encodes the modifier key state, too
  sealed slot %keysym-table :: <object-table> = make (<table>))) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<standard-command-table>))
(define-domain initialize sealed <standard-command-table>)

(defmethod make
    ((class (eql <command-table>)) &rest initargs &key &allow-other-keys) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (command-table <standard-command-table>)))
  (apply make <standard-command-table> initargs))


(defmethod copy-command-table
    ((command-table <standard-command-table>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (new-command-table <standard-command-table>)))
  (copy-command-table-into! command-table (make <standard-command-table>)))

(defmethod copy-command-table-into!
    ((command-table <standard-command-table>) (into <standard-command-table>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (into <standard-command-table>)))
  (setf (command-table-name into) (command-table-name command-table))
  (loop for i :: <integer> from 0 below size (command-table . %key-table) do
    (setf (aref (%key-table into) i) (copy-sequence (aref (%key-table command-table) i))))
  (loop for entry keyed-by key in command-table . %keysym-table do
    (setf (gethash (%keysym-table into) key) (copy-sequence entry)))
  into)


; Note that, in gestures, the character is case sensitive!
(defmethod add-command!
    ((command-table <standard-command-table>) gesture (command <command-oid>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (old-command <command-oid>)))
  (multiple-value-bind (bucket modifier-state) (decode-gesture gesture))
  (let ((old nil)))
  (cond ((instance? bucket <integer>)
    (let ((entries (aref (%key-table command-table) bucket))))
    (when (empty? entries)
      (setf entries (make <simple-object-vector> :size 16)) (setf (aref (%key-table ; XXX: hardcoded number of modifier bits!
      command-table) bucket) entries))
    (setf old (aref entries modifier-state))
    (setf (aref entries modifier-state) command))
  (t
    (let ((entries (gethash (%keysym-table command-table) bucket))))
    (unless entries
      (setf entries (make <simple-object-vector> :size 16)) (setf (funcall ; XXX: hardcoded number of modifier bits!
      gethash (%keysym-table command-table) bucket) entries))
    (setf old (aref entries modifier-state))
    (setf (aref entries modifier-state) command)))
  old)

(defmethod add-commands!
    ((command-table <standard-command-table>) &rest commands) (declare (dylan-modifiers sealed))
 (declare (dylan-results (old-commands <stretchy-object-vector>)))
  (let ((old-commands (make <stretchy-vector>))) (declare (dylan-type old-commands <stretchy-object-vector>)))
  (let ((gesture (vector nil nil))))
  (loop for c in commands do
    (setf (aref gesture 0) (aref c 0))
    (setf (aref gesture 1) (aref c 1))
    (let ((command (aref c 2))))
    (let ((old-command (add-command! command-table gesture command))))
    (add! old-commands (list (aref c 0) (aref c 1) old-command)))
  old-commands)


(defmethod remove-command!
    ((command-table <standard-command-table>) gesture) (declare (dylan-modifiers sealed))
 (declare (dylan-results (command <command-oid>)))
  (multiple-value-bind (bucket modifier-state) (decode-gesture gesture))
  (let ((old nil)))
  (cond ((instance? bucket <integer>)
    (let ((entries (aref (%key-table command-table) bucket))))
    (unless (empty? entries)
      (setf old (aref entries modifier-state))
      (setf (aref entries modifier-state) nil)))
  (t
    (let ((entries (gethash (%keysym-table command-table) bucket))))
    (when entries
      (setf old (aref entries modifier-state))
      (setf (aref entries modifier-state) nil))))
  old)

(defmethod remove-commands!
    ((command-table <standard-command-table>) &rest commands) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((gesture (vector nil nil))))
  (loop for c in commands do
    (setf (aref gesture 0) (aref c 0))
    (setf (aref gesture 1) (aref c 1))
    (remove-command! command-table gesture)))


(defmethod find-command
    ((command-table <standard-command-table>) gesture) (declare (dylan-modifiers sealed))
 (declare (dylan-results (command <command-oid>)))
  (multiple-value-bind (bucket modifier-state) (decode-gesture gesture))
  (cond ((instance? bucket <integer>)
    (let ((entries (aref (%key-table command-table) bucket))))
    (and (not (empty? entries))
    (aref entries modifier-state)))
  (t
    (let ((entries (gethash (%keysym-table command-table) bucket))))
    (and entries (aref entries modifier-state)))))


;/ Gestures

(defconstant $control-key #o01 (declare (dylan-type $control-key <integer>)))
(defconstant $meta-key #o02 (declare (dylan-type $meta-key <integer>)))
(defconstant $super-key #o04 (declare (dylan-type $super-key <integer>)))
(defconstant $shift-key #o10 (declare (dylan-type $shift-key <integer>)))

(defconstant $modifier-key-names (vector "" "c-" "m-" "c-m-" "s-" "s-c-" "s-m-" "s-c-m-"
        "sh-" "c-sh-" "m-sh-" "c-m-sh-" "s-sh-" "s-c-sh-" "s-m-sh-" "s-c-m-sh-") (declare (dylan-type $modifier-key-names <simple-object-vector>)))

(defconstant $left-button #o0400 (declare (dylan-type $left-button <integer>)))
(defconstant $middle-button #o1000 (declare (dylan-type $middle-button <integer>)))
(defconstant $right-button #o2000 (declare (dylan-type $right-button <integer>)))

; The kinds of mouse events...
(defconstant <event-type> (one-of :|press| :|release| :|double-click| :|drag|))


;/ Simple mouse gestures

(defclass <gesture> (<object>) ((dylan-slot
  sealed constant slot %button :: <integer> ,
    :required-init-keyword :button) (dylan-slot
  sealed constant slot %modifiers :: <integer> ,
    :required-init-keyword :modifiers) (dylan-slot
  sealed constant slot %event-type :: false-or (<event-type>) = nil ,
    :init-keyword :event-type)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<gesture>))
(define-domain initialize sealed <gesture>)

(defmethod =
    ((gesture1 <gesture>) (gesture2 <gesture>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (equal? <boolean>)))
  (or (eq gesture1 gesture2)
  (and (equal (%button gesture1) (%button gesture2))
     (equal (%modifiers gesture1) (%modifiers gesture2)))))

(defmethod gesture-matches?
    ((gesture <gesture>) button modifiers &key (event-type $unsupplied))
 (declare (dylan-results (matches? <boolean>)))
    (and (and (eq (%button gesture) button)
  (eq (%modifiers gesture) modifiers))
  (or (or (unsupplied? event-type)
     (eq (%event-type gesture) event-type))
     (eq (%event-type gesture) nil))))


(defparameter $menu-gesture (make <gesture>
           :button $right-button :modifiers 0 :event-type :|press|) (declare (dylan-type $menu-gesture <gesture>)))

(defparameter $move-gesture (make <gesture>
           :button $left-button :modifiers 0 :event-type :|press|) (declare (dylan-type $move-gesture <gesture>)))
(defparameter $copy-gesture (make <gesture>
           :button $left-button :modifiers $control-key :event-type :|press|) (declare (dylan-type $copy-gesture <gesture>)))

(defparameter $edit-gesture (make <gesture>
           :button $left-button :modifiers (+ $control-key $shift-key) :event-type :|press|) (declare (dylan-type $edit-gesture <gesture>)))


; The gesture is a <gesture>, a character, or a two-element sequence of
; a character or keysym followed by a modifier state.
; NB: the case of characters is significant!
(defmethod decode-gesture
    (gesture)
 (declare (dylan-results (bucket (false-or (type-union <integer> <symbol>))) (modifier-state <integer>)))
  (dylan-select gesture by instance?
    <character> =>
      (values (as <integer> gesture) 0)
    <symbol> =>
      (values gesture 0)
    <sequence> =>
      (let ((keysym (aref gesture 0))))
      (let ((modifiers (aref gesture 1))))
      (let ((modifier-state 0)))
      (cond ((instance? modifiers <integer>)
        (setf modifier-state modifiers))
      (t
        (cond ((instance? keysym <character>)
          (when (member? :|shift| modifiers)
            (setf keysym (as-uppercase keysym))))
        (t
          (when (member? :|shift| modifiers)
            (setf modifier-state (logior modifier-state $shift-key)))))
        (when (member? :|control| modifiers)
          (setf modifier-state (logior modifier-state $control-key)))
        (when (or (member? :|meta| modifiers) (member? :|alt| modifiers))
          (setf modifier-state (logior modifier-state $meta-key)))
        (when (or (member? :|super| modifiers) (member? :|option| modifiers))
          (setf modifier-state (logior modifier-state $super-key)))))
      (cond ((instance? keysym <character>)
        (values (as <integer> keysym) modifier-state))
      (t
        (values keysym modifier-state)))))

(defmethod decode-gesture
    ((gesture <gesture>))
 (declare (dylan-results (bucket (type-union <integer> <symbol>)) (modifier-state <integer>)))
  (error "<gesture> objects are not supported in command tables"))


;/ Command sets

(defclass <standard-command-set> (<command-set>) ((dylan-slot
  sealed slot command-set-name = nil ,
    :init-keyword :name) (dylan-slot
  sealed slot standard-command-table :: <standard-command-table> ,
    :required-init-keyword :standard-command-table) (dylan-slot
  sealed slot control-x-command-table :: <standard-command-table> ,
    :required-init-keyword :control-x-command-table) (dylan-slot
  sealed slot control-c-command-table :: <standard-command-table> ,
    :required-init-keyword :control-c-command-table) (dylan-slot
  sealed slot escape-command-table :: <standard-command-table> ,
    :required-init-keyword :escape-command-table)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<standard-command-set>))
(define-domain initialize sealed <standard-command-set>)

(defmethod make
    ((class (eql <command-set>)) &rest initargs &key &allow-other-keys) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (command-set <standard-command-set>)))
  (apply make <standard-command-set> initargs))

(defmethod copy-command-set
    ((command-set <standard-command-set>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (new-command-set <standard-command-set>)))
  (copy-command-set-into! command-set
                         (make <command-set>
                              :standard-command-table (make <command-table>)
                              :control-x-command-table (make <command-table>)
                              :control-c-command-table (make <command-table>)
                              :escape-command-table (make <command-table>))))

(defmethod copy-command-set-into!
    ((command-set <standard-command-set>) (into <standard-command-set>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (into <standard-command-set>)))
  (setf (command-set-name into) (command-set-name command-set))
  (copy-command-table-into! (standard-command-table command-set)
                           (standard-command-table into))
  (copy-command-table-into! (control-x-command-table command-set)
                           (control-x-command-table into))
  (copy-command-table-into! (control-c-command-table command-set)
                           (control-c-command-table into))
  (copy-command-table-into! (escape-command-table command-set)
                           (escape-command-table into))
  ;--- Kludgy way to fix up the prefix bindings...
  (dylan-select command-set-name (into)
    :|emacs| =>
      (let ((command-table (standard-command-table into))))
      (add-command! command-table (vector #\x $control-key)
                   (control-x-command-table into))
      (add-command! command-table (vector #\c $control-key)
                   (control-c-command-table into))
      (add-command! command-table (vector :|escape| 0)
                   (escape-command-table into))
    :|windows| =>
      nil
    otherwise =>
      nil)
  into)
