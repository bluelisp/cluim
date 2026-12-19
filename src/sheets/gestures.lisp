;;; Module:       duim-sheets-internals
;;; Synopsis:     DUIM sheets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Basic gesture support

(defconstant %button_base 8 (declare (dylan-type %button_base <integer>)))
(defconstant $left-button (ash 1 (+ %button_base 0)) (declare (dylan-type $left-button <integer>)))
(defconstant $middle-button (ash 1 (+ %button_base 1)) (declare (dylan-type $middle-button <integer>)))
(defconstant $right-button (ash 1 (+ %button_base 2)) (declare (dylan-type $right-button <integer>)))

; The order of this must match the values above
(defconstant $pointer-buttons (vector :|left| :|middle| :|right|) (declare (dylan-type $pointer-buttons <simple-object-vector>)))

; Button indices are 0, 1, or 2
(defun button-index
    (name) (declare (dylan-modifiers inline)) (declare (dylan-results (index (false-or <integer>))))
  (position $pointer-buttons name))

(defun button-index-name
    ((index <integer>)) (declare (dylan-modifiers inline)) (declare (dylan-results name))
  (aref $pointer-buttons index))


(defconstant %modifier_base 0 (declare (dylan-type %modifier_base <integer>)))
(defconstant $shift-key (ash 1 (+ %modifier_base 0)) (declare (dylan-type $shift-key <integer>)))
(defconstant $control-key (ash 1 (+ %modifier_base 1)) (declare (dylan-type $control-key <integer>)))
(defconstant $meta-key (ash 1 (+ %modifier_base 2)) (declare (dylan-type $meta-key <integer>)))
(defconstant $super-key (ash 1 (+ %modifier_base 3)) (declare (dylan-type $super-key <integer>)))
(defconstant $hyper-key (ash 1 (+ %modifier_base 4)) (declare (dylan-type $hyper-key <integer>)))

(defconstant $bucky-keys (logior $control-key $meta-key $super-key $hyper-key) (declare (dylan-type $bucky-keys <integer>)))

(defconstant $alt-key $meta-key (declare (dylan-type $alt-key <integer>)))
(defconstant $option-key $super-key (declare (dylan-type $option-key <integer>)))

; One more magic key for Windows, which shifts to an alternate set
; of characters on the keyboard
(defconstant $altgr-key (ash 1 (+ %modifier_base 5)) (declare (dylan-type $altgr-key <integer>)))
(defconstant $capslock-key (ash 1 (+ %modifier_base 6)) (declare (dylan-type $capslock-key <integer>)))

; The order of this must match the values above
; #"alt" and #"option" are handled as special cases below
(defconstant $modifier-keys (vector :|shift| :|control| :|meta| :|super| :|hyper|) (declare (dylan-type $modifier-keys <simple-object-vector>)))

; Modifier key indices are 0, 1, 2, 3, or 4
(defun modifier-key-index
    (name) (declare (dylan-modifiers inline)) (declare (dylan-results (index (false-or <integer>))))
  (or (or (position $modifier-keys name)
  (and (eq name :|alt|) (position $modifier-keys :|meta|)))
  (and (eq name :|option|) (position $modifier-keys :|super|))))

(defun modifier-key-index-name
    ((index <integer>)) (declare (dylan-modifiers inline)) (declare (dylan-results name))
  (aref $modifier-keys index))

; Modifier states can be compared with =
(defun make-modifier-state
    (&rest modifiers) (declare (dylan-results (state <integer>)))
  (dynamic-extent modifiers)
  (let ((state 0)))
  (loop for name in modifiers do
    (cond ((member? name (vector 1 2 4 8 16))
      (setf state (logior state name)))
    (t
      (let ((bit (modifier-key-index name))))
      (cond (bit
        (setf state (logior state (ash 1 (+ %modifier_base bit)))))
      (t
        (error "%= is not a valid modifier key name" name))))))
  state)


;/ Higher level gesture support

; The idea here is to provide a "gesture" abstraction that can be matched
; against lower level events.  For example the gesture $left-button + $shift-key
; will match a pointer button event on the left-hand button while the shift
; key is held down.
(define-protocol-class gesture <object>)


;/ Keyboard gestures

(defclass <keyboard-gesture> (<gesture>) ((dylan-slot
  sealed constant slot gesture-keysym :: <symbol> ,
    :required-init-keyword :keysym) (dylan-slot
  sealed constant slot gesture-modifier-state :: <integer> ,
    :required-init-keyword :modifier-state)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<keyboard-gesture>))
(define-domain initialize sealed <keyboard-gesture>)

; Mapping between standard characters and keysyms
(defconstant $standard-char-keysyms (make <vector> :size 128) (declare (dylan-type $standard-char-keysyms <simple-object-vector>)))

(progn
  (loop for ch :: <integer> from 33 below 127 do
    ; Each string must be unique, because 'as(<symbol>, ...)'
    ; doesn't copy the string as it creates the symbol
    (let ((string (make <byte-string> :size 1 :fill (as <character> ch)))))
    (setf (aref $standard-char-keysyms ch) (as <symbol> string)))
  (setf (aref $standard-char-keysyms (as <integer> #\Space)) :|space|)
  (setf (aref $standard-char-keysyms (as <integer> #\Tab)) :|tab|)
  (setf (aref $standard-char-keysyms (as <integer> #\Backspace)) :|backspace|)
  (setf (aref $standard-char-keysyms (as <integer> #\Newline)) :|newline|)
  (setf (aref $standard-char-keysyms (as <integer> #\Return)) :|return|)
  (setf (aref $standard-char-keysyms (as <integer> #\Page)) :|form|)
  (setf (aref $standard-char-keysyms (as <integer> #\\e)) :|escape|)
  (setf (aref $standard-char-keysyms (as <integer> #\Null)) :|null|)
  (setf (aref $standard-char-keysyms 127) :|delete|)        ; formerly #"rubout"
)

(defun standard-char->keysym
    ((char <character>)) (declare (dylan-modifiers inline)) (declare (dylan-results (keysym (false-or <symbol>))))
  (let ((code (as <integer> char))))
  (and (and (<= 0 code) (<= code 127)) (aref $standard-char-keysyms code)))

(defmethod gesture-character
    ((gesture <keyboard-gesture>)) (declare (dylan-results (char (false-or <character>))))
  (let ((code (position $standard-char-keysyms (gesture-keysym gesture)))))
  (when code
    (let ((char (as <character> code))))
    (cond ((alpha-char? char)
      (cond ((zero? (logand (gesture-modifier-state gesture) $shift-key))
        (as-lowercase char))
      (t
        (as-uppercase char))))
    (t
      char))))


;/ Useful methods on characters

(defmethod gesture-character
    ((char <character>)) (declare (dylan-results (char (false-or <character>))))
  char)

(defmethod gesture-keysym
    ((char <character>)) (declare (dylan-results (keysym (false-or <symbol>))))
  (standard-char->keysym char))

(defmethod gesture-modifier-state
    ((char <character>)) (declare (dylan-results (modifier-state <integer>)))
  (cond ((upper-case? char) $shift-key) (t 0)))


;/ Pointer gestures

(defclass <pointer-gesture> (<gesture>) ((dylan-slot
  sealed constant slot gesture-button :: <integer> ,
    :required-init-keyword :button) (dylan-slot
  sealed constant slot gesture-modifier-state :: <integer> ,
    :required-init-keyword :modifier-state)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<pointer-gesture>))
(define-domain initialize sealed <pointer-gesture>)


;/ Constructors

(defparameter *gesture-table* (make <simple-vector> :size 32) (declare (dylan-type *gesture-table* <simple-object-vector>)))

; This interns gestures so that we can use == dispatch on them...
(defmethod make
    ((class (eql <gesture>)) &key keysym button modifiers (modifier-state 0)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (gesture <gesture>)))
  (dylan-case
    keysym =>
      (make <keyboard-gesture>
           :keysym keysym
           :modifiers modifiers :modifier-state modifier-state)
    button =>
      (make <pointer-gesture>
           :button button
           :modifiers modifiers :modifier-state modifier-state)
    otherwise =>
      (error "You must supply one of 'keysym:' or 'button:'")))

(defmethod make
    ((class (eql <keyboard-gesture>)) &key keysym modifiers (modifier-state 0)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (gesture <keyboard-gesture>)))
  (let ((modifier-state (cond (modifiers (apply make-modifier-state modifiers))
      (t modifier-state)))))
  (when (instance? keysym <character>)
    (assert (standard-char? keysym)
           "The character %s is not a standard character" keysym)
    (when (upper-case? keysym)
      (setf modifier-state (logior modifier-state $shift-key)))
    (setf keysym (standard-char->keysym keysym)))
  (let ((bucket (progn
        (let ((bucket (aref *gesture-table* modifier-state))))
        (unless bucket
          (setf bucket (make <table>))
          (setf (aref *gesture-table* modifier-state) bucket))
        bucket))) (declare (dylan-type bucket <object-table>)))
  (or (gethash bucket keysym)
  (progn
      (let ((gesture (next-method class
                                :keysym keysym :modifier-state modifier-state))))
      (setf (gethash bucket keysym) gesture)
      gesture)))

(defmethod make
    ((class (eql <pointer-gesture>)) &key button modifiers (modifier-state 0)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (gesture <pointer-gesture>)))
  (let ((modifier-state (cond (modifiers (apply make-modifier-state modifiers))
      (t modifier-state)))))
  (when (member? button $pointer-buttons)
    (setf button (ash 1 (+ %button_base (button-index button)))))
  (let ((bucket (progn
        (let ((bucket (aref *gesture-table* modifier-state))))
        (unless bucket
          (setf bucket (make <table>))
          (setf (aref *gesture-table* modifier-state) bucket))
        bucket))) (declare (dylan-type bucket <object-table>)))
  (or (gethash bucket button)
  (progn
      (let ((gesture (next-method class
                                :button button :modifier-state modifier-state))))
      (setf (gethash bucket button) gesture)
      gesture)))


; Gesture comparisons
(defgeneric gesture-equal
    (gesture1 gesture2)) (=> true? :: <boolean>)

(defmethod =
    ((g1 <gesture>) (g2 <gesture>)) (declare (dylan-results (true? <boolean>)))
  (or (eq g1 g2)
  (gesture-equal g1 g2)))

(defmethod gesture-equal
    ((gesture1 <gesture>) (gesture2 <gesture>)) (declare (dylan-results (true? <boolean>)))
  nil)

(defmethod gesture-equal
    ((gesture1 <pointer-gesture>) (gesture2 <pointer-gesture>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (true? <boolean>)))
  (and (eq (gesture-button gesture1) (gesture-button gesture2))
  (eq (gesture-modifier-state gesture1) (gesture-modifier-state gesture2))))

(defmethod gesture-equal
    ((gesture1 <keyboard-gesture>) (gesture2 <keyboard-gesture>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (true? <boolean>)))
  (and (eq (gesture-keysym gesture1) (gesture-keysym gesture2))
  (eq (gesture-modifier-state gesture1) (gesture-modifier-state gesture2))))


; Gesture matching
(defgeneric event-matches-gesture?
    ((event <event>) (gesture (type-union <gesture> <character>))))
 (=> true? :: <boolean>)

(defmethod event-matches-gesture?
    ((event <event>) (gesture <gesture>)) (declare (dylan-results (true? <boolean>)))
  nil)

(defmethod event-matches-gesture?
    ((event <pointer-button-event>) (gesture <pointer-gesture>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (true? <boolean>)))
  (and (eq (event-button event) (gesture-button gesture))
  (eq (event-modifier-state event) (gesture-modifier-state gesture))))

(defmethod event-matches-gesture?
    ((event <keyboard-event>) (gesture <keyboard-gesture>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (true? <boolean>)))
  (and (eq (event-key-name event) (gesture-keysym gesture))
  ;---*** This isn't quite right -- if the shift key is held down to
  ;---*** get a shifted keysym, the two modifier states won't match
  (eq (event-modifier-state event) (gesture-modifier-state gesture))))

(defmethod event-matches-gesture?
    ((event <keyboard-event>) (char <character>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (true? <boolean>)))
  (and (equal (event-character event) char)
  (eq (logand (event-modifier-state event) $bucky-keys) 0)))


(defgeneric modifier-state-matches-gesture?
    ((modifier-state <integer>) (gesture <gesture>)))
 (=> true? :: <boolean>)

(defmethod modifier-state-matches-gesture?
    ((modifier-state <integer>) (gesture <pointer-gesture>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (true? <boolean>)))
  (eq modifier-state (gesture-modifier-state gesture)))
