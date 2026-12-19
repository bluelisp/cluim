;;; Module:       duim-sheets-internals
;;; Synopsis:     DUIM sheets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Basic gesture support

(in-package #:cluim)

(export '(+left-button+ +middle-button+ +right-button+ +pointer-buttons+
          button-index button-index-name +meta-key+ +super-key+ +hyper-key+
          +option-key+ +altgr-key+ +capslock-key+ +bucky-keys+ +modifier-keys+
          modifier-key-index modifier-key-index-name make-modifier-state
          gesture keyboard-gesture pointer-gesture make-gesture gesture-character
          gesture-keysym gesture-modifier-state gesture-button standard-char->keysym
          gesture-equal event-matches-gesture-p modifier-state-matches-gesture-p))

(defconstant %button_base 8)
(defconstant +left-button+ (ash 1 (+ %button_base 0)))
(defconstant +middle-button+ (ash 1 (+ %button_base 1)))
(defconstant +right-button+ (ash 1 (+ %button_base 2)))

; The order of this must match the values above
(defparameter +pointer-buttons+ #(:left :middle :right))

; Button indices are 0, 1, or 2
(defun button-index (name)
  (position name +pointer-buttons+))

(defun button-index-name (index)
  (aref +pointer-buttons+ index))

;; Native and synthetic CL events use one-based button numbers. DUIM
;; gestures and pointer state use masks. Accept either at this boundary.
(defun button-mask (button)
  (let ((index (button-index button)))
    (cond (index (ash 1 (+ %button_base index)))
          ((typep button '(integer 1 5)) (ash 1 (+ %button_base (1- button))))
          (t button))))

(defconstant %modifier_base 0)
;; +SHIFT-KEY+, +CONTROL-KEY+ and +ALT-KEY+ belong to the event API.
(defconstant +meta-key+ +alt-key+)
(defconstant +super-key+ (ash 1 (+ %modifier_base 3)))
(defconstant +hyper-key+ (ash 1 (+ %modifier_base 4)))

(defconstant +bucky-keys+ (logior +control-key+ +meta-key+ +super-key+ +hyper-key+))

(defconstant +option-key+ +super-key+)

; One more magic key for Windows, which shifts to an alternate set
; of characters on the keyboard
(defconstant +altgr-key+ (ash 1 (+ %modifier_base 5)))
(defconstant +capslock-key+ (ash 1 (+ %modifier_base 6)))

; The order of this must match the values above
; #"alt" and #"option" are handled as special cases below
(defparameter +modifier-keys+ #(:shift :control :meta :super :hyper))

; Modifier key indices are 0, 1, 2, 3, or 4
(defun modifier-key-index (name)
  (position (case name (:alt :meta) (:option :super) (otherwise name))
            +modifier-keys+))

(defun modifier-key-index-name (index)
  (aref +modifier-keys+ index))

; Modifier states can be compared with =
(defun make-modifier-state (&rest modifiers)
  (declare (dynamic-extent modifiers))
  (let ((state 0))
    (dolist (name modifiers state)
      (let ((bit (modifier-key-index name)))
        (setf state (logior state
                            (cond (bit (ash 1 (+ %modifier_base bit)))
                                  ((member name '(1 2 4 8 16)) name)
                                  (t (error "~S is not a valid modifier key name" name)))))))))


;/ Higher level gesture support

; The idea here is to provide a "gesture" abstraction that can be matched
; against lower level events.  For example the gesture $left-button + $shift-key
; will match a pointer button event on the left-hand button while the shift
; key is held down.
(defclass gesture () ())
(defun gesture-p (object) (typep object 'gesture))
(defgeneric gesture-keysym (gesture))
(defgeneric gesture-modifier-state (gesture))
(defgeneric gesture-character (gesture))
(defgeneric gesture-button (gesture))


;/ Keyboard gestures

(defclass keyboard-gesture (gesture)
  ((keysym :reader gesture-keysym :type symbol
           :initarg :keysym :initform (error "Missing :keysym"))
   (modifier-state :reader gesture-modifier-state :type integer
                   :initarg :modifier-state :initform (error "Missing :modifier-state"))))

; Mapping between standard characters and keysyms
(defparameter +standard-char-keysyms+ (make-array 128 :initial-element nil))

(progn
  (loop for ch from 33 below 127 do
    ; Each string must be unique, because 'as(<symbol>, ...)'
    ; doesn't copy the string as it creates the symbol
    (let ((string (string (char-upcase (code-char ch)))))
      (setf (aref +standard-char-keysyms+ ch) (intern string :keyword))))
  (setf (aref +standard-char-keysyms+ (char-code #\Space)) :space
        (aref +standard-char-keysyms+ (char-code #\Tab)) :tab
        (aref +standard-char-keysyms+ (char-code #\Backspace)) :backspace
        (aref +standard-char-keysyms+ (char-code #\Newline)) :newline
        (aref +standard-char-keysyms+ (char-code #\Return)) :return
        (aref +standard-char-keysyms+ (char-code #\Page)) :form
        (aref +standard-char-keysyms+ 27) :escape
        (aref +standard-char-keysyms+ 0) :null
        (aref +standard-char-keysyms+ 127) :delete))        ; formerly #"rubout"

(defun standard-char->keysym (char)
  (let ((code (char-code char)))
    (and (<= 0 code 127) (aref +standard-char-keysyms+ code))))

(defmethod gesture-character ((gesture keyboard-gesture))
  (let ((code (position (gesture-keysym gesture) +standard-char-keysyms+)))
    (when code
      (let ((char (code-char code)))
        (cond ((not (alpha-char-p char)) char)
              ((zerop (logand (gesture-modifier-state gesture) +shift-key+))
               (char-downcase char))
              (t (char-upcase char)))))))


;/ Useful methods on characters

(defmethod gesture-character ((char character))
  char)

(defmethod gesture-keysym ((char character))
  (standard-char->keysym char))

(defmethod gesture-modifier-state ((char character))
  (if (upper-case-p char) +shift-key+ 0))


;/ Pointer gestures

(defclass pointer-gesture (gesture)
  ((button :reader gesture-button :type integer
           :initarg :button :initform (error "Missing :button"))
   (modifier-state :reader gesture-modifier-state :type integer
                   :initarg :modifier-state :initform (error "Missing :modifier-state"))))


;/ Constructors

;; Include the two additional modifier bits, not just the first five.
(defvar *gesture-table* (make-array 128 :initial-element nil))

; This interns gestures so that we can use == dispatch on them...
(defun make-gesture (&key keysym button modifiers (modifier-state 0))
  (when modifiers
    (setf modifier-state (apply #'make-modifier-state (coerce modifiers 'list))))
  (cond (keysym
         (when (characterp keysym)
           (when (upper-case-p keysym)
             (setf modifier-state (logior modifier-state +shift-key+)))
           (setf keysym (or (standard-char->keysym keysym)
                            (error "The character ~S is not a standard character" keysym))))
         (check-type keysym symbol))
        (button
         (setf button (button-mask button))
         (check-type button integer))
        (t (error "You must supply one of 'keysym:' or 'button:'")))
  (check-type modifier-state (integer 0 127))
  (let* ((key (or keysym button))
         (bucket (or (aref *gesture-table* modifier-state)
                     (setf (aref *gesture-table* modifier-state) (make-hash-table)))))
    (or (gethash key bucket)
        (setf (gethash key bucket)
              (if keysym
                  (make-instance 'keyboard-gesture :keysym keysym :modifier-state modifier-state)
                  (make-instance 'pointer-gesture :button button :modifier-state modifier-state))))))


; Gesture comparisons
(defgeneric gesture-equal (gesture1 gesture2))

(defmethod gesture-equal ((gesture1 gesture) (gesture2 gesture))
  (eq gesture1 gesture2))

(defmethod gesture-equal ((gesture1 pointer-gesture) (gesture2 pointer-gesture))
  (and (= (gesture-button gesture1) (gesture-button gesture2))
       (= (gesture-modifier-state gesture1) (gesture-modifier-state gesture2))))

(defmethod gesture-equal ((gesture1 keyboard-gesture) (gesture2 keyboard-gesture))
  (and (eq (gesture-keysym gesture1) (gesture-keysym gesture2))
       (= (gesture-modifier-state gesture1) (gesture-modifier-state gesture2))))


; Gesture matching
(defgeneric event-matches-gesture-p (event gesture))

(defmethod event-matches-gesture-p ((event event) gesture)
  (declare (ignore gesture))
  nil)

(defmethod event-matches-gesture-p ((event pointer-button-event) (gesture pointer-gesture))
  (and (eql (button-mask (event-button event)) (gesture-button gesture))
       (= (event-modifier-state event) (gesture-modifier-state gesture))))

(defmethod event-matches-gesture-p ((event keyboard-event) (gesture keyboard-gesture))
  (and (eq (event-key-name event) (gesture-keysym gesture))
       ;---*** This isn't quite right -- if the shift key is held down to
       ;---*** get a shifted keysym, the two modifier states won't match
       (= (event-modifier-state event) (gesture-modifier-state gesture))))

(defmethod event-matches-gesture-p ((event keyboard-event) (char character))
  (and (eql (event-character event) char)
       (zerop (logand (event-modifier-state event) +bucky-keys+))))


(defgeneric modifier-state-matches-gesture-p (modifier-state gesture))

(defmethod modifier-state-matches-gesture-p ((modifier-state integer) (gesture pointer-gesture))
  (= modifier-state (gesture-modifier-state gesture)))
