;;; Module:       duim-sheets-internals
;;; Synopsis:     DUIM sheets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Sheet/medium/port protocol classes

(define-protocol-class event-handler <object>)

; "Primary" sheet classes should inherit from <sheet>
; "Mixin" sheet classes should inherit from <abstract-sheet>
(defclass <abstract-sheet> (<event-handler>) () (declare (dylan-modifiers open abstract)))
(define-protocol-class sheet <abstract-sheet>)

(defclass <abstract-medium> (<object>) () (declare (dylan-modifiers open abstract)))
(define-protocol-class medium <abstract-medium>)

(defclass <abstract-port> (<object>) () (declare (dylan-modifiers open abstract)))
(define-protocol-class port <abstract-port>)

(defclass <abstract-display> (<abstract-sheet>) () (declare (dylan-modifiers open abstract)))
(define-protocol-class display <sheet> , <abstract-display>)

(define-protocol-class mirror <object>)

(define-protocol-class event <object>)

(define-protocol-class pointer <object>)

(define-protocol-class caret <object>)

(define-protocol-class clipboard <object>)

(defclass <abstract-frame-manager> (<object>) () (declare (dylan-modifiers open abstract)))
(define-protocol-class frame-manager <abstract-frame-manager>)

(defclass <abstract-frame> (<event-handler>) () (declare (dylan-modifiers open abstract)))
(define-protocol-class frame <abstract-frame>)


; This isn't an abstract superclass of <sheet> and <medium> because
; they don't otherwise have much to do with each other.  <drawable> is
; really just a convenience for the functions (such as the drawing
; functions) that trampoline from sheets to mediums.
(defconstant <drawable> (type-union <abstract-sheet> <abstract-medium>))


; A cursor is a thing that tells what the pointer's cursor should look like.
; Don't confuse this with a "caret", which is a little indicator in a text
; pane that shows you where the next character will be inserted.
(defconstant <cursor> (type-union <symbol> <image>))
