;;; Module:       duim-frames-internals
;;; Synopsis:     DUIM frames
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Frame events

; This event is the first event a frame will see
; It gets put at the head of the event queue, before any other events
(defclass <frame-created-event> (<frame-event>) () (declare (dylan-modifiers sealed)))

; This event gets sent when the UI for a frame gets destroyed by
; a call to 'destroy-frame'
(defclass <frame-destroyed-event> (<frame-event>) () (declare (dylan-modifiers sealed)))

; This event is sent the very first time a frame gets layed out,
; after it gets created but before it gets destroyed
(defclass <frame-layed-out-event> (<frame-event>) () (declare (dylan-modifiers sealed)))

; This event is sent after a frame gets mapped
(defclass <frame-mapped-event> (<frame-event>) () (declare (dylan-modifiers sealed)))

; This event is sent after a frame gets unmapped
(defclass <frame-unmapped-event> (<frame-event>) () (declare (dylan-modifiers sealed)))

(defclass <frame-focus-event> (<frame-event>) () (declare (dylan-modifiers abstract)))

; This event is sent every time a frame gets the input focus
(defclass <frame-focus-in-event> (<frame-focus-event>) () (declare (dylan-modifiers sealed)))

; This event is sent every time a frame loses the input focus
(defclass <frame-focus-out-event> (<frame-focus-event>) () (declare (dylan-modifiers sealed)))

; This event is sent every time the input focus in a frame changes
(defclass <frame-input-focus-changed-event> (<frame-event>) ((dylan-slot
  sealed constant slot event-old-focus :: false-or (<sheet>) ,
    :required-init-keyword :old-focus) (dylan-slot
  sealed constant slot event-new-focus :: false-or (<sheet>) ,
    :required-init-keyword :new-focus)) (declare (dylan-modifiers sealed)))

; This event gets sent when someone calls 'frame-exit'.  The default
; 'handle-event' method just exits the frame, but hackers can write
; their own method that queries the user, for example.
(defclass <frame-exit-event> (<frame-event>) ((dylan-slot
  sealed constant slot event-destroy-frame? = nil ,
    :init-keyword :destroy-frame?)) (declare (dylan-modifiers sealed)))

; This event get sent when a dialog exits normally.
(defclass <dialog-exit-event> (<frame-exit-event>) () (declare (dylan-modifiers sealed)))

; This event get sent when a dialog is cancelled.
(defclass <dialog-cancel-event> (<frame-exit-event>) () (declare (dylan-modifiers sealed)))

; This event gets sent when the UI for a frame has been shut down
(defclass <frame-exited-event> (<frame-event>) ((dylan-slot
  sealed constant slot event-status-code :: false-or (<integer>) = nil ,
    :init-keyword :status-code)) (declare (dylan-modifiers sealed)))

; This event gets sent when a whole application is shut down,
; kind of analogous to the Windows 'PostQuitMessage'
(defclass <application-exited-event> (<frame-exited-event>) () (declare (dylan-modifiers sealed)))


;/ Seal some domains for the concrete event classes

(define-domain make sealed singleton (<frame-created-event>))
(define-domain initialize sealed <frame-created-event>)

(define-domain make sealed singleton (<frame-destroyed-event>))
(define-domain initialize sealed <frame-destroyed-event>)

(define-domain make sealed singleton (<frame-mapped-event>))
(define-domain initialize sealed <frame-mapped-event>)

(define-domain make sealed singleton (<frame-unmapped-event>))
(define-domain initialize sealed <frame-unmapped-event>)

(define-domain make sealed singleton (<frame-focus-in-event>))
(define-domain initialize sealed <frame-focus-in-event>)

(define-domain make sealed singleton (<frame-focus-out-event>))
(define-domain initialize sealed <frame-focus-out-event>)

(define-domain make sealed singleton (<frame-input-focus-changed-event>))
(define-domain initialize sealed <frame-input-focus-changed-event>)

(define-domain make sealed singleton (<frame-exit-event>))
(define-domain initialize sealed <frame-exit-event>)

(define-domain make sealed singleton (<frame-exited-event>))
(define-domain initialize sealed <frame-exited-event>)

(define-domain make sealed singleton (<application-exited-event>))
(define-domain initialize sealed <application-exited-event>)
