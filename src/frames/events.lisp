;;; Module:       duim-frames-internals
;;; Synopsis:     DUIM frames
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(export '(frame-created-event frame-destroyed-event frame-layed-out-event
          frame-mapped-event frame-unmapped-event frame-focus-event
          frame-focus-in-event frame-focus-out-event frame-input-focus-changed-event
          frame-exit-event dialog-exit-event dialog-cancel-event frame-exited-event
          application-exited-event event-destroy-frame-p event-old-focus event-new-focus
          event-status-code))

;/ Frame events

; This event is the first event a frame will see
; It gets put at the head of the event queue, before any other events
(defclass frame-created-event (frame-event) ())

; This event gets sent when the UI for a frame gets destroyed by
; a call to 'destroy-frame'
(defclass frame-destroyed-event (frame-event) ())

; This event is sent the very first time a frame gets layed out,
; after it gets created but before it gets destroyed
(defclass frame-layed-out-event (frame-event) ())

; This event is sent after a frame gets mapped
(defclass frame-mapped-event (frame-event) ())

; This event is sent after a frame gets unmapped
(defclass frame-unmapped-event (frame-event) ())

(defclass frame-focus-event (frame-event) ())

; This event is sent every time a frame gets the input focus
(defclass frame-focus-in-event (frame-focus-event) ())

; This event is sent every time a frame loses the input focus
(defclass frame-focus-out-event (frame-focus-event) ())

; This event is sent every time the input focus in a frame changes
(defclass frame-input-focus-changed-event (frame-event)
  ((old-focus :initarg :old-focus :initform nil :reader event-old-focus)
   (new-focus :initarg :new-focus :initform nil :reader event-new-focus)))

; This event gets sent when someone calls 'frame-exit'.  The default
; 'handle-event' method just exits the frame, but hackers can write
; their own method that queries the user, for example.
(defclass frame-exit-event (frame-event)
  ((destroy-frame-p :initarg :destroy-frame-p :initarg :destroy-p
                    :initform nil :reader event-destroy-frame-p)))

; This event get sent when a dialog exits normally.
(defclass dialog-exit-event (frame-exit-event) ())

; This event get sent when a dialog is cancelled.
(defclass dialog-cancel-event (frame-exit-event) ())

; This event gets sent when the UI for a frame has been shut down
(defclass frame-exited-event (frame-event)
  ((status-code :initarg :status-code :initform nil :reader event-status-code)
   (exit-values :initarg :exit-values :initform nil :reader event-exit-values)
   (success-p :initarg :success-p :initform nil :reader event-success-p)))

; This event gets sent when a whole application is shut down,
; kind of analogous to the Windows 'PostQuitMessage'
(defclass application-exited-event (frame-exited-event) ())


;/ Seal some domains for the concrete event classes

; CLOS has no sealed domains; the concrete classes remain open to :around methods.
