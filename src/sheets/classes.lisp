;;; Module:       duim-sheets-internals
;;; Synopsis:     DUIM sheets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Sheet/medium/port protocol classes

(in-package #:cluim)

(export '(event-handler abstract-sheet abstract-medium abstract-port display mirror
          pointer caret clipboard frame-manager frame drawable cursor sheet-region))

(defclass event-handler () ())

; "Primary" sheet classes should inherit from <sheet>
; "Mixin" sheet classes should inherit from <abstract-sheet>
(defclass abstract-sheet (event-handler) ())
(defclass sheet (abstract-sheet)
  ((preferred-width :initarg :width :initform 0 :reader preferred-width)
   (preferred-height :initarg :height :initform 0 :reader preferred-height)
   (min-width :initarg :min-width :initform nil)
   (max-width :initarg :max-width :initform nil)
   (min-height :initarg :min-height :initform nil)
   (max-height :initarg :max-height :initform nil)
   (space-requirement :initarg :space-requirement :initform nil)
   (cached-space-requirement :initform nil)
   (x :initarg :x :initform 0)
   (y :initarg :y :initform 0)
   (flags :initform nil)
   (region :initarg :region :initform (make-bounding-box 0 0 0 0) :reader sheet-region)
   (transform :initarg :transform :initform nil)
   (cached-device-region :initform nil)
   (cached-device-transform :initform nil)
   (port :initarg :port :initform nil)
   (style-descriptor :initarg :style-descriptor :initform nil)
   (gadget-theme :initarg :gadget-theme :initform nil)
   (help-context :initarg :help-context :initform nil)
   (help-source :initarg :help-source :initform nil)
   (cursor :initarg :cursor :initform nil)
   (caret :initform nil)
   (medium :initform nil)
   (direct-mirror :initform nil)
   (event-queue :initarg :event-queue :initform nil)
   (properties :initform nil)
   (destroyed-p :initform nil)
   (parent :initform nil :reader sheet-parent)
   (frame :initform nil :reader sheet-frame)))

(defclass abstract-medium () ())
(defclass medium (abstract-medium)
  ((medium-state :initform nil)))

(defclass abstract-port () ())
(defclass port (abstract-port)
  ((port-state :initform nil)
   (clipboard-state :initform nil)))

(defvar *port* nil)
(defvar *default-port-class* nil)

(defclass abstract-display (abstract-sheet) ())
(defclass display (sheet abstract-display) ())

(defclass mirror () ())

(defgeneric paint-sheet (sheet medium region))
(defgeneric handle-repaint (sheet medium region))
(defgeneric repaint-sheet (port sheet))
(defgeneric note-sheet-attached (sheet))
(defgeneric do-note-sheet-attached (sheet))
(defgeneric do-note-sheet-detached (sheet))

(defclass pointer () ())

(defclass caret () ())

(defclass clipboard () ())

(defclass abstract-frame-manager () ())
(defclass frame-manager (abstract-frame-manager) ())

(defclass abstract-frame (event-handler) ())
(defclass frame (abstract-frame) ())

(defun event-handler-p (object) (typep object 'event-handler))
(defun sheet-p (object) (typep object 'abstract-sheet))
(defun medium-p (object) (typep object 'abstract-medium))
(defun port-p (object) (typep object 'abstract-port))
(defun display-p (object) (typep object 'abstract-display))
(defun mirror-p (object) (typep object 'mirror))
(defun pointer-p (object) (typep object 'pointer))
(defun caret-p (object) (typep object 'caret))
(defun frame-manager-p (object) (typep object 'abstract-frame-manager))
(defun frame-p (object) (typep object 'abstract-frame))

(defgeneric frame-port (frame))
(defgeneric frame-input-focus (frame))
(defgeneric (setf frame-input-focus) (sheet frame))

(defun repaint (sheet)
  (let* ((frame (sheet-frame sheet))
         (port (and frame (frame-port frame))))
    (when port (repaint-sheet port sheet))))


; This isn't an abstract superclass of <sheet> and <medium> because
; they don't otherwise have much to do with each other.  <drawable> is
; really just a convenience for the functions (such as the drawing
; functions) that trampoline from sheets to mediums.
(deftype drawable () '(or abstract-sheet abstract-medium))


; A cursor is a thing that tells what the pointer's cursor should look like.
; Don't confuse this with a "caret", which is a little indicator in a text
; pane that shows you where the next character will be inserted.
(deftype cursor () '(or symbol image))
