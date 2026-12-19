;;; Module:       duim-frames-internals
;;; Synopsis:     DUIM frames
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(export '(basic-embedded-frame embedded-top-level-sheet))

;/ Embedded frames

(defclass basic-embedded-frame (basic-frame)
  ((layout :initarg :layout :initform nil :accessor %layout)))

(defmethod frame-layout ((frame basic-embedded-frame)) (%layout frame))
(defmethod (setf frame-layout) (layout (frame basic-embedded-frame))
  (setf (%layout frame) layout))

(defmethod frame-menu-bar ((frame basic-embedded-frame)) nil)
(defmethod frame-tool-bar ((frame basic-embedded-frame)) nil)
(defmethod frame-status-bar ((frame basic-embedded-frame)) nil)
(defmethod frame-command-table ((frame basic-embedded-frame)) nil)

(defmethod generate-panes ((framem frame-manager) (frame basic-embedded-frame))
  (frame-layout frame))

(defclass embedded-top-level-sheet (top-level-sheet) ())

(defmethod frame-top-level-sheet-class ((frame basic-embedded-frame) &key)
  'embedded-top-level-sheet)

; Embedded frames don't have any decorations
(defmethod frame-wrapper (framem (frame basic-embedded-frame) sheet)
  (declare (ignore framem frame))
  sheet)
