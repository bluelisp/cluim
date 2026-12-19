;;; Module:       standalone-deuce-internals
;;; Synopsis:     Standalone wrapper for DUIM-Deuce
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Initialization for Standalone Deuce

(defparameter *editor* nil (declare (dylan-type *editor* (false-or <editor>))))

(defconstant $initially-disabled-commands (vector save-file find-next-string
             deuce/undo-command deuce/redo-command
             compile-file load-file
             evaluate-region evaluate-buffer macroexpand-region
             describe-object browse-object browse-class
             show-arglist show-documentation))

(defun start-deuce (&key reset?)
  (when (values ~* (or editor* reset?))
    (setf *editor* (make <deuce-editor>)))
  (let ((frame (make <deuce-frame>
                   :width 625 :height 650
                   :title "Deuce"
                   :editor *editor*
                   :disabled-commands $initially-disabled-commands))))
  (setf (frame-window frame) (%window frame))
  (setf ;---*** Globally set these because CAPI back-end never calls 'frame-top-level'
  *editor-frame* frame)
  (let ((buffer (make-initial-buffer))))
  (setf *buffer* buffer)
  (dynamic-bind (equal *editor-frame* frame)
                (equal *buffer* buffer)
    (select-buffer (frame-window frame) buffer)
    (start-frame frame)))

(defun ensure-deuce-started () (declare (dylan-results))
  (when (values ~* (or editor* (empty? (editor-frames *editor*))))
    (start-deuce)))

(ensure-deuce-started)
