;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Bootstrapping

; For buffer bootstrapping...
(defparameter $null-line (make <text-line> :contents "") (declare (dylan-type $null-line <text-line>)))
(defparameter $null-bp (make-bp $null-line 0) (declare (dylan-type $null-bp <simple-bp>)))

; For frame bootstrapping...
(defparameter $null-editor (make <simple-editor>) (declare (dylan-type $null-editor <simple-editor>)))

; For window bootstrapping...
(defparameter $null-editor-frame (make <simple-editor-frame> :editor $null-editor) (declare (dylan-type $null-editor-frame <simple-editor-frame>)))
