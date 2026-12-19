;;; Module:       Dylan-User
;;; Synopsis:     DUIM back-end for Deuce
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(defpackage #:cluim.editor
  (:use #:cl #:cluim #:cluim.deuce)
  (:export #:editor-pane #:deuce-gadget #:editor-buffer #:editor-point #:make-editor-frame #:run-editor-demo
           #:editor-frame #:frame-editor #:frame-editor-pane #:frame-editor-buffer
           #:editor-command-set #:perform-editor-command #:perform-frame-editor-command
           #:editor-gesture-binding #:editor-command-description
           #:editor-command-enabled-p
           #:editor-incremental-search #:editor-wrap-search-p #:editor-definition-dividers-p
           #:editor-scroll-keeps-point-p #:editor-use-clipboard-p #:editor-copy-line-p
           #:editor-search-string #:switch-editor-buffer #:forget-editor-point
           #:revert-editor-buffer
           #:refresh-editor #:make-editor-interval-stream #:editor-message #:editor-prompt
           #:editor-scroll-position #:set-editor-scroll-position #:make-scrolling-editor-layout
           #:editor-font #:set-default-font-size
           #:confirm-editor-action #:ask-to-save-editor-buffers #:choose-editor-buffer #:choose-source-definition
           #:editor-selection #:set-editor-selection #:clear-editor-selection
           #:editor-undo #:copy-editor-selection #:paste-editor-clipboard))
