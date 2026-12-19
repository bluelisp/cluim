;;; Module:       duim-frames-internals
;;; Synopsis:     DUIM frames
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(export '(*standard-file-command-table* *standard-edit-command-table*
          *standard-view-command-table* *standard-windows-command-table*
          *standard-help-command-table* new-document open-document close-document
          save-document save-document-as save-all-documents note-document-changed
          command-undo command-redo clipboard-cut clipboard-copy clipboard-paste
          clipboard-clear))

;/ Standard commands and command tables

;/ "File"

; The document protocol, such as it is
(defgeneric new-document (frame))
(defgeneric open-document (frame &key document))
(defgeneric close-document (frame &key document))
(defgeneric save-document (frame &key document))
(defgeneric save-document-as (frame &key document))
(defgeneric save-all-documents (frame))
(defgeneric note-document-changed (frame document))

(define-command-table *standard-file-command-table* (*global-command-table*)
  (:menu-item "New..." #'new-document)
  (:menu-item "Open..." #'open-document)
  (:menu-item "Close" #'close-document)
  (:separator)
  (:menu-item "Save" #'save-document)
  (:menu-item "Save As..." #'save-document-as)
  (:menu-item "Save All" #'save-all-documents)
  (:separator)
  (:menu-item "Exit" #'exit-frame))


;/ "Edit"

(defgeneric command-undo (frame))
(defgeneric command-redo (frame))
(defgeneric clipboard-cut (frame))
(defgeneric clipboard-copy (frame))
(defgeneric clipboard-paste (frame))
(defgeneric clipboard-clear (frame))

(define-command-table *standard-edit-command-table* (*global-command-table*)
  (:menu-item "Undo" #'command-undo)
  (:menu-item "Redo" #'command-redo)
  (:separator)
  (:menu-item "Cut" #'clipboard-cut)
  (:menu-item "Copy" #'clipboard-copy)
  (:menu-item "Paste" #'clipboard-paste)
  (:menu-item "Clear" #'clipboard-clear))


;/ "View"

(define-command-table *standard-view-command-table* (*global-command-table*))


;/ "Windows"

(define-command-table *standard-windows-command-table* (*global-command-table*))


;/ "Help"

(define-command-table *standard-help-command-table* (*global-command-table*)
  (:menu-item "Topics..." 'help-on-topics)
  (:separator)
  (:menu-item "About..." 'help-on-version))
