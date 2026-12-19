;;; Module:       duim-frames-internals
;;; Synopsis:     DUIM frames
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Standard commands and command tables

;/ "File"

; The document protocol, such as it is
(define-protocol <<document>>
  function (new-document
    frame :: <abstract-frame>) (=> &rest values)
  function (open-document
    frame :: <abstract-frame> &key document) (=> &rest values)
  function (close-document
    frame :: <abstract-frame> &key document) (=> &rest values)
  function (save-document
    frame :: <abstract-frame> &key document) (=> &rest values)
  function (save-document-as
    frame :: <abstract-frame> &key document) (=> &rest values)
  function (save-all-documents
    frame :: <abstract-frame>) (=> &rest values)
  function (note-document-changed
    frame :: <abstract-frame> document :: <object>) (=>))

(define-command-table *standard-file-command-table* *global-command-table*
  menu-item (equal "New..." new-document)
  menu-item (equal "Open..." open-document)
  menu-item (equal "Close" close-document)
  separator
  menu-item (equal "Save" save-document)
  menu-item (equal "Save As..." save-document-as)
  menu-item (equal "Save All" save-all-documents)
  separator
  menu-item (equal "Exit" exit-frame))


;/ "Edit"

(defgeneric command-undo
    ((frame <abstract-frame>)) (declare (dylan-modifiers open))) (=> &rest values)

(defgeneric command-redo
    ((frame <abstract-frame>)) (declare (dylan-modifiers open))) (=> &rest values)

(defgeneric clipboard-cut
    ((frame <abstract-frame>)) (declare (dylan-modifiers open))) (=> &rest values)

(defgeneric clipboard-copy
    ((frame <abstract-frame>)) (declare (dylan-modifiers open))) (=> &rest values)

(defgeneric clipboard-paste
    ((frame <abstract-frame>)) (declare (dylan-modifiers open))) (=> &rest values)

(defgeneric clipboard-clear
    ((frame <abstract-frame>)) (declare (dylan-modifiers open))) (=> &rest values)

(define-command-table *standard-edit-command-table* *global-command-table*
  menu-item (equal "Undo" command-undo)
  menu-item (equal "Redo" command-redo)
  separator
  menu-item (equal "Cut" clipboard-cut)
  menu-item (equal "Copy" clipboard-copy)
  menu-item (equal "Paste" clipboard-paste)
  menu-item (equal "Clear" clipboard-clear))


;/ "View"

(define-command-table *standard-view-command-table* *global-command-table*)


;/ "Windows"

(define-command-table *standard-windows-command-table* *global-command-table*)


;/ "Help"

(define-command-table *standard-help-command-table* *global-command-table*
  menu-item (equal "Topics..." <help-on-topics>)
  separator
  menu-item (equal "About..." <help-on-version>))
