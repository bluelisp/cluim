;;; Module:       interface-builder
;;; Author:       Andy Armstrong
;;; Synopsis:     DUIM interface builder
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.interface-builder)

(define-command-table *file-io-command-table* (*global-command-table*)
  (:menu-item "&New" #'frame-new-frame)
  ; menu-item "Open..." = frame-open-file;
  (:menu-item "&Save" #'frame-save-file)
  (:menu-item "Save &As..." #'frame-save-as-file))

(define-command-table *file-command-table* (*global-command-table*)
  (:include *file-io-command-table*)
  (:menu-item "E&xit" #'exit-frame))

(define-command-table *edit-command-table* (*global-command-table*)
  (:menu-item "&Add..." #'frame-add-sheet)
  (:menu-item "&Delete" #'frame-remove-sheet
   :accelerator :delete
   :documentation "Remove the selected pane from the hierarchy.")
  (:menu-item "&Properties" #'frame-sheet-properties))

(define-command-table *view-command-table* (*global-command-table*)
  (:menu-item "&Refresh" #'frame-refresh-representation
   :accelerator :f5
   :documentation "Refresh"))

(define-command-table *frame-command-table* (*global-command-table*)
  (:menu-item "&File" *file-command-table*)
  (:menu-item "&Edit" *edit-command-table*)
  (:menu-item "&View" *view-command-table*))

(define-command-table *model-command-table* (*global-command-table*)
  (:menu-item "&Add" #'frame-add-sheet)
  (:menu-item "&Remove" #'frame-remove-sheet)
  (:menu-item "&Properties" #'frame-sheet-properties))
