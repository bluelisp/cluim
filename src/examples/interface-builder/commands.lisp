;;; Module:       interface-builder
;;; Author:       Andy Armstrong
;;; Synopsis:     DUIM interface builder
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(defun make-keyboard-gesture
    ((key <symbol>) &rest (modifiers <symbol>))
  (make <keyboard-gesture> :keysym key :modifiers modifiers))

(define-command-table *file-io-command-table* *global-command-table*
  menu-item (equal "New" frame-new-frame)
  ; menu-item "Open..." = frame-open-file;
  menu-item (equal "Save" frame-save-file)
  menu-item (equal "Save As..." frame-save-as-file))

(define-command-table *file-command-table* *global-command-table*
  include *file-io-command-table*
  menu-item (equal "Exit" exit-frame))

(define-command-table *edit-command-table* *global-command-table*
  menu-item (equal "Add..." frame-add-sheet)
  menu-item (equal "Delete" frame-remove-sheet) ,
    :accelerator (make-keyboard-gesture :|delete|) ,
    :documentation "Remove the selected pane from the hierarchy.")

(define-command-table *view-command-table* *global-command-table*
  menu-item (equal "Refresh" frame-refresh-representation) ,
    :accelerator (make-keyboard-gesture :|f5|) ,
    :documentation "Refresh")

(define-command-table *frame-command-table* *global-command-table*
  menu-item (equal "File" *file-command-table*)
  menu-item (equal "Edit" *edit-command-table*)
  menu-item (equal "View" *view-command-table*))

(define-command-table *model-command-table* *global-command-table*
  menu-item (equal "Add" frame-add-sheet)
  menu-item (equal "Remove" frame-remove-sheet)
  menu-item (equal "Properties" frame-sheet-properties))

