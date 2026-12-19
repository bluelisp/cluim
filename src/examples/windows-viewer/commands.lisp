;;; Module:       windows-viewer
;;; Author:       Andy Armstrong
;;; Synopsis:     Windows viewer
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(defun make-keyboard-gesture
    ((key <symbol>) &rest (modifiers <symbol>))
  (make <keyboard-gesture> :keysym key :modifiers modifiers))

(define-command-table *file-command-table* *global-command-table*
  menu-item (equal "Exit" exit-frame))

(define-command-table *edit-command-table* *global-command-table*)

(define-command-table *view-command-table* *global-command-table*
  menu-item (equal "Refresh" refresh-windows-viewer) ,
    :accelerator (make-keyboard-gesture :|f5|) ,
    :documentation "Updates the display to reflect any changes")

(define-command-table *help-command-table* *global-command-table*
  menu-item (equal "About Windows Viewer..." about-windows-viewer) ,
    :documentation "Displays program information, version and copyright.")

(define-command-table *windows-viewer-command-table* *global-command-table*
  menu-item (equal "File" *file-command-table*)
  menu-item (equal "Edit" *edit-command-table*)
  menu-item (equal "View" *view-command-table*)
  menu-item (equal "Help" *help-command-table*))
