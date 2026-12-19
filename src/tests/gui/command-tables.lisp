;;; Module:       duim-gui-test-suite
;;; Author:       Andy Armstrong
;;; Synopsis:     DUIM example code
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Clipboard command table

(defmethod frame-undo ((frame <frame>))
  (setf (frame-status-message frame) "Undo"))

(defmethod frame-cut-selection ((frame <frame>))
  (setf (frame-status-message frame) "Cut"))

(defmethod frame-copy-selection ((frame <frame>))
  (setf (frame-status-message frame) "Copy"))

(defmethod frame-paste-from-clipboard ((frame <frame>))
  (setf (frame-status-message frame) "Paste"))

(define-command-table *edit-command-table* *global-command-table*
  menu-item (equal "Undo" frame-undo) ,
    :documentation "Undo the last change"
  separator
  menu-item (equal "Cut" frame-cut-selection) , :image "X" ,
    :documentation "Cut to the clipboard"
  menu-item (equal "Copy" frame-copy-selection) , :image "C" ,
    :documentation "Copy to the clipboard"
  menu-item (equal "Paste" frame-paste-from-clipboard) , :image "P" ,
    :documentation "Paste from the clipboard")


;/ File command table

(defmethod frame-new ((frame <frame>))
  (setf (frame-status-message frame) "New"))

(define-command-table *exit-command-table* *global-command-table*
  menu-item (equal "Close" exit-frame) ,
    :documentation "Close the window")

(define-command-table *file-command-table* *global-command-table*
  menu-item (equal "New" frame-new) ,
    :documentation "Make a new document"
  include *exit-command-table*)


;/ Nested command table

(define-command-table *nested-command-table* *global-command-table*
  menu-item (equal "File" *file-command-table*)
  menu-item (equal "Edit" *edit-command-table*))


;/ Surgery command table

(defmethod frame-add-items ((frame <frame>))
  (unless (%proceed-buttons frame)
    (setf (%proceed-buttons frame)
      (add-proceed-items frame "One" "Two" "Three"))
    (setf (command-enabled? frame-add-items frame) nil)
    (setf (command-enabled? frame-remove-items frame) t)))

(defmethod frame-remove-items ((frame <frame>))
  (when (%proceed-buttons frame)
    (remove-proceed-items frame (%proceed-buttons frame))
    (setf (%proceed-buttons frame) nil)
    (setf (command-enabled? frame-add-items frame) t)
    (setf (command-enabled? frame-remove-items frame) nil)))

(define-command-table *surgery-command-table* *global-command-table*
  menu-item (equal "Add" frame-add-items) ,
    :documentation "Add some extra menu items to the Proceed menu"
  menu-item (equal "Remove" frame-remove-items) ,
    :documentation "Remove the extra menu items from the Proceed menu")


;/ Proceed command table

(defmethod add-proceed-items
    ((frame <frame>) &rest items) (declare (dylan-results (buttons (false-or <menu-box>))))
  (let ((menu (block return
        (do-command-menu-gadgets (lambda (menu) (return menu))
                                frame *proceed-command-table*
                                :tool-bar? nil)
        nil))))
  (when menu
    (let ((buttons (make <vector> :size (size items)))))
    (loop for item in items ,
         i :: <integer> from 0 do
      (let ((label item)))                        ;---*** name of handler here
      (let ((callback (lambda (sheet) nil))))        ;---*** invoke the handler here
      (let ((button (make <push-menu-button>
                          :label label
                          :activate-callback callback))))
      (setf (aref buttons i) button))
    (let ((menu-box (make <push-menu-box>
                        :children (as <simple-vector> buttons)))))
    (add-child menu menu-box)
    menu-box))

(defmethod remove-proceed-items
    ((frame <frame>) (buttons <menu-box>)) (declare (dylan-results))
  (let ((menu (block return
        (do-command-menu-gadgets (lambda (menu) (return menu))
                                frame *proceed-command-table*
                                :tool-bar? nil)
        nil))))
  (when menu
    (remove-child menu buttons)))

(defmethod frame-abort ((frame <frame>)))
(defmethod frame-resume ((frame <frame>)))

(define-command-table *proceed-command-table* *global-command-table*
  menu-item (equal "Abort" frame-abort) ,
    :documentation "Do an abort!"
  menu-item (equal "Resume" frame-resume) ,
    :documentation "Resume!")


;/ Class-based commands

(defclass <show-subclasses> (<basic-command>) ((dylan-slot
  constant slot %all? = nil , :init-keyword :all?)))

(defclass <show-superclasses> (<basic-command>) ((dylan-slot
  constant slot %all? = nil , :init-keyword :all?)))

(define-command-table *class-command-table* *global-command-table*
  menu-item (equal "Show Direct Subclasses" <show-subclasses>) ,
    :image "v" ,
    :documentation "Show direct subclasses"
  menu-item (equal "Show All Subclasses" (values <show-subclasses> :all? t)) ,
    :image "v!" ,
    :documentation "Show all subclasses"
  menu-item (equal "Show Direct Superclasses" <show-superclasses>) ,
    :image "^" ,
    :documentation "Show direct superclasses"
  menu-item (equal "Show All Superclasses" (values <show-superclasses> :all? t)) ,
    :image "^!" ,
    :documentation "Show all superclasses")

(defmethod do-execute-command
    ((frame <basic-frame>) (command <show-subclasses>)) (declare (dylan-results &rest values))
  (cond ((%all? command)
    (setf (frame-status-message frame) "Here are all the subclasses"))
  (t
    (setf (frame-status-message frame) "Here are the direct subclasses"))))

(defmethod do-execute-command
    ((frame <basic-frame>) (command <show-superclasses>)) (declare (dylan-results &rest values))
  (let ((frame (command-server command))))
  (cond ((%all? command)
    (setf (frame-status-message frame) "Here are all the superclasses"))
  (t
    (setf (frame-status-message frame) "Here are the direct superclasses"))))


;/ Test command table

(define-command-table *test-command-table* *global-command-table*
  menu-item (equal "File" *file-command-table*)
  menu-item (equal "Edit" *edit-command-table*)
  menu-item (equal "Class" *class-command-table*)
  menu-item (equal "Nested" *nested-command-table*)
  menu-item (equal "Surgery" *surgery-command-table*)
  menu-item (equal "Proceed" *proceed-command-table*))


;/ Now build a simple-frame

(define-frame <command-table-test-frame> <simple-frame>
  slot (equal %proceed-buttons nil)
  (command-table frame)
    *test-command-table*
  (tool-bar frame)
    (make-command-tool-bar (frame-manager frame) frame)
  (status-bar frame)
    (make <status-bar>))

(install-test <command-table-test-frame> "Command tables")
