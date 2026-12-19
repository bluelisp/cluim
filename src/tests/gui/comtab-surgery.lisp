;;; Module:    duim-gui-test-suite
;;; Author:    Scott McKay
;;; Synopsis:  DUIM example code
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Surgery test frame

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

(define-command-table *file-command-table* *global-command-table*
  menu-item (equal "Add" frame-add-items)
  menu-item (equal "Remove" frame-remove-items)
  separator
  menu-item (equal "Exit" exit-frame))


(defmethod frame-abort ((frame <frame>)))
(defmethod frame-resume ((frame <frame>)))

(define-command-table *proceed-command-table* *global-command-table*
  menu-item (equal "Abort" frame-abort)
  menu-item (equal "Resume" frame-resume))


(define-command-table *surgery-command-table* *global-command-table*
  menu-item (equal "File" *file-command-table*)
  menu-item (equal "Proceed" *proceed-command-table*)) *test-command-table*


(define-frame <surgery-frame> <simple-frame>
  slot (equal %proceed-buttons nil)
  (command-table frame) *surgery-command-table*)


;/ Adding and removing proceed items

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


(install-test <surgery-frame> "Dynamic Command Tables")
