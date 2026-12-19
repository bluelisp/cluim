;;; Module:       duim-gui-test-suite
;;; Author:       Andy Armstrong
;;; Synopsis:     DUIM example code
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Dynamic layouts

(define-frame <dynamic-layout-frame> <simple-frame>
  pane (add-button frame)
    (make <button>
         :label "Add sheet"
         :activate-callback dynamic-layout-add-sheet)
  pane (replace-button frame)
    (make <button>
         :label "Replace sheet"
         :activate-callback dynamic-layout-replace-sheet)
  pane (remove-button frame)
    (make <button>
         :label "Remove sheet"
         :activate-callback dynamic-layout-remove-sheet)
  pane (dynamic-layout frame)
    (vertically :spacing 2
      (make <text-field>))
  pane (main-layout frame)
    (vertically :spacing 5 :x-alignment :|centre|
      (horizontally :spacing 2
        (add-button frame)
        (replace-button frame)
        (remove-button frame))
      (dynamic-layout frame))
  (layout frame) (main-layout frame))

(defmethod dynamic-layout-add-sheet
    ((sheet <sheet>)) (declare (dylan-results))
  (let ((frame (sheet-frame sheet))))
  (let ((layout (dynamic-layout frame))))
  (let ((new-child (make <text-field> :parent layout))))
  (relayout-parent layout)
  (setf (sheet-mapped? new-child) t))

(defun find-child-of-class
    ((sheet <sheet>) (class <class>))
 (declare (dylan-results (child (false-or <sheet>))))
  (block return
    (loop for child in sheet-children (sheet) do
      (cond ((instance? child class)
        (return child))))))

(defmethod dynamic-layout-replace-sheet
    ((sheet <sheet>)) (declare (dylan-results))
  (let ((frame (sheet-frame sheet))))
  (let ((layout (dynamic-layout frame))))
  (let ((child (find-child-of-class layout <text-field>))))
  (cond (child
    (let ((new-child (make <scroll-bar>))))
    (replace-child layout child new-child)
    (relayout-parent layout)
    (setf (sheet-mapped? new-child) t))))

(defmethod dynamic-layout-remove-sheet
    ((sheet <sheet>)) (declare (dylan-results))
  (let ((frame (sheet-frame sheet))))
  (let ((layout (dynamic-layout frame))))
  (let ((children (sheet-children layout))))
  (unless (empty? children)
    (remove-child layout (aref children 0))
    (relayout-parent layout)))

(install-test <dynamic-layout-frame> "Dynamic layouts")
