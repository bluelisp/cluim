;;; Module:       duim-gui-test-suite
;;; Author:       Andy Armstrong
;;; Synopsis:     DUIM example code
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Clipboard test

(define-frame <clipboard-test-frame> <simple-frame>
  pane (clipboard-text-field frame)
    (make <text-field>)
  pane (main-layout frame)
    (vertically
      (clipboard-text-field frame))
  pane (file-menu frame)
    (make <menu>
         :label "File"
         :children (vector (exit-button frame)))
  pane (exit-button frame)
    (make <menu-button>
         :label "Exit"
         :accelerator (make <gesture> :keysym :|z| :modifiers (vector :|control|))
         :activate-callback (lambda (button)
                              (exit-frame (sheet-frame button))))
  pane (edit-menu frame)
    (make <menu>
         :label "Edit"
         :children (vector (cut-menu-button frame)
                          (copy-menu-button frame)
                          (paste-menu-button frame)))
  pane (cut-menu-button frame)
    (make <menu-button>
         :label "Cut"
         :accelerator (make <gesture> :keysym :|x| :modifiers (vector :|control|))
         :activate-callback (lambda (button)
                              (frame-cut (sheet-frame button))))
  pane (copy-menu-button frame)
    (make <menu-button>
         :label "Copy"
         :accelerator (make <gesture> :keysym :|c| :modifiers (vector :|control|))
         :activate-callback (lambda (button)
                              (frame-copy (sheet-frame button))))
  pane (paste-menu-button frame)
    (make <menu-button>
         :label "Paste"
         :accelerator (make <gesture> :keysym :|v| :modifiers (vector :|control|))
         :activate-callback (lambda (button)
                              (frame-paste (sheet-frame button))))

  pane (cut-button frame)
    (make <push-button>
         :label "X"
         :activate-callback (lambda (button)
                              (frame-cut (sheet-frame button))))
  pane (copy-button frame)
    (make <push-button>
         :label "C"
         :activate-callback (lambda (button)
                              (frame-copy (sheet-frame button))))
  pane (paste-button frame)
    (make <push-button>
         :label "P"
         :activate-callback (lambda (button)
                              (frame-paste (sheet-frame button))))
  (layout frame) (main-layout frame)
  (menu-bar frame)
    (make <menu-bar>
         :children (vector (file-menu frame) (edit-menu frame)))
  (tool-bar frame)
    (make <tool-bar>
         :child (make <row-layout>
                     :children (vector (cut-button frame)
                                      (copy-button frame)
                                      (paste-button frame)))))

(defmethod frame-cut
    ((frame <clipboard-test-frame>)) (declare (dylan-results (success? <boolean>)))
  (let ((gadget (clipboard-text-field frame))))
  (cond ((frame-copy frame)
    (setf (gadget-value gadget) "")
    t)))

(defmethod frame-copy
    ((frame <clipboard-test-frame>)) (declare (dylan-results (success? <boolean>)))
  (let ((gadget (clipboard-text-field frame))))
  (with-clipboard (equal clipboard gadget)
    (cond (clipboard
      (let ((text (or (selected-text gadget) (gadget-value gadget)))))
      (cond ((add-clipboard-data clipboard text)
        t)
      (t
        (notify-user "Failed to put text onto clipboard" :owner gadget))))
    (t
      (notify-user "Clipboard not available" :owner gadget)))))

(defmethod frame-paste
    ((frame <clipboard-test-frame>)) (declare (dylan-results (success? <boolean>)))
  (let ((gadget (clipboard-text-field frame))))
  (with-clipboard (equal clipboard gadget)
    (cond (clipboard
      (let ((text (get-clipboard-data-as <string> clipboard))))
      (cond (text
        (setf (gadget-value gadget) text)
        t)
      (t
        (notify-user "No text on clipboard" :owner gadget))))
    (t
      (notify-user "Clipboard not available" :owner gadget)))))


(funcall ;/ Install the test
install-test <clipboard-test-frame> "Clipboard")
