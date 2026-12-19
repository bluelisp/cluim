;;; Module:       duim-examples
;;; Author:       Andy Armstrong, Scott McKay
;;; Synopsis:     DUIM example code
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Clipboard example

(define-frame <clipboard-example-frame> <simple-frame>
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
         :activate-callback (lambda (button)
                              (exit-frame (sheet-frame button))))
  pane (edit-menu frame)
    (make <menu>
         :label "Edit"
         :children (vector (cut-button frame)
                          (copy-button frame)
                          (paste-button frame)))
  pane (cut-button frame)
    (make <menu-button>
         :label "Cut"
         :activate-callback (lambda (button)
                              (frame-cut (sheet-frame button))))
  pane (copy-button frame)
    (make <menu-button>
         :label "Copy"
         :activate-callback (lambda (button)
                              (frame-copy (sheet-frame button))))
  pane (paste-button frame)
    (make <menu-button>
         :label "Paste"
         :activate-callback (lambda (button)
                              (frame-paste (sheet-frame button))))
  (layout frame) (main-layout frame)
  (menu-bar frame)
    (make <menu-bar>
         :children (vector (file-menu frame) (edit-menu frame))))

(defmethod frame-cut
    ((frame <clipboard-example-frame>)) (declare (dylan-results (success? <boolean>)))
  (let ((gadget (clipboard-text-field frame))))
  (cond ((frame-copy frame)
    (setf (gadget-value gadget) "")
    t)))

(defmethod frame-copy
    ((frame <clipboard-example-frame>)) (declare (dylan-results (success? <boolean>)))
  (let ((gadget (clipboard-text-field frame))))
  (with-clipboard (equal clipboard gadget)
    (cond (clipboard
      (cond ((add-clipboard-data clipboard (gadget-value gadget))
        t)
      (t
        (notify-user "Failed to put text onto clipboard" :owner gadget))))
    (t
      (notify-user "Clipboard not available" :owner gadget)))))

(defmethod frame-paste
    ((frame <clipboard-example-frame>)) (declare (dylan-results (success? <boolean>)))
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


(funcall ;/ Install the example
install-example <clipboard-example-frame> "Clipboard Example")
