;;; Module:       duim-examples
;;; Author:       Andy Armstrong, Scott McKay
;;; Synopsis:     DUIM example code
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.examples)

;/ Clipboard example

(define-frame clipboard-example-frame (simple-frame)
  (:pane (clipboard-text-field frame)
    (make-instance 'text-field))
  (:pane (main-layout frame)
    (vertically ()
      (clipboard-text-field frame)))
  (:pane (file-menu frame)
    (make-instance 'menu
                   :label "File"
                   :children (vector (exit-button frame))))
  (:pane (exit-button frame)
    (make-instance 'menu-button
                   :label "Exit"
                   :activate-callback (lambda (button)
                                        (exit-frame (sheet-frame button)))))
  (:pane (edit-menu frame)
    (make-instance 'menu
                   :label "Edit"
                   :children (vector (cut-button frame)
                                     (copy-button frame)
                                     (paste-button frame))))
  (:pane (cut-button frame)
    (make-instance 'menu-button
                   :label "Cut"
                   :activate-callback (lambda (button)
                                        (frame-cut (sheet-frame button)))))
  (:pane (copy-button frame)
    (make-instance 'menu-button
                   :label "Copy"
                   :activate-callback (lambda (button)
                                        (frame-copy (sheet-frame button)))))
  (:pane (paste-button frame)
    (make-instance 'menu-button
                   :label "Paste"
                   :activate-callback (lambda (button)
                                        (frame-paste (sheet-frame button)))))
  (:layout (frame) (main-layout frame))
  (:menu-bar (frame)
    (make-instance 'menu-bar
                   :children (vector (file-menu frame) (edit-menu frame)))))

(defmethod frame-cut ((frame clipboard-example-frame))
  (let ((gadget (clipboard-text-field frame)))
    (when (frame-copy frame)
      (setf (gadget-value gadget) "")
      t)))

(defmethod frame-copy ((frame clipboard-example-frame))
  (let ((gadget (clipboard-text-field frame)))
    (with-clipboard (clipboard gadget)
      (if clipboard
          (if (add-clipboard-data clipboard (gadget-value gadget))
              t
              (progn
                (notify-user "Failed to put text onto clipboard" :owner gadget)
                nil))
          (progn
            (notify-user "Clipboard not available" :owner gadget)
            nil)))))

(defmethod frame-paste ((frame clipboard-example-frame))
  (let ((gadget (clipboard-text-field frame)))
    (with-clipboard (clipboard gadget)
      (if clipboard
          (let ((text (get-clipboard-data-as 'string clipboard)))
            (if text
                (progn
                  (setf (gadget-value gadget) text)
                  t)
                (progn
                  (notify-user "No text on clipboard" :owner gadget)
                  nil)))
          (progn
            (notify-user "Clipboard not available" :owner gadget)
            nil)))))


;/ Install the example
(install-example 'clipboard-example-frame "Clipboard Example")
