;;; Module:       duim-gui-test-suite
;;; Author:       Andy Armstrong
;;; Synopsis:     DUIM example code
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Standard dialogs frame

(define-frame <standard-dialogs-frame> <simple-frame>
  pane (ellipse-pane frame)
    (make <ellipse-pane> :foreground $red)
  pane (text-pane frame)
    (make <text-pane>)
  pane (new-file-button frame)
    (make <menu-button>
         :label "Open..."
         :documentation "Test of the standard file 'Open' dialog"
         :activate-callback (lambda (button)
                              (let ((file (choose-file :direction :|input| :owner frame))))
                              (cond (file
                                (setf (frame-status-message frame)
                                  (format-to-string "Opened file %s" file))))))
  pane (open-file-button frame)
    (make <menu-button>
         :label "Save As..."
         :documentation "Test of the standard file 'Save As' dialog"
         :activate-callback (lambda (button)
                              (let ((file (choose-file :direction :|output| :owner frame))))
                              (cond (file
                                (setf (frame-status-message frame)
                                  (format-to-string "Saved file as %s" file))))))
  pane (choose-directory-button frame)
    (make <menu-button>
         :label "Choose Directory..."
         :documentation "Choose a directory using the standard dialog"
         :activate-callback (lambda (button)
                              (let ((directory (choose-directory :owner frame))))
                              (cond (directory
                                (setf (frame-status-message frame)
                                  (format-to-string "Directory: %s"
                                                      directory))))))
  pane (choose-color-button frame)
    (make <menu-button>
         :label "Choose Color..."
         :documentation "Test of the standard 'choose color' dialog"
         :activate-callback (lambda (button)
                              (let ((color (choose-color :owner frame))))
                              (and color (change-ellipse-color frame color))))
  pane (choose-font-button frame)
    (make <menu-button>
         :label "Choose Font..."
         :documentation "Test of the standard 'choose font' dialog"
         :activate-callback (lambda (button)
                              (let ((font (choose-text-style :owner frame))))
                              (and font (change-text-font frame font))))
  pane (exit-button frame)
    (make <menu-button>
         :documentation "Exit this example"
         :label "Exit"
         :activate-callback (lambda (button)
                              (exit-frame (sheet-frame button))))
  pane (about-button frame)
    (make <menu-button>
         :label "About Standard Dialogs Test"
         :documentation "Show information about this test window"
         :activate-callback (lambda (button)
                              (notify-user "Standard Dialogs Test" :owner frame)))
  pane (file-menu-box frame)
    (make <menu-box>
         :children (vector (new-file-button frame)
                          (open-file-button frame)
                          (choose-directory-button frame)))
  pane (file-menu frame)
    (make <menu>
         :label "File"
         :documentation "The standard File menu"
         :children (vector (file-menu-box frame)
                          (exit-button frame)))
  pane (edit-menu frame)
    (make <menu>
         :label "Edit"
         :documentation "The standard Edit menu"
         :children (vector (choose-color-button frame)
                          (choose-font-button frame)))
  pane (help-menu frame)
    (make <menu>
         :label "Help"
         :documentation "The standard Help menu"
         :children (vector (about-button frame)))
  (menu-bar frame)
    (make <menu-bar>
         :children (vector (file-menu frame) (edit-menu frame) (help-menu frame)))
  (layout frame)
    (vertically :spacing 4
      (with-border :type :|sunken|
        (text-pane frame))
      (with-border :type :|sunken|
        (ellipse-pane frame)))
  (status-bar frame)
    (make <status-bar>))

(defun change-ellipse-color
    ((frame <standard-dialogs-frame>) (color <color>)) (declare (dylan-results))
  (let ((pane (ellipse-pane frame))))
  (setf (ellipse-foreground pane) color)
  (repaint-sheet pane $everywhere)
  (multiple-value-bind (red green blue) (color-rgb color))
  (setf (frame-status-message frame)
    (format-to-string "Ellipse color is now %d, %d, %d"
                        red green blue)))

(defun change-text-font
    ((frame <standard-dialogs-frame>) (text-style <text-style>)) (declare (dylan-results))
  (let ((pane (text-pane frame))))
  (setf (pane-text-style pane) text-style)
  (clear-box* pane $everywhere)
  (repaint-sheet pane $everywhere)
  (setf (frame-status-message frame) (format-to-string "Font is %s" text-style)))

(install-test <standard-dialogs-frame> "Standard dialogs")
