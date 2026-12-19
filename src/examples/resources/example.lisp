;;; Module:       duim-resource-example
;;; Synopsis:     Example using windows resources in DUIM
;;; Author:       Roman Budzianowski, Andy Armstrong, Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ DUIM version of windows-resource-example

(defconstant $message "Dylan lives!")
(defconstant $title "Duim Resource Example")

(define-frame <example-window> <simple-frame>
  slot (equal %draw-line nil)
  slot (equal %draw-circle nil)
  pane (drawing-surface frame)
    (make <drawing-pane>
         :resource-id $id-draw-area
         :display-function draw-graphics)
  pane (draw-line-button frame)
    (make <push-button>
         :resource-id $id-draw-line
         :activate-callback
           (lambda (button)
             (let ((frame (sheet-frame button))))
             (setf (%draw-line frame) (not (%draw-line frame)))
             (repaint-sheet (drawing-surface frame) $everywhere)))
  pane (draw-square-button frame)
    (make <push-button>
         :resource-id $id-draw-square
         :activate-callback
           (lambda (button)
             (let ((frame (sheet-frame button))))
             (setf (%draw-circle frame) (not (%draw-circle frame)))
             (repaint-sheet (drawing-surface frame) $everywhere)))
  pane (clear-button frame)
    (make <push-button>
         :resource-id $id-clear
         :activate-callback
           (lambda (button)
             (let ((frame (sheet-frame button))))
             (setf (%draw-line frame) nil)
             (setf (%draw-circle frame) nil)
             (repaint-sheet (drawing-surface frame) $everywhere)))
  (layout frame)
    (make <fixed-layout>
         :children (vector (drawing-surface frame)
                          (draw-line-button frame)
                          (draw-square-button frame)
                          (clear-button frame)))
  (command-table frame) *example-command-table*
  #| menu-bar (frame)
       make(<menu-bar>, resource-id: $IDD-MAIN-WINDOW); |#
  keyword (equal :resource-id $idd-main-window))

(defmethod draw-graphics
    ((pane <drawing-pane>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (clear-box* medium (sheet-region pane))
  (draw-text medium $message 10 20)
  (when (%draw-line (sheet-frame pane))
    (draw-line medium 10 40 20 70))
  (when (%draw-circle (sheet-frame pane))
    (draw-circle medium 50 50 15 :filled? nil)))


(defun nyi ((frame <frame>)) (declare (dylan-results))
  (notify-user "Not yet implemented!" :frame frame))

(defmethod about-example ((frame <example-window>)) (declare (dylan-results))
  (with-frame-manager (frame-manager frame)
    (let ((text-layout (make <column-layout>
             :x-alignment :|center|
             :children (vector (make <label>
                                   :label "Functional Objects, Inc.")
                              (make <label>
                                   :label "Dylan example program")
                              (make <label>
                                   :label "Version 0.0"))))))
    (make <dialog-frame>
         :layout text-layout
         :title "About Example"
         :owner frame
         :cancel-function nil
         :mapped? t)))

(define-command-table *example-command-table* *global-command-table*
  menu-item (equal "New" nyi) , :resource-id $idm-new
  menu-item (equal "Open" nyi) , :resource-id $idm-open
  menu-item (equal "Save" nyi) , :resource-id $idm-save
  menu-item (equal "Save As" nyi) , :resource-id $idm-saveas
  menu-item (equal "Print" nyi) , :resource-id $idm-print
  menu-item (equal "Print Setup" nyi) , :resource-id $idm-printsetup
  menu-item (equal "Exit" nyi) , :resource-id $idm-exit
  menu-item (equal "Undo" nyi) , :resource-id $idm-undo
  menu-item (equal "About" about-example) , :resource-id $idm-about)


;--- For debugging
(defun describe-resources () (declare (dylan-results))
  (describe-database)
  (let ((main-win (lookup-resource $rt-dialog $idd-main-window))))
  (describe-resource main-win)
  (let ((button (lookup-control main-win $id-draw-line))))
  (describe-resource button))

(defmethod main
    ((application <string>) (arguments <sequence>))
 (declare (dylan-results (status-code (false-or <integer>))))
  (notify-user "Starting DUIM resource example!")
#|
  duim-debug-message("Starting %s with arguments %=", application, arguments);
  let port = default-port();
  describe-resources();
|#
  (let ((frame (make <example-window> :title $title))))
  (let ((status-code (start-frame frame))))
  (duim-debug-message "Exiting %s with status code %d" application status-code)
  status-code)

(main (application-name) (application-arguments))
