;;; Module:       duim-gui-test-suite
;;; Author:       Andy Armstrong
;;; Synopsis:     DUIM example code
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Menu handling

(defclass <my-drawing-pane> (<drawing-pane>) ())

(defmethod handle-event
    ((client <my-drawing-pane>) (event <button-release-event>)) (declare (dylan-results))
  (cond ((eq (event-button event) $right-button)
    (let ((frame (sheet-frame client))))
    (let ((menu (popup-menu frame))))
    (display-menu menu :x (event-x event) :y (event-y event)))))

(define-frame <menu-test-frame> <simple-frame>
  pane (drawing-pane frame)
    (make <my-drawing-pane>
         :client frame
         :width 300 :height 100)
  pane (test-button-state-field frame)
    (make <radio-box>
         :items (list (list "Enabled" t) (list "Disabled" nil))
         :label-key first
         :value-key second
         :documentation "Choose whether to enable or disable the test menu button"
         :value t
         :value-changed-callback (lambda (button)
                                   (let ((frame (sheet-frame button))))
                                   (setf (gadget-enabled? (test-menu-button frame))
                                     (gadget-value button))))
  pane (test-button-label-field frame)
    (make <text-field>
         :value "Test Button"
         :documentation "Change the text here to update the test menu button's label"
         :value-changing-callback (lambda (gadget)
                                    (let ((frame (sheet-frame gadget))))
                                    (setf (gadget-label (test-menu-button frame))
                                      (gadget-value gadget))))
  pane (button-modifiers frame)
    (make <table-layout>
         :x-alignment (vector :|right| :|left|)
         :y-alignment :|center|
         :columns 2
         :children (vector (make <label> :label "State:")
                          (test-button-state-field frame)
                          (make <label> :label "Label:")
                          (test-button-label-field frame)))
  pane (main-layout frame)
    (vertically :y-spacing 5
      (vertically
        (make <label> :label "Test button state:")
        (with-spacing :spacing 8
          (button-modifiers frame)))
      (make <separator>)
      (vertically
        (make <label> :label "Right click below for a popup menu:")
        (with-border :type :|raised|
          (drawing-pane frame))))
  pane (file-menu frame)
    (make <menu>
         :label "File"
         :children (vector (make <menu-button>
                               :label "Close"
                               :documentation "Closes this window"
                               :activate-callback (lambda (sheet)
                                                    (exit-frame (sheet-frame sheet))))))
  pane (test-menu-button frame)
    (make <menu-button>
         :label "Test Button")
  pane (dynamic-menu-box frame)
    (make <push-menu-box>
         :items (vector 1 2 3 4 5 6 7 8 9)
         :update-callback (lambda ((box <menu-box>))
                            (let ((items (gadget-items box))))
                            (let ((last-index (- (size items) 1))))
                            (let ((new-items (concatenate
                                  (vector (aref items last-index))
                                   (copy-sequence items :end last-index)))))
                            (setf (gadget-items box) new-items))
         :activate-callback (lambda ((box <menu-box>))
                              (notify-user (format-to-string
                                            "Pressed button %="
                                             (gadget-value box))
                                          :owner frame)))
  pane (dynamic-menu frame)
    (make <menu>
         :label "Dynamic"
         :children (vector (test-menu-button frame) (dynamic-menu-box frame)))
  pane (submenu frame)
    (make <menu>
         :label "Submenu"
         :documentation "The color submenu"
         :children (vector (make <radio-menu-box>
                               :items (list "Red" "Green" "Blue")
                               :documentation "Changes the color"
                               :value-changed-callback change-color-callback)))
  pane (popup-submenu frame)
    (make <menu>
         :label "Submenu"
         :documentation "The color submenu"
         :children (vector (make <radio-menu-box>
                               :items (list "Red" "Green" "Blue")
                               :documentation "Changes the color"
                               :value-changed-callback change-color-callback)))
  pane (popup-menu frame)
    (make <menu>
         :owner (drawing-pane frame)
         :children (vector (make <menu-button>
                               :label "Action One"
                               :documentation "Does action one!"
                               :activate-callback action-callback)
                          (make <menu-button>
                               :label "Action Two"
                               :documentation "Does action two!"
                               :default? t
                               :activate-callback action-callback)
                          (make <menu-button>
                               :label "Action Three"
                               :documentation "Does action three!"
                               :activate-callback action-callback)
                          (make <radio-menu-box>
                               :items (list "Red" "Green" "Blue")
                               :documentation "Changes the color"
                               :value-changed-callback change-color-callback)
                          (popup-submenu frame)
                          (make <check-menu-box>
                               :items (list "One" "Two" "Three")
                               :documentation "Select a number!"
                               :value-changed-callback new-check-value-callback)))
  pane (kitchen-sink-menu frame)
    (make <menu>
         :label "Kitchen Sink"
         :children (vector (make <menu-button>
                               :label "Action One"
                               :documentation "Does action one!"
                               :activate-callback action-callback)
                          (make <menu-button>
                               :label "Action Two"
                               :documentation "Does action two!"
                               :default? t
                               :activate-callback action-callback)
                          (make <menu-button>
                               :label "Action Three"
                               :documentation "Does action three!"
                               :activate-callback action-callback)
                          (make <radio-menu-box>
                               :items (list "Red" "Green" "Blue")
                               :documentation "Changes the color"
                               :value-changed-callback change-color-callback)
                          (submenu frame)
                          (make <check-menu-box>
                               :items (list "One" "Two" "Three")
                               :documentation "Select a number!"
                               :value-changed-callback new-check-value-callback)))
  pane (status frame)
    (make <status-bar>)
  (menu-bar frame)
    (make <menu-bar>
         :children (vector (file-menu frame)
                          (kitchen-sink-menu frame)
                          (dynamic-menu frame)))
  (layout frame) (main-layout frame)
  (status-bar frame) (status frame))

(defmethod sheet-message
    ((sheet <sheet>) (message <string>) &rest format-args) (declare (dylan-results))
  (let ((frame (sheet-frame sheet))))
  (setf (gadget-label (status frame)) (apply format-to-string message format-args)))

(defmethod action-callback ((gadget <gadget>)) (declare (dylan-results))
  (sheet-message gadget "Activated gadget '%s'" (gadget-label gadget)))

(defmethod change-color-callback ((gadget <gadget>)) (declare (dylan-results))
  (sheet-message gadget "Changed color to %=" (gadget-value gadget)))

(defmethod new-check-value-callback ((gadget <gadget>)) (declare (dylan-results))
  (sheet-message gadget "Check box value %=" (gadget-value gadget)))

(install-test <menu-test-frame> "Menus")
