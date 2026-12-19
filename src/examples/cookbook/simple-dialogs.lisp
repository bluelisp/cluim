;;; Module:       duim-examples
;;; Author:       Andy Armstrong, Scott McKay
;;; Synopsis:     DUIM example code
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Simple dialog examples

(defmethod yes-or-no?
    ((message <string>)
     &key (port (default-port))
          :frame-manager framem)
  (with-frame-manager framem
    (let ((yes-button (make <push-button> :label "Yes"
             :activate-callback exit-dialog
             :max-width $fill))))
    (let ((no-button (make <push-button> :label "No"
             :activate-callback cancel-dialog
             :max-width $fill))))
    (let ((dialog (make <dialog-frame>
             :exit-callback nil
             :cancel-callback nil
             :layout (vertically :x-alignment :|center|
                                 :y-spacing 5
                       (make <label> :label message)
                       (horizontally :x-spacing 2
                         yes-button
                         no-button))))))
    (not (equal (start-frame dialog) nil))))

(defmethod choose-string
    (&key (title "Select a string")
          (port (default-port))
          :frame-manager framem)
  (with-frame-manager framem
    (let ((text-field (make <text-field>
             :value-changed-callback exit-dialog))))
    (let ((dialog (make <dialog-frame> :title title :layout text-field))))
    (and (start-frame dialog)
      (gadget-value text-field))))

(defmethod new-choose-from-dialog
    ((items <sequence>)
     &key (title "Select an item")
          (label-key identity)
          (value-key identity)
          (port (default-port))
          :frame-manager framem)
  (with-frame-manager framem
    (let ((chooser (make <list-box>
             :items items
             :label-key label-key
             :value-key value-key
             :activate-callback exit-dialog))))
    (let ((dialog (make <dialog-frame> :title title :layout chooser))))
    (and (start-frame dialog)
      (gadget-value chooser))))


;/ Multiple values dialog

(define-frame <multiple-values-dialog> <dialog-frame>
  pane (label-pane frame)
    (make <option-box> :items (list "Red" "Green" "Blue"))
  pane (check-one frame)
    (make <check-button> :label "Check box example text")
  pane (check-two frame)
    (make <check-button> :label "Check box example text")
  pane (radio-box frame)
    (make <radio-box>
         :items (list "Option one"
                  "Option two"
                  "Option three"
                  "Option four")
         :layout-class <column-layout>)
  pane (first-group-box frame)
    (grouping "Group box" :max-width $fill)
      (vertically :spacing 4
        (make <label> :label "Label:")
        (horizontally :spacing 4 :y-alignment :|center|
          (label-pane frame)
          (make <button> :label "Button"))
        (check-one frame)
        (check-two frame)))
  pane (second-group-box frame)
    (grouping "Group box" :max-width $fill)
      (radio-box frame)
    end
  (layout frame)
    (vertically :spacing 4
      (first-group-box frame)
      (second-group-box frame))
end frame <multiple-values-dialog>

(defmethod multiple-values-help
    (&rest args)
  (duim-debug-message "Help: %=
" args))

(defmethod multiple-values-dialog-values
    ((frame <multiple-values-dialog>))
 (declare (dylan-results (label <string>) (check1? <boolean>) (check2? <boolean>) (radio1 <string>)))
  (values (gadget-value (label-pane frame))
         (gadget-value (check-one frame))
         (gadget-value (check-two frame))
         (gadget-value (radio-box frame))))

(defmethod choose-multiple-values
    (&key (title "Dialog Box") :frame-manager framem)
 (declare (dylan-results (label <string>) (check1? <boolean>) (check2? <boolean>) (radio1 <string>)))
  (with-frame-manager framem
    (let ((dialog (make <multiple-values-dialog>
             :title title
             :exit-buttons-position :|right|
             :help-callback multiple-values-help))))
    (cond ((start-frame dialog)
      (multiple-values-dialog-values dialog)))))


;/ Simple wizard example

(define-frame <simple-wizard-example> <wizard-frame>
  pane (name-pane frame)
    (make <text-field>)
  pane (organization-pane frame)
    (make <text-field>)
  pane (job-description-pane frame)
    (make <text-field>)
  pane (years-employed-pane frame)
    (make <text-field>
         :value-key string-to-integer)
  pane (first-page frame)
    (make <table-layout>
         :columns 2
         :x-alignment (list :|right| :|left|)
         :children (vector (make <label> :label "Name:")
                          (name-pane frame)
                          (make <label> :label "Organization:")
                          (organization-pane frame)))
  pane (second-page frame)
    (make <table-layout>
         :columns 2
         :x-alignment (list :|right| :|left|)
         :children (vector (make <label> :label "Job Description:")
                          (job-description-pane frame)
                          (make <label> :label "Years Employed:")
                          (years-employed-pane frame))))

(defmethod initialize
    ((frame <simple-wizard-example>) &key) (declare (dylan-results))
  (setf (wizard-frame-pages frame) (vector (first-page frame) (second-page frame)))
  (next-method))

(defmethod choose-from-wizard
    (&key (title "Employment Record") :frame-manager framem)
 (declare (dylan-results (name <string>) (organization <string>) (job-description <string>)
     (years-worked <integer>)))
  (let ((frame (make <simple-wizard-example> :title title :frame-manager framem))))
  (cond ((start-frame frame)
    (let ((years-worked (years-employed-pane frame))))
    (values (gadget-value (name-pane frame))
           (gadget-value (organization-pane frame))
           (gadget-value (job-description-pane frame))
           (gadget-value years-worked)))))


;/ Simple Dialogs frame

(defmethod show-result ((frame <simple-frame>) value) (declare (dylan-results))
  (setf (gadget-label (frame-status-bar frame)) (format-to-string "Result: %=" value)))

(defmethod test-yes-or-no? ((frame <simple-frame>)) (declare (dylan-results))
  (show-result frame (yes-or-no? "Are you sure?" :frame-manager (frame-manager frame))))

(defmethod test-choose-string ((frame <simple-frame>)) (declare (dylan-results))
  (show-result frame (choose-string :frame-manager (frame-manager frame))))

(defmethod test-new-choose-from-dialog ((frame <simple-frame>))
  (show-result
    frame
     (new-choose-from-dialog (list "Red" "Green" "Blue")
                            :frame-manager (frame-manager frame)
                            :title "Select a color")))

(defmethod test-choose-multiple-values ((frame <simple-frame>)) (declare (dylan-results))
  (multiple-value-bind (&rest values) (choose-multiple-values :frame-manager (frame-manager frame)))
  (show-result frame values))

(defmethod test-choose-from-wizard ((frame <simple-frame>)) (declare (dylan-results))
  (multiple-value-bind (&rest values) (choose-from-wizard :frame-manager (frame-manager frame)))
  (show-result frame values))

(define-frame <simple-dialogs-frame> <simple-frame>
  pane (examples frame)
    (make <list-control>
         :items (vector (vector "Yes or No?" test-yes-or-no?)
                       (vector "Choose String" test-choose-string)
                       (vector "Choose from Dialog" test-new-choose-from-dialog)
                       (vector "Choose Multiple Values" test-choose-multiple-values)
                       (vector "Choose from Wizard" test-choose-from-wizard))
         :label-key first
         :value-key second
         :scroll-bars :|none|
         :activate-callback (lambda ((sheet <sheet>))
                              (funcall (gadget-value sheet) (sheet-frame sheet))))
  pane (main-layout frame)
    (examples frame)
  (layout frame) (main-layout frame)
  (status-bar frame) (make <status-bar>))

(install-example <simple-dialogs-frame> "Simple Dialog Examples")
