;;; Module:       duim-gui-test-suite
;;; Author:       Andy Armstrong
;;; Synopsis:     An interactive test-suite for DUIM objects
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Dialog tests

(defconstant $default-title "Test Suite")

(defmethod yes-or-no?
    ((message <string>)
     &key (title $default-title)
          (port (default-port))
          owner)
 (declare (dylan-results (yes? <boolean>)))
  (with-frame-manager (frame-manager owner)
    (let ((yes-button (make <push-button> :label "Yes"
             :activate-callback exit-dialog
             :max-width $fill))))
    (let ((no-button (make <push-button> :label "No"
             :activate-callback cancel-dialog
             :max-width $fill))))
    (let ((dialog (make <dialog-frame>
             :title title
             :owner owner
             :resizable? nil
             :exit-buttons? nil         ; we'll do our own exit buttons
             :layout (vertically :x-alignment :|center|
                                 :y-spacing 5
                       (make <label> :label message)
                       (horizontally :x-spacing 2
                         yes-button
                         no-button))))))
    (not (equal (start-dialog dialog) nil))))

(defmethod choose-string
    (&key (title "Select a string")
          (port (default-port))
          owner)
 (declare (dylan-results (string (false-or <string>))))
  (with-frame-manager (frame-manager owner)
    (let ((text-field (make <text-field> :activate-callback exit-dialog))))
    (let ((dialog (make <dialog-frame>
             :title title
             :owner owner
             :layout text-field
             :input-focus text-field))))
    (and (start-dialog dialog)
      (gadget-value text-field))))

(defmethod choose-integer
    (&key (title "Select an integer")
          (port (default-port))
          owner)
 (declare (dylan-results (integer (false-or <integer>))))
  (with-frame-manager (frame-manager owner)
    (let ((text-field (make <text-field>
             :value-type <integer>
             :value-changing-callback (lambda (gadget)
                                        (let ((dialog (sheet-frame gadget))))
                                        (setf (dialog-exit-enabled? dialog)
                                          (not (equal (gadget-value gadget) nil))))
             :activate-callback exit-dialog))))
    (let ((dialog (make <dialog-frame>
             :title title
             :owner owner
             :layout text-field
             :input-focus text-field))))
    (setf (dialog-exit-enabled? dialog) (not (equal (gadget-value text-field) nil)))
    (and (start-dialog dialog)
      (gadget-value text-field))))

(defmethod new-choose-from-dialog
    ((items <sequence>)
     &key (title "Select an item")
          (label-key identity)
          (value-key identity)
          (port (default-port))
          owner)
 (declare (dylan-results item))
  (with-frame-manager (frame-manager owner)
    (let ((chooser (make <list-box>
             :items items
             :label-key label-key
             :value-key value-key
             :activate-callback exit-dialog))))
    (let ((dialog (make <dialog-frame>
             :title title
             :owner owner
             :layout chooser
             :input-focus chooser))))
    (and (start-dialog dialog)
      (gadget-value chooser))))


;/ Multiple values dialog

(define-frame <multiple-values-dialog> <dialog-frame>
  pane (label-pane frame)
    (make <option-box> :items (list "&Red" "&Green" "&Blue"))
  pane (check-one frame)
    (make <check-button> :label "Check box test text")
  pane (check-two frame)
    (make <check-button> :label "Check box test text")
  pane (radio-box frame)
    (make <radio-box>
         :items (list "Option &1" "Option &2" "Option &3" "Option &4")
         :orientation :|vertical|)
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
    ((frame <multiple-values-dialog>)) (declare (dylan-results))
  (notify-user "Help!" :frame frame))

(defmethod multiple-values-dialog-values
    ((frame <multiple-values-dialog>))
 (declare (dylan-results (label <string>) (check1? <boolean>) (check2? <boolean>) (radio1 <string>)))
  (values (gadget-value (label-pane frame))
         (gadget-value (check-one frame))
         (gadget-value (check-two frame))
         (gadget-value (radio-box frame))))

(defmethod choose-multiple-values
    (&key (title "Dialog Box")
          owner)
 (declare (dylan-results (label (false-or <string>))
     (check1? <boolean>)
     (check2? <boolean>)
     (radio1 (false-or <string>))))
  (with-frame-manager (frame-manager owner)
    (let ((dialog (make <multiple-values-dialog>
             :title title
             :exit-buttons-position :|right|
             :help-callback multiple-values-help))))
    (cond ((start-dialog dialog)
      (multiple-values-dialog-values dialog)))))


;/ Simple wizard test

(define-frame <simple-wizard-test> <wizard-frame>
  pane (name-pane frame)
    (make <text-field>)
  pane (organization-pane frame)
    (make <text-field>)
  pane (job-description-pane frame)
    (make <text-field>)
  pane (years-employed-pane frame)
    (make <text-field> :value-type <integer>)
  pane (first-page-layout frame)
    (make <table-layout>
         :columns 2
         :x-alignment (list :|right| :|left|)
         :children (vector (make <label> :label "Name:")
                          (name-pane frame)
                          (make <label> :label "Organization:")
                          (organization-pane frame)))
  pane (second-page-layout frame)
    (make <table-layout>
         :columns 2
         :x-alignment (list :|right| :|left|)
         :children (vector (make <label> :label "Job Description:")
                          (job-description-pane frame)
                          (make <label> :label "Years Employed:")
                          (years-employed-pane frame)))
  pane (first-page frame)
    (make <wizard-page> :child (first-page-layout frame))
  pane (second-page frame)
    (make <wizard-page> :child (second-page-layout frame))
  (pages frame)
    (vector (first-page frame) (second-page frame))
  keyword (equal :title "Simple Wizard Test"))

(defmethod initialize
    ((frame <simple-wizard-test>) &key) (declare (dylan-results))
  (next-method)
  (setf (frame-input-focus frame) (name-pane frame)))

(defmethod choose-from-wizard
    (&key (title "Employment Record")
          owner)
 (declare (dylan-results (name (false-or <string>))
     (organization (false-or <string>))
     (job-description (false-or <string>))
     (years-worked (false-or <integer>))))
  (let ((frame (make <simple-wizard-test>
           :title title
           :owner owner))))
  (cond ((start-dialog frame)
    (let ((years-worked (years-employed-pane frame))))
    (values (gadget-value (name-pane frame))
           (gadget-value (organization-pane frame))
           (gadget-value (job-description-pane frame))
           (gadget-value years-worked)))))


;/ Simple property test

(define-frame <simple-property-test> <property-frame>
  pane (name-pane frame)
    (make <text-field>)
  pane (organization-pane frame)
    (make <text-field>)
  pane (job-description-pane frame)
    (make <text-field>)
  pane (years-employed-pane frame)
    (make <text-field>
         :value-type <integer>
         :value-changing-callback (lambda (gadget)
                                    (let ((dialog (sheet-frame gadget))))
                                    (let ((enabled? (not (equal (gadget-value gadget) nil)))))
                                    (setf (dialog-exit-enabled? dialog) enabled?)))
  pane (first-page-layout frame)
    (make <table-layout>
         :columns 2
         :x-alignment (list :|right| :|left|)
         :children (vector (make <label> :label "Name:")
                          (name-pane frame)
                          (make <label> :label "Organization:")
                          (organization-pane frame)))
  pane (second-page-layout frame)
    (make <table-layout>
         :columns 2
         :x-alignment (list :|right| :|left|)
         :children (vector (make <label> :label "Job Description:")
                          (job-description-pane frame)
                          (make <label> :label "Years Employed:")
                          (years-employed-pane frame)))
  pane (first-page frame)
    (make <tab-control-page>
         :label "First"
         :child (first-page-layout frame))
  pane (second-page frame)
    (make <tab-control-page>
         :label "Second"
         :child (second-page-layout frame))
  (pages frame)
    (vector (first-page frame) (second-page frame))
  keyword (equal :title "Simple Property Test")
  keyword (equal :apply-callback test-apply-callback))

(defmethod initialize
    ((frame <simple-property-test>) &key) (declare (dylan-results))
  (next-method)
  (setf (dialog-exit-enabled? frame) nil)
  (setf (frame-input-focus frame) (name-pane frame)))

(defmethod test-apply-callback
    ((frame <simple-property-test>)) (declare (dylan-results))
  (notify-user "Apply clicked!" :owner frame))

(defmethod display-properties
    (&key (title "Employment Record")
          owner)
 (declare (dylan-results (name (false-or <string>))
     (organization (false-or <string>))
     (job-description (false-or <string>))
     (years-worked (false-or <integer>))))
  (let ((frame (make <simple-property-test>
           :title title
           :owner owner))))
  (cond ((start-dialog frame)
    (let ((years-worked (years-employed-pane frame))))
    (values (gadget-value (name-pane frame))
           (gadget-value (organization-pane frame))
           (gadget-value (job-description-pane frame))
           (gadget-value years-worked)))))


;/ Modeless dialog test

(defun start-modeless-dialog
    ((frame <frame>)
     &key (title "Modeless Dialog")
          owner) (declare (dylan-results))
  (with-frame-manager (frame-manager owner)
    (let ((text-field (make <text-field>
             :value-type <integer>
             :value-changing-callback (lambda (gadget)
                                        (let ((dialog (sheet-frame gadget))))
                                        (setf (dialog-exit-enabled? dialog)
                                          (not (equal (gadget-value gadget) nil))))
             :activate-callback (lambda (gadget)
                                  (let ((text (gadget-text gadget))))
                                  (setf (frame-status-message frame)
                                    (format-to-string "Activated gadget: '%s'" text)))))))
    (let ((dialog (make <dialog-frame>
             :mode :|modeless|
             :title title
             :owner owner
             :layout text-field
             :input-focus text-field))))
    (start-dialog dialog)))


;/ Simple Dialogs frame

(defmethod show-result ((frame <simple-frame>) value) (declare (dylan-results))
  (setf (frame-status-message frame) (format-to-string "Result: %=" value)))

(defmethod test-yes-or-no? ((frame <simple-frame>)) (declare (dylan-results))
  (show-result frame (yes-or-no? "Are you sure?" :owner frame)))

(defmethod test-choose-string ((frame <simple-frame>)) (declare (dylan-results))
  (show-result frame (choose-string :owner frame)))

(defmethod test-choose-integer ((frame <simple-frame>)) (declare (dylan-results))
  (show-result frame (choose-integer :owner frame)))

(defmethod test-new-choose-from-dialog ((frame <simple-frame>))
  (show-result
    frame
     (new-choose-from-dialog (list "Red" "Green" "Blue")
                            :title "Select a color"
                            :owner frame)))

(defmethod test-choose-multiple-values ((frame <simple-frame>)) (declare (dylan-results))
  (multiple-value-bind (label check1 check2 radio1) (choose-multiple-values :owner frame))
  (setf (frame-status-message frame)
    (format-to-string "Result: %=, %=, %=, %="
                        label check1 check2 radio1)))

(defmethod test-choose-from-wizard ((frame <simple-frame>)) (declare (dylan-results))
  (multiple-value-bind (name organization job-description years-worked) (choose-from-wizard :owner frame))
  (setf (frame-status-message frame)
    (format-to-string "Result: %=, %=, %=, %="
                        name organization job-description years-worked)))

(defmethod test-display-properties ((frame <simple-frame>)) (declare (dylan-results))
  (multiple-value-bind (name organization job-description years-worked) (display-properties :owner frame))
  (setf (frame-status-message frame)
    (format-to-string "Result: %=, %=, %=, %="
                        name organization job-description years-worked)))

(defmethod test-modeless-dialog ((frame <simple-frame>)) (declare (dylan-results))
  (start-modeless-dialog frame :owner frame))

(define-frame <simple-dialogs-frame> <simple-frame>
  pane (tests frame)
    (make <list-box>
         :items (vector (vector "Yes or No?" test-yes-or-no?)
                       (vector "Choose String" test-choose-string)
                       (vector "Choose Integer" test-choose-integer)
                       (vector "Choose from Dialog" test-new-choose-from-dialog)
                       (vector "Choose Multiple Values" test-choose-multiple-values)
                       (vector "Choose from Wizard" test-choose-from-wizard)
                       (vector "Properties" test-display-properties)
                       (vector "Modeless Dialog" test-modeless-dialog))
         :label-key first
         :value-key second
         :scroll-bars :|none|
         :activate-callback (lambda ((sheet <sheet>))
                              (funcall (gadget-value sheet) (sheet-frame sheet))))
  pane (main-layout frame)
    (tests frame)
  (layout frame) (main-layout frame)
  (status-bar frame) (make <status-bar>))

(install-test <simple-dialogs-frame> "Dialogs")
