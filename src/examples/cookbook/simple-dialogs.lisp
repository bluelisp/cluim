;;; Module:       duim-examples
;;; Author:       Andy Armstrong, Scott McKay
;;; Synopsis:     DUIM example code
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.examples)

;/ Simple dialog examples

(defun yes-or-no? (message &key (port (default-port)) frame-manager owner)
  (check-type message string)
  (let ((framem (or frame-manager (and owner (frame-manager owner)))))
    (with-frame-manager (framem)
      (let* ((yes-button
               (make-instance 'push-button :label "Yes"
                              :activate-callback #'exit-dialog
                              :max-width +fill+))
             (no-button
               (make-instance 'push-button :label "No"
                              :activate-callback #'cancel-dialog
                              :max-width +fill+))
             (dialog
               (make-instance 'dialog-frame
                              :title "Question"
                              :owner owner
                              :frame-manager framem
                              :exit-callback nil
                              :cancel-callback nil
                              :layout (vertically (:x-alignment :center :y-spacing 5)
                                        (make-instance 'label-pane :label message)
                                        (horizontally (:x-spacing 2)
                                          yes-button
                                          no-button)))))
        (not (null (start-frame dialog :port port)))))))

(defun choose-string (&key (title "Select a string") (port (default-port))
                        frame-manager owner)
  (let ((framem (or frame-manager (and owner (frame-manager owner)))))
    (with-frame-manager (framem)
      (let* ((text-field
               (make-instance 'text-field
                              :activate-callback #'exit-dialog))
             (dialog (make-instance 'dialog-frame :title title :owner owner
                                                  :frame-manager framem
                                                  :layout text-field)))
        (and (start-frame dialog :port port)
             (gadget-value text-field))))))

(defun new-choose-from-dialog
    (items &key (title "Select an item") (label-key #'identity) (value-key #'identity)
             (port (default-port)) frame-manager owner)
  (let ((framem (or frame-manager (and owner (frame-manager owner)))))
    (with-frame-manager (framem)
      (let* ((chooser
               (make-instance 'list-box
                              :items items
                              :label-key label-key
                              :value-key value-key
                              :activate-callback #'exit-dialog))
             (dialog (make-instance 'dialog-frame :title title :owner owner :frame-manager framem :layout chooser)))
        (and (start-frame dialog :port port)
             (gadget-value chooser))))))


;/ Multiple values dialog

(define-frame multiple-values-dialog (dialog-frame)
  (:pane (label-pane frame)
    (make-instance 'option-box :items #("Red" "Green" "Blue")))
  (:pane (check-one frame)
    (make-instance 'check-button :label "Check box example text"))
  (:pane (check-two frame)
    (make-instance 'check-button :label "Check box example text"))
  (:pane (radio-box frame)
    (make-instance 'radio-box-pane
                   :items #("Option one" "Option two" "Option three" "Option four")
                   :layout-class 'column-layout))
  (:pane (first-group-box frame)
    (grouping ("Group box" :max-width +fill+)
      (vertically (:spacing 4)
        (make-instance 'label-pane :label "Label:")
        (horizontally (:spacing 4 :y-alignment :center)
          (label-pane frame)
          (make-button :label "Button"))
        (check-one frame)
        (check-two frame))))
  (:pane (second-group-box frame)
    (grouping ("Group box" :max-width +fill+)
      (radio-box frame)))
  (:layout (frame)
    (vertically (:spacing 4)
      (first-group-box frame)
      (second-group-box frame))))

(defun multiple-values-help (&rest args)
  (duim-debug-message "Help: ~S~%" args))

(defun multiple-values-dialog-values (frame)
  (values (gadget-value (label-pane frame))
          (gadget-value (check-one frame))
          (gadget-value (check-two frame))
          (gadget-value (radio-box frame))))

(defun choose-multiple-values
    (&key (title "Dialog Box") frame-manager owner
          (port (or (and owner (frame-port owner)) (default-port))))
  (let ((framem (or frame-manager (and owner (frame-manager owner)))))
    (with-frame-manager (framem)
      (let ((dialog
              (make-instance 'multiple-values-dialog
                             :title title
                             :owner owner
                             :frame-manager framem
                             :exit-buttons-position :right
                             :help-callback #'multiple-values-help)))
        (when (start-frame dialog :port port)
          (multiple-values-dialog-values dialog))))))


;/ Simple wizard example

(define-frame simple-wizard-example (wizard-frame)
  (:pane (name-pane frame)
    (make-instance 'text-field))
  (:pane (organization-pane frame)
    (make-instance 'text-field))
  (:pane (job-description-pane frame)
    (make-instance 'text-field))
  (:pane (years-employed-pane frame)
    ;; CL text fields express the original STRING-TO-INTEGER value key with
    ;; the integer value type and its checked parser.
    (make-instance 'text-field :value-type 'integer))
  (:pane (first-page frame)
    (make-instance 'table-layout
                   :columns 2
                   :x-alignment #(:right :left)
                   :children (vector (make-instance 'label-pane :label "Name:")
                                     (name-pane frame)
                                     (make-instance 'label-pane :label "Organization:")
                                     (organization-pane frame))))
  (:pane (second-page frame)
    (make-instance 'table-layout
                   :columns 2
                   :x-alignment #(:right :left)
                   :children (vector (make-instance 'label-pane :label "Job Description:")
                                     (job-description-pane frame)
                                     (make-instance 'label-pane :label "Years Employed:")
                                     (years-employed-pane frame)))))

(defmethod initialize-instance :before ((frame simple-wizard-example) &key)
  ;; The original WIZARD-FRAME-PAGES name denotes DIALOG-PAGES, the protocol
  ;; supplied by MULTI-PAGE-DIALOG-FRAME.
  (setf (dialog-pages frame) (vector (first-page frame) (second-page frame))))

(defun choose-from-wizard
    (&key (title "Employment Record") frame-manager owner
          (port (or (and owner (frame-port owner)) (default-port))))
  (let* ((framem (or frame-manager (and owner (frame-manager owner))))
         (frame (with-frame-manager (framem)
                  (make-instance 'simple-wizard-example :title title :owner owner
                                                     :frame-manager framem))))
    (when (start-frame frame :port port)
      (let ((years-worked (years-employed-pane frame)))
        (values (gadget-value (name-pane frame))
                (gadget-value (organization-pane frame))
                (gadget-value (job-description-pane frame))
                (gadget-value years-worked))))))


;/ Simple Dialogs frame

(defmethod show-result ((frame simple-frame) value)
  (setf (gadget-label (frame-status-bar frame)) (format nil "Result: ~S" value))
  (values))

(defmethod test-yes-or-no? ((frame simple-frame))
  (show-result frame (yes-or-no? "Are you sure?"
                                 :port (frame-port frame)
                                 :owner frame
                                 :frame-manager (frame-manager frame)))
  (values))

(defmethod test-choose-string ((frame simple-frame))
  (show-result frame (choose-string :port (frame-port frame)
                                    :owner frame
                                    :frame-manager (frame-manager frame)))
  (values))

(defmethod test-new-choose-from-dialog (frame)
  (show-result
   frame
   (new-choose-from-dialog #("Red" "Green" "Blue")
                           :port (frame-port frame)
                           :owner frame
                           :frame-manager (frame-manager frame)
                           :title "Select a color")))

(defmethod test-choose-multiple-values ((frame simple-frame))
  (let ((values (multiple-value-list
                 (choose-multiple-values :port (frame-port frame)
                                         :owner frame
                                         :frame-manager (frame-manager frame)))))
    (show-result frame values))
  (values))

(defmethod test-choose-from-wizard ((frame simple-frame))
  (let ((values (multiple-value-list
                 (choose-from-wizard :port (frame-port frame)
                                     :owner frame
                                     :frame-manager (frame-manager frame)))))
    (show-result frame values))
  (values))

(define-frame simple-dialogs-frame (simple-frame)
  (picker-directory :initarg :picker-directory :initform nil :reader picker-directory)
  (:pane (examples frame)
    (make-instance 'list-control
                   :items (vector (vector "Yes or No?" #'test-yes-or-no?)
                                  (vector "Choose String" #'test-choose-string)
                                  (vector "Choose from Dialog" #'test-new-choose-from-dialog)
                                  (vector "Choose Multiple Values" #'test-choose-multiple-values)
                                  (vector "Choose from Wizard" #'test-choose-from-wizard)
                                  (vector "Open File…"
                                          (lambda (frame)
                                            (show-result frame (choose-file :owner frame
                                                                            :default (picker-directory frame)))))
                                  (vector "Save File…"
                                          (lambda (frame)
                                            (show-result frame (choose-file :owner frame
                                                                            :default (picker-directory frame)
                                                                            :direction :output))))
                                  (vector "Choose Directory…"
                                          (lambda (frame)
                                            (show-result frame (choose-directory :owner frame
                                                                                 :default (picker-directory frame))))))
                   :label-key (lambda (example) (aref example 0))
                   :value-key (lambda (example) (aref example 1))
                   :scroll-bars :none
                   :activate-callback
                   (lambda (sheet)
                     (funcall (gadget-value sheet) (sheet-frame sheet)))))
  (:pane (main-layout frame)
    (examples frame))
  (:layout (frame) (main-layout frame))
  (:status-bar (frame) (make-instance 'status-bar-pane)))

(install-example 'simple-dialogs-frame "Simple Dialog Examples")
