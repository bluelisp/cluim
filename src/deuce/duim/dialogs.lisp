;;; Module:       duim-deuce-internals
;;; Synopsis:     DUIM back-end for Deuce
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.editor)

(defclass editor-dialog (dialog-frame) ())

(defmethod handle-event ((dialog editor-dialog) (event key-press-event))
  (if (eq (event-key-name event) :escape)
      (progn (cancel-dialog dialog) t)
      (call-next-method)))

(defun start-editor-dialog (frame dialog)
  (let ((focus (frame-input-focus frame)))
    (unwind-protect
         (start-dialog dialog :port (frame-port frame))
      (setf (frame-input-focus frame) (if (and focus (eq frame (sheet-frame focus)))
                                         focus (frame-editor-pane frame))))))

(defun editor-prompt (frame title fields &key presets)
  "Return edited values for (LABEL INITIAL-VALUE) pairs. Boolean values use check buttons."
  (let* ((controls (loop for (label initial) in fields
                         collect (if (typep initial 'boolean)
                                     (list nil (make-instance 'check-button :label label :value initial))
                                     (list (make-instance 'label-pane :label label)
                                           (make-instance 'text-field :text initial :width 420
                                                                      :activate-callback #'exit-dialog)))))
         (buttons (loop for (label . values) in presets
                        collect (let ((preset values))
                                  (make-instance 'push-button :label label
                                                 :activate-callback
                                                 (lambda (button)
                                                   (declare (ignore button))
                                                   (mapc (lambda (row value)
                                                           (if (first row)
                                                               (setf (gadget-text (second row)) value)
                                                               (setf (gadget-value (second row)) value)))
                                                         controls preset))))))
         (dialog (make-instance 'editor-dialog :title title :owner frame
                                :frame-manager (frame-manager frame)
                                :layout (make-instance 'column-layout :spacing 6
                                                       :children (append (remove nil (apply #'append controls))
                                                                         (when buttons
                                                                           (list (make-instance 'row-layout
                                                                                                :spacing 6
                                                                                                :children buttons))))))))
    (setf (frame-input-focus dialog) (second (first controls)))
    (when (first (first controls))
      (setf (text-selection (frame-input-focus dialog)) t))
    (when (start-editor-dialog frame dialog)
      (mapcar (lambda (row) (if (first row) (gadget-text (second row)) (gadget-value (second row)))) controls))))

(defun confirm-editor-action (frame title message)
  (let ((dialog (make-instance 'editor-dialog :title title :owner frame
                               :frame-manager (frame-manager frame)
                               :layout (make-instance 'label-pane :label message))))
    (start-editor-dialog frame dialog)))

(defclass save-editor-dialog (editor-dialog)
  ((action :initform nil :accessor save-editor-action)))

(defun finish-save-editor-dialog (dialog action)
  (setf (save-editor-action dialog) action)
  (exit-dialog dialog)
  t)

(defmethod handle-event ((dialog save-editor-dialog) (event key-press-event))
  (if (zerop (event-modifier-state event))
      (case (event-key-name event)
        (:s (finish-save-editor-dialog dialog :save))
        (:d (finish-save-editor-dialog dialog :discard))
        (:return (if (eq (frame-input-focus dialog) (dialog-exit-button dialog))
                     (finish-save-editor-dialog dialog :discard)
                     (call-next-method)))
        (otherwise (call-next-method)))
      (call-next-method)))

(defun ask-to-save-editor-buffers (frame buffers)
  (let* ((message (format nil "Save changes to ~{~A~^, ~}?" (mapcar #'buffer-name buffers)))
         (save (make-instance 'push-button :label "Save"
                              :activate-callback (lambda (button)
                                                   (finish-save-editor-dialog (sheet-frame button) :save))))
         (discard (make-instance 'push-button :label "Discard"
                                 :activate-callback (lambda (button)
                                                      (finish-save-editor-dialog (sheet-frame button) :discard))))
         (cancel (make-instance 'push-button :label "Cancel" :activate-callback #'cancel-dialog))
         (dialog (make-instance 'save-editor-dialog :title "Unsaved Changes" :owner frame
                                :frame-manager (frame-manager frame) :exit-buttons-p nil
                                :exit-button discard :cancel-button cancel
                                :layout (make-instance 'column-layout :spacing 8
                                                       :children (list (make-instance 'label-pane :label message)
                                                                       (make-instance 'row-layout :spacing 6
                                                                                      :children (list save discard cancel)))))))
    (setf (frame-input-focus dialog) discard)
    (when (start-editor-dialog frame dialog)
      (save-editor-action dialog))))

(defun choose-editor-item (frame title items label-key &key value width height)
  (let* ((list (make-instance 'list-box :items items :value (if (member value items) value (first items))
                              :width width :height height :label-key label-key
                              :activate-callback #'exit-dialog))
         (dialog (make-instance 'editor-dialog :title title :owner frame
                                :frame-manager (frame-manager frame) :layout list)))
    (setf (frame-input-focus dialog) list)
    (when (start-editor-dialog frame dialog)
      (gadget-value list))))

(defun choose-editor-buffer (frame &key (buffers (editor-buffers (frame-editor frame))))
  (when buffers
    (choose-editor-item frame "Switch Buffer" buffers
                        (lambda (buffer)
                          (format nil "~A~A" (or (buffer-pathname buffer) (buffer-name buffer))
                                  (if (buffer-modified-p buffer) " *" "")))
                        :value (frame-editor-buffer frame) :width 300 :height 150)))

(defun choose-source-definition (frame definitions)
  (if (null definitions)
      (progn (editor-message frame "No definitions in the open buffers.") nil)
      (choose-editor-item frame "Browse Definitions" definitions
                          (lambda (definition)
                            (let ((start (interval-start-bp (definition-interval definition))))
                              (format nil "~A ~A    ~A:~D"
                                      (source-definition-type definition)
                                      (source-definition-name definition)
                                      (buffer-name (source-definition-buffer definition))
                                      (1+ (line-number (bp-line start))))))
                          :width 420 :height 220)))
