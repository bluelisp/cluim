;;; Module:       interface-builder
;;; Author:       Andy Armstrong
;;; Synopsis:     DUIM interface builder
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.interface-builder)

(define-frame model-property-frame (dialog-frame)
  (dialog-model :initarg :model :reader dialog-model)
  (:pane (dialog-general-page frame)
    (make-instance 'table-layout :columns 2 :spacing 5
                   :children (make-property-gadgets frame)))
  (:pane (dialog-property-page frame)
    (make-instance 'tab-control
                   :pages (list (make-instance 'tab-control-page :label "General"
                                               :child (dialog-general-page frame)))))
  (:layout (frame) (dialog-property-page frame))
  (:default-initargs :title "Properties"))

(defun make-property-gadgets (dialog)
  (loop for type in (model-property-types (dialog-model dialog))
        append (list (make-label-for-property-type type) (make-gadget-for-property-type type))))

(defgeneric model-property-types (model))

(defmethod model-property-types ((model model-object)) '("Name"))

(defmethod model-property-types ((model model-frame))
  (append (call-next-method) '("Module" "Superclasses" "Title")))

(defmethod model-property-types ((model model-gadget))
  (append (call-next-method) '("Label")))

(defun make-label-for-property-type (type)
  (make-instance 'label :label (format nil "~A:" type)))

(defun make-gadget-for-property-type (type)
  (make-instance 'text-field :id type :width 200))

(defun gadget-for-property-type (dialog type)
  (find type (sheet-children (dialog-general-page dialog)) :test #'equal
        :key (lambda (child) (when (typep child 'basic-gadget) (gadget-id child)))))

(defun property-value (dialog type)
  (gadget-value (gadget-for-property-type dialog type)))

(defun (setf property-value) (value dialog type)
  (setf (gadget-value (gadget-for-property-type dialog type)) (or value "")))

(defun show-model-properties (model &key owner)
  (let ((dialog (make-instance 'model-property-frame :model model :owner owner)))
    (update-property-gadgets dialog model)
    (when (start-frame dialog :port (frame-port owner))
      (set-model-properties dialog model)
      t)))

(defgeneric update-property-gadgets (dialog model))

(defmethod update-property-gadgets (dialog (model model-object))
  (setf (property-value dialog "Name") (model-name model)))

(defmethod update-property-gadgets (dialog (model model-frame))
  (call-next-method)
  (setf (property-value dialog "Module") (model-module-name model)
        (property-value dialog "Title") (model-title model)
        (property-value dialog "Superclasses") (model-superclasses model)))

(defmethod update-property-gadgets (dialog (model model-gadget))
  (call-next-method)
  (setf (property-value dialog "Label") (model-label model)))

(defgeneric set-model-properties (dialog model))

(defmethod set-model-properties (dialog (model model-object))
  (let ((name (property-value dialog "Name")))
    (setf (model-name model) (unless (zerop (length name)) name))
    (when (and (model-name model) (typep model 'model-sheet))
      (use-name (model-name-generator (find-model-frame model)) name))))

(defmethod set-model-properties (dialog (model model-frame))
  (call-next-method)
  (let ((module (property-value dialog "Module"))
        (superclasses (property-value dialog "Superclasses")))
    (unless (zerop (length module)) (setf (model-module-name model) module))
    (unless (zerop (length superclasses)) (setf (model-superclasses model) superclasses))
    (setf (model-title model) (property-value dialog "Title"))))

(defmethod set-model-properties (dialog (model model-gadget))
  (call-next-method)
  (setf (model-label model) (property-value dialog "Label")))
