;;; Module:       interface-builder
;;; Author:       Andy Armstrong
;;; Synopsis:     DUIM interface builder
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(define-frame <model-property-frame> <dialog-frame>
  slot dialog-model :: <model-object> ,
    :required-init-keyword :model
  pane (dialog-name-field frame)
    (make <text-field>
         :value (model-name (dialog-model frame)))
  pane (dialog-label-field frame)
    (make <text-field>
         :value (model-label (dialog-model frame)))
  pane (dialog-general-page frame)
    (make <table-layout>
         :columns 2
         :x-alignment (vector :|right| :|left|)
         :children (make-property-gadgets frame))
  pane (dialog-property-page frame)
    (make <tab-control>
         :pages (vector (make <tab-control-page>
                            :label "General"
                            :child (dialog-general-page frame))))
  (layout frame)
    (dialog-property-page frame)
  keyword (equal :title "Properties"))

(defmethod make-property-gadgets
    ((dialog <model-property-frame>)) (declare (dylan-results (children <sequence>)))
  (let ((children (make <stretchy-vector>))) (declare (dylan-type children <stretchy-object-vector>)))
  (let ((model (dialog-model dialog))))
  (loop for type :: <string> in model . model-property-types do
    (add! children (make-label-for-property-type dialog type))
    (add! children (make-gadget-for-property-type dialog type)))
  children)

(defmethod model-property-types
    ((model <model-object>)) (declare (dylan-results (types <sequence>)))
  (vector "Name"))

(defmethod model-property-types
    ((model <model-frame>)) (declare (dylan-results (types <sequence>)))
  (concatenate (next-method) (vector "Module" "Superclasses" "Title")))

(defmethod model-property-types
    ((model <model-gadget>)) (declare (dylan-results (types <sequence>)))
  (concatenate (next-method) (vector "Label")))

(defmethod make-label-for-property-type
    ((dialog <model-property-frame>) (type <string>))
 (declare (dylan-results (label <label>)))
  (make <label> :label (format-to-string "%s:" type)))

(defmethod make-gadget-for-property-type
    ((dialog <model-property-frame>) (type <string>))
 (declare (dylan-results (gadget <text-field>)))
  (let ((id (as <symbol> type))))
  (make <text-field> :id id))

(defmethod gadget-for-property-type
    ((dialog <model-property-frame>) (type <string>))
 (declare (dylan-results (gadget (false-or <gadget>))))
  (let ((children (sheet-children (dialog-general-page dialog)))))
  (let ((id (as <symbol> type))))
  (block return
    (loop for child in children do
      (cond ((eq (gadget-id child) id)
        (return child))))
    nil))

(defmethod show-model-properties
    ((model <model-object>) &key (owner (error "Owner not supplied!")))
 (declare (dylan-results (updated? <boolean>)))
  (let ((dialog (make <model-property-frame> :model model :owner owner))))
  (update-property-gadgets dialog model)
  (cond ((start-frame dialog)
    (set-model-properties dialog model)
    t)))

(defmethod update-property-gadgets
    ((dialog <model-property-frame>) (model <model-object>)) (declare (dylan-results))
  (let ((gadget (gadget-for-property-type dialog "Name"))))
  (setf (gadget-value gadget) (or (model-name model) "")))

(defmethod update-property-gadgets
    ((dialog <model-property-frame>) (model <model-frame>)) (declare (dylan-results))
  (next-method)
  (let ((gadget (gadget-for-property-type dialog "Module"))))
  (setf (gadget-value gadget) (model-module-name model))
  (let ((gadget (gadget-for-property-type dialog "Title"))))
  (setf (gadget-value gadget) (model-title model))
  (let ((gadget (gadget-for-property-type dialog "Superclasses"))))
  (setf (gadget-value gadget) (model-superclasses model)))

(defmethod update-property-gadgets
    ((dialog <model-property-frame>) (model <model-gadget>)) (declare (dylan-results))
  (next-method)
  (let ((gadget (gadget-for-property-type dialog "Label"))))
  (setf (gadget-value gadget) (or (model-label model) "")))

(defmethod set-model-properties
    ((dialog <model-property-frame>) (model <model-object>)) (declare (dylan-results))
  (let ((name (gadget-value (gadget-for-property-type dialog "Name")))))
  (setf (model-name model) (and (not (empty? name)) name)))

(defmethod set-model-properties
    ((dialog <model-property-frame>) (model <model-frame>)) (declare (dylan-results))
  (next-method)
  (let ((module (gadget-value (gadget-for-property-type dialog "Module")))))
  (setf (model-module-name model) module)
  (let ((title (gadget-value (gadget-for-property-type dialog "Title")))))
  (setf (model-title model) title)
  (let ((superclasses (gadget-value (gadget-for-property-type dialog "Superclasses")))))
  (setf (model-superclasses model) superclasses))

(defmethod set-model-properties
    ((dialog <model-property-frame>) (model <model-gadget>)) (declare (dylan-results))
  (next-method)
  (let ((label (gadget-value (gadget-for-property-type dialog "Label")))))
  (setf (model-label model) (and (not (empty? label)) label)))

