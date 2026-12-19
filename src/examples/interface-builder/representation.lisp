;;; Module:       interface-builder
;;; Author:       Andy Armstrong
;;; Synopsis:     DUIM interface builder
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.interface-builder)

; We need a few workarounds for DUIM version 1.0.
;; CLUIM supports replacing a frame layout while its native window is open.

(defclass representation-frame (simple-frame) ())

(defmethod handle-event ((frame representation-frame) (event cluim::frame-unmapped-event))
  (declare (ignore event))
  nil)

(defun find-parent-representation (model)
  (when (and (typep model 'model-sheet) (model-parent model))
    (model-representation (model-parent model))))

; Ensure a representation

(defun ensure-representation (model)
  (or (model-representation model) (make-representation model)))

; Make a representation

(defgeneric make-representation (model))

(defmethod make-representation ((model model-sheet))
  (let* ((class (representation-class model))
         (children (mapcar #'make-representation (model-children model)))
         (child-key (representation-child-key class)))
    (setf (model-representation model)
          (apply #'make-instance class
                 (append (when (and children child-key)
                           (list child-key
                                 (case child-key
                                   (:child (if (cdr children)
                                               (make-instance 'row-layout :children children)
                                               (first children)))
                                   (otherwise children))))
                         (representation-arguments model))))))

(defmethod make-representation ((model model-frame))
  (setf (model-representation model)
        (make-instance 'representation-frame :title (model-title model)
                       :layout (make-representation-layout model)
                       :menu-bar (when (model-menu-bar model) (make-representation (model-menu-bar model)))
                       :tool-bar (when (model-tool-bar model) (make-representation (model-tool-bar model)))
                       :status-bar (when (model-status-bar model) (make-representation (model-status-bar model))))))

(defun make-representation-layout (model)
  (if (model-layout model)
      (make-representation (model-layout model))
      (make-instance 'label :label "Add a layout in Interface Builder" :width 280 :height 60)))

(defun representation-class (model)
  (case (info-class (model-class model))
    (tool-bar 'tool-bar-pane)
    (spin-box 'spin-box-pane)
    (push-box 'push-box-pane)
    (radio-box 'radio-box-pane)
    (check-box 'check-box-pane)
    (status-bar 'status-bar-pane)
    (otherwise (info-class (model-class model)))))

(defun representation-child-key (class)
  (case class
    (tab-control :pages)
    ((tab-control-page tool-bar-pane) :child)
    (otherwise :children)))

(defun representation-arguments (model)
  (let ((class (info-class (model-class model)))
        (arguments (model-arguments model)))
    (append
     (unless (or (member :label arguments)
                 (typep model 'model-layout)
                 (member class '(menu-bar tool-bar push-menu-box radio-menu-box check-menu-box)))
       (list :label (info-title (model-class model))))
     (case class
       (table-layout '(:columns 2 :spacing 4))
       ((column-layout row-layout) '(:spacing 4))
       (table-control (list :columns #()))
       (tree-control '(:children-generator cl:identity))
       (otherwise nil))
     arguments)))

(defun update-representation (builder model)
  (let* ((model-frame (find-model-frame model))
         (frame (and model-frame (model-representation model-frame))))
    (when (and frame (frame-running-p (frame-port builder) frame))
      (setf (frame-title frame) (model-title model-frame)
            (frame-layout frame) (make-representation-layout model-frame)
            (frame-menu-bar frame) (when (model-menu-bar model-frame)
                                     (make-representation (model-menu-bar model-frame)))
            (frame-tool-bar frame) (when (model-tool-bar model-frame)
                                     (make-representation (model-tool-bar model-frame)))
            (frame-status-bar frame) (when (model-status-bar model-frame)
                                       (make-representation (model-status-bar model-frame)))))))

(defgeneric destroy-representation (model))

(defmethod destroy-representation ((model model-object))
  (map nil #'destroy-representation (model-children model))
  (setf (model-representation model) nil))

(defmethod destroy-representation :before ((model model-frame))
  (let ((frame (model-representation model)))
    (when (and frame (frame-port frame) (frame-running-p (frame-port frame) frame))
      (exit-frame frame))))

(defun refresh-representation (builder model)
  (when (and model (frame-port builder) (frame-running-p (frame-port builder) builder))
    (let ((frame (model-representation model)))
      (if (and frame (frame-running-p (frame-port builder) frame))
          (update-representation builder model)
          (start-frame (make-representation model) :port (frame-port builder))))))
