;;; Module:       interface-builder
;;; Author:       Andy Armstrong
;;; Synopsis:     DUIM interface builder
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.interface-builder)

;/ Model representations

(defclass model-object ()
  ((representation :initarg :representation :initform nil :accessor model-representation)
   (name :initarg :name :initform nil :accessor model-name)))

(defgeneric model-arguments (model))
(defgeneric model-children (model))
(defgeneric find-model-frame (model))
(defgeneric add-model-child (model info))
(defgeneric remove-model-child (model child))

(defmethod model-arguments ((model model-object)) nil)
(defmethod model-children ((model model-object)) nil)


;/ Model sheet handling

(defclass model-sheet (model-object)
  ((class :initarg :class :reader model-class)
   (arguments :initarg :arguments :initform nil :reader model-arguments)
   (parent :initarg :parent :accessor model-parent)
   (children :initarg :children :initform nil :accessor model-children)))

(defclass model-gadget (model-sheet)
  ((label :initarg :label :initform nil :accessor model-label)))

(defmethod model-arguments ((model model-gadget))
  (append (call-next-method) (when (model-label model) (list :label (model-label model)))))

(defclass model-layout (model-sheet) ())

(defmethod find-model-frame ((sheet model-sheet))
  (when (model-parent sheet) (find-model-frame (model-parent sheet))))

(defmethod generate-next-name ((sheet model-sheet) name &key remove-number-p)
  (generate-next-name (find-model-frame sheet) name :remove-number-p remove-number-p))

(defmethod sheet-potential-child-classes ((sheet model-sheet))
  (when (or (not (eq (info-class (model-class sheet)) 'tab-control-page))
            (null (model-children sheet)))
    (sheet-potential-child-classes (model-class sheet))))

(defmethod add-model-child ((sheet model-sheet) (info gadget-info))
  (let ((child (make-instance 'model-gadget :class info :parent sheet
                              :name (generate-next-name sheet (info-name info)))))
    (setf (model-children sheet) (append (model-children sheet) (list child)))
    child))

(defmethod add-model-child ((sheet model-sheet) (info layout-info))
  (let ((child (make-instance 'model-layout :class info :parent sheet)))
    (setf (model-children sheet) (append (model-children sheet) (list child)))
    child))

(defmethod remove-model-child ((sheet model-sheet) (child model-sheet))
  (setf (model-children sheet) (remove child (model-children sheet))
        (model-parent child) nil)
  child)


;/ Model frame handling

(defclass model-frame (model-object)
  ((filename :initform nil :accessor model-filename)
   (module-name :initform "my-module" :accessor model-module-name)
   (superclasses :initform "simple-frame" :accessor model-superclasses)
   (title :initarg :title :initform "Untitled" :accessor model-title)
   (menu-bar :initform nil :accessor model-menu-bar)
   (tool-bar :initform nil :accessor model-tool-bar)
   (layout :initform nil :accessor model-layout)
   (status-bar :initform nil :accessor model-status-bar)
   (name-generator :initform (make-instance 'name-generator) :reader model-name-generator)))

(defmethod find-model-frame ((frame model-frame)) frame)

(defmethod generate-next-name ((frame model-frame) name &key remove-number-p)
  (generate-next-name (model-name-generator frame) name :remove-number-p remove-number-p))

(defmethod sheet-potential-child-classes ((frame model-frame))
  (remove-if-not (lambda (info)
                   (case (info-class info)
                     (menu-bar (not (model-menu-bar frame)))
                     (tool-bar (not (model-tool-bar frame)))
                     (status-bar (not (model-status-bar frame)))
                     (otherwise (and (typep info 'layout-info) (not (model-layout frame))))))
                 (sheet-classes)))

(defmethod add-model-child ((frame model-frame) (info gadget-info))
  (let ((child (make-instance 'model-gadget :class info :parent frame)))
    (ecase (info-class info)
      (menu-bar (setf (model-menu-bar frame) child))
      (tool-bar (setf (model-tool-bar frame) child))
      (status-bar (setf (model-status-bar frame) child)))))

(defmethod add-model-child ((frame model-frame) (info layout-info))
  (setf (model-layout frame) (make-instance 'model-layout :class info :parent frame)))

(defmethod remove-model-child ((frame model-frame) (child model-sheet))
  (cond ((eq child (model-menu-bar frame)) (setf (model-menu-bar frame) nil))
        ((eq child (model-tool-bar frame)) (setf (model-tool-bar frame) nil))
        ((eq child (model-layout frame)) (setf (model-layout frame) nil))
        ((eq child (model-status-bar frame)) (setf (model-status-bar frame) nil)))
  (setf (model-parent child) nil)
  child)

(defmethod model-children ((frame model-frame))
  (remove nil (list (model-menu-bar frame) (model-tool-bar frame)
                    (model-layout frame) (model-status-bar frame))))
