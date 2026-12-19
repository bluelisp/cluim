;;; Module:       duim-frames-internals
;;; Synopsis:     DUIM frames
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(export '(command-decorator decorator-object decorator-type decorator-label
          decorator-image decorator-accelerator decorator-mnemonic decorator-documentation
          decorator-options decorator-resource-id ensure-command-decorator))

;/ Decorators for commands, command tables, menus, etc.

(defclass command-decorator (command)
  (; The object being decorated and its intentional type
   (object :initarg :object :initform (error "Decorator requires :OBJECT.")
           :reader decorator-object)
   (type :initarg :type :initform (error "Decorator requires :TYPE.")
         :reader decorator-type)
   ; The label to be used in a menu or menu bar...
   (label :initarg :label :initform nil :reader decorator-label)
   ; The label to be used in a tool bar...
   (image :initarg :image :initform nil :reader decorator-image)
   ; Other properties
   (accelerator :initarg :accelerator :initform nil :reader decorator-accelerator)
   (mnemonic :initarg :mnemonic :initform nil :reader decorator-mnemonic)
   (documentation :initarg :documentation :initform nil :reader decorator-documentation)
   (options :initarg :options :initform nil :reader decorator-options)
   (resource-id :initarg :resource-id :initform nil :reader decorator-resource-id)))


;/ Trampolines from decorators to commands

(defmethod execute-command-type
    ((decorator command-decorator) &rest initargs
     &key client server invoker results-to &allow-other-keys)
  (declare (ignore client server invoker results-to))
  (ensure-command-decorator decorator)
  (apply #'execute-command-type (decorator-object decorator) initargs))

(defmethod execute-command ((decorator command-decorator))
  (ensure-command-decorator decorator)
  (execute-command (decorator-object decorator)))

(defmethod do-execute-command (server (decorator command-decorator))
  (ensure-command-decorator decorator)
  (do-execute-command server (decorator-object decorator)))

(defmethod command-undoable-p ((decorator command-decorator))
  (ensure-command-decorator decorator)
  (command-undoable-p (decorator-object decorator)))

(defmethod undo-command ((decorator command-decorator))
  (ensure-command-decorator decorator)
  (undo-command (decorator-object decorator)))

(defmethod redo-command ((decorator command-decorator))
  (ensure-command-decorator decorator)
  (redo-command (decorator-object decorator)))

(defun ensure-command-decorator (decorator)
  (let ((type (decorator-type decorator)))
    (assert (or (member type '(command function))
                (and (typep type 'class)
                     (or (subtypep type 'command) (eq type (find-class 'function))))
                (and (symbolp type) (find-class type nil)
                     (subtypep type 'command)))
            () "Trying to treat a non-command decorator as a command"))
  decorator)
