;;; Module:       duim-frames-internals
;;; Synopsis:     DUIM frames
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Decorators for commands, command tables, menus, etc.

(defclass <command-decorator> (<command>) ((dylan-slot
  ; The object being decorated and its intentional type
  sealed constant slot decorator-object ,
    :required-init-keyword :object) (dylan-slot
  sealed constant slot decorator-type ,
    :required-init-keyword :type) (dylan-slot
  ; The label to be used in a menu or menu bar...
  sealed constant slot decorator-label :: false-or (<string>) = nil ,
    :init-keyword :label) (dylan-slot
  ; The label to be used in a tool bar...
  sealed constant slot decorator-image :: false-or (type-union (<string> , <image>)) = nil ,
    :init-keyword :image) (dylan-slot
  ; Other properties
  sealed constant slot decorator-accelerator = $unsupplied ,
    :init-keyword :accelerator) (dylan-slot
  sealed constant slot decorator-mnemonic = $unsupplied ,
    :init-keyword :mnemonic) (dylan-slot
  sealed constant slot decorator-documentation :: false-or (<string>) = nil ,
    :init-keyword :documentation) (dylan-slot
  sealed constant slot decorator-options = #() ,
    :init-keyword :options) (dylan-slot
  sealed constant slot decorator-resource-id = nil ,
    :init-keyword :resource-id)) (declare (dylan-modifiers sealed)))


;/ Trampolines from decorators to commands

(defmethod execute-command-type
    ((decorator <command-decorator>) &rest initargs
     &key client server invoker results-to)
 (declare (dylan-results (results (false-or <command-results>))))
  (ignore client server invoker results-to)
  (ensure-command-decorator decorator)
  (apply execute-command-type (decorator-object decorator) initargs))

(defmethod execute-command
    ((decorator <command-decorator>)) (declare (dylan-modifiers sealed)) (declare (dylan-results &rest values))
  (ensure-command-decorator decorator)
  (execute-command (decorator-object decorator)))

(defmethod do-execute-command
    (server (decorator <command-decorator>)) (declare (dylan-modifiers sealed)) (declare (dylan-results &rest values))
  (ensure-command-decorator decorator)
  (do-execute-command server (decorator-object decorator)))

(defmethod command-undoable?
    ((decorator <command-decorator>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (undoable? <boolean>)))
  (ensure-command-decorator decorator)
  (command-undoable? (decorator-object decorator)))

(defmethod undo-command
    ((decorator <command-decorator>)) (declare (dylan-modifiers sealed)) (declare (dylan-results &rest values))
  (ensure-command-decorator decorator)
  (undo-command (decorator-object decorator)))

(defmethod redo-command
    ((decorator <command-decorator>)) (declare (dylan-modifiers sealed)) (declare (dylan-results &rest values))
  (ensure-command-decorator decorator)
  (redo-command (decorator-object decorator)))

(defun ensure-command-decorator
    ((decorator <command-decorator>)) (declare (dylan-modifiers inline)) (declare (dylan-results))
  (let ((type (decorator-type decorator))))
  (assert (or (eq type <command>) (eq type <function>))
         "Trying to treat a non-command decorator as a command"))
