;;; Module:       interface-builder
;;; Author:       Andy Armstrong
;;; Synopsis:     DUIM interface builder
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Model representations

(defconstant <representation> (type-union <sheet> <frame>))

(defclass <model-object> (<object>) ((dylan-slot
  slot model-representation :: false-or (<representation>) = nil ,
    :init-keyword :representation) (dylan-slot
  slot model-name :: false-or (<string>) = nil ,
    :init-keyword :name)))

(defmethod model-arguments
    ((model <model-object>)) (declare (dylan-results (arguments <sequence>)))
  (vector))

;/ Model sheet handling

(defclass <model-sheet> (<model-object>) ((dylan-slot
  slot model-class :: <sheet-info> ,
    :required-init-keyword :class) (dylan-slot
  slot model-arguments :: <sequence> = #[] ,
    :init-keyword :arguments) (dylan-slot
  slot model-parent :: false-or (<model-object>) = nil ,
    :init-keyword :parent) (dylan-slot
  slot model-children :: <stretchy-vector> = make (<stretchy-vector>) ,
    :init-keyword :children)) (declare (dylan-modifiers abstract)))

(defclass <model-gadget> (<model-sheet>) ((dylan-slot
  slot model-label :: false-or (<string>) = nil ,
    :init-keyword :label)))

(defmethod model-arguments
    ((model <model-gadget>)) (declare (dylan-results (arguments <sequence>)))
  (let ((label (model-label model))))
  (concatenate (next-method)
              (cond (label (vector :label label)) (t (vector)))))

(defclass <model-layout> (<model-sheet>) ())

(defmethod find-model-frame
    ((sheet <model-sheet>))
 (declare (dylan-results (frame (false-or <model-frame>))))
  (let ((parent (model-parent sheet))))
  (cond (parent
    (find-model-frame parent))))

(defmethod generate-next-name
    ((sheet <model-sheet>) (name <string>) &key remove-number?)
 (declare (dylan-results (name <string>)))
  (generate-next-name (find-model-frame sheet) name
                     :remove-number? remove-number?))

(defmethod add-model-child
    ((sheet <model-sheet>) (info <gadget-info>))
 (declare (dylan-results (child <model-gadget>)))
  (let ((new-child (make <model-gadget>
           :class info
           :parent sheet
           :name (generate-next-name sheet (info-name info))))))
  (add! (model-children sheet) new-child)
  new-child)

(defmethod add-model-child
    ((sheet <model-sheet>) (info <layout-info>))
 (declare (dylan-results (child <model-layout>)))
  (let ((new-child (make <model-layout>
           :class info
           :parent sheet))))
  (add! (model-children sheet) new-child)
  new-child)

(defmethod remove-model-child
    ((sheet <model-sheet>) (child <model-sheet>))
 (declare (dylan-results (child <model-sheet>)))
  (remove! (model-children sheet) child)
  child)


;/ Model frame handling

(defclass <model-frame> (<model-object>) ((dylan-slot
  slot model-filename :: false-or (<string>) = nil ,
    :init-keyword :filename) (dylan-slot
  slot model-module-name :: false-or (<string>) = "my-module" ,
    :init-keyword :module-name) (dylan-slot
  slot model-superclasses :: <string> = "<simple-frame>" ,
    :init-keyword :superclasses) (dylan-slot
  slot model-title :: <string> = "Untitled" ,
    :init-keyword :title) (dylan-slot
  slot model-slots :: <sequence> = #() ,
    :init-keyword :slots) (dylan-slot
  slot model-menu-bar :: false-or (<model-sheet>) = nil ,
    :init-keyword :menu-bar) (dylan-slot
  slot model-tool-bar :: false-or (<model-sheet>) = nil ,
    :init-keyword :tool-bar) (dylan-slot
  slot model-layout :: false-or (<model-sheet>) = nil ,
    :init-keyword :layout) (dylan-slot
  slot model-status-bar :: false-or (<model-sheet>) = nil ,
    :init-keyword :status-bar) (dylan-slot
  slot model-name-generator = make (<name-generator>))))

(defmethod find-model-frame
    ((frame <model-frame>)) (declare (dylan-results (frame <model-frame>)))
  frame)

(defmethod generate-next-name
    ((frame <model-frame>) (name <string>) &key remove-number?)
 (declare (dylan-results (name <string>)))
  (generate-next-name (model-name-generator frame) name
                     :remove-number? remove-number?))

(defmethod add-model-child
    ((frame <model-frame>) (info <gadget-info>))
 (declare (dylan-results (child <model-gadget>)))
  (let ((model (make <model-gadget> :class info :parent frame))))
  (dylan-select info . info-class
    <menu-bar> => (setf (model-menu-bar frame) model)
    <tool-bar> => (setf (model-tool-bar frame) model)
    <status-bar> => (setf (model-status-bar frame) model)))

(defmethod add-model-child
    ((frame <model-frame>) (info <layout-info>))
 (declare (dylan-results (child <model-layout>)))
  (setf (model-layout frame) (make <model-layout> :class info :parent frame)))

(defmethod remove-model-child
    ((frame <model-frame>) (child <model-sheet>))
 (declare (dylan-results (child <model-sheet>)))
  (dylan-select child
    (model-menu-bar frame) => (setf (model-menu-bar frame) nil)
    (model-tool-bar frame) => (setf (model-tool-bar frame) nil)
    (model-layout frame) => (setf (model-layout frame) nil)
    (model-status-bar frame) => (setf (model-status-bar frame) nil))
  child)

(defmethod model-children
    ((frame <model-frame>)) (declare (dylan-results (children <sequence>)))
  (let ((vector (make <stretchy-vector>))))
  (let ((menu-bar (model-menu-bar frame))))
  (let ((tool-bar (model-tool-bar frame))))
  (let ((status-bar (model-status-bar frame))))
  (let ((layout (model-layout frame))))
  (and menu-bar (add! vector menu-bar))
  (and tool-bar (add! vector tool-bar))
  (and layout (add! vector layout))
  (and status-bar (add! vector status-bar))
  vector)

