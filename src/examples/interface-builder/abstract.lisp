;;; Module:    interface-builder
;;; Author:    Andy Armstrong
;;; Synopsis:  DUIM interface builder
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

;/ Model representations

(defclass <model-object> (<object>) ((dylan-slot
  slot model-representation = nil ,
    :init-keyword :representation) (dylan-slot
  slot model-name :: false-or (<string>) ,
    :init-keyword :name)))

#|---*** Probably not needed anymore
define method flatten-model-hierarchy (object :: <model-object>)
  let vector = vector(object);
  for (child in model-children(object))
    vector := concatenate(vector, flatten-model-hierarchy(child))
  end;
  vector
end method flatten-model-hierarchy;
|#

/// Model sheet handling

(defclass <model-sheet> (<model-object>) ((dylan-slot
  slot model-sheet-class :: <class> ,
    :required-init-keyword :class) (dylan-slot
  slot model-sheet-arguments :: <sequence> = #[] ,
    :init-keyword :arguments) (dylan-slot
  slot model-sheet-parent :: false-or (<model-sheet>) = nil ,
    :init-keyword :parent) (dylan-slot
  slot model-children :: <stretchy-vector> = make (<stretchy-vector>) ,
    :init-keyword :children)))

(defmethod find-model-frame
    ((sheet <model-sheet>))
 (declare (dylan-results (frame (false-or <model-frame>))))
  (let ((parent (model-sheet-parent sheet))))
  (cond (parent
    (find-model-frame parent))))

(defmethod generate-next-name
    ((sheet <model-sheet>) (name <string>) &key remove-number?)
  (generate-next-name (find-model-frame sheet) name
                     :remove-number? remove-number?))

(defmethod add-model-child
    ((sheet <model-sheet>) (class (subclass <sheet>)))
 (declare (dylan-results (child <model-sheet>)))
  (let ((new-child (make <model-sheet>
           :class class
           :parent sheet
           :name (generate-next-name sheet "sheet")))))
  (add! (model-children sheet) new-child)
  new-child)

(defmethod add-model-child
    ((sheet <model-sheet>) (class (subclass <gadget>)))
 (declare (dylan-results (child <model-sheet>)))
  (let ((new-child (make <model-sheet>
           :class class
           :parent sheet
           :name (generate-next-name sheet "gadget")))))
  (add! (model-children sheet) new-child)
  new-child)


(defmethod remove-model-child
    ((sheet <model-sheet>) (child <model-sheet>))
 (declare (dylan-results (child <model-sheet>)))
  (remove! (model-children sheet) child)
  child)


;/ Model frame handling

(defclass <model-frame> (<model-object>) ((dylan-slot
  slot model-frame-superclasses :: <sequence> = vector (<simple-frame>) ,
    :init-keyword :superclasses) (dylan-slot
  slot model-frame-menu-bar :: false-or (<model-sheet>) = nil ,
    :init-keyword :menu-bar) (dylan-slot
  slot model-frame-tool-bar :: false-or (<model-sheet>) = nil ,
    :init-keyword :tool-bar) (dylan-slot
  slot model-frame-layout :: false-or (<model-sheet>) = nil ,
    :init-keyword :layout) (dylan-slot
  slot model-frame-status-bar :: false-or (<model-sheet>) = nil ,
    :init-keyword :status-bar) (dylan-slot
  slot model-frame-title :: <string> = "Untitled" ,
    :init-keyword :title) (dylan-slot
  slot model-frame-name-generator = make (<name-generator>)) (dylan-slot
  slot model-frame-slots :: <sequence> = #() ,
    :init-keyword :slots)))

(defmethod find-model-frame
    ((frame <model-frame>)) (declare (dylan-results (frame <model-frame>)))
  frame)

(defmethod generate-next-name
    ((frame <model-frame>) (name <string>) &key remove-number?)
  (generate-next-name (model-frame-name-generator frame) name
                     :remove-number? remove-number?))

(defmethod add-model-child
    ((frame <model-frame>) (class (subclass <menu-bar>)))
  (setf (model-frame-menu-bar frame)
    (make <model-sheet>
            :class class
            :parent frame
            :name "menu-bar")))

(defmethod add-model-child
    ((frame <model-frame>) (class (subclass <tool-bar>)))
  (setf (model-frame-tool-bar frame)
    (make <model-sheet>
            :class class
            :parent frame
            :name "tool-bar")))

(defmethod add-model-child
    ((frame <model-frame>) (class (subclass <layout-pane>)))
  (setf (model-frame-layout frame)
    (make <model-sheet>
            :class class
            :parent frame
            :name "layout")))

(defmethod add-model-child
    ((frame <model-frame>) (class (subclass <status-bar>)))
  (setf (model-frame-status-bar frame)
    (make <model-sheet>
            :class class
            :parent frame
            :name "status-bar")))

(defmethod remove-model-child
    ((frame <model-frame>) (child <model-sheet>))
 (declare (dylan-results (child <model-sheet>)))
  (dylan-case
    (equal child (model-frame-menu-bar frame)) =>
      (setf (model-frame-menu-bar frame) nil)
    (equal child (model-frame-layout frame)) =>
      (setf (model-frame-layout frame) nil)
    (equal child (model-frame-tool-bar frame)) =>
      (setf (model-frame-tool-bar frame) nil)
    (equal child (model-frame-status-bar frame)) =>
      (setf (model-frame-menu-bar frame) nil))
  child)

(defmethod model-children ((frame <model-frame>))
  (let ((menu-bar (model-frame-menu-bar frame))))
  (let ((tool-bar (model-frame-tool-bar frame))))
  (let ((status-bar (model-frame-status-bar frame))))
  (let ((layout (model-frame-layout frame))))
  (let ((vector (make <stretchy-vector>))))
  (cond (menu-bar (add! vector menu-bar)))
  (cond (tool-bar (add! vector tool-bar)))
  (cond (layout (add! vector layout)))
  (cond (status-bar (add! vector status-bar)))
  vector)

