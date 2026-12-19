;;; Module:       interface-builder
;;; Author:       Andy Armstrong
;;; Synopsis:     DUIM interface builder
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Interface builder frame handling

(define-frame <interface-builder> <simple-frame>
  slot frame-model-frame :: (equal (false-or <model-frame>) nil)
  pane (hierarchy-pane frame)
    (make <tree-control>
         :label-key (lambda ((model <model-object>))
                      (let ((name (model-name model))))
                      (cond (name
                        (as <string> name))
                      (t
                        (info-name (model-class model)))))
         :children-predicate (lambda ((model <model-object>))
                               (not (empty? (model-children model))))
         :children-generator model-children
         :value-changed-callback (lambda ((gadget <tree-control>))
                                   (let ((value (gadget-value gadget))))
                                   (setf (frame-selected-model frame) value))
         :popup-menu-callback (lambda ((gadget <tree-control>) &rest args)
                                (apply frame-popup-menu frame args))
         :always-show-selection? t
         :width 300 :height 400)
  pane (status frame)
    (make <status-bar>)
  pane (main-layout frame)
    (vertically :spacing 2
      (hierarchy-pane frame))
  (layout frame) (main-layout frame)
  (command-table frame) *frame-command-table*
  (status-bar frame) (status frame))

(defmethod initialize
    ((frame <interface-builder>) &key) (declare (dylan-results))
  (next-method)
  (update-interface-builder frame)
  (setf (frame-selected-model frame) nil))

(defmethod frame-current-model
    ((frame <interface-builder>))
 (declare (dylan-results (model (false-or <model-object>))))
  (gadget-value (hierarchy-pane frame)))

(defmethod frame-popup-menu
    ((frame <interface-builder>) (target (false-or <model-object>))
     &key (x <integer>) (y <integer>))
 (declare (dylan-results))
  (let ((framem (frame-manager frame))))
  (let ((command-table *model-command-table*)))
  (let ((menu (make-menu-from-command-table-menu
        (command-table-menu command-table) frame framem
         :command-table command-table
         :owner frame))))
  (display-menu menu :x x :y y))

(defmethod frame-add-sheet
    ((frame <interface-builder>)) (declare (dylan-results))
  (let ((parent (frame-current-model frame))))
  (let ((classes (sheet-potential-child-classes parent))))
  (cond ((not (empty? classes))
    (let ((info (choose-from-dialog classes
                           :label-key info-title
                           :owner frame
                           :title "Select a class of sheet to add:"))))
    (cond (info
      (let ((new-child (add-model-child parent info))))
      (update-interface-builder frame)
      (cond ((class-has-children? (model-class new-child))
        (setf (frame-selected-model frame) new-child)))
      (cond ((or (instance? parent <model-frame>)
            (class-has-children? (model-class parent)))
        (frame-ensure-node-expanded frame parent)))
      (update-representation frame new-child))))
  (t
    (beep frame))))

(defmethod frame-remove-sheet
    ((frame <interface-builder>)) (declare (dylan-results))
  (let ((model (frame-current-model frame))))
  (dylan-select model by instance?
    <model-frame> =>
      (destroy-representation model)
      (setf (frame-model-frame frame) nil)
      (update-interface-builder frame)
      (setf (frame-selected-model frame) nil)
    <model-sheet> =>
      (let ((parent (model-parent model))))
      (remove-model-child parent model)
      (update-interface-builder frame)
      (setf (frame-selected-model frame) parent)
      (update-representation frame parent)
    otherwise =>
      (beep frame)))

(defmethod frame-selected-model
    ((frame <interface-builder>))
 (declare (dylan-results (model (false-or <model-object>))))
  (let ((gadget (hierarchy-pane frame))))
  (gadget-value gadget))

(defmethod frame-selected-model-setter
    ((model (false-or <model-object>)) (frame <interface-builder>))
 (declare (dylan-results (model (false-or <model-object>))))
  (let ((gadget (hierarchy-pane frame))))
  (let ((selection? (not (eq model nil)))))
  (let ((can-add? (and model (not (empty? (sheet-potential-child-classes model)))))))
  (setf (command-enabled? frame-add-sheet frame) can-add?)
  (setf (command-enabled? frame-remove-sheet frame) selection?)
  (setf (command-enabled? frame-sheet-properties frame) selection?)
  (setf (gadget-value gadget) model))

(defmethod frame-ensure-node-expanded
    ((frame <interface-builder>) (model <model-object>)) (declare (dylan-results))
  (let ((gadget (hierarchy-pane frame))))
  (let ((node (find-node gadget model))))
  (and node (expand-node gadget node)))

(defmethod update-interface-builder
    ((frame <interface-builder>)) (declare (dylan-results))
  (let ((tree-control (hierarchy-pane frame))))
  (let ((model-frame (frame-model-frame frame))))
  (let ((roots (tree-control-roots tree-control))))
  (let ((old-child (and (not (empty? roots)) (aref roots 0)))))
  (let ((frame? (not (eq model-frame nil)))))
  (setf (command-enabled? frame-save-file frame) frame?)
  (setf (command-enabled? frame-save-as-file frame) frame?)
  (setf (command-enabled? frame-refresh-representation frame) frame?)
  (cond ((equal old-child model-frame)
    (update-gadget tree-control))
  (t
    (setf (tree-control-roots tree-control)
      (cond (frame? (vector model-frame)) (t (vector))))
    (setf (gadget-value tree-control) model-frame))))

(defmethod frame-new-frame
    ((frame <interface-builder>)) (declare (dylan-results))
  (let ((old-model (frame-model-frame frame))))
  (and old-model (destroy-representation old-model))
  (let ((model-frame (make <model-frame> :name "my-frame" :title "My Frame"))))
  (setf (frame-model-frame frame) model-frame)
  (refresh-representation frame model-frame)
  (update-interface-builder frame)
  (setf (frame-selected-model frame) model-frame))

(defmethod frame-refresh-representation
    ((frame <interface-builder>)) (declare (dylan-results))
  (let ((model (frame-model-frame frame))))
  (refresh-representation frame model))


;/ File saving

(defmethod frame-save-file
    ((frame <interface-builder>)) (declare (dylan-results))
  (let ((model (frame-model-frame frame))))
  (frame-save-as-file frame :filename (model-filename model)))

(defmethod frame-open-file
    ((frame <interface-builder>)) (declare (dylan-results))
  (notify-user "Not yet implemented!" :owner frame))

(defmethod frame-save-as-file
    ((frame <interface-builder>) &key filename) (declare (dylan-results))
  (let ((filename (or filename
        (choose-file :owner frame
                      :title "Choose a filename for your code"
                      :direction :|output|)))))
  (cond (filename
    (let ((model (frame-model-frame frame))))
    (setf (model-filename model) filename)
    (save-model (frame-model-frame frame) :|duim|))))


;/ Properties

(defmethod frame-sheet-properties
    ((frame <interface-builder>)) (declare (dylan-results))
  (let ((model (frame-selected-model frame))))
  (cond ((show-model-properties model :owner frame)
    (frame-refresh-representation frame)
    (update-interface-builder frame))))


;/ Start it up
(defmethod start-interface-builder () (declare (dylan-results))
  (let ((frame (make <interface-builder> :title "Interface Builder"))))
  (start-frame frame))
