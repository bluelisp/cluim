;;; Module:       interface-builder
;;; Author:       Andy Armstrong
;;; Synopsis:     DUIM interface builder
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.interface-builder)

;/ Interface builder frame handling

(defvar *frame-command-table*)
(defvar *model-command-table*)

(define-frame interface-builder (simple-frame)
  (model-frame :initform nil :accessor frame-model-frame)
  (:pane (hierarchy-pane frame)
    (make-instance 'tree-control
                   :label-key (lambda (model)
                                (or (model-name model)
                                    (if (typep model 'model-sheet)
                                        (info-title (model-class model))
                                        (model-title model))))
                   :children-predicate (lambda (model) (not (null (model-children model))))
                   :children-generator #'model-children
                   :value-changed-callback (lambda (gadget)
                                             (setf (frame-selected-model frame) (gadget-value gadget)))
                   :popup-menu-callback (lambda (gadget target &rest arguments)
                                          (declare (ignore gadget))
                                          (apply #'frame-popup-menu frame target arguments))
                   :width 380 :height 355))
  (:pane (add-button frame)
    (builder-button frame "Add..." #'frame-add-sheet))
  (:pane (remove-button frame)
    (builder-button frame "Remove" #'frame-remove-sheet))
  (:pane (properties-button frame)
    (builder-button frame "Properties" #'frame-sheet-properties))
  (:pane (preview-button frame)
    (builder-button frame "Preview" #'frame-refresh-representation))
  (:pane (status frame)
    (make-instance 'label :label "Choose File > New to create an interface"))
  (:pane (main-layout frame)
    (make-instance 'column-layout :spacing 4
                   :children (list (make-instance 'row-layout :spacing 4
                                                  :children (list (builder-button frame "New" #'frame-new-frame)
                                                                  (add-button frame) (remove-button frame)
                                                                  (properties-button frame) (preview-button frame)))
                                   (hierarchy-pane frame) (status frame))))
  (:layout (frame) (main-layout frame))
  (:command-table (frame) *frame-command-table*)
  (:default-initargs :title "Interface Builder"))

(defun builder-button (frame label action)
  (make-instance 'push-button :label label :width 82
                 :activate-callback (lambda (button)
                                      (declare (ignore button))
                                      (funcall action frame))))

(defmethod initialize-instance :after ((frame interface-builder) &key)
  (update-interface-builder frame)
  (setf (frame-selected-model frame) nil))

(defun frame-current-model (frame)
  (gadget-value (hierarchy-pane frame)))

(defun frame-popup-menu (frame target &key x y)
  (when (typep target 'model-object)
    (setf (frame-selected-model frame) target))
  (when (frame-current-model frame)
    (let ((menu (make-menu-from-command-table-menu
                 (command-table-menu *model-command-table*) frame (cluim::frame-manager frame)
                 :command-table *model-command-table* :owner (hierarchy-pane frame))))
      (display-menu menu :x x :y y))))

(defun choose-sheet-class (frame classes)
  (let* ((class-list (make-instance 'list-box :items classes :label-key #'info-title
                                    :width 280 :lines (length classes)
                                    :activate-callback #'exit-dialog))
         (scroller (make-instance 'scroller-pane :contents class-list :scroll-bars :vertical
                                  :width 320 :height 320 :child-width 280 :child-height 300))
         (dialog (make-instance 'dialog-frame :title "Select a class of sheet to add"
                                :owner frame :input-focus class-list :layout scroller)))
    (when (start-dialog dialog :port (frame-port frame))
      (gadget-value class-list))))

(defun frame-add-sheet (frame &optional info)
  (let* ((parent (frame-current-model frame))
         (classes (and parent (sheet-potential-child-classes parent))))
    (when classes
      (let ((info (or info (choose-sheet-class frame classes))))
        (when (member info classes)
          (let ((child (add-model-child parent info)))
            (update-interface-builder frame)
            (frame-ensure-node-expanded frame parent)
            (setf (frame-selected-model frame)
                  (if (class-has-children-p (model-class child)) child parent))
            (update-representation frame child)
            child))))))

(defun frame-remove-sheet (frame)
  (let ((model (frame-current-model frame)))
    (typecase model
      (model-frame
       (destroy-representation model)
       (setf (frame-model-frame frame) nil)
       (update-interface-builder frame)
       (setf (frame-selected-model frame) nil))
      (model-sheet
       (let ((parent (model-parent model)))
         (remove-model-child parent model)
         (destroy-representation model)
         (update-interface-builder frame)
         (setf (frame-selected-model frame) parent)
         (update-representation frame parent))))))

(defun frame-selected-model (frame)
  (gadget-value (hierarchy-pane frame)))

(defun (setf frame-selected-model) (model frame)
  (let* ((selected-p (not (null model)))
         (can-add-p (and model (not (null (sheet-potential-child-classes model))))))
    (setf (command-enabled-p #'frame-add-sheet frame) can-add-p
          (command-enabled-p #'frame-remove-sheet frame) selected-p
          (command-enabled-p #'frame-sheet-properties frame) selected-p
          (gadget-enabled-p (add-button frame)) can-add-p
          (gadget-enabled-p (remove-button frame)) selected-p
          (gadget-enabled-p (properties-button frame)) selected-p
          (gadget-value (hierarchy-pane frame)) model)))

(defun frame-ensure-node-expanded (frame model)
  (let* ((tree (hierarchy-pane frame))
         (node (find-node tree model)))
    (when node (expand-node tree node))))

(defun update-interface-builder (frame)
  (let* ((tree (hierarchy-pane frame))
         (model (frame-model-frame frame))
         (roots (tree-control-roots tree))
         (frame-p (not (null model))))
    (setf (command-enabled-p #'frame-save-file frame) frame-p
          (command-enabled-p #'frame-save-as-file frame) frame-p
          (command-enabled-p #'frame-refresh-representation frame) frame-p
          (gadget-enabled-p (preview-button frame)) frame-p
          (gadget-label (status frame)) (if model (model-title model)
                                           "Choose File > New to create an interface"))
    (if (and (plusp (length roots)) (eq (elt roots 0) model))
        (update-gadget tree)
        (setf (tree-control-roots tree) (if model (vector model) #())
              (gadget-value tree) model))))

(defun frame-new-frame (frame)
  (when (frame-model-frame frame) (destroy-representation (frame-model-frame frame)))
  (let ((model (make-instance 'model-frame :name "my-frame" :title "My Frame")))
    (setf (frame-model-frame frame) model)
    (update-interface-builder frame)
    (setf (frame-selected-model frame) model)
    (refresh-representation frame model)
    model))

(defun frame-refresh-representation (frame)
  (refresh-representation frame (frame-model-frame frame)))


;/ File saving

(defun frame-save-file (frame)
  (let ((model (frame-model-frame frame)))
    (when model (frame-save-as-file frame :filename (model-filename model)))))

;; Open was unfinished upstream. The generated file is Common Lisp source.
(defun frame-save-as-file (frame &key filename)
  (let ((model (frame-model-frame frame)))
    (when model
      (let ((file (or filename (choose-file :owner frame :direction :output
                                            :title "Choose a filename for your Common Lisp code"
                                            :default-type "lisp"))))
        (when file
          (handler-case
              (progn
                (save-model model file)
                (setf (model-filename model) file))
            (error (condition) (notify-user (princ-to-string condition) :owner frame :style :error))))))))

(defun frame-sheet-properties (frame)
  (let ((model (frame-current-model frame)))
    (when (and model (show-model-properties model :owner frame))
      (update-interface-builder frame)
      (setf (frame-selected-model frame) model)
      (update-representation frame model))))

(defmethod cluim::note-frame-unmapped :before (manager (frame interface-builder))
  (declare (ignore manager))
  (when (frame-model-frame frame)
    (destroy-representation (frame-model-frame frame))))

(defun start-interface-builder (&key port)
  (let ((frame (make-instance 'interface-builder)))
    (if port (start-frame frame :port port) (start-frame frame))
    frame))
