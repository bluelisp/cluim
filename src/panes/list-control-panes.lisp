;;; Module:       duim-gadget-panes-internals
;;; Synopsis:     DUIM concrete gadget panes
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Generic implementation of list control panes

(defclass <list-control-pane>
    (<standard-input-mixin>
     <standard-repainting-mixin>
     <permanent-medium-mixin>
     <homegrown-control-mixin>
     <list-control>
     <single-child-wrapping-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <frame-manager>) (class (eql <list-control>)) &key) (declare (dylan-modifiers sideways))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <list-control-pane> nil))

(define-domain make sealed singleton (<list-control-pane>))
(define-domain initialize sealed <list-control-pane>)


(defclass <list-control-layout>
    (<homegrown-control-layout-mixin> <column-layout>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<list-control-layout>))
(define-domain initialize sealed <list-control-layout>)


(defmethod initialize
    ((pane <list-control-pane>) &key :frame-manager framem) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (with-frame-manager framem
    (let ((layout (make <list-control-layout>))))
    (setf (%layout-pane pane) layout)
    (setf (%control-pane layout) pane)
    (let ((scroll-bars (gadget-scroll-bars pane))))
    (setf (sheet-child pane)
      (cond ((eq scroll-bars :|none|)
           layout)
         (t
           (scrolling :scroll-bars scroll-bars :border-type nil
             layout))))))

; Build the items for the first time when the sheet is fully attached
(defmethod note-sheet-attached ((pane <list-control-pane>)) (declare (dylan-results))
  (next-method)
  (note-gadget-items-changed pane))

; Keep the children of the layout pane in step with 'gadget-items'
(defmethod note-gadget-items-changed
    ((pane <list-control-pane>)) (declare (dylan-results))
  (next-method)
  (delaying-layout pane
    (let ((layout (%layout-pane pane))))
    (let ((framem (frame-manager pane))))
    (when framem
      (setf (sheet-children layout) (vector))
      (loop for object in gadget-items (pane) do
        (let ((item (make-item pane object :frame-manager framem))))
        (do-add-item pane item)))))


;/ Generic implementation of list item panes

(defclass <list-item-pane>
    (<row-layout> <labelled-gadget-mixin> <basic-action-gadget> <list-item>) ((dylan-slot
  sealed slot %icon = nil ,
    :init-keyword :icon)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<list-item-pane>))
(define-domain initialize sealed <list-item-pane>)

(defmethod initialize
    ((item <list-item-pane>)
     &key label small-icon large-icon :frame-manager framem) (declare (dylan-modifiers sealed))
  (ignore large-icon)
  (next-method)
  (with-frame-manager framem
    (when small-icon
      (add-child item (make <label> :label small-icon)))
    (when label
      (add-child item (make <list-item-label-button> :label label)))))

(defmethod do-make-item
    ((pane <list-control-pane>) (class (eql <list-item>))
     &rest initargs &key object :frame-manager (framem (frame-manager pane)))
 (declare (dylan-results (item <list-item-pane>)))
  (let ((label-function (gadget-label-key pane))))
  (let ((icon-function (list-control-icon-function pane))))
  (let ((label (or (and label-function (label-function object)) ""))))
  (multiple-value-bind (small-icon large-icon) (and icon-function (icon-function object)))
  (apply make <list-item-pane>
        :label label
        :small-icon small-icon
        :large-icon large-icon
        :x-spacing 4 :y-alignment :|center|
        :frame-manager framem
        initargs))

(defmethod do-find-item
    ((pane <list-control-pane>) object &key) (declare (dylan-modifiers sealed))
 (declare (dylan-results (node (false-or <list-item-pane>))))
  (let ((key (gadget-value-key pane))))
  (let ((test (gadget-test pane))))
  (let ((the-key (key object))))
  (block return
    (loop for item in sheet-children (pane) do
      (when (test (key (item-object item)) the-key)
        (return item)))
    nil))

(defmethod do-add-item
    ((pane <list-control-pane>) (item <list-item-pane>) &key after) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((layout (%layout-pane pane))))
  (let ((index (and after (position (sheet-children layout) after)))))
  (add-child layout item :index (or index :|end|))
  (setf (sheet-mapped? item :do-repaint? nil) (sheet-mapped? pane))
  (layout-homegrown-control pane))

(defmethod do-remove-item
    ((pane <list-control-pane>) (item <list-item-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((layout (%layout-pane pane))))
  (remove-child layout item)
  (layout-homegrown-control pane))


(defmethod item-label
    ((item <list-item-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (label (false-or <string>))))
  (gadget-label item))

(defmethod item-label-setter
    ((label (false-or <string>)) (item <list-item-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (label (false-or <string>))))
  (setf (gadget-label item) label)
  (block break
    (loop for child in sheet-children (item) do
      (when (instance? child <list-item-label-button>)
        (setf (gadget-label child) label)
        (clear-box* item (sheet-region item))
        (repaint-sheet item $everywhere)
        (break))))
  label)

(defmethod item-icon
    ((item <list-item-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (icon (false-or <image>))))
  (%icon item))

(defmethod item-icon-setter
    ((icon (false-or <image>)) (item <list-item-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (icon (false-or <image>))))
  (setf (%icon item) icon)
  (block break
    (loop for child in sheet-children (item) do
      (when (instance? child <label>)
        (setf (gadget-label child) icon)
        (clear-box* item (sheet-region item))
        (repaint-sheet item $everywhere)
        (break))))
  icon)


(defclass <list-item-label-button>
    (<homegrown-control-button-mixin> <push-button> <simple-pane>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<list-item-label-button>))
(define-domain initialize sealed <list-item-label-button>)
