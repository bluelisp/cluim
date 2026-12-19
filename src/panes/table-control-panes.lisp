;;; Module:       duim-gadget-panes-internals
;;; Synopsis:     DUIM concrete gadget panes
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Generic implementation of table control panes

(defclass <table-control-pane>
    (<standard-input-mixin>
     <standard-repainting-mixin>
     <permanent-medium-mixin>
     <homegrown-control-mixin>
     <table-control>
     <single-child-wrapping-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <frame-manager>) (class (eql <table-control>)) &key) (declare (dylan-modifiers sideways))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <table-control-pane> nil))

(define-domain make sealed singleton (<table-control-pane>))
(define-domain initialize sealed <table-control-pane>)


(defclass <table-control-layout>
    (<homegrown-control-layout-mixin> <column-layout>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<table-control-layout>))
(define-domain initialize sealed <table-control-layout>)


(defmethod initialize
    ((pane <table-control-pane>) &key :frame-manager framem) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (let ((n-columns (size (table-control-columns pane)))) (declare (dylan-type n-columns <integer>)))
  (with-frame-manager framem
    (let ((layout (make <table-control-layout>
                       :x-spacing 4
                       :columns n-columns))))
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
(defmethod note-sheet-attached ((pane <table-control-pane>)) (declare (dylan-results))
  (next-method)
  (note-gadget-items-changed pane))

(defmethod note-gadget-items-changed
    ((pane <table-control-pane>)) (declare (dylan-results))
  (next-method)
  (delaying-layout pane
    (let ((framem (frame-manager pane))))
    (let ((layout (%layout-pane pane))))
    (when framem
      (setf (sheet-children layout) (make-table-control-children (frame-manager pane) pane)))))

; Keep the children of the layout pane in step with 'gadget-items'
;--- This doesn't observe 'table-column-width' or 'table-column-alignment'
(defmethod make-table-control-children
    ((framem <frame-manager>) (pane <table-control-pane>))
 (declare (dylan-results (children <stretchy-vector>)))
  (let ((children (make <stretchy-vector>))) (declare (dylan-type children <stretchy-object-vector>)))
  (let ((columns (table-control-columns pane))))
  (loop for column in columns do
    (let ((heading (table-column-heading column))))
    (add! children
         (make <label-pane>
              :label heading
              :frame-manager framem
              :text-style (make <text-style> :weight :|bold|))))
  (loop for item in gadget-items (pane) do
    (loop for column in columns do
      (let ((generator (table-column-generator column))) (declare (dylan-type generator <function>)))
      (let ((object (generator item))))
      (add! children (make-item pane object :frame-manager framem))))
  children)


;/ Generic implementation of table item panes

(defclass <table-item-pane>
    (<row-layout> <labelled-gadget-mixin> <basic-action-gadget> <table-item>) ((dylan-slot
  sealed slot %icon = nil ,
    :init-keyword :icon)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<table-item-pane>))
(define-domain initialize sealed <table-item-pane>)

(defmethod initialize
    ((item <table-item-pane>)
     &key label small-icon large-icon :frame-manager framem) (declare (dylan-modifiers sealed))
  (ignore large-icon)
  (next-method)
  (with-frame-manager framem
    (when small-icon
      (add-child item (make <label> :label small-icon)))
    (when label
      (add-child item (make <table-item-label-button> :label label)))))

(defmethod do-make-item
    ((pane <table-control-pane>) (class (eql <table-item>))
     &rest initargs &key object :frame-manager (framem (frame-manager pane)))
 (declare (dylan-results (item <table-item-pane>)))
  (let ((label-function (gadget-label-key pane))))
  (let ((icon-function (table-control-icon-function pane))))
  (let ((label (or (and label-function (label-function object)) ""))))
  (multiple-value-bind (small-icon large-icon) (and icon-function (icon-function object)))
  (apply make <table-item-pane>
        :label label
        :small-icon small-icon
        :large-icon large-icon
        :x-spacing 4 :y-alignment :|center|
        :frame-manager framem
        initargs))

(defmethod do-find-item
    ((pane <table-control-pane>) object &key) (declare (dylan-modifiers sealed))
 (declare (dylan-results (node (false-or <table-item-pane>))))
  (let ((key (gadget-value-key pane))))
  (let ((test (gadget-test pane))))
  (let ((the-key (key object))))
  (block return
    (loop for item in sheet-children (pane) do
      (when (test (key (item-object item)) the-key)
        (return item)))
    nil))

(defmethod do-add-item
    ((pane <table-control-pane>) (item <table-item-pane>) &key after) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((layout (%layout-pane pane))))
  (let ((index (and after (position (sheet-children layout) after)))))
  (add-child layout item :index (or index :|end|))
  (setf (sheet-mapped? item :do-repaint? nil) (sheet-mapped? pane))
  (layout-homegrown-control pane))

(defmethod do-remove-item
    ((pane <table-control-pane>) (item <table-item-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((layout (%layout-pane pane))))
  (remove-child layout item)
  (layout-homegrown-control pane))

(defmethod do-add-column
    ((pane <table-control-pane>) (column <table-column>) (index <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  ;---*** Do this, fixing up all existing items
)

(defmethod do-remove-column
    ((pane <table-control-pane>) (index <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  ;---*** Do this, fixing up all existing items
)


(defmethod item-label
    ((item <table-item-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (label (false-or <string>))))
  (gadget-label item))

(defmethod item-label-setter
    ((label (false-or <string>)) (item <table-item-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (label (false-or <string>))))
  (setf (gadget-label item) label)
  (block break
    (loop for child in sheet-children (item) do
      (when (instance? child <table-item-label-button>)
        (setf (gadget-label child) label)
        (clear-box* item (sheet-region item))
        (repaint-sheet item $everywhere)
        (break))))
  label)

(defmethod item-icon
    ((item <table-item-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (icon (false-or <image>))))
  (%icon item))

(defmethod item-icon-setter
    ((icon (false-or <image>)) (item <table-item-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (icon (false-or <image>))))
  (setf (%icon item) icon)
  (block break
    (loop for child in sheet-children (item) do
      (when (instance? child <label>)
        (setf (gadget-label child) icon)
        (clear-box* item (sheet-region item))
        (repaint-sheet item $everywhere)
        (break))))
  icon)


(defclass <table-item-label-button>
    (<homegrown-control-button-mixin> <push-button> <simple-pane>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<table-item-label-button>))
(define-domain initialize sealed <table-item-label-button>)


;/ Mapping items <-> indices

(defmethod item-to-index
    ((table <table-control-pane>) item) (declare (dylan-modifiers sealed))
 (declare (dylan-results (index <integer>)))
  (let ((layout (%layout-pane table))))
  (let ((index (position (sheet-children layout) item))))
  (let ((n-columns (size (table-control-columns table)))) (declare (dylan-type n-columns <integer>)))
  (cond (index
    (- (floor/ index n-columns) 1))
  (t
    (error "Failed to find item %= in %=" item table))))

(defmethod index-to-item
    ((table <table-control-pane>) (index <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results item))
  (let ((layout (%layout-pane table))))
  (let ((n-columns (size (table-control-columns table)))) (declare (dylan-type n-columns <integer>)))
  (aref (sheet-children layout) (+ (* index n-columns) n-columns)))

(defmethod item-selected?
    ((table <table-control-pane>) item) (declare (dylan-modifiers sealed))
 (declare (dylan-results (selected? <boolean>)))
  (block return
    (let ((client (%layout-pane table))))
    (let ((children (sheet-children client))))
    (let ((n-columns (size (table-control-columns table)))) (declare (dylan-type n-columns <integer>)))
    (loop for index :: <integer> in gadget-selection (table) do
      (let ((child (aref children (+ (* index n-columns) n-columns)))))
      (when (eq child item)
        (return t)))
    nil))
