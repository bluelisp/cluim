;;; Module:       duim-gadget-panes-internals
;;; Synopsis:     DUIM concrete gadget panes
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Generic implementation of tree control panes

(defclass <tree-control-pane>
    (<standard-input-mixin>
     <standard-repainting-mixin>
     <permanent-medium-mixin>
     <homegrown-tree-control-mixin>
     <tree-control>
     <single-child-wrapping-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <frame-manager>) (class (eql <tree-control>)) &key) (declare (dylan-modifiers sideways))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <tree-control-pane> nil))

(define-domain make sealed singleton (<tree-control-pane>))
(define-domain initialize sealed <tree-control-pane>)

(defmethod initialize
    ((tree <tree-control-pane>)
     &key :frame-manager framem) (declare (dylan-modifiers sealed))
  (next-method)
  (with-frame-manager framem
    (let ((layout (make <tree-control-layout>))))
    (setf (%layout-pane tree) layout)
    (setf (%control-pane layout) tree)
    (let ((scroll-bars (gadget-scroll-bars tree))))
    (setf (sheet-child tree)
      (cond ((eq scroll-bars :|none|)
           layout)
         (t
           (scrolling :scroll-bars scroll-bars :border-type nil
             layout))))))


;/ Tree control layout

; A streamlined version of column-layouts, with drawing capabilities
(defclass <tree-control-layout>
    (<homegrown-control-layout-mixin> <column-layout>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<tree-control-layout>))
(define-domain initialize sealed <tree-control-layout>)

; Like 'box-pane-allocate-space', but much more streamlined
(defmethod do-allocate-space
    ((layout <tree-control-layout>) (width <integer>) (height <integer>)) (declare (dylan-results))
  (let ((nodes (sheet-children layout))))
  (let ((indentation $tree-control-generation-indentation)))
  (let ((offset $tree-control-indentation-offset)))
  (let ((y-spacing (layout-y-spacing layout))) (declare (dylan-type y-spacing <integer>)))
  (let ((y-position 0)) (declare (dylan-type y-position <integer>)))
  (loop for node :: <tree-node-pane> in nodes do
    (unless (sheet-withdrawn? node)
      (let ((x-position (+ (* indentation (node-generation node)) offset))))
      (let ((space-req (compose-space node))))
      (multiple-value-bind (w w- w+ h h- h+) (space-requirement-components node space-req))
      (ignore w- w+ h- h+)
      (let ((width w)) (declare (dylan-type width <integer>)))
      (let ((height h)) (declare (dylan-type height <integer>)))
      (set-sheet-edges
        node x-position y-position (+ x-position width) (+ y-position height))
      (inc! y-position (+ height y-spacing)))))

(defmethod handle-repaint
    ((layout <tree-control-layout>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (let ((tree (%control-pane layout))) (declare (dylan-type tree <tree-control-pane>)))
  (when (tree-control-show-edges? tree)
   (with-drawing-options medium :brush $tree-control-gray
      ;--- The fudge offsets here are dubious...
      (local (local-method draw-edges ((node <tree-node-pane>)) (declare (dylan-results))
              (unless (sheet-withdrawn? node)
                (multiple-value-bind (from-x from-y) (sheet-position node))
                (inc! from-x 4)
                (inc! from-y (- (box-height (sheet-region node)) 2))
                (loop for child :: <tree-node-pane> in node-children (node) do
                  (unless (sheet-withdrawn? child)
                    (multiple-value-bind (to-x to-y) (sheet-position child))
                    (dec! to-x 4)
                    (inc! to-y (truncate/ (box-height (sheet-region child)) 2))
                    (draw-line medium from-x from-y from-x to-y)
                    (draw-line medium from-x to-y to-x to-y)
                    (unless (empty? (node-children child))
                      (draw-edges child)))))))
      (loop for node in tree-control-root-nodes (tree) do
        (draw-edges node)))))


;/ Roots and items

; Build the items for the first time when the sheet is fully attached
(defmethod note-sheet-attached
    ((tree <tree-control-pane>)) (declare (dylan-results))
  (next-method)
  (initialize-tree-control-icons (port tree) tree)
  (funcall ;--- Too bad we've lost the 'value:' initarg by the time we get here
  note-tree-control-roots-changed tree))

(defmethod note-tree-control-roots-changed
    ((tree <tree-control-pane>) &key (value $unsupplied)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (with-busy-cursor tree
    (next-method)
    (let ((roots (tree-control-roots tree))))
    (let ((layout (%layout-pane tree))))
    (let ((state (sheet-state tree))))
    (when (eq state :|mapped|)
      (clear-box* (or (sheet-viewport layout) layout) (sheet-viewport-region layout)))
    (setf (gadget-selection tree) (vector))
    (setf (sheet-children layout) (vector))
    (setf (%visible-items tree) nil)
    (let ((generator (tree-control-children-generator tree))) (declare (dylan-type generator <function>)))
    (let ((predicate (tree-control-children-predicate tree))) (declare (dylan-type predicate <function>)))
    (local (local-method add-one (node object depth) (declare (dylan-results))
            (let ((child-node (make-node tree object))))
            (add-node tree node child-node :setting-roots? t)
            (setf (sheet-withdrawn? child-node :do-repaint? nil) nil)
            (when (and (> depth 0) (predicate object))
              (loop for child in generator (object) do
                (add-one child-node child (- depth 1)))
              (setf (node-state child-node) :|expanded|))))
    (delaying-layout tree
      (loop for root in roots do
        (add-one tree root (tree-control-initial-depth tree)))
      (let ((items (gadget-items tree))))
      ; Try to preserve the old value and selection
      (dylan-select gadget-selection-mode (tree)
        :|single| =>
          (unless (empty? items)
            (let ((index (and (supplied? value) (position items value)))))
            (cond (index
              (setf (gadget-selection tree) (vector index)))
            (t
              (setf (gadget-selection tree) (vector 0)))))
        :|multiple| =>
          (let ((selection (make <stretchy-vector>))) (declare (dylan-type selection <stretchy-object-vector>)))
          (when (supplied? value)
            (loop for v in value do
              (let ((index (position items v))))
              (when index
                (add! selection index))))
          (unless (empty? selection)
            (setf (gadget-selection tree) selection))
        otherwise =>
          nil))))


;/ Generic implementation of tree node panes

(defclass <tree-node-pane>
    (<tree-node-pane-mixin> <tree-node>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<tree-node-pane>))
(define-domain initialize sealed <tree-node-pane>)

(defconstant $tree-control-generation-indentation 16 (declare (dylan-type $tree-control-generation-indentation <integer>)))
(defconstant $tree-control-indentation-offset 4 (declare (dylan-type $tree-control-indentation-offset <integer>)))

; Add generation spacing to each row to account for the indentation
(defmethod do-compose-space
    ((node <tree-node-pane>) &key width height)
 (declare (dylan-results (space-req <space-requirement>)))
  (ignore width height)
  (let ((space-req (next-method))))
  (let ((indentation $tree-control-generation-indentation)))
  (let ((offset $tree-control-indentation-offset)))
  (let ((extra (+ (* indentation (node-generation node)) offset))))
  (space-requirement+ node space-req
                     :width extra :min-width extra :max-width extra))

(defmethod do-make-node
    ((tree <tree-control-pane>) (class (eql <tree-node>))
     &rest initargs &key object)
 (declare (dylan-results (item <tree-node-pane>)))
  (let ((framem (frame-manager tree))))
  (let ((label-function (gadget-label-key tree))))
  (let ((icon-function (tree-control-icon-function tree))))
  (let ((label (or (and label-function (label-function object)) ""))))
  (multiple-value-bind (icon selected-icon) (cond (icon-function (icon-function object)) (t (values nil nil))))
  (apply make <tree-node-pane>
        :tree tree
        :label label
        :icon icon
        :selected-icon selected-icon
        :x-spacing 4 :y-alignment :|center|
        :frame-manager framem
        initargs))

(defmethod do-find-node
    ((tree <tree-control-pane>) object &key :node parent-node) (declare (dylan-modifiers sealed))
 (declare (dylan-results (node (false-or <tree-node-pane>))))
  (let ((key (gadget-value-key tree))))
  (let ((test (gadget-test tree))))
  (let ((the-key (key object))))
  (block return
    (loop for node in sheet-children (tree . %layout-pane) do
      (when (test (key (node-object node)) the-key)
        ; Is it a child of the requested node?
        (when (or (not parent-node) (member? node (node-children parent-node)))
          (return node))))
    nil))

; Note that we don't relayout the tree -- that only happens
; in 'expand-node' and 'contract-node'
(defmethod do-add-node
    ((tree <tree-control-pane>) parent (node <tree-node-pane>) &key after) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (%visible-items tree) nil)
  (unless after
    ; The idea here is to ensure that the new node comes after
    ; the last node (and all of that node's descendents) in its
    ; own generation
    (local (local-method last-child (node) (declare (dylan-results child))
            (cond ((empty? (node-children node))
              node)
            (t
              (last-child (last (node-children node)))))))
    (unless (empty? (node-parents node))
      (setf after (last-child (aref (node-parents node) 0)))))
  (let ((layout (%layout-pane tree))))
  (let ((index (and after (position (sheet-children layout) after)))))
  (add-child layout node :index (cond (index (+ index 1)) (t :|end|)))
  (setf (sheet-withdrawn? node :do-repaint? nil) t))

(defmethod do-add-nodes
    ((tree <tree-control-pane>) parent (nodes <sequence>) &key after) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((selected-nodes (gadget-selected-nodes tree))))
  (setf (%visible-items tree) nil)
  (setf (gadget-selection tree) (vector))
  (loop for node in nodes do
    (add-node tree parent node :after after))
  (setf (gadget-selection tree) (compute-gadget-selection tree selected-nodes)))

; Note that we don't relayout the tree -- that only happens
; in 'expand-node' and 'contract-node'
(defmethod do-remove-node
    ((tree <tree-control-pane>) (node <tree-node-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (%visible-items tree) nil)
  (remove-child (%layout-pane tree) node))

(defmethod node-children-setter
    ((children <sequence>) (node <tree-node-pane>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (children <sequence>)))
  (let ((tree (control-for-item node))))
  (let ((old-children (node-children node))))
  (let ((selected-nodes (gadget-selected-nodes tree))))
  (setf (%visible-items tree) nil)
  (setf (gadget-selection tree) (vector))
  (next-method)
  (delaying-layout tree
    (loop for n in old-children do
      (remove-child (%layout-pane tree) n))
    (loop for n in children do
      (add-node tree node n))
    (setf (gadget-selection tree) (compute-gadget-selection tree selected-nodes)))
  children)

(defmethod gadget-selected-nodes
    ((tree <tree-control-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (nodes <sequence>)))
  (let ((nodes (make <stretchy-vector>))) (declare (dylan-type nodes <stretchy-object-vector>)))
  (let ((selection (gadget-selection tree))))
  (let ((index -1)) (declare (dylan-type index <integer>)))
  (loop for node :: <tree-node-pane> in sheet-children (tree . %layout-pane) do
    (unless (sheet-withdrawn? node)
      (inc! index)
      (when (member? index selection)
        (add! nodes node))))
  nodes)

;--- Not correct if the same object appears twice in the tree
(defmethod compute-gadget-selection
    ((tree <tree-control-pane>) nodes) (declare (dylan-modifiers sealed)) (declare (dylan-results (selection <sequence>)))
  (let ((new-selection (make <stretchy-vector>))) (declare (dylan-type new-selection <stretchy-object-vector>)))
  (let ((items (gadget-items tree))))
  (loop for node :: <tree-node-pane> in nodes do
    (let ((index (position items (node-object node)))))
    (when index
      (add! new-selection index)))
  new-selection)

(defmethod do-expand-node
    ((tree <tree-control-pane>) (node <tree-node-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (%visible-items tree) nil)
  (delaying-layout tree
    (let ((mapped? (sheet-mapped? node))))
    (local (local-method unwithdraw ((node <tree-node-pane>))
            (setf (funcall ; Only map in the first level
            sheet-withdrawn? node :do-repaint? nil) nil)
            (setf (sheet-mapped? node :do-repaint? nil) mapped?)))
    (do unwithdraw (node-children node))))

(defmethod do-contract-node
    ((tree <tree-control-pane>) (node <tree-node-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (%visible-items tree) nil)
  (delaying-layout tree
    (local (local-method withdraw ((node <tree-node-pane>))
            (setf (sheet-withdrawn? node :do-repaint? nil) t)
            (when (eq (node-state node) :|expanded|)
              (setf (node-state node) :|contracted|))
            (funcall ; Withdraw all the way to the bottom
            do withdraw (node-children node))))
    (do withdraw (node-children node))))


(defmethod node-label
    ((node <tree-node-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (label (false-or <string>))))
  (gadget-label node))

(defmethod node-label-setter
    ((label (false-or <string>)) (node <tree-node-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (label (false-or <string>))))
  (setf (gadget-label node) label)
  (block break
    (loop for child in sheet-children (node) do
      (when (instance? child <tree-node-label-button>)
        (setf (gadget-label child) label)
        (clear-box* node (sheet-region node))
        (repaint-sheet node $everywhere)
        (break))))
  label)

(defmethod node-icon
    ((node <tree-node-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (icon (false-or <image>))))
  (%icon node))

(defmethod node-icon-setter
    ((icon (false-or <image>)) (node <tree-node-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (icon (false-or <image>))))
  (setf (%icon node) icon)
  (block break
    (loop for child in sheet-children (node) do
      (when (instance? child <label>)
        (setf (gadget-label child) icon)
        (clear-box* node (sheet-region node))
        (repaint-sheet node $everywhere)
        (break))))
  icon)
