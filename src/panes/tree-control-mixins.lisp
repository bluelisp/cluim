;;; Module:       duim-gadget-panes-internals
;;; Synopsis:     DUIM concrete gadget panes
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Shared tree/graph control pane functionality

(defclass <homegrown-tree-control-mixin> (<homegrown-control-mixin>) ((dylan-slot
  ; A cache for 'gadget-items' in tree and graph controls
  sealed slot %visible-items = nil) (dylan-slot
  sealed slot tree-control-expand-icon :: false-or (<image>) = $tree-expand-icon) (dylan-slot
  sealed slot tree-control-contract-icon :: false-or (<image>) = $tree-contract-icon)) (declare (dylan-modifiers open abstract)))

(defgeneric initialize-tree-control-icons
  ((port <abstract-port>) (tree <tree-control>)) (declare (dylan-modifiers open))) (=>)

(defmethod initialize-tree-control-icons
    ((port <port>) (tree <tree-control>)) (declare (dylan-results))
  ; $tree-expand-icon and $tree-contract-icon are reasonable defaults...
  nil)

(defmethod gadget-items
    ((tree <homegrown-tree-control-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (items <sequence>)))
  (or (%visible-items tree)
  (progn
      (let ((layout (%layout-pane tree))))
      (cond (layout
        (let ((items (make <stretchy-vector>))) (declare (dylan-type items <stretchy-object-vector>)))
        (loop for node in sheet-children (layout) do
          (unless (sheet-withdrawn? node)
            (add! items (node-object node))))
        (setf (%visible-items tree) items))
      (t
        (vector))))))


;/ Gadget update protocol

(defmethod update-gadget
    ((tree <homegrown-tree-control-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (delaying-layout tree
    (next-method)
    (funcall ;--- We do this here because if the tree ends up the same size then
    ;--- the kids fail to get layed out.
    relayout-children tree)))

(defmethod gadget-state-setter
    ((state <tree-control-state>) (tree <homegrown-tree-control-mixin>))
 (declare (dylan-results (state <tree-control-state>)))
  (delaying-layout tree
    (next-method)
    (relayout-children tree))
  state)


#|
//---*** I think we need something like the following...

define sealed method item-to-index
    (tree :: <tree-control-pane>, node :: <tree-node-pane>)
 => (index :: <integer>)
  block (return)
    let index :: <integer> = -1;
    for (n :: <tree-node-pane> in sheet-children(tree.%layout-pane))
      unless (sheet-withdrawn?(n))
        inc!(index);
        when (n == node)
          return(index)
        end
      end
    end;
    error("Failed to find item %= in %=", node, tree)
  end
end method item-to-index;

define sealed method index-to-item
    (tree :: <tree-control-pane>, index :: <integer>)
 => (node :: <tree-node-pane>)
  block (return)
    let i :: <integer> = -1;
    for (node :: <tree-node-pane> in sheet-children(tree.%layout-pane))
      unless (sheet-withdrawn?(node))
        inc!(i);
        when (i == index)
          return(node)
        end
      end
    end;
    error("Failed to find index %= in %=", index, tree)
  end
end method index-to-item;

define sealed method item-selected?
    (tree :: <tree-control-pane>, node :: <tree-node-pane>)
 => (selected? :: <boolean>)
  let index = item-to-index(tree, node);
  member?(index, gadget-selection(tree))
end method item-selected?;
|#


/// Shared tree/graph control label button functionality

(defclass <tree-node-pane-mixin>
    (<row-layout> <labelled-gadget-mixin> <basic-action-gadget> <tree-node>) ((dylan-slot
  sealed slot %icon = nil ,
    :init-keyword :icon) (dylan-slot
  sealed slot %selected-icon = nil ,
    :init-keyword :selected-icon)) (declare (dylan-modifiers open abstract)))

(defmethod initialize
    ((node <tree-node-pane-mixin>)
     &key label icon selected-icon tree :frame-manager framem) (declare (dylan-modifiers sealed))
  (ignore selected-icon)
  (next-method)
  (when tree
    (with-frame-manager framem
      (when (and (tree-control-show-buttons? tree)
            (funcall (tree-control-children-predicate tree) (node-object node)))
        ; Assumes expand and contract icons are the same size.
        ; We'll just change the label's icon as necessary
        (local (local-method toggle-node (button) (declare (dylan-results))
                (ignore button)
                (cond ((eq (node-state node) :|expanded|)
                  (contract-node tree node))
                (t
                  (expand-node tree node)))
                (distribute-node-state-changed-callback tree node)))
        (add-child node (make <tree-node-control-button>
                             :activate-callback toggle-node)))
      (when icon
        (funcall ; Assumes select and deselect icons are the same size.
        ; We'll just change the label's icon as necessary
        add-child node (make <label> :label icon)))
      (when label
        (add-child node (make <tree-node-label-button> :label label))))))


;/ Tree node labels

(defclass <tree-node-label-button>
    (<homegrown-control-button-mixin> <push-button> <simple-pane>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<tree-node-label-button>))
(define-domain initialize sealed <tree-node-label-button>)


;/ Tree node expand and contract buttons

(defclass <tree-node-control-button>
    (<push-button> <simple-pane>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<tree-node-control-button>))
(define-domain initialize sealed <tree-node-control-button>)

(defconstant $tree-control-black $black)
(defconstant $tree-control-gray (make-rgb-color (/ 150.0 255.0) (/ 150.0 255.0) (/ 150.0 255.0)))

(define-pattern $tree-expand-icon
    list ($background , $tree-control-black , $tree-control-gray)
  2 , 2 , 2 , 2 , 2 , 2 , 2 , 2 , 2
  2 , 0 , 0 , 0 , 0 , 0 , 0 , 0 , 2
  2 , 0 , 0 , 0 , 1 , 0 , 0 , 0 , 2
  2 , 0 , 0 , 0 , 1 , 0 , 0 , 0 , 2
  2 , 0 , 1 , 1 , 1 , 1 , 1 , 0 , 2
  2 , 0 , 0 , 0 , 1 , 0 , 0 , 0 , 2
  2 , 0 , 0 , 0 , 1 , 0 , 0 , 0 , 2
  2 , 0 , 0 , 0 , 0 , 0 , 0 , 0 , 2
  2 , 2 , 2 , 2 , 2 , 2 , 2 , 2 , 2)

(define-pattern $tree-contract-icon
    list ($background , $tree-control-black , $tree-control-gray)
  2 , 2 , 2 , 2 , 2 , 2 , 2 , 2 , 2
  2 , 0 , 0 , 0 , 0 , 0 , 0 , 0 , 2
  2 , 0 , 0 , 0 , 0 , 0 , 0 , 0 , 2
  2 , 0 , 0 , 0 , 0 , 0 , 0 , 0 , 2
  2 , 0 , 1 , 1 , 1 , 1 , 1 , 0 , 2
  2 , 0 , 0 , 0 , 0 , 0 , 0 , 0 , 2
  2 , 0 , 0 , 0 , 0 , 0 , 0 , 0 , 2
  2 , 0 , 0 , 0 , 0 , 0 , 0 , 0 , 2
  2 , 2 , 2 , 2 , 2 , 2 , 2 , 2 , 2)

(defmethod initialize
    ((pane <tree-node-control-button>) &key) (declare (dylan-modifiers sealed))
  (next-method)
  (setf (funcall ; Pick an icon so that 'compose-space' will win...
  gadget-label pane) $tree-expand-icon))

(defmethod control-and-item-from-button
    ((button <tree-node-control-button>)) (declare (dylan-modifiers sealed)) (declare (dylan-results tree node))
  (let ((node (sheet-parent button))))
  (let ((tree (control-for-item node))))
  (values tree node))

(defmethod do-compose-space
    ((pane <tree-node-control-button>) &key width height)
 (declare (dylan-results (space-req <space-requirement>)))
  (ignore width height)
  (multiple-value-bind (width height) (gadget-label-size pane))
  (make <space-requirement>
       :width width :height height))

(defmethod handle-repaint
    ((pane <tree-node-control-button>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (multiple-value-bind (tree node) (control-and-item-from-button pane))
  (cond ((eq (node-state node) :|expanded|)
    (draw-image medium (tree-control-contract-icon tree) 0 0))
  (t
    (draw-image medium (tree-control-expand-icon tree) 0 0))))

(defmethod handle-event
    ((pane <tree-node-control-button>) (event <button-press-event>)) (declare (dylan-results))
  (when (gadget-enabled? pane)
    (dylan-select event-button (event)
      $left-button =>
        (funcall ; Use the activation callback to fire the expand/contract
        activate-gadget pane)
      $right-button =>
        (multiple-value-bind (tree node) (control-and-item-from-button pane))
        (ignore node)
        (let ((x (event-x event))))
        (let ((y (event-y event))))
        (execute-popup-menu-callback
          tree (gadget-client tree) (gadget-id tree) nil :x x :y y)
      otherwise =>
        nil)))
