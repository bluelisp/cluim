;;; Module:       duim-gadget-panes-internals
;;; Synopsis:     DUIM concrete gadget panes
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Generic implementation of graph control panes

(defclass <graph-control-pane>
    (<standard-input-mixin>
     <standard-repainting-mixin>
     <permanent-medium-mixin>
     <homegrown-tree-control-mixin>
     <graph-control>
     <single-child-wrapping-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <frame-manager>) (class (eql <graph-control>)) &key (graph-type :|tree|)) (declare (dylan-modifiers sideways))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (dylan-select graph-type
    :|tree| => (values <tree-graph-pane> nil)
    :|DAG| => (values <dag-graph-pane> nil)))

(define-domain make sealed subclass (<graph-control-pane>))
(define-domain initialize sealed <graph-control-pane>)

(defmethod initialize
    ((graph <graph-control-pane>)
     &key :frame-manager framem)
  (next-method)
  (with-frame-manager framem
    (let ((layout-class (layout-class-for-graph graph))))
    (let ((layout (make layout-class :graph-control graph))))
    (setf (%layout-pane graph) layout)
    (setf (%control-pane layout) graph)
    (let ((scroll-bars (gadget-scroll-bars graph))))
    (setf (sheet-child graph)
      (cond ((eq scroll-bars :|none|)
           layout)
         (t
           (scrolling :scroll-bars scroll-bars :border-type nil
             layout))))))


;/ Roots and items

; Build the items for the first time when the sheet is fully attached
(defmethod note-sheet-attached
    ((graph <graph-control-pane>)) (declare (dylan-results))
  (next-method)
  (initialize-tree-control-icons (port graph) graph)
  (funcall ;--- Too bad we've lost the 'value:' initarg by the time we get here
  note-tree-control-roots-changed graph))

(defmethod note-tree-control-roots-changed
    ((graph <graph-control-pane>) &key (value $unsupplied)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (with-busy-cursor graph
    (next-method)
    (let ((roots (tree-control-roots graph))))
    (let ((layout (%layout-pane graph))))
    (let ((state (sheet-state graph))))
    (when (eq state :|mapped|)
      (clear-box* (or (sheet-viewport layout) layout) (sheet-viewport-region layout)))
    (setf (gadget-selection graph) (vector))
    (setf (sheet-children layout) (vector))
    (setf (%visible-items graph) nil)
    (delaying-layout graph
      (generate-graph-nodes graph roots)
      (let ((items (gadget-items graph))))
      ; Try to preserve the old value and selection
      (dylan-select gadget-selection-mode (graph)
        :|single| =>
          (unless (empty? items)
            (let ((index (and (supplied? value) (position items value)))))
            (cond (index
              (setf (gadget-selection graph) (vector index)))
            (t
              (setf (gadget-selection graph) (vector 0)))))
        :|multiple| =>
          (let ((selection (make <stretchy-vector>))) (declare (dylan-type selection <stretchy-object-vector>)))
          (when (supplied? value)
            (loop for v in value do
              (let ((index (position items v))))
              (when index
                (add! selection index))))
          (unless (empty? selection)
            (setf (gadget-selection graph) selection))
        otherwise =>
          nil))))

(defmethod gadget-items
    ((graph <graph-control-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (items <sequence>)))
  (or (%visible-items graph)
  (progn
      (let ((layout (%layout-pane graph))))
      (cond (layout
        (let ((items (make <stretchy-vector>))) (declare (dylan-type items <stretchy-object-vector>)))
        (loop for node in sheet-children (layout) do
          (unless (sheet-withdrawn? node)
            (add! items (node-object node))))
        (when (graph-edge-generator graph)
          (loop for edge :: <graph-edge> in layout . %edges do
            (when (eq (node-state (graph-edge-from-node edge)) :|expanded|)
              (unless (sheet-withdrawn? (graph-edge-to-node edge))
                (add! items (graph-edge-object edge))))))
        (setf (%visible-items graph) items))
      (t
        (vector))))))


;/ Generic implementation of graph node panes

(defclass <graph-node-pane>
    (<tree-node-pane-mixin> <graph-node>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<graph-node-pane>))
(define-domain initialize sealed <graph-node-pane>)

(defmethod do-make-node
    ((graph <graph-control-pane>) (class (eql <graph-node>))
     &rest initargs &key object)
 (declare (dylan-results (item <graph-node-pane>)))
  (let ((framem (frame-manager graph))))
  (let ((label-function (gadget-label-key graph))))
  (let ((icon-function (tree-control-icon-function graph))))
  (let ((label (or (and label-function (label-function object)) ""))))
  (multiple-value-bind (icon selected-icon) (cond (icon-function (icon-function object)) (t (values nil nil))))
  (apply make <graph-node-pane>
        :tree graph
        :label label
        :icon icon
        :selected-icon selected-icon
        :x-spacing 4 :y-alignment :|center|
        :frame-manager framem
        initargs))

(defmethod node-x
    ((node <graph-node-pane>)) (declare (dylan-results (x <integer>)))
  (multiple-value-bind (x y) (sheet-position node))
  (ignore y)
  x)

(defmethod node-x-setter
    ((new-x <integer>) (node <graph-node-pane>)) (declare (dylan-results (x <integer>)))
  (multiple-value-bind (x y) (sheet-position node))
  (ignore x)
  (set-sheet-position node new-x y)
  new-x)

(defmethod node-y
    ((node <graph-node-pane>)) (declare (dylan-results (y <integer>)))
  (multiple-value-bind (x y) (sheet-position node))
  (ignore x)
  y)

(defmethod node-y-setter
    ((new-y <integer>) (node <graph-node-pane>)) (declare (dylan-results (y <integer>)))
  (multiple-value-bind (x y) (sheet-position node))
  (ignore y)
  (set-sheet-position node x new-y)
  new-y)

(defmethod do-find-node
    ((graph <graph-control-pane>) object &key :node parent-node) (declare (dylan-modifiers sealed))
 (declare (dylan-results (node (false-or <graph-node-pane>))))
  (let ((key (gadget-value-key graph))))
  (let ((test (gadget-test graph))))
  (let ((the-key (key object))))
  (block return
    (loop for node in sheet-children (graph . %layout-pane) do
      (when (test (key (node-object node)) the-key)
        ; Is it a child of the requested node?
        (when (or (not parent-node) (member? node (node-children parent-node)))
          (return node))))
    nil))

; Note that we don't relayout the graph -- that only happens
; in 'expand-node' and 'contract-node'
(defmethod do-add-node
    ((graph <graph-control-pane>) parent (node <graph-node-pane>) &key after) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (%visible-items graph) nil)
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
  (let ((layout (%layout-pane graph))))
  (let ((index (and after (position (sheet-children layout) after)))))
  (add-child layout node :index (cond (index (+ index 1)) (t :|end|)))
  (setf (sheet-withdrawn? node :do-repaint? nil) t))

(defmethod do-add-nodes
    ((graph <graph-control-pane>) parent (nodes <sequence>) &key after) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((selected-nodes (gadget-selected-nodes graph))))
  (setf (%visible-items graph) nil)
  (setf (gadget-selection graph) (vector))
  (loop for node in nodes do
    (add-node graph parent node :after after))
  (setf (gadget-selection graph) (compute-gadget-selection graph selected-nodes)))

; Note that we don't relayout the graph -- that only happens
; in 'expand-node' and 'contract-node'
(defmethod do-remove-node
    ((graph <graph-control-pane>) (node <graph-node-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (%visible-items graph) nil)
  (remove-child (%layout-pane graph) node))

(defmethod gadget-selected-nodes
    ((graph <graph-control-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (nodes <sequence>)))
  (let ((nodes (make <stretchy-vector>))) (declare (dylan-type nodes <stretchy-object-vector>)))
  (let ((selection (gadget-selection graph))))
  (let ((index -1)) (declare (dylan-type index <integer>)))
  (loop for node :: <graph-node-pane> in sheet-children (graph . %layout-pane) do
    (unless (sheet-withdrawn? node)
      (inc! index)
      (when (member? index selection)
        (add! nodes node))))
  nodes)

;--- Not correct if the same object appears twice in the graph
(defmethod compute-gadget-selection
    ((graph <graph-control-pane>) nodes) (declare (dylan-modifiers sealed)) (declare (dylan-results (selection <sequence>)))
  (let ((new-selection (make <stretchy-vector>))) (declare (dylan-type new-selection <stretchy-object-vector>)))
  (let ((items (gadget-items graph))))
  (loop for node :: <graph-node-pane> in nodes do
    (let ((index (position items (node-object node)))))
    (when index
      (add! new-selection index)))
  new-selection)

(defmethod do-expand-node
    ((graph <graph-control-pane>) (node <graph-node-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (%visible-items graph) nil)
  (delaying-layout graph
    (let ((mapped? (sheet-mapped? node))))
    (local (local-method unwithdraw ((node <graph-node-pane>))
            (setf (funcall ; Only map in the first level
            sheet-withdrawn? node :do-repaint? nil) nil)
            (setf (sheet-mapped? node :do-repaint? nil) mapped?)))
    (do unwithdraw (node-children node))))

(defmethod do-contract-node
    ((graph <graph-control-pane>) (node <graph-node-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (%visible-items graph) nil)
  (delaying-layout graph
    (local (local-method withdraw ((node <graph-node-pane>))
            (setf (sheet-withdrawn? node :do-repaint? nil) t)
            (when (eq (node-state node) :|expanded|)
              (setf (node-state node) :|contracted|))
            (funcall ; Withdraw all the way to the bottom
            do withdraw (node-children node))))
    (do withdraw (node-children node))))


(defmethod node-label
    ((node <graph-node-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (label (false-or <string>))))
  (gadget-label node))

(defmethod node-label-setter
    ((label (false-or <string>)) (node <graph-node-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (label (false-or <string>))))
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
    ((node <graph-node-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (icon (false-or <image>))))
  (%icon node))

(defmethod node-icon-setter
    ((icon (false-or <image>)) (node <graph-node-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (icon (false-or <image>))))
  (setf (%icon node) icon)
  (block break
    (loop for child in sheet-children (node) do
      (when (instance? child <label>)
        (setf (gadget-label child) icon)
        (clear-box* node (sheet-region node))
        (repaint-sheet node $everywhere)
        (break))))
  icon)


;/ Graph control edges

(defclass <graph-edge-pane> (<graph-edge>) ((dylan-slot
  sealed slot %x1 :: <integer> ,
    :required-init-keyword :x1) (dylan-slot
  sealed slot %y1 :: <integer> ,
    :required-init-keyword :y1) (dylan-slot
  sealed slot %x2 :: <integer> ,
    :required-init-keyword :x2) (dylan-slot
  sealed slot %y2 :: <integer> ,
    :required-init-keyword :y2)) (declare (dylan-modifiers open abstract primary)))

(define-domain make sealed subclass (<graph-edge-pane>))
(define-domain initialize sealed <graph-edge-pane>)


(defclass <line-graph-edge> (<graph-edge-pane>) () (declare (dylan-modifiers sealed)))

(defmethod draw-edge
    ((edge <line-graph-edge>) (medium <basic-medium>) (region <region>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (multiple-value-bind (x1 y1 x2 y2) (values (%x1 edge) (%y1 edge) (%x2 edge) (%y2 edge)))
  (when (or (region-contains-position? region x1 y1)
        (region-contains-position? region x2 y2))
    (draw-line medium x1 y1 x2 y2)))


(defclass <arrow-graph-edge> (<graph-edge-pane>) ((dylan-slot
  sealed slot %direction-flags :: <integer> = %to_head)) (declare (dylan-modifiers sealed)))

(defconstant %from_head #o01 (declare (dylan-type %from_head <integer>)))
(defconstant %to_head #o02 (declare (dylan-type %to_head <integer>)))

(defmethod initialize
    ((edge <arrow-graph-edge>)
     &key (from-head? nil) (to-head? t))
  (next-method)
  (let ((bits (logior (cond (from-head? %from_head) (t 0))
                    (cond (to-head? %to_head) (t 0))))))
  (setf (%direction-flags edge) bits))

(defmethod draw-edge
    ((edge <arrow-graph-edge>) (medium <basic-medium>) (region <region>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (multiple-value-bind (x1 y1 x2 y2) (values (%x1 edge) (%y1 edge) (%x2 edge) (%y2 edge)))
  (when (or (region-contains-position? region x1 y1)
        (region-contains-position? region x2 y2))
    (draw-arrow medium x1 y1 x2 y2
               :from-head? (not (equal (logand (%direction-flags edge) %from_head) 0))
               :to-head? (not (equal (logand (%direction-flags edge) %to_head) 0)))))


(defmethod edge-attachment-points
    ((parent <graph-node-pane>) (child <graph-node-pane>) orientation)
 (declare (dylan-results x1 y1 x2 y2))
  (local (local-method north (node) (declare (dylan-results x y))
          (multiple-value-bind (left top right bottom) (sheet-edges node))
          (ignore bottom)
          (values (floor/ (+ right left) 2) (- top 1)))
        (local-method south (node) (declare (dylan-results x y))
          (multiple-value-bind (left top right bottom) (sheet-edges node))
          (ignore top)
          (values (floor/ (+ right left) 2) (+ bottom 1)))
        (local-method west (node) (declare (dylan-results x y))
          (multiple-value-bind (left top right bottom) (sheet-edges node))
          (ignore right)
          (values (- left 1) (floor/ (+ bottom top) 2)))
        (local-method east (node) (declare (dylan-results x y))
          (multiple-value-bind (left top right bottom) (sheet-edges node))
          (ignore left)
          (values (+ right 1) (floor/ (+ bottom top) 2))))
  (dylan-select orientation
    :|vertical| , :|down| =>
      (multiple-value-bind (x1 y1) (south parent))
      (multiple-value-bind (x2 y2) (north child))
      (values x1 y1 x2 y2)
    :|up| =>
      (multiple-value-bind (x1 y1) (north parent))
      (multiple-value-bind (x2 y2) (south child))
      (values x1 y1 x2 y2)
    :|horizontal| , :|right| =>
      (multiple-value-bind (x1 y1) (east parent))
      (multiple-value-bind (x2 y2) (west child))
      (values x1 y1 x2 y2)
    :|left| =>
      (multiple-value-bind (x1 y1) (west parent))
      (multiple-value-bind (x2 y2) (east child))
      (values x1 y1 x2 y2)))


;/ Basic graph layout pane class

(defclass <graph-control-layout>
    (<standard-repainting-mixin>
     <layout-border-mixin>
     <homegrown-control-layout-mixin>
     <layout-pane>) ((dylan-slot
  sealed slot %edges :: <vector> = #[])) (declare (dylan-modifiers abstract)))

(define-domain make sealed subclass (<graph-control-layout>))
(define-domain initialize sealed <graph-control-layout>)

(defmethod do-compose-space
    ((layout <graph-control-layout>) &key width height)
 (declare (dylan-results (space-req <space-requirement>)))
  (ignore width height)
  (multiple-value-bind (width height) (layout-graph-nodes layout))
  (layout-graph-edges layout :reuse-edges? nil)
  (make <space-requirement>
       :width width :height height))

(defmethod do-allocate-space
    ((layout <graph-control-layout>) (width <integer>) (height <integer>)) (declare (dylan-results))
  (ignore width height)
  (layout-graph-nodes layout)
  (layout-graph-edges layout :reuse-edges? t))

;---*** Still need to highlight the selected edges somehow...
;---*** Edges probably need to have labels, then we can highlight the labels
(defmethod handle-repaint
    ((layout <graph-control-layout>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (next-method)
  (let ((graph (%control-pane layout))))
  (when (tree-control-show-edges? graph)
    (with-drawing-options medium :brush $tree-control-gray
      (loop for edge in layout . %edges do
        (draw-edge edge medium region)))))


; Useful macro
(define-macro with-node-breadth-and-depth-functions
  (dylan-brace (with-node-breadth-and-depth-functions
       (equal (values ? breadthfun:name ? depthfun:name
         ? breadth-start-setter:name ? depth-start-setter:name
         ? depth-incrementer:name ? depth-startfun:name) ?) orientation:expression
      ? : body))
    => (dylan-brace local (local-method node-bottom (node)
                 (+ (node-y node) (box-height node)))
               (local-method node-bottom-setter (b node)
                 (setf (node-y node) (- b (box-height node))))
               (local-method node-right (node)
                  (+ (node-x node) (box-width node)))
               (local-method node-right-setter (r node)
                 (setf (node-x node) (- r (box-width node))))
         (equal (let ? breadthfun :: <function> ? depthfun :: <function>
              ? breadth-start-setter :: <function> ? depth-start-setter :: <function>
              ? depth-startfun :: <function>)
           (dylan-select ? orientation
               :|vertical| , :|down| , :|up| =>
                 (values box-width box-height
                        node-x-setter
                        (cond ((values ? (eq orientation :|up|)) node-bottom-setter) (t node-y-setter))
                        (cond ((values ? (eq orientation :|up|)) node-bottom) (t node-y)))
               :|horizontal| , :|right| , :|left| =>
                 (values box-height box-width
                        node-y-setter
                        (cond ((values ? (eq orientation :|left|)) node-right-setter) (t node-x-setter))
                        (cond ((values ? (eq orientation :|left|)) node-right) (t node-x)))))
         let ? depth-incrementer :: (equal <function>
           (dylan-select ? orientation
               :|vertical| , :|down| , :|horizontal| , :|right| => +
               :|up| , :|left| => -))
         ? body))


;/ Event handling for edges

(defmethod handle-event
    ((pane <graph-control-layout>) (event <button-press-event>)) (declare (dylan-results))
  (let ((graph (%control-pane pane))))
  (when (gadget-enabled? graph)
    (let ((edge (find-edge-at-position pane (event-x event) (event-y event)))))
    (cond (edge
      (set-edge-selection graph edge event)
      (dylan-select event-button (event)
        $left-button => nil
        $middle-button =>
          (activate-gadget graph)
        $right-button =>
          (let ((value (graph-edge-object edge))))
          (execute-popup-menu-callback
            graph (gadget-client graph) (gadget-id graph) value
             :x (event-x event) :y (event-y event))))
    (t
      (next-method)))))

(defmethod handle-event
    ((pane <graph-control-layout>) (event <double-click-event>)) (declare (dylan-results))
  (let ((graph (%control-pane pane))))
  (when (and (gadget-enabled? graph)
        (eq (event-button event) $left-button))
    (let ((edge (find-edge-at-position pane (event-x event) (event-y event)))))
    (cond (edge
      (set-edge-selection graph edge event)
      (activate-gadget graph))
    (t
      (next-method)))))

(defmethod find-edge-at-position
    ((layout <graph-control-layout>) (x <integer>) (y <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (edge (false-or <graph-edge>))))
  (let ((graph (%control-pane layout))))
  (when (graph-edge-generator graph)
    (block return
      (loop for edge :: <graph-edge-pane> in layout . %edges do
        (when (position-close-to-line? x y
                                      (%x1 edge) (%y1 edge) (%x2 edge) (%y2 edge) :thickness 4)
          (return edge))))))

(defmethod set-edge-selection
    ((graph <graph-control-pane>) (edge <graph-edge>) event) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((index (position (gadget-items graph) (graph-edge-object edge)))))
  (let ((selection (gadget-selection graph))))
  (dylan-select gadget-selection-mode (graph)
    :|none| => nil
    :|single| =>
      (setf (gadget-selection graph :do-callback? t) (vector index))
    :|multiple| =>
      (dylan-select event-modifier-state (event)
        $shift-key =>
          (let ((min-index (reduce min index selection))))
          (let ((max-index (reduce max index selection))))
          (setf (gadget-selection graph :do-callback? t)
            (range :from min-index :to max-index))
        $control-key =>
          (cond ((member? index selection)
            (setf (gadget-selection graph :do-callback? t) (remove selection index)))
          (t
            (setf (gadget-selection graph :do-callback? t) (add selection index))))
        otherwise =>
          (setf (gadget-selection graph :do-callback? t) (vector index)))))


;/ Tree graphs

(defclass <tree-graph-pane> (<graph-control-pane>) () (declare (dylan-modifiers sealed)))

(defclass <tree-graph-layout> (<graph-control-layout>) () (declare (dylan-modifiers sealed)))

(defmethod layout-class-for-graph
    ((graph <tree-graph-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (class (subclass <graph-control-layout>))))
  <tree-graph-layout>)


(defmethod generate-graph-nodes
    ((graph <tree-graph-pane>) (roots <sequence>)
     &key (key identity) (test ==)) (declare (dylan-results))
  (let ((generator (tree-control-children-generator graph))) (declare (dylan-type generator <function>)))
  (let ((predicate (tree-control-children-predicate graph))) (declare (dylan-type predicate <function>)))
  (local (local-method add-one (node object (depth <integer>)) (declare (dylan-results))
          (let ((child-node (make-node graph object))))
          (add-node graph node child-node :setting-roots? t)
          (setf (sheet-withdrawn? child-node :do-repaint? nil) nil)
          (when (and (> depth 0) (predicate object))
            (loop for child in generator (object) do
              (add-one child-node child (- depth 1)))
            (setf (node-state child-node) :|expanded|))))
  (loop for root in roots do
    (add-one graph root (tree-control-initial-depth graph))))

;--- If anyone wanted, it would be easy to add an option which said which way
;--- the kids ran -- e.g. left-to-right or right-to-left in the case of vertical
;--- graphs.  Just change the one remaining '+' to call a new breadth incrementer.
(defmethod layout-graph-nodes
    ((layout <tree-graph-layout>))
 (declare (dylan-results (width <integer>) (height <integer>)))
  (let ((graph (%control-pane layout))) (declare (dylan-type graph <graph-control-pane>)))
  (let ((root-nodes (tree-control-root-nodes graph))))
  (let ((orientation (graph-orientation graph))))
  (let ((inter-generation (graph-inter-generation-spacing graph))))
  (let ((intra-generation (graph-intra-generation-spacing graph))))
  (let ((most-negative-depth 0)) (declare (dylan-type most-negative-depth <integer>)))
  (let ((start-breadth 0)) (declare (dylan-type start-breadth <integer>)))
  (let ((width 0)) (declare (dylan-type width <integer>)))
  (let ((height 0)) (declare (dylan-type height <integer>)))
  ;--- There might be a more elegant way to do this!
  (loop for node in sheet-children (layout) do
    (unless (sheet-withdrawn? node)
      (let ((space-req (compose-space node))))
      (multiple-value-bind (w w- w+ h h- h+) (space-requirement-components node space-req))
      (ignore w- w+ h- h+)
      (set-sheet-size node w h)))
  (with-node-breadth-and-depth-functions
     (equal (values breadthfun depthfun
       breadth-start-setter depth-start-setter
       depth-incrementer depth-startfun) orientation)
    (local (local-method layout-graph
              (root (start-depth <integer>) (start-breadth <integer>) tallest-sibling)
            (let ((children (node-children root))))
            (let ((breadth start-breadth)) (declare (dylan-type breadth <integer>)))
            (let ((root-breadth (breadthfun root))) (declare (dylan-type root-breadth <integer>)))
            (let ((breadth-margin (floor/ intra-generation 2))) (declare (dylan-type breadth-margin <integer>)))
            (let ((tallest-child 0)) (declare (dylan-type tallest-child <integer>)))
            (let ((n-children 0)) (declare (dylan-type n-children <integer>)))
            (loop for child in children do
              (unless (sheet-withdrawn? child)
                (max! tallest-child (depthfun child))
                (inc! n-children)))
            (loop for child in children do
              (unless (sheet-withdrawn? child)
                (inc! breadth breadth-margin)
                (let ((child-breadth (layout-graph child
                                 (depth-incrementer start-depth (+ tallest-sibling inter-generation))
                                 breadth
                                 tallest-child))) (declare (dylan-type child-breadth <integer>)))
                (inc! breadth child-breadth)
                (inc! breadth breadth-margin)))
            (let ((total-child-breadth (- breadth start-breadth))) (declare (dylan-type total-child-breadth <integer>)))
            (let ((my-breadth (+ start-breadth (floor/ (max 0 (- total-child-breadth root-breadth)) 2)))) (declare (dylan-type my-breadth <integer>)))
            (depth-start-setter start-depth root)
            (breadth-start-setter my-breadth root)
            (multiple-value-bind (left top right bottom) (sheet-edges root))
            (ignore left top)
            (max! width right)
            (max! height bottom)
            (when (not (zero? n-children))
              (min! most-negative-depth
                   (depth-incrementer start-depth tallest-sibling)))
            (funcall ; Returns the breadth of the graph as a result
            max total-child-breadth root-breadth)))
    (loop for root-node in root-nodes do
      (inc! start-breadth
           (layout-graph root-node 0 start-breadth (depthfun root-node))))
    ; For up and right, we've laid out into negative coordinates.  Correct this.
    (when (negative? most-negative-depth)
      (do-sheet-children (lambda (node)
                          (depth-start-setter (- (depth-startfun node) most-negative-depth) node)) layout)))
  (values width height))

(defmethod layout-graph-edges
    ((layout <tree-graph-layout>) &key (reuse-edges? nil)) (declare (dylan-results))
  (let ((graph (%control-pane layout))) (declare (dylan-type graph <graph-control-pane>)))
  (let ((orientation (graph-orientation graph))))
  (cond (reuse-edges?
    (let ((edges (%edges layout))) (declare (dylan-type edges <stretchy-object-vector>)))
    (loop for edge :: <graph-edge-pane> in edges do
      (let ((from-node (graph-edge-from-node edge))))
      (let ((to-node (graph-edge-to-node edge))))
      (multiple-value-bind (x1 y1 x2 y2) (edge-attachment-points from-node to-node orientation))
      (setf (%x1 edge) x1)
      (setf (%y1 edge) y1)
      (setf (%x2 edge) x2)
      (setf (%y2 edge) y2)))
  (t
    (let ((root-nodes (tree-control-root-nodes graph))))
    (let ((edge-class (or (graph-edge-class graph) <line-graph-edge>))))
    (let ((edge-initargs (graph-edge-initargs graph))))
    (let ((edge-function (graph-edge-generator graph))))
    (let ((edges (make <stretchy-vector>))) (declare (dylan-type edges <stretchy-object-vector>)))
    (local (local-method make-edges ((from-node <graph-node>))
            ; By definition, expanded nodes aren't withdrawn, so we
            ; do the more general test
            (when (eq (node-state from-node) :|expanded|)
              (loop for to-node :: <graph-node> in node-children (from-node) do
                (when (not (sheet-withdrawn? to-node))
                  (unless (empty? (node-children to-node))
                    (make-edges to-node))
                  (multiple-value-bind (x1 y1 x2 y2) (edge-attachment-points from-node to-node orientation))
                  (let ((object (and edge-function (edge-function (node-object from-node) (node-object to-node))))))
                  (let ((edge (apply make edge-class
                            :x1 x1 :y1 y1 :x2 x2 :y2 y2
                            :from-node from-node :to-node to-node
                            :object object
                            edge-initargs))))
                  (add! edges edge))))))
    (loop for root-node in root-nodes do
      (make-edges root-node))
    (setf (%edges layout) edges))))


;/ Directed graphs, both acyclic and cyclic

(defclass <dag-graph-pane> (<graph-control-pane>) ((dylan-slot
  sealed slot %node-table :: <object-table> = make (<table>) ,
    :init-keyword :node-table) (dylan-slot
  sealed slot %n-generations :: <integer> = 0)) (declare (dylan-modifiers sealed)))

(defclass <dag-graph-layout> (<graph-control-layout>) () (declare (dylan-modifiers sealed)))

(defmethod layout-class-for-graph
    ((graph <dag-graph-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (class (subclass <graph-control-layout>))))
  <dag-graph-layout>)


; Note that we don't use 'add-node' directly to do any of this
; because it's too simple-minded to do the sharing we need here
(defmethod generate-graph-nodes
    ((graph <dag-graph-pane>) (roots <sequence>)
     &key (key identity) (test ==)) (declare (dylan-results))
  (let ((layout (%layout-pane graph))))
  (let ((generator (tree-control-children-generator graph))) (declare (dylan-type generator <function>)))
  (let ((predicate (tree-control-children-predicate graph))) (declare (dylan-type predicate <function>)))
  (let ((node-table (%node-table graph))) (declare (dylan-type node-table <object-table>)))
  (let ((root-nodes (make <stretchy-vector>))) (declare (dylan-type root-nodes <stretchy-object-vector>)))
  (let ((max-depth (tree-control-initial-depth graph))))
  (setf (%n-generations graph) 0)
  (local (local-method do-children ((function <function>) node)
          (do function (generator node)))
        (local-method create-node (parent-object parent-node child-object nothing)
          (ignore nothing)
          (let ((child-node (make-node graph child-object))))
          (add! (gadget-items graph) child-object)
          (add-child layout child-node)
          (when parent-node
            (setf (node-state parent-node) :|expanded|))
          ; This guarantees that the next phase will have at least one
          ; node from which to start.  Otherwise the entire graph gets
          ; lost.  If the first node isn't really a root, it will be
          ; deleted from the set of roots when the cycle is detected.
          (when (empty? root-nodes)
            (add! root-nodes child-node))
          (initialize-node parent-object parent-node child-object child-node))
        (local-method initialize-node (parent-object parent-node child-object child-node)
          (ignore parent-object child-object)
          (let ((old-generation (node-generation child-node))))
          (funcall ; Set the generation of this node to 1 greater than the parent,
          ; and keep track of the highest generation encountered.
          max! (%n-generations graph)
               (max! (node-generation child-node)
                    (cond (parent-node (+ (node-generation parent-node) 1)) (t 0))))
          ; If the child node got its generation adjusted, then we must
          ; adjust the generation number of already-processed children,
          ; and their children, etc.
          (unless (eq (node-generation child-node) old-generation)
            (increment-generation child-node))
          ; Preserve the ordering of the nodes
          (when parent-node
            (unless (member? parent-node (node-parents child-node))
              (add! (node-parents child-node) parent-node))
            (unless (member? child-node (node-children parent-node))
              (add! (node-children parent-node) child-node)))
          child-node)
        (local-method increment-generation (node)
          (let ((new-generation (+ (node-generation node) 1))))
          (loop for child in node-children (node) do
            ; Remember which generation the child belonged to.
            (let ((old-generation (node-generation child))))
            (max! (%n-generations graph)
                 (max! (node-generation child) new-generation))
            ; If it has changed, fix up the next generation recursively.
            (unless (>= (node-generation child) old-generation)
              (increment-generation child)))))
  (traverse-graph roots do-children node-table key
                 create-node initialize-node :max-depth max-depth)
  (do (lambda (node)
       (when (empty? (node-parents node))
         (add-new! root-nodes node)))
     node-table)
  (setf (tree-control-root-nodes graph) root-nodes))

(defmethod do-add-nodes
    ((graph <dag-graph-pane>) parent (nodes <sequence>) &key after) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((layout (%layout-pane graph))))
  (let ((node-table (%node-table graph))) (declare (dylan-type node-table <object-table>)))
  (let ((root-nodes (tree-control-root-nodes graph))) (declare (dylan-type root-nodes <stretchy-object-vector>)))
  (let ((selected-nodes (gadget-selected-nodes graph))))
  (setf (%visible-items graph) nil)
  (setf (gadget-selection graph) (vector))
  (local (local-method do-children ((function <function>) node)
          (do function (node-children node)))
        (local-method record-node (parent hash child depth)
          (ignore parent hash depth)
          child))
  (funcall ; Record all the existing nodes
  traverse-graph root-nodes do-children node-table node-object
                 record-node ignore)
  ; These two local methods are copied from 'generate-graph-nodes' above
  (local (local-method initialize-node (parent-node child-node)
          (let ((old-generation (node-generation child-node))))
          (max! (%n-generations graph)
               (max! (node-generation child-node)
                    (cond (parent-node (+ (node-generation parent-node) 1)) (t 0))))
          (unless (eq (node-generation child-node) old-generation)
            (increment-generation child-node))
          ; Preserve the ordering of the nodes
          (when parent-node
            (unless (member? parent-node (node-parents child-node))
              (add! (node-parents child-node) parent-node))
            (unless (member? child-node (node-children parent-node))
              (add! (node-children parent-node) child-node))))
        (local-method increment-generation (node)
          (let ((new-generation (+ (node-generation node) 1))))
          (loop for child in node-children (node) do
            ; Remember which generation the child belonged to.
            (let ((old-generation (node-generation child))))
            (max! (%n-generations graph)
                 (max! (node-generation child) new-generation))
            ; If it has changed, fix up the next generation recursively.
            (unless (>= (node-generation child) old-generation)
              (increment-generation child)))))
  (loop for new-child in nodes do
    ; The following is based on 'create-node' in 'generate-graph-nodes' above
    (let ((object (node-object new-child))))
    (let ((old-child (gethash node-table object))))
    (unless old-child
      (add! (gadget-items graph) object)
      (add-child layout new-child)
      (setf (gethash node-table object) new-child))
    (when parent
      (setf (node-state parent) :|expanded|))
    (initialize-node parent (or old-child new-child)))
  (setf (gadget-selection graph) (compute-gadget-selection graph selected-nodes)))

(defmethod do-contract-node
    ((graph <dag-graph-pane>) (node <graph-node-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (%visible-items graph) nil)
  (delaying-layout graph
    (local (local-method withdraw ((node <graph-node-pane>))
            ; Need to be careful not to withdraw a child node if there are
            ; any parents that still points to it...
            (when (every? (lambda (n) (eq (node-state n) :|contracted|)) (node-parents node))
              (setf (sheet-withdrawn? node :do-repaint? nil) t)
              (when (eq (node-state node) :|expanded|)
                (setf (node-state node) :|contracted|))
              (funcall ; Withdraw all the way to the bottom
              do withdraw (node-children node)))))
    (do withdraw (node-children node))))

(defclass <generation-descriptor> (<object>) ((dylan-slot
  sealed slot generation-generation :: <integer> = 0 ,        ; generation number
    :init-keyword :generation) (dylan-slot
  sealed slot generation-breadth :: <integer> = 0) (dylan-slot        ; sum of breadth of all nodes in this generation
  sealed slot generation-depth :: <integer> = 0) (dylan-slot        ; maximum depth of any node in this generation
  sealed slot generation-start-depth :: <integer> = 0 ,        ; starting depth position for this generation
    :init-keyword :start-depth) (dylan-slot
  sealed slot generation-size :: <integer> = 0) (dylan-slot        ; number of nodes in this generation
  ; "Temporaries" used during placement
  sealed slot generation-breadth-so-far :: <integer> = 0 , ; running placement on the breadth axis
    :init-keyword :start-breadth) (dylan-slot
  sealed slot generation-inner-breadth-separation :: <integer> = 0) (dylan-slot
  sealed slot generation-edge-breadth-separation :: <integer> = 0) (dylan-slot
  sealed slot generation-touched? :: <boolean> = nil)) (declare (dylan-modifiers sealed))        ; if #t, use inner breadth separation
)

(defmethod layout-graph-nodes
    ((layout <dag-graph-layout>))
 (declare (dylan-results (width <integer>) (height <integer>)))
  (let ((graph (%control-pane layout))) (declare (dylan-type graph <graph-control-pane>)))
  (let ((node-table (%node-table graph))) (declare (dylan-type node-table <object-table>)))
  (let ((root-nodes (tree-control-root-nodes graph))) (declare (dylan-type root-nodes <stretchy-object-vector>)))
  (let ((n-generations (%n-generations graph))))
  (let ((orientation (graph-orientation graph))))
  (let ((inter-generation (graph-inter-generation-spacing graph))))
  (let ((intra-generation (graph-intra-generation-spacing graph))))
  (let ((center-nodes? (graph-center-nodes? graph))))
  (let ((start-x 0)) (declare (dylan-type start-x <integer>)))
  (let ((start-y 0)) (declare (dylan-type start-y <integer>)))
  (let ((width 0)) (declare (dylan-type width <integer>)))
  (let ((height 0)) (declare (dylan-type height <integer>)))
  ;--- There might be a more elegant way to do this!
  (loop for node in sheet-children (layout) do
    (unless (sheet-withdrawn? node)
      (let ((space-req (compose-space node))))
      (multiple-value-bind (w w- w+ h h- h+) (space-requirement-components node space-req))
      (ignore w- w+ h- h+)
      (set-sheet-size node w h)))
  (unless (empty? root-nodes)
    (local (local-method do-children ((function <function>) node)
            (do function (node-children node)))
          (local-method traverse ((new-node-function <function>) (old-node-function <function>))
            (traverse-graph root-nodes do-children node-table identity
                           new-node-function old-node-function))
          (local-method set-sheet-position-yx (sheet y x)
            (set-sheet-position sheet x y)))
    (multiple-value-bind ((breadthfun <function>) (depthfun <function>) (position-setter <function>)
         (start-breadth <integer>) (start-depth <integer>)) (dylan-select orientation
          :|vertical| , :|down| , :|up| =>
            (values box-width box-height set-sheet-position start-x start-y)
          :|horizontal| , :|right| , :|left| =>
            (values box-height box-width set-sheet-position-yx start-y start-x)))
    (let ((generation-descriptors (make <vector> :size (+ n-generations 1)))) (declare (dylan-type generation-descriptors <simple-object-vector>)))
    (let ((max-gen-breadth 0)) (declare (dylan-type max-gen-breadth <integer>)))
    (let ((broadest-gen-descr nil)))
    (loop for generation :: <integer> from 0 to n-generations do
      (setf (aref generation-descriptors generation) (make <generation-descriptor>
                                                 :generation generation
                                                 :start-breadth start-breadth)))
    (when (or (eq orientation :|up|) (eq orientation :|left|))
      (setf generation-descriptors (reverse! generation-descriptors)))
    ; Determine the breadth and depth of each generation
    (local (local-method collect-node-size (parent hash child depth)
            (ignore parent hash depth)
            (unless (sheet-withdrawn? child)
              (let ((descr (find-element generation-descriptors
                                       (lambda (gd)
                                         (equal (generation-generation gd) (node-generation child)))))))
              (inc! (generation-size descr))
              (inc! (generation-breadth descr) (breadthfun child))
              (max! (generation-depth descr) (depthfun child)))))
    (traverse collect-node-size ignore)
    ; Determine max-breadth and starting-depth
    (let ((depth-so-far start-depth)) (declare (dylan-type depth-so-far <integer>)))
    (loop for descr in generation-descriptors do
      (let ((gen-breadth (generation-breadth descr))))
      (when (or (not broadest-gen-descr) (> gen-breadth max-gen-breadth))
        (setf max-gen-breadth gen-breadth)
        (setf broadest-gen-descr descr))
      (setf (generation-start-depth descr) depth-so-far)
      (inc! depth-so-far (+ inter-generation (generation-depth descr))))
    (funcall ; Determine breadth-spacing
    inc! max-gen-breadth (* intra-generation (generation-size broadest-gen-descr)))
    (loop for descr in generation-descriptors do
      (let ((excess (floor/ (- max-gen-breadth (generation-breadth descr))
                          (max (generation-size descr) 1)))))
      (setf (generation-inner-breadth-separation descr) excess)
      (setf (generation-edge-breadth-separation descr) (floor/ excess 2)))
    (local (local-method place-node (parent hash child depth)
            (ignore parent hash depth)
            (unless (sheet-withdrawn? child)
              (let ((descr (find-element generation-descriptors
                                       (lambda (gd)
                                         (equal (generation-generation gd) (node-generation child)))))))
              (inc! (generation-breadth-so-far descr)
                   (cond ((generation-touched? descr)
                     (generation-inner-breadth-separation descr))
                   (t
                     (setf (generation-touched? descr) t)
                     (generation-edge-breadth-separation descr))))
              (position-setter child
                              (generation-breadth-so-far descr)
                              (cond (center-nodes?
                                (+ (generation-start-depth descr)
                                (floor/ (- (generation-depth descr) (depthfun child)) 2)))
                              (t
                                (generation-start-depth descr))))
              (multiple-value-bind (left top right bottom) (sheet-edges child))
              (ignore left top)
              (max! width right)
              (max! height bottom)
              (inc! (generation-breadth-so-far descr) (breadthfun child)))))
    (traverse place-node ignore))
  (values width height))

(defmethod layout-graph-edges
    ((layout <dag-graph-layout>) &key (reuse-edges? nil)) (declare (dylan-results))
  (let ((graph (%control-pane layout))) (declare (dylan-type graph <graph-control-pane>)))
  (let ((orientation (graph-orientation graph))))
  (cond (reuse-edges?
    (let ((edges (%edges layout))) (declare (dylan-type edges <stretchy-object-vector>)))
    (loop for edge :: <graph-edge-pane> in edges do
      (let ((from-node (graph-edge-from-node edge))))
      (let ((to-node (graph-edge-to-node edge))))
      (multiple-value-bind (x1 y1 x2 y2) (edge-attachment-points from-node to-node orientation))
      (setf (%x1 edge) x1)
      (setf (%y1 edge) y1)
      (setf (%x2 edge) x2)
      (setf (%y2 edge) y2)))
  (t
    (let ((node-table (%node-table graph))) (declare (dylan-type node-table <object-table>)))
    (let ((root-nodes (tree-control-root-nodes graph))) (declare (dylan-type root-nodes <stretchy-object-vector>)))
    (let ((edge-class (or (graph-edge-class graph) <arrow-graph-edge>))))
    (let ((edge-initargs (graph-edge-initargs graph))))
    (let ((edge-function (graph-edge-generator graph))))
    (let ((edges (make <stretchy-vector>))) (declare (dylan-type edges <stretchy-object-vector>)))
    (unless (empty? root-nodes)
      (local (local-method do-children ((function <function>) node)
              (do function (node-children node)))
            (local-method create-edge (from-node hash to-node depth)
              (ignore hash depth)
              ; By definition, expanded nodes aren't withdrawn, so we
              ; do the more general test; we don't want to draw edges
              ; from unexpanded nodes to "shared" child nodes
              (when (and (and from-node (eq (node-state from-node) :|expanded|))
                    (not (sheet-withdrawn? to-node)))
                (multiple-value-bind (x1 y1 x2 y2) (edge-attachment-points from-node to-node orientation))
                (let ((object (and edge-function (edge-function (node-object from-node) (node-object to-node))))))
                (let ((edge (apply make edge-class
                          :x1 x1 :y1 y1 :x2 x2 :y2 y2
                          :from-node from-node :to-node to-node
                          :object object
                          edge-initargs))))
                (add! edges edge))))
      (traverse-graph root-nodes do-children node-table identity
                     create-edge create-edge))
    (setf (%edges layout) edges))))

; 'roots' is a sequence of the roots of the graph.
; 'child-mapper' is a function of two arguments, a function and an object
; over whose child objects the function should be applied.
; 'node-table' is a table that is used to record and detect when an object has
; already been included in the graph.
; 'key' is a function of one argument used to produce the hash table key.
; There is no 'test' function, since it is already captured in the hash table.
; 'new-node-function' is a function of four arguments (the parent object, the
; parent object's hash value, the child object, and "nothing").  Its return
; value will be stored as the hash value of the child object.
; 'old-node-function' is a function of four arguments (the parent object, the
; parent object's hash value, the child object, and the child object's hash
; value).  Its return value is ignored.
; 'max-depth' is the cutoff depth of the tree, or #f for no cutoff.
;--- Potential bug: the cutoff may fall short in that you may reach a certain
;--- node at the maximum depth, mark that node as seen and decline to descend
;--- into its children, then find that node again through a shorter path.  If
;--- you really want to fix this, write a breadth-first descent of the graph.
(defmethod traverse-graph
    ((roots <sequence>) (child-mapper <function>)
     (node-table <object-table>) (key <function>)
     (new-node-function <function>) (old-node-function <function>)
     &key (max-depth (false-or <integer>) nil)) (declare (dylan-results))
  (remove-all-keys! node-table)
  (local (local-method traverse (parent-object parent-hashval object max-depth)
          (let ((object-hashval (new-node-function parent-object parent-hashval object nil))))
          (setf (gethash node-table (key object)) object-hashval)
          (when max-depth (dec! max-depth))
          (when (or (not max-depth) (>= max-depth 0))
            (local (local-method traverse1 (child-object)
                    (let ((child-key (key child-object))))
                    (multiple-value-bind (child-hashval found?) (gethash node-table child-key))
                    (cond (found?
                      (old-node-function object object-hashval child-object child-hashval))
                    (t
                      (traverse object object-hashval child-object max-depth)))))
            (child-mapper traverse1 object))))
  (do (lambda (root) (traverse nil nil root max-depth)) roots))
