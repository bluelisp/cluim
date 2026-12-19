;;; Module:       duim-gadgets-internals
;;; Synopsis:     DUIM gadgets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Tree controls

; The nodes in a tree control are layed out in a column (with indentation)
; Note that nodes are not modelled as sheets!
(defclass <tree-control>
    (<bordered-gadget-mixin>
     <scrolling-gadget-mixin>
     <action-gadget-mixin>
     <key-press-gadget-mixin>
     <popup-menu-gadget-mixin>
     <basic-choice-gadget>) ((dylan-slot
  sealed constant slot gadget-lines :: false-or (<integer>) = nil ,
    :init-keyword :lines) (dylan-slot
  sealed slot tree-control-roots :: <stretchy-object-vector> = make (<stretchy-vector>) ,
    :setter %roots-setter) (dylan-slot
  sealed slot tree-control-root-nodes :: <stretchy-object-vector> = make (<stretchy-vector>)) (dylan-slot
  ; How deep should the tree be initially?
  sealed slot tree-control-initial-depth :: <integer> = 0 ,
    :init-keyword :depth) (dylan-slot
  ; Takes an object, produces child objects
  sealed slot tree-control-children-generator :: <function> ,
    :required-init-keyword :children-generator) (dylan-slot
  ; Takes an object, returns #t iff there are any child objects
  sealed slot tree-control-children-predicate :: <function> = default-children-predicate ,
    :init-keyword :children-predicate) (dylan-slot
  ; Takes an object, produces two icons -- a normal and a selected icon
  sealed constant slot tree-control-icon-function :: false-or (<function>) = nil ,
    :init-keyword :icon-function) (dylan-slot
  ; Compressed tree control flag word
  sealed slot tree-control-flags :: <integer> = $initial-tree-control-flags) (dylan-slot
  ; Callback for node-state changed
  sealed slot tree-node-state-changed-callback :: <callback-type> = nil ,
    :init-keyword :node-state-changed-callback)) (declare (dylan-modifiers open abstract)))

; Bits 0..2 are some basic boolean flags
(defconstant %tree_show_edges #o01 (declare (dylan-type %tree_show_edges <integer>)))
(defconstant %tree_show_root_edges #o02 (declare (dylan-type %tree_show_root_edges <integer>)))
(defconstant %tree_show_buttons #o04 (declare (dylan-type %tree_show_buttons <integer>)))

(defconstant $initial-tree-control-flags (logior %tree_show_edges %tree_show_root_edges %tree_show_buttons) (declare (dylan-type $initial-tree-control-flags <integer>)))

(defmethod initialize
    ((tree <tree-control>)
     &key (roots (vector)) (show-edges? t) (show-root-edges? t) (show-buttons? t))
  (next-method)
  (let ((bits (logior (cond (show-edges? %tree_show_edges) (t 0))
                    (cond (show-root-edges? %tree_show_root_edges) (t 0))
                    (cond (show-buttons? %tree_show_buttons) (t 0))))))
  (setf (tree-control-flags tree) bits)
  (setf (%roots tree) (as <stretchy-vector> roots))
  (setf (%items tree) (make <stretchy-vector>)))


(defmethod tree-control-show-edges?
    ((tree <tree-control>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (show-edges? <boolean>)))
  (equal (logand (tree-control-flags tree) %tree_show_edges) %tree_show_edges))

(defmethod tree-control-show-edges?-setter
    ((show-edges? <boolean>) (tree <tree-control>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (show-edges? <boolean>)))
  (setf (tree-control-flags tree)
    (logior (logand (tree-control-flags tree) (lognot %tree_show_edges))
              (cond (show-edges? %tree_show_edges) (t 0))))
  show-edges?)

(defmethod tree-control-show-root-edges?
    ((tree <tree-control>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (show-root-edges? <boolean>)))
  (equal (logand (tree-control-flags tree) %tree_show_root_edges) %tree_show_root_edges))

(defmethod tree-control-show-root-edges?-setter
    ((show-root-edges? <boolean>) (tree <tree-control>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (show-root-edges? <boolean>)))
  (setf (tree-control-flags tree)
    (logior (logand (tree-control-flags tree) (lognot %tree_show_root_edges))
              (cond (show-root-edges? %tree_show_root_edges) (t 0))))
  show-root-edges?)

(defmethod tree-control-show-buttons?
    ((tree <tree-control>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (show-buttons? <boolean>)))
  (equal (logand (tree-control-flags tree) %tree_show_buttons) %tree_show_buttons))

(defmethod tree-control-show-buttons?-setter
    ((show-buttons? <boolean>) (tree <tree-control>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (show-buttons? <boolean>)))
  (setf (tree-control-flags tree)
    (logior (logand (tree-control-flags tree) (lognot %tree_show_buttons))
              (cond (show-buttons? %tree_show_buttons) (t 0))))
  show-buttons?)


; #f means that no items have ever been added to the node
(defconstant <node-state> (one-of :|expanded| :|contracted| nil))

(defclass <tree-node> (<item>) ((dylan-slot
  sealed constant slot node-object = nil ,
    :init-keyword :object) (dylan-slot
  sealed slot node-parents :: <sequence> = make (<stretchy-vector>) ,
    :init-keyword :node-parents) (dylan-slot
  sealed slot node-children :: <sequence> = make (<stretchy-vector>) ,
    :init-keyword :node-children ,
    :setter %node-children-setter) (dylan-slot
  sealed slot node-state :: <node-state> = nil) (dylan-slot
  sealed slot node-generation :: <integer> = 0 ,
    :init-keyword :generation)) (declare (dylan-modifiers open abstract)))

(define-protocol <<tree-control>>
  getter (tree-control-roots
    tree :: <tree-control>) (=> roots :: <sequence>)
  setter (tree-control-roots-setter
    roots :: <sequence> tree :: <tree-control>)
 (=> roots :: <sequence>)
  getter (tree-control-root-nodes
    tree :: <tree-control>) (=> nodes :: (false-or <sequence>))
  setter (tree-control-root-nodes-setter
    nodes :: (false-or <sequence>) tree :: <tree-control>)
 (=> nodes :: (false-or <sequence>))
  function (note-tree-control-roots-changed
    tree :: <tree-control> &key value) (=>)
  getter (tree-control-expanded-objects
    tree :: <tree-control>)
 (=> objects :: <sequence> depth :: <integer>)
  setter (tree-control-expanded-objects-setter
    objects :: <sequence> tree :: <tree-control> &key depth)
 (=> objects :: <sequence>)
  getter (tree-control-expanded-object-count
    tree :: <tree-control>)
 (=> count :: <integer> depth :: <integer>)
  function (make-node tree-control object &key &allow-other-keys) (=> node)
  function (find-node tree-control object &key &allow-other-keys) (=> node)
  function (add-node tree-control parent node &key after setting-roots?) (=>)
  function (remove-node tree-control node) (=>)
  function (expand-node tree-control node) (=>)
  function (contract-node tree-control node) (=>)
  function (do-make-node tree-control node-class &key &allow-other-keys) (=> node)
  function (do-find-node tree-control object &key &allow-other-keys) (=> node)
  function (do-add-node tree-control parent node &key after) (=>)
  function (do-add-nodes tree-control parent nodes :: <sequence> &key after) (=>)
  function (do-remove-node tree-control node) (=>)
  function (do-expand-node tree-control node) (=>)
  function (do-contract-node tree-control node) (=>)
  ; Node state changed notification callback
  getter (tree-node-state-changed-callback
    tree :: <tree-control>) (=> callback :: <callback-type>)
  setter (tree-node-state-changed-callback-setter
    callback :: <callback-type> tree :: <tree-control>)
 (=> callback :: <callback-type>))

(define-protocol <<tree-node>>
  getter (node-object
    node :: <tree-node>) (=> object)
  getter (node-parents
    node :: <tree-node>) (=> parents :: <sequence>)
  setter (node-parents-setter
    parents :: <sequence> node :: <tree-node>) (=> parents :: <sequence>)
  getter (node-children
    node :: <tree-node>) (=> children :: <sequence>)
  setter (node-children-setter
    children :: <sequence> node :: <tree-node>) (=> children :: <sequence>)
  getter (node-label
    node :: <tree-node>) (=> label :: (false-or <string>))
  setter (node-label-setter
    label :: (false-or <string>) node :: <tree-node>) (=> label :: (false-or <string>))
  getter (node-icon
    node :: <tree-node>) (=> icon :: (false-or <image>))
  setter (node-icon-setter
    icon :: (false-or <image>) node :: <tree-node>) (=> icon :: (false-or <image>)))


; For convenience...
(defmethod item-object
    ((node <tree-node>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results object))
  (node-object node))


(defun default-children-predicate (node) (declare (dylan-results (true? <boolean>)))
  (ignore node)
  t)

(defmethod tree-control-roots-setter
    ((roots <sequence>) (tree <tree-control>))
 (declare (dylan-results (roots <sequence>)))
  (let ((value (gadget-value tree))))
  (setf (%roots tree) (as <stretchy-vector> roots))
  (note-tree-control-roots-changed tree :value value)
  roots)

(defmethod note-tree-control-roots-changed
     ((tree <tree-control>) &key (value $unsupplied)) (declare (dylan-results))
  (ignore value)
  (setf (size (funcall ; The back end needs to fill these in...
  gadget-items tree)) 0)
  (setf (size (tree-control-root-nodes tree)) 0))

(defmethod gadget-items-setter
    ((items <sequence>) (gadget <tree-control>))
 (declare (dylan-results (items <sequence>)))
  (error "Use 'tree-control-roots-setter' to set the items of a tree control")
  items)


;/ Gadget state

(defmethod update-gadget
    ((tree <tree-control>)) (declare (dylan-results))
  (let ((state (gadget-state tree))))
  (setf (tree-control-roots tree) (vector))
  (setf (gadget-state tree) state))

(defmethod tree-control-expanded-objects
    ((tree <tree-control>))
 (declare (dylan-results (objects <stretchy-vector>) (depth <integer>)))
  (let ((objects (make <stretchy-vector>))) (declare (dylan-type objects <stretchy-object-vector>)))
  (let ((depth 0)) (declare (dylan-type depth <integer>)))
  (local (local-method walk-nodes ((node <tree-node>)) (declare (dylan-results))
          (when (eq (node-state node) :|expanded|)
            (add! objects (node-object node))
            (max! depth (node-generation node))
            (do walk-nodes (node-children node)))))
  (do walk-nodes (tree-control-root-nodes tree))
  (values objects depth))

(defmethod tree-control-expanded-objects-setter
    ((objects <sequence>) (tree <tree-control>) &key (depth 1))
 (declare (dylan-results (objects <sequence>)))
  (local (local-method expand-one ((node <tree-node>)) (declare (dylan-results))
          (when (member? (node-object node) objects :test (gadget-test tree))
            (expand-node tree node)
            (when (<= (node-generation node) depth)
              (do expand-one (node-children node))))))
  (do expand-one (tree-control-root-nodes tree))
  objects)

(defmethod tree-control-expanded-object-count
    ((tree <tree-control>))
 (declare (dylan-results (count <integer>) (depth <integer>)))
  (let ((count 0)) (declare (dylan-type count <integer>)))
  (let ((depth 0)) (declare (dylan-type depth <integer>)))
  (local (local-method walk-nodes ((node <tree-node>)) (declare (dylan-results))
          (when (eq (node-state node) :|expanded|)
            (inc! count 1)
            (max! depth (node-generation node))
            (do walk-nodes (node-children node)))))
  (do walk-nodes (tree-control-root-nodes tree))
  (values count depth))


(defclass <tree-control-state> (<value-gadget-state>) ((dylan-slot
  sealed constant slot %state-roots :: <sequence> ,
    :required-init-keyword :roots) (dylan-slot
  sealed constant slot %state-expanded-objects :: <sequence> ,
    :required-init-keyword :expanded-objects) (dylan-slot
  sealed constant slot %state-expanded-depth :: <integer> ,
    :required-init-keyword :expanded-depth)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<tree-control-state>))
(define-domain initialize sealed <tree-control-state>)

(defmethod gadget-state
    ((tree <tree-control>)) (declare (dylan-results (state <tree-control-state>)))
  (multiple-value-bind (objects depth) (tree-control-expanded-objects tree))
  (make <tree-control-state>
       :value (gadget-value tree)
       :roots (tree-control-roots tree)
       :expanded-objects objects
       :expanded-depth depth))

(defmethod gadget-state-setter
    ((state <tree-control-state>) (tree <tree-control>))
 (declare (dylan-results (state <tree-control-state>)))
  (with-busy-cursor tree
    (setf (tree-control-roots tree) (%state-roots state))
    (setf (tree-control-expanded-objects tree :depth (%state-expanded-depth state))
      (%state-expanded-objects state))
    (next-method)))


;/ Tree controls nodes

(defmethod make-node
    ((tree <tree-control>) object &rest initargs &key) (declare (dylan-modifiers sealed))
 (declare (dylan-results (node <tree-node>)))
  (apply do-make-node tree <tree-node> :object object initargs))

(defmethod find-node
    ((tree <tree-control>) object &key :node parent-node) (declare (dylan-modifiers sealed))
 (declare (dylan-results (node (false-or <tree-node>))))
  (do-find-node tree object :node parent-node))

; AFTER indicates which root to place the new root after
(defmethod add-node
    ((tree <tree-control>) (parent <tree-control>) (node <tree-node>)
     &key after setting-roots?) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((roots (tree-control-roots tree))))
  (let ((root-nodes (tree-control-root-nodes tree))))
  (setf (node-generation node) 0)
  (setf (node-parents node) (vector))
  (add! (gadget-items tree) (node-object node))
  (do-add-node tree parent node :after after)
  (let ((index (and after (position root-nodes after)))))
  ; Insert the new node into the set of roots
  (unless setting-roots?        (funcall ;--- I'm ashamed...
    insert-at! roots (node-object node) (or index :|end|)))
  (insert-at! root-nodes node (or index :|end|)))

; AFTER indicates which of NODE's children to place the new node after
(defmethod add-node
    ((tree <tree-control>) (parent <tree-node>) (node <tree-node>)
     &key after setting-roots?) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore setting-roots?)
  (let ((children (node-children parent))))
  (setf (node-generation node) (+ (node-generation parent) 1))
  (setf (node-parents node) (make <stretchy-vector> :size 1 :fill parent))
  (add! (gadget-items tree) (node-object node))
  (do-add-node tree parent node :after after)
  (let ((index (and after (position children after)))))
  (insert-at! children node (or index :|end|))
  (setf (node-state parent) (or (node-state parent) :|contracted|)))

(defmethod remove-node
    ((tree <tree-control>) (node <tree-node>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((roots (tree-control-roots tree))))
  (let ((root-nodes (tree-control-root-nodes tree))))
  (remove! (gadget-items tree) (node-object node))
  (remove! roots (node-object node))        (funcall ; just in case...
  remove! root-nodes node)
  (do-remove-node tree node))

(defmethod node-children-setter
    ((children <sequence>) (node <tree-node>))
 (declare (dylan-results (children <sequence>)))
  (setf (node-state node) nil)
  (setf (%node-children node) (as <stretchy-vector> children)))

(defmethod expand-node
    ((tree <tree-control>) (node <tree-node>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (unless (node-state node)
    (with-busy-cursor tree
      ; If no items have ever been added, do it now
      (let ((children-predicate (tree-control-children-predicate tree))))
      (when (children-predicate (node-object node))
        (let ((children-generator (tree-control-children-generator tree))))
        (let ((objects (children-generator (node-object node)))))
        (let ((nodes (map-as <simple-vector>
                           (lambda (object) (make-node tree object)) objects))))
        (do-add-nodes tree node nodes))
      (setf (node-state node) :|contracted|)))
  (when (eq (node-state node) :|contracted|)
    (setf (node-state node) :|expanded|)
    (do-expand-node tree node)))

(defmethod contract-node
    ((tree <tree-control>) (node <tree-node>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (when (eq (node-state node) :|expanded|)
    (setf (node-state node) :|contracted|)
    (do-contract-node tree node)))

(defmethod ensure-node-visible
    ((tree <tree-control>) (node <tree-node>)) (declare (dylan-results))
  ; The back-end is expected to fill this in
  nil)


;/ Node state changed callback

(defmethod execute-node-state-changed-callback
    ((tree <tree-control>) client id (node <tree-node>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore client id)
  (let ((callback (tree-node-state-changed-callback tree))))
  (cond (callback
    (execute-callback tree callback tree node))
  (t
    (do-execute-node-state-changed-callback tree client id node))))

(defmethod do-execute-node-state-changed-callback
    ((tree <tree-control>) client id (node <tree-node>)) (declare (dylan-results))
  (ignore client id node)
  nil)

(defclass <node-state-changed-gadget-event> (<gadget-event>) ((dylan-slot
  sealed constant slot event-tree-node ,
    :required-init-keyword :node)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<node-state-changed-gadget-event>))
(define-domain initialize sealed <node-state-changed-gadget-event>)

(defmethod handle-event
    ((tree <tree-control>) (event <node-state-changed-gadget-event>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (execute-node-state-changed-callback
    tree (gadget-client tree) (gadget-id tree) (event-tree-node event)))

(defun distribute-node-state-changed-callback
    ((tree <tree-control>) (node <tree-node>)) (declare (dylan-results))
  (distribute-event (port tree)
                   (make <node-state-changed-gadget-event>
                        :gadget tree
                        :node node)))
