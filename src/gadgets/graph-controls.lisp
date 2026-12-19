;;; Module:       duim-gadgets-internals
;;; Synopsis:     DUIM gadgets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Graph controls

(defconstant <graph-orientation> (one-of :|horizontal| :|vertical| :|up| :|down| :|left| :|right|))

; The nodes in a tree control are layed out in a genuine graph
; Note that nodes and edges are not modelled as sheets in the front end!
;--- In a perfect world, <tree-control> would be a subclass of <graph-control>
(defclass <graph-control> (<tree-control>) ((dylan-slot
  ; Various user-settable properties
  sealed constant slot graph-edge-class :: false-or (subclass (<graph-edge>)) = nil ,
    :init-keyword :edge-class) (dylan-slot
  sealed constant slot graph-edge-initargs :: <sequence> = #[] ,
    :init-keyword :edge-initargs) (dylan-slot
  sealed constant slot graph-edge-generator :: false-or (<function>) = nil ,
    :init-keyword :edge-generator) (dylan-slot
  sealed constant slot graph-orientation :: <graph-orientation> = :|horizontal| ,
    :init-keyword :orientation) (dylan-slot
  sealed constant slot graph-center-nodes? :: <boolean> = nil ,
    :init-keyword :center-nodes?) (dylan-slot
  sealed constant slot graph-inter-generation-spacing :: <integer> = 20 ,
    :init-keyword :inter-generation-spacing) (dylan-slot
  sealed constant slot graph-intra-generation-spacing :: <integer> = 8 ,
    :init-keyword :intra-generation-spacing)) (declare (dylan-modifiers open abstract)))


; Nodes within a graph control
;--- In a perfect world, <tree-node> would be a subclass of <graph-node>
(defclass <graph-node> (<tree-node>) () (declare (dylan-modifiers open abstract)))

(define-protocol <<graph-node>> <<tree-node>>
  getter (node-x
    node :: <tree-node>) (=> x :: <integer>)
  getter (node-x-setter
    x :: <integer> node :: <tree-node>) (=> x :: <integer>)
  getter (node-y
    node :: <tree-node>) (=> y :: <integer>)
  getter (node-y-setter
    y :: <integer> node :: <tree-node>) (=> y :: <integer>))

(defmethod make-node
    ((graph <graph-control>) object &rest initargs &key) (declare (dylan-modifiers sealed))
 (declare (dylan-results (node <graph-node>)))
  (apply do-make-node graph <graph-node> :object object initargs))

(defmethod find-node
    ((graph <graph-control>) object &key :node parent-node) (declare (dylan-modifiers sealed))
 (declare (dylan-results (node (false-or <graph-node>))))
  (do-find-node graph object :node parent-node))


; Edges within a graph control
(defclass <graph-edge> (<object>) ((dylan-slot
  sealed constant slot graph-edge-from-node :: <graph-node> ,
    :required-init-keyword :from-node) (dylan-slot
  sealed constant slot graph-edge-to-node :: <graph-node> ,
    :required-init-keyword :to-node) (dylan-slot
  sealed constant slot graph-edge-object :: <object> = nil ,
    :init-keyword :object)) (declare (dylan-modifiers open abstract primary)))

(define-protocol <<graph-edge>>
  getter (draw-edges
    edge :: <graph-edge> medium :: <abstract-medium> region :: <region>) (=>))
