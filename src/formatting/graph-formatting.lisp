;;; Module:       DUIM-formatting-internals
;;; Synopsis:     DUIM formatted output
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Graph formatting

; The basic graph output record class
(defclass <basic-graph-record> (<sequence-record>) ((dylan-slot
  ; The output records corresponding to the root nodes
  sealed slot graph-root-nodes :: <sequence> = #[] ,
    :init-keyword :root-nodes) (dylan-slot
  sealed slot graph-node-table :: false-or (<table>) = nil ,
    :init-keyword :node-table) (dylan-slot
  ; Stores things like :ORIENTATION, :MERGE-DUPLICATES?, etc.
  sealed slot graph-properties :: <sequence> = #[] ,
    :init-keyword :properties) (dylan-slot
  ; A few things to make this act like a tree control...
  sealed slot tree-control-children-generator :: <function> ,
    :required-init-keyword :children-generator) (dylan-slot
  sealed slot tree-control-children-predicate :: false-or (<function>) ,
    :required-init-keyword :children-predicate)) (declare (dylan-modifiers open abstract)))

; Skip the 'update-region-for-new-child', because we're going to do
; layout and 'recompute-region' right away
(defmethod note-child-added
    ((record <basic-graph-record>) (child <output-record>)) (declare (dylan-results))
  (note-child-added-1 record child))

; Recover the hash table during incremental redisplay
(defmethod match-output-records
    ((record <basic-graph-record>) &key node-table &allow-other-keys) (declare (dylan-results (true? <boolean>)))
  (block
    (next-method)
  (dylan-afterwards
    (when node-table
      (setf (graph-node-table record) node-table)))))


; The basic graph node output record class
;--- Should we store the in and out edges for each node?
(defclass <graph-node-record> (<sequence-record>) ((dylan-slot
  ; The output records corresponding to this node's parents and children
  sealed slot node-parents :: <sequence> = #[] ,
    :init-keyword :node-parents) (dylan-slot
  sealed slot node-children :: <sequence> = #[] ,
    :init-keyword :node-children) (dylan-slot
  sealed slot node-object ,
    :required-init-keyword :object) (dylan-slot
  sealed slot node-generation :: <integer> = 0 ,
    :init-keyword :generation)) (declare (dylan-modifiers sealed)))

(defmethod graph-node? (object) (declare (dylan-results (true? <boolean>))) nil)
(defmethod graph-node? ((object <graph-node-record>)) (declare (dylan-results (true? <boolean>))) t)

(defmethod initialize ((node <graph-node-record>) &key key test)
  (ignore key test)
  (next-method))

(define-output-record-constructor <graph-node-record>
    &key parent , sheet , region , transform ,
          :node-children children , :node-parents parents , object , key , test
  :parent parent , :sheet sheet ,
  :region region , :transform transform ,
  :node-children children , :node-parents parents , :object object
end)

(defmethod graph-node-x ((node <graph-node-record>)) (declare (dylan-results x))
  (multiple-value-bind (x y) (sheet-position node))
  (ignore y)
  x)

(defmethod graph-node-x-setter (new-x (node <graph-node-record>)) (declare (dylan-results x))
  (multiple-value-bind (x y) (sheet-position node))
  (ignore x)
  (%set-sheet-position node new-x y))

(defmethod graph-node-y ((node <graph-node-record>)) (declare (dylan-results y))
  (multiple-value-bind (x y) (sheet-position node))
  (ignore x)
  y)

(defmethod graph-node-y-setter (new-y (node <graph-node-record>)) (declare (dylan-results y))
  (multiple-value-bind (x y) (sheet-position node))
  (ignore y)
  (%set-sheet-position node x new-y))

; Graph node output records match if their objects match
(defmethod match-output-records
    ((record <graph-node-record>)
     &key object (key identity) (test ==) &allow-other-keys) (declare (dylan-results (true? <boolean>)))
  (when (or (and (not object) (not (node-object record)))
        (test (key object) (key (node-object record))))
    (setf (size (node-children record)) 0)
    t))


; The basic graph edge output record class
(defclass <graph-edge-record> (<basic-leaf-record>) ((dylan-slot
  sealed slot graph-edge-from-node :: <graph-node-record> ,
    :required-init-keyword :from-node) (dylan-slot
  sealed slot graph-edge-to-node :: <graph-node-record> ,
    :required-init-keyword :to-node) (dylan-slot
  sealed slot %x1 :: <integer> ,
    :required-init-keyword :x1) (dylan-slot
  sealed slot %y1 :: <integer> ,
    :required-init-keyword :y1) (dylan-slot
  sealed slot %x2 :: <integer> ,
    :required-init-keyword :x2) (dylan-slot
  sealed slot %y2 :: <integer> ,
    :required-init-keyword :y2)) (declare (dylan-modifiers open abstract)))

(defmethod match-output-records
    ((record <graph-edge-record>)
     &key from-node to-node &allow-other-keys) (declare (dylan-results (true? <boolean>)))
  (and (eq (graph-edge-from-node node) from-node)
  (eq (graph-edge-to-node node) to-node)))

(defclass <line-graph-edge> (<graph-edge-record>) () (declare (dylan-modifiers sealed)))

(defmethod handle-repaint
    ((record <line-graph-edge>) (region <region>) (medium <medium>)) (declare (dylan-results))
  (ignore region)
  (with-record-medium-state medium record
    (draw-line medium (%x1 record) (%y1 record) (%x2 record) (%y2 record))))

(defclass <arrow-graph-edge> (<graph-edge-record>) ((dylan-slot
  sealed slot %from-head? = nil , :init-keyword :from-head?) (dylan-slot
  sealed slot %to-head? = nil , :init-keyword :to-head?)) (declare (dylan-modifiers sealed)))

(defmethod handle-repaint
    ((record <arrow-graph-edge>) (region <region>) (medium <medium>)) (declare (dylan-results))
  (ignore region)
  (with-record-medium-state medium record
    (draw-arrow medium (%x1 record) (%y1 record) (%x2 record) (%y2 record)
               :from-head? (%from-head? record) :to-head? (%to-head? record))))

(defmethod edge-attachment-points
    ((parent <graph-node-record>) (child <graph-node-record>) orientation)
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


;/ Useful macros

(define-macro with-node-breadth-and-depth-functions
  (dylan-brace (with-node-breadth-and-depth-functions
       (equal (values ? breadthfun:name ? depthfun:name
         ? breadth-start-setter:name ? depth-start-setter:name
         ? depth-incrementor:name ? depth-startfun:name) ?) orientation:expression
      ? : body))
    => (dylan-brace let (equal node-bottom
          (lambda (node) (+ (graph-node-y node) (box-height node))))
         let (equal node-bottom-setter
          (lambda (b node) (setf (graph-node-y node) (- b (box-height node)))))
         let (equal node-right
          (lambda (node) (+ (graph-node-x node) (box-width node))))
         let (equal node-right-setter
          (lambda (r node) (setf (graph-node-x node) (- r (box-width node)))))
         (equal (let ? breadthfun ? depthfun
              ? breadth-start-setter ? depth-start-setter ? depth-startfun)
           (dylan-select ? orientation
               :|vertical| , :|down| , :|up| =>
                 (values box-width box-height
                        graph-node-x-setter
                        (cond ((values ? (eq orientation :|up|)) node-bottom-setter) (t graph-node-y-setter))
                        (cond ((values ? (eq orientation :|up|)) node-bottom) (t graph-node-y)))
               :|horizontal| , :|right| , :|left| =>
                 (values box-height box-width
                        graph-node-y-setter
                        (cond ((values ? (eq orientation :|left|)) node-right-setter) (t graph-node-x-setter))
                        (cond ((values ? (eq orientation :|left|)) node-right) (t graph-node-x)))))
         let ? (equal depth-incrementor
           (dylan-select ? orientation
               :|vertical| , :|down| , :|horizontal| , :|right| => +
               :|up| , :|left| => -))
         ? body))


;/ Tree graphs

(defclass <tree-graph-record> (<basic-graph-record>) () (declare (dylan-modifiers sealed)))

(defmethod generate-graph-nodes
    ((graph <tree-graph-record>) (sheet <output-recording-mixin>) (roots <sequence>)
     (object-printer <function>) (children-generator <function>)
     &key (key identity) (test ==)) (declare (dylan-results))
  (let ((properties (graph-properties graph))))
  (let ((cutoff-depth (get-property properties :cutoff-depth))))
  (local (local-method format-node (object &key (depth 1))
          (block return
            (when (and cutoff-depth (> depth cutoff-depth))
              (return))
            (let ((children (make <stretchy-vector>))) (declare (dylan-type children <stretchy-object-vector>)))
            (loop for child in children-generator (object) do
              (let ((node (format-node child :depth (+ depth 1)))))
              (when (and node (not (member? node children)))
                (funcall ; Don't add the same node to the children more than
                ; once, which can come up during redisplay
                add! children node)))
            (let ((this-node (with-caret-position-saved sheet
                  (do-with-new-output-record-1
                    sheet (lambda (record) (object-printer object sheet))
                     <graph-node-record> <graph-node-record>-constructor nil
                     :object object
                     :node-children children
                     :key key :test test)))))
            (let ((parents (vector this-node))))
            (loop for child in children do
              (setf (node-parents child) parents))
            this-node)))
  (setf (graph-root-nodes graph) (map-as <stretchy-vector> format-node roots)))

;--- If anyone desired, it would be extremely easy to add an option which said
;--- which way the kids ran - e.g. left-to-right or right-to-left in the case
;--- of vertical graphs.  Just change the one remaining "+" to funcalling
;--- a new breadth-incrementor function.  - jga 25 Nov 94
(defmethod layout-graph-nodes
    ((graph <tree-graph-record>) (sheet <output-recording-mixin>)) (declare (dylan-results))
  (let ((root-nodes (graph-root-nodes graph))))
  (let ((properties (graph-properties graph))))
  (let ((orientation (get-property properties :orientation))))
  (let ((inter-generation (get-property properties :inter-generation-separation))))
  (let ((intra-generation (get-property properties :intra-generation-separation))))
  (let ((most-negative-depth 0)))
  (let ((start-breadth 0)))
  (with-node-breadth-and-depth-functions
     (equal (values breadthfun depthfun
       breadth-start-setter depth-start-setter
       depth-incrementor depth-startfun) orientation)
    (local (local-method layout-graph (root start-depth start-breadth tallest-sibling)
            (let ((children (node-children root))))
            (let ((breadth start-breadth)))
            (let ((root-breadth (breadthfun root))))
            (let ((breadth-margin (floor/ intra-generation 2))))
            (let ((tallest-child 0)))
            (loop for child in children do
              (max! tallest-child (depthfun child)))
            (loop for child in children do
              (inc! breadth breadth-margin)
              (let ((child-breadth (layout-graph child
                               (depth-incrementor start-depth tallest-sibling inter-generation)
                               breadth
                               tallest-child))))
              (inc! breadth child-breadth)
              (inc! breadth breadth-margin))
            (let ((total-child-breadth (- breadth start-breadth))))
            (let ((my-breadth (+ start-breadth (floor/ (max 0 (- total-child-breadth root-breadth)) 2)))))
            (depth-start-setter start-depth root)
            (breadth-start-setter my-breadth root)
            (when (empty? children)
              (min! most-negative-depth
                   (depth-incrementor start-depth tallest-sibling)))
            (funcall ; Returns the breadth of the graph as a result
            max total-child-breadth root-breadth)))
    (loop for root-node in root-nodes do
      (inc! start-breadth
           (layout-graph root-node 0 start-breadth (depthfun root-node))))
    ; For up and right, we've laid out into negative coordinates.  Correct this.
    (when (negative? most-negative-depth)
      (do-sheet-children (lambda (node)
                          (depth-start-setter (- (depth-startfun node) most-negative-depth) node)) graph))))

(defmethod layout-graph-edges
    ((graph <tree-graph-record>) (sheet <output-recording-mixin>)
     &key (edge-class <line-graph-edge>) (edge-initargs (vector))) (declare (dylan-results))
  (let ((root-nodes (graph-root-nodes graph))))
  (let ((properties (graph-properties graph))))
  (let ((orientation (get-property properties :orientation))))
  (let ((medium-state (sheet-medium-state sheet))))
  (let ((medium (sheet-medium sheet))))
  (with-identity-transform medium
    (with-output-recording-options sheet :draw? nil :record? t
      (with-new-output-record (equal record sheet)
                              :record-class <sequence-record>
                              :parent graph
        (local (local-method make-edges (parent)
                (loop for child in node-children (parent) do
                  (unless (empty? (node-children child))
                    (make-edges child))
                  (multiple-value-bind (x1 y1 x2 y2) (edge-attachment-points parent child orientation))
                  (let ((transform (make <mutable-translation-transform> :tx x1 :ty y1))))
                  (let ((region (make-bounding-box 0 0 (- x2 x1) (- y2 y1)))))
                  (let ((edge (apply make edge-class
                                   :region region :transform transform
                                   :x1 0 :y1 0 :x2 (- x2 x1) :y2 (- y2 y1)
                                   :from-node parent :to-node child
                                   :medium-state medium-state
                                   edge-initargs))))
                  (add-child record edge))))
        (loop for root-node in root-nodes do
          (make-edges root-node))))))


;/ Directed graphs, both acyclic and cyclic

(defclass <dag-graph-record> (<basic-graph-record>) ((dylan-slot
  sealed slot %n-generations :: <integer> = 0)) (declare (dylan-modifiers sealed)))

(defmethod generate-graph-nodes
    ((graph <dag-graph-record>) (sheet <output-recording-mixin>) (roots <sequence>)
     (object-printer <function>) (children-generator <function>)
     &key (key identity) (test ==)) (declare (dylan-results))
  (let ((properties (graph-properties graph))))
  (let ((cutoff-depth (get-property properties :cutoff-depth))))
  (let ((node-table (graph-node-table graph))))
  (let ((root-nodes (make <stretchy-vector>))) (declare (dylan-type root-nodes <stretchy-object-vector>)))
  (local (local-method do-children (function node)
          (do function (children-generator node)))
        (local-method new-node-function (parent-object parent-record child-object nothing)
          (ignore nothing)
          (let ((child-record (with-caret-position-saved sheet
                (do-with-new-output-record-1
                  sheet (lambda (record) (object-printer child-object sheet))
                   <graph-node-record> <graph-node-record>-constructor nil
                   :object child-object
                   :node-children (make <stretchy-vector>)
                   :node-parents (make <stretchy-vector>)
                   :key key :test test)))))
          ; This guarantees that the next phase will have at least one
          ; node from which to start.  Otherwise the entire graph gets
          ; lost.  If the first node isn't really a root, it will be
          ; deleted from the set of roots when the cycle is detected.
          (when (empty? root-nodes)
            (add! root-nodes child-record))
          (old-node-function parent-object parent-record child-object child-record))
        (local-method old-node-function (parent-object parent-record child-object child-record)
          (ignore parent-object child-object)
          (let ((old-generation (node-generation child-record))))
          (funcall ; Set the generation of this node to 1 greater than the parent,
          ; and keep track of the highest generation encountered.
          max! (%n-generations graph)
               (max! (node-generation child-record)
                    (cond (parent-record (+ (node-generation parent-record) 1)) (t 0))))
          ; If the child-record got its generation adjusted, then we must
          ; adjust the generation-number of already-processed children,
          ; and their children, etc.
          (unless (eq (node-generation child-record) old-generation)
            (increment-generation child-record))
          ; Preserve the ordering of the nodes
          (when parent-record
            (unless (member? parent-record (node-parents child-record))
              (add! (node-parents child-record) parent-record))
            (unless (member? child-record (node-children parent-record))
              (add! (node-children parent-record) child-record)))
          child-record)
        (local-method increment-generation (record)
          (let ((new-generation (+ (node-generation record) 1))))
          (loop for child in node-children (record) do
            ; Remember which generation the child belonged to.
            (let ((old-generation (node-generation child))))
            (max! (%n-generations graph)
                 (max! (node-generation child) new-generation))
            ; If it has changed, fix up the next generation recursively.
            (unless (>= (node-generation child) old-generation)
              (increment-generation child)))))
  (traverse-graph roots do-children node-table key
                 new-node-function old-node-function :max-depth cutoff-depth)
  (do (lambda (node)
       (when (and (graph-node? node)
             (empty? (node-parents node)))
         (add-new! root-nodes node)))
     node-table)
  (setf (graph-root-nodes graph) root-nodes))

(defclass <generation-descriptor> (<object>) ((dylan-slot
  sealed slot generation-generation :: <integer> = 0 ,        ; generation number
    :init-keyword :generation) (dylan-slot
  sealed slot generation-breadth :: <integer> = 0) (dylan-slot        ; sum of breadth of all nodes in this generation
  sealed slot generation-depth :: <integer> = 0) (dylan-slot        ; maximum depth of any node in this generation
  sealed slot generation-start-depth :: <integer> = 0 ,        ; starting depth position for this generation
    :init-keyword :start-depth) (dylan-slot
  sealed slot generation-size :: <integer> = 0) (dylan-slot                ; number of nodes in this generation
  ; "Temporaries" used during placement
  sealed slot generation-breadth-so-far :: <integer> = 0 , ; running placement on the breadth axis
    :init-keyword :start-breadth) (dylan-slot
  sealed slot generation-inner-breadth-separation :: <integer> = 0) (dylan-slot
  sealed slot generation-edge-breadth-separation :: <integer> = 0) (dylan-slot
  sealed slot generation-touched? :: <boolean> = nil)) (declare (dylan-modifiers sealed))        ; if #t, use inner breadth separation
)

(defmethod layout-graph-nodes
    ((graph <dag-graph-record>) (sheet <output-recording-mixin>)) (declare (dylan-results))
  (let ((root-nodes (graph-root-nodes graph))))
  (let ((node-table (graph-node-table graph))))
  (let ((n-generations (%n-generations graph))))
  (let ((properties (graph-properties graph))))
  (let ((orientation (get-property properties :orientation))))
  (let ((center-nodes? (get-property properties :center-nodes?))))
  (let ((inter-generation (get-property properties :inter-generation-separation))))
  (let ((intra-generation (get-property properties :intra-generation-separation))))
  (let ((start-x 0)))
  (let ((start-y 0)))
  (unless (empty? root-nodes)
    (local (local-method %set-sheet-position-yx (record y x)
            (%set-sheet-position record x y)))
    (local (local-method do-children (function node)
            (do function (node-children node)))
          (local-method traverse (new-node-function old-node-function)
            (traverse-graph root-nodes do-children node-table identity
                           new-node-function old-node-function)))
    (multiple-value-bind (breadthfun depthfun set-positionfun start-breadth start-depth) (dylan-select orientation
          :|vertical| , :|down| , :|up| =>
            (values box-width box-height %set-sheet-position start-x start-y)
          :|horizontal| , :|right| , :|left| =>
            (values box-height box-width %set-sheet-position-yx start-y start-x)))
    (let ((generation-descriptors (make <simple-vector> :size (+ n-generations 1)))))
    (let ((max-gen-breadth 0)))
    (let ((broadest-gen-descr nil)))
    (loop for generation :: <integer> from 0 to n-generations do
      (setf (aref generation-descriptors generation) (make <generation-descriptor>
                                                 :generation generation
                                                 :start-breadth start-breadth)))
    (when (or (eq orientation :|up|) (eq orientation :|left|))
      (setf generation-descriptors (reverse! generation-descriptors)))
    ; Determine the breadth and depth of each generation
    (local (local-method collect-node-size (p ph child-node nothing)
            (ignore p ph nothing)
            (let ((descr (find-element generation-descriptors
                                   (lambda (gd)
                                     (equal (generation-generation gd) (node-generation child-node)))))))
            (inc! (generation-size descr))
            (inc! (generation-breadth descr) (breadthfun child-node))
            (max! (generation-depth descr) (depthfun child-node))))
    (traverse collect-node-size ignore)
    ; Determine max-breadth and starting-depth
    (let ((depth-so-far start-depth)))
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
    (local (local-method place-node (p ph child-node nothing)
            (ignore p ph nothing)
            (let ((descr (find-element generation-descriptors
                                   (lambda (gd)
                                     (equal (generation-generation gd) (node-generation child-node)))))))
            (inc! (generation-breadth-so-far descr)
                 (cond ((generation-touched? descr)
                   (generation-inner-breadth-separation descr))
                 (t
                   (setf (generation-touched? descr) t)
                   (generation-edge-breadth-separation descr))))
            (set-positionfun child-node
                            (generation-breadth-so-far descr)
                            (cond (center-nodes?
                              (+ (generation-start-depth descr)
                              (floor/ (- (generation-depth descr) (depthfun child-node)) 2)))
                            (t
                              (generation-start-depth descr))))
            (inc! (generation-breadth-so-far descr) (breadthfun child-node))))
    (traverse place-node ignore)))

(defmethod layout-graph-edges
    ((graph <dag-graph-record>) (sheet <output-recording-mixin>)
     &key (edge-class <line-graph-edge>) (edge-initargs (vector))) (declare (dylan-results))
  (let ((root-nodes (graph-root-nodes graph))))
  (let ((node-table (graph-node-table graph))))
  (let ((properties (graph-properties graph))))
  (let ((orientation (get-property properties :orientation))))
  (let ((medium-state (sheet-medium-state sheet))))
  (let ((medium (sheet-medium sheet))))
  (unless (empty? root-nodes)
    (local (local-method do-children (function node)
            (do function (node-children node))))
    (with-identity-transform medium
      (with-output-recording-options sheet :draw? nil :record? t
        (with-new-output-record (equal record sheet)
                                :record-class <sequence-record>
                                :parent graph
          (local (local-method make-edge (parent ph child ch)
                  (ignore ph ch)
                  (when parent
                    (multiple-value-bind (x1 y1 x2 y2) (edge-attachment-points parent child orientation))
                    (let ((transform (make <mutable-translation-transform> :tx x1 :ty y1))))
                    (let ((region (make-bounding-box 0 0 (- x2 x1) (- y2 y1)))))
                    (let ((edge (apply make edge-class
                                     :region region :transform transform
                                     :x1 0 :y1 0 :x2 (- x2 x1) :y2 (- y2 y1)
                                     :from-node parent :to-node child
                                     :medium-state medium-state
                                     edge-initargs))))
                    (add-child record edge))))
          (traverse-graph root-nodes do-children node-table identity
                         make-edge make-edge))))))

; ROOTS is a sequence of the roots of the graph.
; CHILD-MAPPER is a function of two arguments, a function and an object
; over whose child objects the function should be applied.
; NODE-TABLE is a table that is used to record and detect when an object has
; already been included in the graph.
; KEY is a function of one argument used to produce the hash table key.
; There is no TEST function, since it is already captured in the hash table.
; NEW-NODE-FUNCTION is a function of four arguments, the parent object, the
; parent object's hash value, the child object, and "nothing".  Its returned
; value will be stored as the hash value of the child object.
; OLD-NODE-FUNCTION is a function of four arguments, the parent object, the
; parent object's hash value, the child object, and the child object's hash
; value.  Its returned value is ignored.
; MAX-DEPTH is the cutoff depth of the tree, or NIL for no cutoff.
;--- Potential bug: the cutoff (MAX-DEPTH) may fall short in that you may
;--- reach a certain node at the maximum depth, mark that node as seen and
;--- decline to descend into its children, then find that node again
;--- through a shorter path.  If you really want to fix this, write a
;--- breadth-first descent of the graph.
(defmethod traverse-graph
    ((roots <sequence>) (child-mapper <function>) node-table (key <function>)
     (new-node-function <function>) (old-node-function <function>)
     &key (max-depth (false-or <integer>) nil)) (declare (dylan-results))
  (remove-all-keys! node-table)
  (local (local-method traverse (parent-object parent-hashval object max-depth)
          (let ((object-hashval (new-node-function parent-object parent-hashval object nil))))
          (setf (gethash node-table (key object)) object-hashval)
          (when max-depth (dec! max-depth))
          (unless (equal max-depth 0)
            (local (local-method traverse1 (child-object)
                    (let ((child-key (key child-object))))
                    (multiple-value-bind (child-hashval found?) (gethash node-table child-key))
                    (cond (found?
                      (old-node-function object object-hashval child-object child-hashval))
                    (t
                      (traverse object object-hashval child-object max-depth)))))
            (child-mapper traverse1 object))))
  (do (lambda (root) (traverse nil nil root max-depth)) roots))


;/ The grapher

(defparameter *inter-generation-separation* 20 (declare (dylan-type *inter-generation-separation* <integer>)))
(defparameter *intra-generation-separation* 10 (declare (dylan-type *intra-generation-separation* <integer>)))

(defmethod format-graph-from-roots
    ((sheet <output-recording-mixin>) (roots <sequence>)
     (object-printer <function>) (children-generator <function>)
     &key x y (orientation :|horizontal|)
          (merge-duplicates? nil)
          (key identity) (test ==) (table-class <object-table>)
          (children-predicate nil)
          (graph-class (cond (merge-duplicates? <dag-graph-record>) (t <tree-graph-record>)))
          (center-nodes? nil) (maximize-generations? nil)
          (cutoff-depth (false-or <integer>) nil)
          (edge-class <line-graph-edge>) (edge-initargs (vector))
          (inter-generation-separation <integer> *inter-generation-separation*)
          (intra-generation-separation <integer> *intra-generation-separation*)
          (store-objects? t) (move-caret? t))
 (declare (dylan-results (record <basic-graph-record>)))
  (unless merge-duplicates?
    (setf ; Guarantees that each object in the graph is unique...
    key vector)
    (setf test ==))
  (let ((node-table (make table-class))) (declare (dylan-type node-table <table>)))
  (let ((properties (vector :orientation orientation
                          :center-nodes? center-nodes?
                          :cutoff-depth cutoff-depth
                          :merge-duplicates? merge-duplicates?
                          :maximize-generations maximize-generations?
                          :inter-generation-separation inter-generation-separation
                          :intra-generation-separation intra-generation-separation))))
  (let ((graph-record (with-output-recording-options sheet :draw? nil :record? t
        (with-end-of-line-action sheet :|allow|
          (with-end-of-page-action sheet :|allow|
            (with-new-output-record (equal graph-record sheet)
                                    :record-class graph-class
                                    :children-generator children-generator
                                    :children-predicate children-predicate
                                    :node-table node-table
                                    :properties properties
              (generate-graph-nodes graph-record sheet
                                   roots object-printer children-generator
                                   :key key :test test)
              graph-record)))))))
  (block
    (layout-graph-nodes graph-record sheet)
    (when (find-key (graph-root-nodes graph-record)
                   (lambda (node) (not (empty? (node-children node)))))
      (funcall ; Don't bother with edges if there are only root nodes
      layout-graph-edges graph-record sheet
                         :edge-class edge-class :edge-initargs edge-initargs))
  (dylan-cleanup
    ; Flush any references to the user's objects if he doesn't want
    ; them stored
    (unless store-objects?
      (do-sheet-children (lambda (node) (setf (node-object node) nil))
                        graph-record))
    (setf (funcall ; We're going to free the node table as we exit, so make sure
    ; there are no pointers to it
    graph-node-table graph-record) nil)))
  (cond ((and x y)
    (%set-sheet-position graph-record x y))
  (t
    (multiple-value-bind (x y) (sheet-caret-position sheet))
    (%set-sheet-position graph-record x y)))
  (recompute-region graph-record)
  (when (sheet-drawing? sheet)
    (repaint-sheet graph-record $everywhere))
  (when move-caret?
    (move-caret-beyond-output-record sheet graph-record))
  graph-record)
