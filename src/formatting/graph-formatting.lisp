;;; Module:       DUIM-formatting-internals
;;; Synopsis:     DUIM formatted output
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim)

(export '(basic-graph-record tree-graph-record dag-graph-record graph-node-record
          graph-edge-record line-graph-edge arrow-graph-edge
          graph-root-nodes graph-node-table graph-properties graph-node-x graph-node-y
          node-object node-parents node-children node-generation graph-edge-from-node
          graph-edge-to-node edge-attachment-points generate-graph-nodes graph-node-p
          layout-graph-nodes layout-graph-edges format-graph-from-roots traverse-graph
          *inter-generation-separation* *intra-generation-separation*))

;/ Graph formatting

; The basic graph output record class
(defclass basic-graph-record (sequence-record)
  (; The output records corresponding to the root nodes
   (root-nodes :initarg :root-nodes :initform #() :accessor graph-root-nodes)
   (node-table :initarg :node-table :initform nil :accessor graph-node-table)
   ; Stores things like :ORIENTATION, :MERGE-DUPLICATES?, etc.
   (properties :initarg :properties :initform nil :reader graph-properties)
   ; A few things to make this act like a tree control...
   (children-generator :initarg :children-generator :initform nil
                       :reader tree-control-children-generator)
   (children-predicate :initarg :children-predicate :initform nil
                       :reader tree-control-children-predicate)))

; Skip the 'update-region-for-new-child', because we're going to do
; layout and 'recompute-region' right away
;; The CL record also keeps parent links live during layout.

; Recover the hash table during incremental redisplay
;; The current formatter supplies the node table when it creates the record.

; The basic graph node output record class
;--- Should we store the in and out edges for each node?
(defclass graph-node-record (sequence-record)
  (; The output records corresponding to this node's parents and children
   (node-parents :initarg :node-parents :initform (make-array 0 :adjustable t :fill-pointer 0)
                 :accessor node-parents)
   (node-children :initarg :node-children :initform (make-array 0 :adjustable t :fill-pointer 0)
                  :accessor node-children)
   (node-object :initarg :object :initform nil :accessor node-object)
   (node-generation :initarg :generation :initform 0 :accessor node-generation)))

(defun graph-node-p (object) (typep object 'graph-node-record))

(defmethod initialize-instance :after ((node graph-node-record) &key key test)
  (declare (ignore key test))
  (setf (node-parents node) (coerce (node-parents node) 'vector)
        (node-children node) (coerce (node-children node) 'vector)))

(defun graph-node-x (node) (nth-value 0 (sheet-position node)))
(defun (setf graph-node-x) (new-x node)
  (multiple-value-bind (x y) (sheet-position node)
    (declare (ignore x))
    (%set-sheet-position node new-x y))
  new-x)
(defun graph-node-y (node) (nth-value 1 (sheet-position node)))
(defun (setf graph-node-y) (new-y node)
  (multiple-value-bind (x y) (sheet-position node)
    (declare (ignore y))
    (%set-sheet-position node x new-y))
  new-y)

; Graph node output records match if their objects match
(defmethod match-output-records
    ((record graph-node-record) &key object (key #'identity) (test #'eql) &allow-other-keys)
  (when (funcall test (funcall key object) (funcall key (node-object record)))
    (setf (fill-pointer (node-children record)) 0)
    t))

; The basic graph edge output record class
(defclass graph-edge-record (graphics-record)
  ((from-node :initarg :from-node :reader graph-edge-from-node)
   (to-node :initarg :to-node :reader graph-edge-to-node))
  (:default-initargs :kind :line :drawing-transform +identity-transform+))

(defmethod match-output-records
    ((record graph-edge-record) &key from-node to-node &allow-other-keys)
  ;; The Dylan source accidentally referred to NODE here instead of RECORD.
  (and (eq (graph-edge-from-node record) from-node)
       (eq (graph-edge-to-node record) to-node)))

(defclass line-graph-edge (graph-edge-record) ())
(defclass arrow-graph-edge (graph-edge-record) ()
  (:default-initargs :kind :arrow))

(defgeneric edge-attachment-points (parent child orientation))
(defmethod edge-attachment-points ((parent graph-node-record) (child graph-node-record) orientation)
  (flet ((north (node)
           (multiple-value-bind (left top right bottom) (sheet-edges node)
             (declare (ignore bottom))
             (values (floor (+ right left) 2) (- top 1))))
         (south (node)
           (multiple-value-bind (left top right bottom) (sheet-edges node)
             (declare (ignore top))
             (values (floor (+ right left) 2) (+ bottom 1))))
         (west (node)
           (multiple-value-bind (left top right bottom) (sheet-edges node)
             (declare (ignore right))
             (values (- left 1) (floor (+ bottom top) 2))))
         (east (node)
           (multiple-value-bind (left top right bottom) (sheet-edges node)
             (declare (ignore left))
             (values (+ right 1) (floor (+ bottom top) 2)))))
    (ecase orientation
      ((:vertical :down) (multiple-value-call #'values (south parent) (north child)))
      (:up (multiple-value-call #'values (north parent) (south child)))
      ((:horizontal :right) (multiple-value-call #'values (east parent) (west child)))
      (:left (multiple-value-call #'values (west parent) (east child))))))


;/ Useful macros
;; The CL translation uses functions for these coordinate operations.

(defun graph-breadth (node orientation)
  (if (member orientation '(:vertical :down :up)) (box-width node) (box-height node)))
(defun graph-depth (node orientation)
  (if (member orientation '(:vertical :down :up)) (box-height node) (box-width node)))
(defun set-graph-breadth (node value orientation)
  (if (member orientation '(:vertical :down :up))
      (setf (graph-node-x node) value)
      (setf (graph-node-y node) value)))
(defun set-graph-depth (node value orientation)
  (ecase orientation
    ((:vertical :down :right :horizontal) (%set-sheet-position node
       (if (member orientation '(:vertical :down)) (graph-node-x node) value)
       (if (member orientation '(:vertical :down)) value (graph-node-y node))))
    (:up (setf (graph-node-y node) (- value (box-height node))))
    (:left (setf (graph-node-x node) (- value (box-width node))))))
(defun graph-depth-start (node orientation)
  (case orientation
    (:up (+ (graph-node-y node) (box-height node)))
    (:left (+ (graph-node-x node) (box-width node)))
    ((:vertical :down) (graph-node-y node))
    ((:horizontal :right) (graph-node-x node))))
(defun depth+ (orientation a b)
  (if (member orientation '(:up :left)) (- a b) (+ a b)))

(defun make-node-children (objects)
  (make-array (length objects) :adjustable t :fill-pointer (length objects)
              :initial-contents objects))

(defun call-with-graph-node (target object children function)
  (if (typep target 'recording-medium)
      (call-with-record-group
       target (make-instance 'graph-node-record :object object :node-children children)
       function)
      (do-with-new-output-record
       target (lambda (record) (declare (ignore record)) (funcall function target))
       :record-class 'graph-node-record :object object :node-children children)))

;/ Tree graphs

(defclass tree-graph-record (basic-graph-record) ())

(defgeneric generate-graph-nodes (graph sheet roots object-printer children-generator
                                  &key key test))
(defmethod generate-graph-nodes
    ((graph tree-graph-record) sheet roots object-printer children-generator
     &key (key #'identity) (test #'eql))
  (declare (ignore key test))
  (let* ((properties (graph-properties graph))
         (cutoff-depth (getf properties :cutoff-depth)))
    (labels ((format-node (object depth)
               (when (and cutoff-depth (> depth cutoff-depth))
                 (return-from format-node nil))
               (let ((children nil))
                 (map nil (lambda (child)
                            (let ((node (format-node child (+ depth 1))))
                              ; Don't add the same node to the children more than
                              ; once, which can come up during redisplay
                              (when (and node (not (member node children :test #'eq)))
                                (setf children (append children (list node))))))
                      (funcall children-generator object))
                 (let ((node (call-with-graph-node
                              sheet object (make-node-children children)
                              (lambda (target) (funcall object-printer object target)))))
                   (let ((parents (make-node-children (list node))))
                     (map nil (lambda (child) (setf (node-parents child) parents)) children))
                   node))))
      (setf (graph-root-nodes graph)
            (make-node-children (loop for root across (coerce roots 'vector)
                                      for node = (format-node root 1) when node collect node)))))
  graph)

;--- If anyone desired, it would be extremely easy to add an option which said
;--- which way the kids ran - e.g. left-to-right or right-to-left in the case
;--- of vertical graphs.  Just change the one remaining "+" to funcalling
;--- a new breadth-incrementor function.  - jga 25 Nov 94
(defgeneric layout-graph-nodes (graph sheet))
(defmethod layout-graph-nodes ((graph tree-graph-record) sheet)
  (declare (ignore sheet))
  (let* ((properties (graph-properties graph))
         (orientation (getf properties :orientation :horizontal))
         (inter-generation (getf properties :inter-generation-separation 20))
         (intra-generation (getf properties :intra-generation-separation 10))
         (most-negative-depth 0)
         (start-breadth 0))
    (labels ((layout (root start-depth start-breadth tallest-sibling)
               (let* ((children (coerce (node-children root) 'list))
                      (breadth start-breadth)
                      (root-breadth (graph-breadth root orientation))
                      (breadth-margin (floor intra-generation 2))
                      (tallest-child (reduce #'max children :key
                                             (lambda (node) (graph-depth node orientation))
                                             :initial-value 0)))
                 (dolist (child children)
                   (incf breadth breadth-margin)
                   (incf breadth
                         (layout child
                                 (depth+ orientation start-depth (+ tallest-sibling inter-generation))
                                 breadth tallest-child))
                   (incf breadth breadth-margin))
                 (let* ((total-child-breadth (- breadth start-breadth))
                        (my-breadth (+ start-breadth
                                       (floor (max 0 (- total-child-breadth root-breadth)) 2))))
                   (set-graph-depth root start-depth orientation)
                   (set-graph-breadth root my-breadth orientation)
                   (when (null children)
                     (setf most-negative-depth
                           (min most-negative-depth
                                (depth+ orientation start-depth tallest-sibling))))
                   ; Returns the breadth of the graph as a result
                   (max total-child-breadth root-breadth)))))
      (map nil (lambda (root)
                 (incf start-breadth
                       (layout root 0 start-breadth (graph-depth root orientation))))
           (graph-root-nodes graph))
      ; For up and right, we've laid out into negative coordinates.  Correct this.
      ;; Here :LEFT names the negative horizontal direction.
      (when (minusp most-negative-depth)
        (do-sheet-children
         (lambda (node)
           (when (graph-node-p node)
             (set-graph-depth node
                              (- (graph-depth-start node orientation) most-negative-depth)
                              orientation)))
         graph))))
  graph)


;/ Directed graphs, both acyclic and cyclic

(defclass dag-graph-record (basic-graph-record)
  ((generations :initform 0)
   (ordered-nodes :initform nil :accessor graph-ordered-nodes)))

(defun ensure-vector-push (item vector)
  (unless (find item vector :test #'eq)
    (let ((length (length vector)))
      (unless (array-has-fill-pointer-p vector)
        (setf vector (make-array (max 1 length) :adjustable t :fill-pointer length
                                 :initial-contents vector)))
      (vector-push-extend item vector)))
  vector)

(defmethod generate-graph-nodes
    ((graph dag-graph-record) sheet roots object-printer children-generator
     &key (key #'identity) (test #'eql))
  (let* ((properties (graph-properties graph))
         (cutoff-depth (getf properties :cutoff-depth))
         (node-table (or (graph-node-table graph)
                         (make-hash-table :test (if (eq test #'equal) #'equal #'eql))))
         (first-node nil)
         (ordered nil))
    (labels ((new-node (parent-object parent-record child-object nothing)
               (declare (ignore parent-object nothing))
               (let ((record (call-with-graph-node
                              sheet child-object (make-array 0 :adjustable t :fill-pointer 0)
                              (lambda (target) (funcall object-printer child-object target)))))
                 (setf (node-parents record) (make-array 0 :adjustable t :fill-pointer 0))
                 (push record ordered)
                 ; This guarantees that the next phase will have at least one
                 ; node from which to start.  Otherwise the entire graph gets
                 ; lost.  If the first node isn't really a root, it will be
                 ; deleted from the set of roots when the cycle is detected.
                 (unless first-node (setf first-node record))
                 (link-node parent-record record)
                 record))
             (old-node (parent-object parent-record child-object child-record)
               (declare (ignore parent-object child-object))
               (link-node parent-record child-record)
               child-record)
             (link-node (parent child)
               (when parent
                 ; Set the generation of this node to 1 greater than the parent,
                 ; and keep track of the highest generation encountered.
                 (setf (node-generation child)
                       (max (node-generation child) (+ (node-generation parent) 1))
                       (slot-value graph 'generations)
                       (max (slot-value graph 'generations) (node-generation child)))
                 ;; The original also adjusted descendants as visited nodes moved:
                 ; If the child-record got its generation adjusted, then we must
                 ; adjust the generation-number of already-processed children,
                 ; and their children, etc.
                 ; Preserve the ordering of the nodes
                 (setf (node-parents child) (ensure-vector-push parent (node-parents child))
                       (node-children parent) (ensure-vector-push child (node-children parent))))))
      ;; The original descendant update compared generation numbers:
      ; Remember which generation the child belonged to.
      ; If it has changed, fix up the next generation recursively.
      (traverse-graph
       roots (lambda (function node) (map nil function (funcall children-generator node)))
       node-table key #'new-node #'old-node :max-depth cutoff-depth))
    (setf ordered (nreverse ordered))
    (let ((root-nodes (remove-if (lambda (node) (plusp (length (node-parents node)))) ordered)))
      (setf (graph-root-nodes graph) (make-node-children (or root-nodes
                                                           (when first-node (list first-node))))
            (graph-ordered-nodes graph) ordered)))
  graph)

(defclass generation-descriptor ()
  ((generation :initarg :generation :reader generation-generation) ; generation number
   (breadth :initform 0 :accessor generation-breadth) ; sum of breadth of all nodes in this generation
   (depth :initform 0 :accessor generation-depth) ; maximum depth of any node in this generation
   (start-depth :initform 0 :accessor generation-start-depth) ; starting depth position for this generation
   (size :initform 0 :accessor generation-size) ; number of nodes in this generation
   ; "Temporaries" used during placement
   (breadth-so-far :initform 0 :accessor generation-breadth-so-far))) ; running placement on the breadth axis
;; The original tracked which generations used inner breadth separation:
; if #t, use inner breadth separation

(defmethod layout-graph-nodes ((graph dag-graph-record) sheet)
  (declare (ignore sheet))
  (let* ((nodes (graph-ordered-nodes graph))
         (properties (graph-properties graph))
         (orientation (getf properties :orientation :horizontal))
         (center-nodes (getf properties :center-nodes))
         (inter-generation (getf properties :inter-generation-separation 20))
         (intra-generation (getf properties :intra-generation-separation 10))
         (n-generations (slot-value graph 'generations))
         (descriptors (make-array (1+ n-generations))))
    (dotimes (generation (1+ n-generations))
      (setf (aref descriptors generation)
            (make-instance 'generation-descriptor :generation generation)))
    ; Determine the breadth and depth of each generation
    (dolist (node nodes)
      (let ((descriptor (aref descriptors (min n-generations (node-generation node)))))
        (incf (generation-size descriptor))
        (incf (generation-breadth descriptor) (graph-breadth node orientation))
        (setf (generation-depth descriptor)
              (max (generation-depth descriptor) (graph-depth node orientation)))))
    ; Determine max-breadth and starting-depth
    (let ((depth 0)
          (widest (reduce #'max descriptors :key #'generation-breadth :initial-value 0)))
      (dotimes (generation (1+ n-generations))
        (let ((descriptor (aref descriptors generation)))
          (setf (generation-start-depth descriptor) depth)
          (incf depth (+ inter-generation (generation-depth descriptor)))))
      ; Determine breadth-spacing
      (dotimes (generation (1+ n-generations))
        (let* ((descriptor (aref descriptors generation))
               (count (generation-size descriptor))
               (free (max 0 (- widest (generation-breadth descriptor)
                                (* intra-generation (max 0 (1- count))))))
               (edge-margin (floor free 2)))
          (setf (generation-breadth-so-far descriptor) edge-margin)
          (dolist (node nodes)
            (when (= (min n-generations (node-generation node)) generation)
              (set-graph-breadth node (generation-breadth-so-far descriptor) orientation)
              (let ((start (generation-start-depth descriptor)))
                (when center-nodes
                  (incf start (floor (- (generation-depth descriptor)
                                        (graph-depth node orientation)) 2)))
                (set-graph-depth node start orientation))
              (incf (generation-breadth-so-far descriptor)
                    (+ (graph-breadth node orientation) intra-generation)))))))
    (let ((minimum 0))
      (dolist (node nodes)
        (setf minimum (min minimum (graph-node-x node) (graph-node-y node))))
      (when (minusp minimum)
        (dolist (node nodes)
          (%set-sheet-position node (- (graph-node-x node) minimum)
                               (- (graph-node-y node) minimum))))))
  graph)


;/ Graph edges

(defun add-graph-edge (target parent child orientation edge-class edge-initargs)
  (multiple-value-bind (x1 y1 x2 y2) (edge-attachment-points parent child orientation)
    (let* ((medium (recording-target-medium target))
           (kind (if (subtypep edge-class 'arrow-graph-edge) :arrow :line))
             (arguments (append (list x1 y1 x2 y2) (copy-list edge-initargs)))
             (state (sheet-medium-state target))
             (region (if medium (graphic-bounds medium kind arguments +identity-transform+)
                         (make-bounding-box (min x1 x2) (min y1 y2)
                                            (max x1 x2) (max y1 y2))))
             (edge (make-instance edge-class :kind kind :arguments arguments
                                  :drawing-transform +identity-transform+
                                  :medium-state state :region region
                                  :from-node parent :to-node child)))
        (add-output-record target edge)
        edge)))

(defun call-with-edge-group (graph target function)
  (if (typep target 'recording-medium)
      (let ((group (make-instance 'sequence-record)))
        (do-with-output-record target group
                               (lambda (record) (declare (ignore record))
                                 (funcall function target)))
        (add-child graph group)
        group)
      (do-with-new-output-record target (lambda (record) (declare (ignore record))
                                                        (funcall function target))
                                 :record-class 'sequence-record :parent graph)))

(defgeneric layout-graph-edges (graph sheet &key edge-class edge-initargs))
(defmethod layout-graph-edges ((graph basic-graph-record) sheet
                               &key (edge-class 'line-graph-edge) (edge-initargs nil))
  (let ((orientation (getf (graph-properties graph) :orientation :horizontal)))
    (labels ((draw-edge (target parent child)
               (add-graph-edge target parent child orientation edge-class edge-initargs))
             (tree-edges (parent target)
               (loop for child across (node-children parent) do
                 (draw-edge target parent child)
                 (tree-edges child target))))
      (call-with-edge-group
       graph sheet
       (lambda (target)
         (if (typep graph 'dag-graph-record)
             (dolist (parent (graph-ordered-nodes graph))
               (loop for child across (node-children parent) do
                 (draw-edge target parent child)))
             (loop for root across (graph-root-nodes graph) do
               (tree-edges root target)))))))
  (recompute-region graph)
  graph)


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
(defun traverse-graph (roots child-mapper node-table key new-node-function old-node-function
                       &key max-depth)
  (clrhash node-table)
  (labels ((traverse (parent-object parent-hashval object depth)
             (let ((object-hashval (funcall new-node-function parent-object parent-hashval object nil)))
               (setf (gethash (funcall key object) node-table) object-hashval)
               (when depth (decf depth))
               (unless (eql depth 0)
                 (funcall child-mapper
                          (lambda (child-object)
                            (let ((child-key (funcall key child-object)))
                              (multiple-value-bind (child-hashval found)
                                  (gethash child-key node-table)
                                (if found
                                    (funcall old-node-function object object-hashval
                                             child-object child-hashval)
                                    (traverse object object-hashval child-object depth)))))
                          object)))))
    (map nil (lambda (root)
               (unless (nth-value 1 (gethash (funcall key root) node-table))
                 (traverse nil nil root max-depth)))
         roots))
  node-table)


;/ The grapher

(defparameter *inter-generation-separation* 20)
(defparameter *intra-generation-separation* 10)

(defgeneric format-graph-from-roots
    (sheet roots object-printer children-generator &rest options &key &allow-other-keys))
(defmethod format-graph-from-roots
    ((sheet recording-medium) roots object-printer children-generator
     &rest options &key x y (orientation :horizontal) merge-duplicates
       (merge-duplicates? merge-duplicates) (key #'identity) (test #'eql) table-class
       children-predicate (graph-class (if merge-duplicates? 'dag-graph-record 'tree-graph-record))
       center-nodes (center-nodes? center-nodes) maximize-generations
       (maximize-generations? maximize-generations) cutoff-depth
       (edge-class 'line-graph-edge) (edge-initargs nil)
       (inter-generation-separation *inter-generation-separation*)
       (intra-generation-separation *intra-generation-separation*)
       (store-objects t) (store-objects? store-objects) &allow-other-keys)
  (declare (ignore options table-class))
  (%format-graph-from-roots
   sheet roots object-printer children-generator x y orientation merge-duplicates?
   key test children-predicate graph-class center-nodes? maximize-generations? cutoff-depth
   edge-class edge-initargs inter-generation-separation intra-generation-separation store-objects? nil))

(defmethod format-graph-from-roots
    ((sheet output-recording-mixin) roots object-printer children-generator
     &rest options &key x y (orientation :horizontal) merge-duplicates
       (merge-duplicates? merge-duplicates) (key #'identity) (test #'eql) table-class
       children-predicate (graph-class (if merge-duplicates? 'dag-graph-record 'tree-graph-record))
       center-nodes (center-nodes? center-nodes) maximize-generations
       (maximize-generations? maximize-generations) cutoff-depth
       (edge-class 'line-graph-edge) (edge-initargs nil)
       (inter-generation-separation *inter-generation-separation*)
       (intra-generation-separation *intra-generation-separation*)
       (store-objects t) (store-objects? store-objects) (move-caret t) (move-caret? move-caret)
     &allow-other-keys)
  (declare (ignore options table-class))
  (%format-graph-from-roots
   sheet roots object-printer children-generator x y orientation merge-duplicates?
   key test children-predicate graph-class center-nodes? maximize-generations? cutoff-depth
   edge-class edge-initargs inter-generation-separation intra-generation-separation store-objects?
   move-caret?))

(defun %format-graph-from-roots
    (sheet roots object-printer children-generator x y orientation merge-duplicates
     key test children-predicate graph-class center-nodes maximize-generations cutoff-depth
     edge-class edge-initargs inter-generation-separation intra-generation-separation
     store-objects move-caret)
  ;; The original used unique keys for graphs with duplicate merging disabled:
  ; Guarantees that each object in the graph is unique...
  (let* ((properties (list :orientation orientation :center-nodes center-nodes
                           :cutoff-depth cutoff-depth :merge-duplicates merge-duplicates
                           ; MAXIMIZE-GENERATIONS is an original layout placeholder.
                           :maximize-generations maximize-generations
                           :inter-generation-separation inter-generation-separation
                           :intra-generation-separation intra-generation-separation))
         (node-table (make-hash-table :test (cond ((eq test #'equal) #'equal)
                                                  ((eq test #'equalp) #'equalp)
                                                  ((eq test #'eql) #'eql) (t #'eq))))
         (graph nil))
    (if (typep sheet 'recording-medium)
        (let ((new-graph (make-instance graph-class :children-generator children-generator
                                        :children-predicate children-predicate :node-table node-table
                                        :properties properties)))
          (setf graph new-graph)
          (call-with-record-group
           sheet new-graph
           (lambda (target)
             (generate-graph-nodes new-graph target roots object-printer children-generator
                                   :key key :test test))))
        (setf graph
              (do-with-output-recording-options
               sheet
               (lambda ()
                 (do-with-new-output-record
                  sheet
                  (lambda (record)
                    (generate-graph-nodes record sheet roots object-printer children-generator
                                          :key key :test test))
                  :record-class graph-class :children-generator children-generator
                  :children-predicate children-predicate :node-table node-table :properties properties))
               :draw nil :record t)))
    (layout-graph-nodes graph sheet)
    ; Don't bother with edges if there are only root nodes
    (when (some (lambda (node) (plusp (length (node-children node))))
                (if (typep graph 'dag-graph-record)
                    (graph-ordered-nodes graph)
                    (graph-root-nodes graph)))
      (layout-graph-edges graph sheet :edge-class edge-class :edge-initargs edge-initargs))
    ; Flush any references to the user's objects if he doesn't want
    ; them stored
    (unless store-objects
      (do-sheet-children (lambda (node)
                           (when (graph-node-p node) (setf (node-object node) nil)))
                         graph))
    ; We're going to free the node table as we exit, so make sure
    ; there are no pointers to it
    (setf (graph-node-table graph) nil)
    (if (and x y)
        (%set-sheet-position graph x y)
        (if (typep sheet 'recording-medium)
            (%set-sheet-position graph (or x 0) (or y 0))
            (multiple-value-bind (x y) (sheet-caret-position sheet)
              (%set-sheet-position graph x y))))
    (recompute-region graph)
    (when (and (not (typep sheet 'recording-medium))
               (sheet-drawing-p sheet) (sheet-medium sheet))
      (replay-output-record graph (sheet-medium sheet)))
    (when (and move-caret (not (typep sheet 'recording-medium)))
      (move-caret-beyond-output-record sheet graph))
    graph))
