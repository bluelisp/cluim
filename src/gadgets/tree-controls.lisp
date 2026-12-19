;;; Module:       duim-gadgets-internals
;;; Synopsis:     DUIM gadgets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(export '(tree-control make-tree-control tree-node node-object node-label node-icon
          node-parents node-children node-state node-generation make-node find-node
          add-node remove-node expand-node contract-node ensure-node-visible
          tree-control-roots tree-control-root-nodes tree-control-children-generator
          tree-control-children-predicate tree-control-initial-depth
          tree-control-show-edges-p tree-control-show-root-edges-p tree-control-show-buttons-p
          tree-control-expanded-objects tree-control-expanded-objects-setter
          tree-control-expanded-object-count tree-node-state-changed-callback))

;/ Tree controls

; The nodes in a tree control are layed out in a column (with indentation)
; Note that nodes are not modelled as sheets!
(defclass tree-control (basic-choice-gadget)
  ((roots :initarg :roots :initform #() :reader tree-control-roots :accessor %tree-roots)
   (root-nodes :initform #() :accessor tree-control-root-nodes)
   ; How deep should the tree be initially?
   (initial-depth :initarg :depth :initform 0 :accessor tree-control-initial-depth)
   ; Takes an object, produces child objects
   (children-generator :initarg :children-generator :accessor tree-control-children-generator)
   ; Takes an object, returns #t iff there are any child objects
   (children-predicate :initarg :children-predicate :initform #'default-children-predicate
                       :accessor tree-control-children-predicate)
   ; Takes an object, produces two icons -- a normal and a selected icon
   (icon-function :initarg :icon-function :initform nil :reader tree-control-icon-function)
   ; Compressed tree control flag word
   (tree-flags :initform 0 :accessor tree-control-flags)
   ; Callback for node-state changed
   (node-state-changed-callback :initarg :node-state-changed-callback :initform nil
                                :accessor tree-node-state-changed-callback)
   (visible-nodes :initform #() :accessor tree-visible-nodes)))

; Bits 0..2 are some basic boolean flags
(defconstant +tree-show-edges+ #o01)
(defconstant +tree-show-root-edges+ #o02)
(defconstant +tree-show-buttons+ #o04)

(defun make-tree-control (&rest initargs) (apply #'make-instance 'tree-control initargs))

(defmethod initialize-instance :after ((tree tree-control)
                                       &key (show-edges-p t) (show-root-edges-p t) (show-buttons-p t))
  (check-type (tree-control-initial-depth tree) (integer 0))
  (unless (slot-boundp tree 'children-generator)
    (error "A tree control requires :CHILDREN-GENERATOR"))
  (setf (tree-control-flags tree)
        (logior (if show-edges-p +tree-show-edges+ 0)
                (if show-root-edges-p +tree-show-root-edges+ 0)
                (if show-buttons-p +tree-show-buttons+ 0)))
  (rebuild-tree-roots tree (tree-control-roots tree)))

(defmacro define-tree-flag (name mask)
  `(progn
     (defun ,name (tree) (logtest ,mask (tree-control-flags tree)))
     (defun (setf ,name) (enabled tree)
       (setf (tree-control-flags tree)
             (if enabled (logior ,mask (tree-control-flags tree))
                 (logandc2 (tree-control-flags tree) ,mask)))
       (repaint tree)
       enabled)))

(define-tree-flag tree-control-show-edges-p +tree-show-edges+)
(define-tree-flag tree-control-show-root-edges-p +tree-show-root-edges+)
(define-tree-flag tree-control-show-buttons-p +tree-show-buttons+)

; #f means that no items have ever been added to the node
(deftype node-state () '(member nil :contracted :expanded))

(defclass tree-node (item)
  ((object :initarg :object :initform nil :reader node-object)
   (parents :initform #() :accessor node-parents)
   (children :initform #() :reader node-children :accessor %node-children)
   (state :initform nil :accessor node-state)
   (generation :initform 0 :accessor node-generation)))

; Node state changed notification callback
;; The callback slot above is invoked by the portable canvas event handler.

; For convenience...
(defmethod item-object ((node tree-node)) (node-object node))
(defun node-label (node) (item-label node))
(defun (setf node-label) (label node) (setf (item-label node) label))
(defun node-icon (node) (item-icon node))
(defun (setf node-icon) (icon node) (setf (item-icon node) icon))

(defun default-children-predicate (node) (declare (ignore node)) t)

(defun refresh-visible-tree (tree)
  ; The back end needs to fill these in...
  (let ((nodes (make-array 0 :adjustable t :fill-pointer 0)))
    (labels ((visit (node)
               (vector-push-extend node nodes)
               (when (eq (node-state node) :expanded)
                 (map nil #'visit (node-children node)))))
      (map nil #'visit (tree-control-root-nodes tree)))
    (setf (tree-visible-nodes tree) nodes
          (%collection-items tree) (map 'vector #'node-object nodes))
    (repaint tree)))

(defun rebuild-tree-roots (tree roots)
  (setf (%tree-roots tree) (map 'vector #'identity roots)
        (tree-control-root-nodes tree) (map 'vector (lambda (object) (make-node tree object)) roots))
  (labels ((open-level (node depth)
             (when (and (plusp depth) (tree-node-has-children-p tree node))
               (open-tree-node tree node)
               (map nil (lambda (child) (open-level child (1- depth))) (node-children node)))))
    (map nil (lambda (node) (open-level node (tree-control-initial-depth tree)))
         (tree-control-root-nodes tree)))
  (refresh-visible-tree tree))

(defun (setf tree-control-roots) (roots tree)
  (with-preserved-selection (tree) (rebuild-tree-roots tree roots))
  roots)

(defmethod gadget-items-setter (items (tree tree-control))
  (declare (ignore items))
  (error "Use (SETF TREE-CONTROL-ROOTS) to set the items of a tree control"))

;/ Gadget state

(defmethod update-gadget ((tree tree-control))
  (setf (gadget-state tree) (gadget-state tree)))

(defun tree-control-expanded-objects (tree)
  (let ((objects (make-array 0 :adjustable t :fill-pointer 0)) (depth 0))
    (loop for node across (tree-visible-nodes tree)
          when (eq (node-state node) :expanded)
          do (vector-push-extend (node-object node) objects)
             (setf depth (max depth (node-generation node))))
    (values objects depth)))

(defun tree-control-expanded-objects-setter (objects tree &key (depth 1))
  (with-preserved-selection (tree)
    (labels ((expand-one (node)
               (when (find-if (lambda (object) (funcall (gadget-test tree) (node-object node) object))
                              objects)
                 (open-tree-node tree node)
                 (when (<= (node-generation node) depth)
                   (map nil #'expand-one (node-children node))))))
      (map nil #'expand-one (tree-control-root-nodes tree)))
    (refresh-visible-tree tree))
  objects)

(defun (setf tree-control-expanded-objects) (objects tree &key (depth 1))
  (tree-control-expanded-objects-setter objects tree :depth depth))

(defun tree-control-expanded-object-count (tree)
  (multiple-value-bind (objects depth) (tree-control-expanded-objects tree)
    (values (length objects) depth)))

(defstruct tree-control-state roots expanded-objects expanded-depth value selection-p)

(defmethod gadget-state ((tree tree-control))
  (multiple-value-bind (objects depth) (tree-control-expanded-objects tree)
    (make-tree-control-state :roots (copy-seq (tree-control-roots tree))
                             :expanded-objects objects :expanded-depth depth
                             :value (gadget-value tree)
                             :selection-p (plusp (length (gadget-selection tree))))))

(defmethod gadget-state-setter ((state tree-control-state) (tree tree-control))
  (setf (gadget-selection tree) #())
  ;; Replay the saved expansions, even if a node initially opened by :DEPTH was closed.
  (let ((initial-depth (tree-control-initial-depth tree)))
    (unwind-protect
         (progn (setf (tree-control-initial-depth tree) 0)
                (rebuild-tree-roots tree (tree-control-state-roots state)))
      (setf (tree-control-initial-depth tree) initial-depth)))
  (tree-control-expanded-objects-setter (tree-control-state-expanded-objects state) tree
                                        :depth (tree-control-state-expanded-depth state))
  (when (tree-control-state-selection-p state)
    (setf (gadget-value tree) (tree-control-state-value state)))
  state)

;/ Tree controls nodes

(defun make-node (tree object &rest initargs)
  (apply #'do-make-node tree 'tree-node :object object initargs))

(defgeneric do-make-node (tree node-class &rest initargs))
(defmethod do-make-node ((tree tree-control) node-class &rest initargs)
  (apply #'make-instance node-class initargs))

(defun find-node (tree object &key node)
  (do-find-node tree object :node node))

(defgeneric do-find-node (tree object &key node))
(defmethod do-find-node ((tree tree-control) object &key node)
  (labels ((search-nodes (nodes)
             (loop for candidate across nodes
                   for found = (if (funcall (gadget-test tree) (node-object candidate) object)
                                   candidate (search-nodes (node-children candidate)))
                   when found return found)))
    (search-nodes (if node (node-children node) (tree-control-root-nodes tree)))))

(defun attach-tree-node (parent node)
  (if parent
      (setf (node-generation node) (1+ (node-generation parent))
            (node-parents node) (vector parent))
      (setf (node-generation node) 0 (node-parents node) #()))
  (map nil (lambda (child) (attach-tree-node node child)) (node-children node))
  node)

; AFTER indicates which root to place the new root after
(defun add-node (tree parent node &key after)
  (do-add-node tree parent node :after after))

(defgeneric do-add-node (tree parent node &key after))
(defmethod do-add-node ((tree tree-control) parent node &key after)
  (let* ((root-p (eq tree parent))
         (siblings (if root-p (tree-control-root-nodes tree) (node-children parent)))
         (position (and after (position after siblings)))
         (index (if position (1+ position) (length siblings))))
    (attach-tree-node (unless root-p parent) node)
    (with-preserved-selection (tree)
      (if root-p
          (progn
            ; Insert the new node into the set of roots
            ;--- I'm ashamed...
            (setf (tree-control-root-nodes tree) (insert-collection-element siblings node index)
                (%tree-roots tree) (insert-collection-element (tree-control-roots tree) (node-object node) index)))
          ; AFTER indicates which of NODE's children to place the new node after
          (setf (%node-children parent) (insert-collection-element siblings node index)
                (node-state parent) (or (node-state parent) :contracted)))
      (refresh-visible-tree tree)))
  node)

(defgeneric do-add-nodes (tree parent nodes &key after))
(defmethod do-add-nodes ((tree tree-control) parent nodes &key after)
  (map nil (lambda (node) (do-add-node tree parent node :after after)) nodes))

(defun remove-node (tree node)
  (do-remove-node tree node))

(defgeneric do-remove-node (tree node))
(defmethod do-remove-node ((tree tree-control) node)
  (let* ((parent (when (plusp (length (node-parents node))) (aref (node-parents node) 0)))
         (siblings (if parent (node-children parent) (tree-control-root-nodes tree)))
         (index (position node siblings)))
    (when index
      (with-preserved-selection (tree)
        (if parent (setf (%node-children parent) (remove-collection-element siblings index))
            (setf (tree-control-root-nodes tree) (remove-collection-element siblings index) ; just in case...
                  (%tree-roots tree) (remove-collection-element (tree-control-roots tree) index)))
        (setf (node-parents node) #())
        (refresh-visible-tree tree))
      node)))

(defmethod (setf node-children) (children (node tree-node))
  (setf (node-state node) nil
        (%node-children node) (map 'vector (lambda (child) (attach-tree-node node child)) children))
  children)

(defun tree-node-has-children-p (tree node)
  (if (node-state node) (plusp (length (node-children node)))
      (funcall (tree-control-children-predicate tree) (node-object node))))

(defun open-tree-node (tree node)
  (unless (node-state node)
    ; If no items have ever been added, do it now
    (when (tree-node-has-children-p tree node)
      (setf (%node-children node)
            (map 'vector (lambda (object) (attach-tree-node node (make-node tree object)))
                 (funcall (tree-control-children-generator tree) (node-object node)))))
    (setf (node-state node) :contracted))
  (setf (node-state node) :expanded))

(defun expand-node (tree node)
  (do-expand-node tree node))

(defgeneric do-expand-node (tree node))
(defmethod do-expand-node ((tree tree-control) node)
  (unless (eq (node-state node) :expanded)
    (with-preserved-selection (tree) (open-tree-node tree node) (refresh-visible-tree tree)))
  node)

(defun contract-node (tree node)
  (do-contract-node tree node))

(defgeneric do-contract-node (tree node))
(defmethod do-contract-node ((tree tree-control) node)
  (when (eq (node-state node) :expanded)
    (with-preserved-selection (tree)
      (setf (node-state node) :contracted)
      (refresh-visible-tree tree)))
  node)

(defun ensure-node-visible (tree node)
  ; The back-end is expected to fill this in
  (when (plusp (length (node-parents node)))
    (let ((parent (aref (node-parents node) 0)))
      (ensure-node-visible tree parent)
      (expand-node tree parent)))
  node)

;/ Node state changed callback

(defun execute-node-state-changed-callback (tree node)
  (let ((callback (tree-node-state-changed-callback tree)))
    (when callback (funcall callback tree node))))

(defun tree-node-x (node) (+ 6 (* 16 (node-generation node))))

(defmethod collection-click ((tree tree-control) x y event)
  (let ((index (floor y +collection-row-height+)))
    (when (< -1 index (length (tree-visible-nodes tree)))
      (let* ((node (aref (tree-visible-nodes tree) index)) (left (tree-node-x node)))
        (if (and (tree-control-show-buttons-p tree) (<= left x (+ left 12))
                 (tree-node-has-children-p tree node))
            (unless (typep event 'double-click-event)
              (if (eq (node-state node) :expanded) (contract-node tree node) (expand-node tree node))
              (execute-node-state-changed-callback tree node))
            (call-next-method))))))

(defmethod paint-collection-row ((tree tree-control) medium object index y selected-p)
  (let* ((node (aref (tree-visible-nodes tree) index)) (left (tree-node-x node))
         (text-color (if selected-p #xffffff #x222222)))
    (when (and (tree-control-show-edges-p tree)
               (or (> (node-generation node) 1)
                   (and (= (node-generation node) 1) (tree-control-show-root-edges-p tree))))
      (draw-line medium (- left 9) y (- left 9) (+ y 10) :color text-color)
      (draw-line medium (- left 9) (+ y 10) (1- left) (+ y 10) :color text-color))
    (when (and (tree-control-show-buttons-p tree) (tree-node-has-children-p tree node))
      (draw-text medium (if (eq (node-state node) :expanded) "-" "+") left (+ y 15) :color text-color))
    (draw-text medium (or (node-label node) (collection-gadget-item-label tree object))
               (+ left 15) (+ y 15) :color text-color)))
