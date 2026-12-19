;;; Module:       duim-gadgets-internals
;;; Synopsis:     DUIM gadgets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(export '(list-control make-list-control list-control-view
          item list-item item-object item-label item-icon make-item find-item add-item remove-item))

;/ List controls

(deftype list-control-view () '(member :list :small-icon :large-icon))

; The items in a list control are layed out in one or more columns
; Note that items are not modelled as sheets!
(defclass list-control (basic-choice-gadget)
  ((view :initarg :view :initform :list :reader list-control-view :accessor %list-control-view)
   ; Takes an object, produces two icons -- a small and a large icon
   (icon-function :initarg :icon-function :initform nil :reader list-control-icon-function)))

(defun make-list-control (&rest initargs) (apply #'make-instance 'list-control initargs))

; Ensure the items are in a stretchy vector so we can use 'add!' and 'remove!'
;; The collection superclass instead copies sequences into replaceable CL vectors.
(defmethod initialize-instance :after ((pane list-control) &key)
  (check-type (list-control-view pane) list-control-view))

; Ensure the items are in a stretchy vector so we can use 'add!' and 'remove!'
;; The shared item setter makes the same copy on replacement.

; The superclass of list and table items and tree nodes...
(defclass item ()
  ((label :initarg :label :initform nil :accessor item-label)
   (icon :initarg :icon :initform nil :accessor item-icon)))

(defclass list-item (item)
  ((object :initarg :object :initform nil :reader item-object)))

; This protocol is shared by list controls and table controls
(defgeneric make-item (control object &rest initargs &key &allow-other-keys))
(defgeneric find-item (control object &key))
(defgeneric add-item (control item &key after))
(defgeneric remove-item (control item))
(defgeneric do-make-item (control class object &rest initargs))
(defgeneric do-find-item (control object))
(defgeneric do-add-item (control item after))
(defgeneric do-remove-item (control item))

; Back-end function to make and find an item
; The concrete implementation should add the list item to the
; list control, and then re-layout and redisplay the list control
; The concrete implementation should remove the list item from the
; list control, and then re-layout and redisplay the list control
; Views, etc

;; The row canvas owns display and selection. Item wrappers are data, not sheets.
(defgeneric control-item-class (pane))
(defmethod control-item-class ((pane basic-choice-gadget)) 'list-item)

(defmethod (setf list-control-view) (view (pane list-control))
  (check-type view list-control-view)
  (setf (%list-control-view pane) view)
  (repaint pane)
  view)

(defmethod make-item ((pane basic-choice-gadget) object &rest initargs &key)
  (apply #'do-make-item pane (control-item-class pane) object initargs))

(defmethod do-make-item ((pane basic-choice-gadget) class object &rest initargs)
  (apply #'make-instance class :object object initargs))

(defun collection-object-position (pane object)
  (position-if (lambda (item)
                 (funcall (gadget-test pane) (gadget-item-value pane item) object))
               (gadget-items pane)))

(defmethod find-item ((pane basic-choice-gadget) object &key)
  (do-find-item pane object))

(defmethod do-find-item ((pane basic-choice-gadget) object)
  (let ((index (collection-object-position pane object)))
    (when index (make-item pane (aref (gadget-items pane) index)))))

(defun collection-raw-position (pane object)
  (position-if (lambda (item) (funcall (gadget-test pane) item object))
               (gadget-items pane)))

(defun insert-collection-element (sequence element index)
  (check-type index (integer 0))
  (assert (<= index (length sequence)))
  (concatenate 'vector (subseq sequence 0 index) (vector element) (subseq sequence index)))

(defun remove-collection-element (sequence index)
  (check-type index (integer 0))
  (assert (< index (length sequence)))
  (concatenate 'vector (subseq sequence 0 index) (subseq sequence (1+ index))))

; AFTER indicates which item to place the new item after
(defmethod add-item ((pane basic-choice-gadget) (item item) &key after)
  (do-add-item pane item after))

(defmethod do-add-item ((pane basic-choice-gadget) (item item) after)
  (let* ((items (gadget-items pane))
         (after-index (and after (collection-raw-position pane (item-object after))))
         (index (if after-index (1+ after-index) (length items))))
    ; Update the set of items, bypassing 'note-gadget-items-changed'
    (setf (%collection-items pane) (insert-collection-element items (item-object item) index))
    ; Update the selection by incrementing the indices of anything
    ; after the newly added item
    (setf (%collection-selection pane)
          (map 'vector (lambda (i) (if (>= i index) (1+ i) i)) (gadget-selection pane)))
    (repaint pane)
    item))

(defmethod remove-item ((pane basic-choice-gadget) (item item))
  (do-remove-item pane item))

(defmethod do-remove-item ((pane basic-choice-gadget) (item item))
  (let ((index (collection-raw-position pane (item-object item))))
    (when index
      (setf (%collection-items pane) (remove-collection-element (gadget-items pane) index))
      ; Update the selection by decrementing the indices of anything
      ; after the deleted item
      (setf (%collection-selection pane)
            (map 'vector (lambda (i) (if (> i index) (1- i) i))
                 (remove index (gadget-selection pane))))
      (repaint pane)
      item)))
