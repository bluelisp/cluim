;;; Module:       duim-gadgets-internals
;;; Synopsis:     DUIM gadgets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ List controls

(defconstant <list-control-view> (one-of :|list| :|small-icon| :|large-icon|))

; The items in a list control are layed out in one or more columns
; Note that items are not modelled as sheets!
(defclass <list-control>
    (<bordered-gadget-mixin>
     <scrolling-gadget-mixin>
     <action-gadget-mixin>
     <key-press-gadget-mixin>
     <popup-menu-gadget-mixin>
     <basic-choice-gadget>) ((dylan-slot
  sealed constant slot gadget-lines :: false-or (<integer>) = nil ,
    :init-keyword :lines) (dylan-slot
  sealed slot list-control-view :: <list-control-view> = :|list| ,
    :init-keyword :view ,
    :setter %list-control-view-setter) (dylan-slot
  ; Takes an object, produces two icons -- a small and a large icon
  sealed constant slot list-control-icon-function :: false-or (<function>) = nil ,
    :init-keyword :icon-function)) (declare (dylan-modifiers open abstract)))

(defmethod initialize
    ((pane <list-control>)
     &rest initargs &key (items (vector))) (declare (dylan-results))
  (funcall ; Ensure the items are in a stretchy vector so we can use 'add!' and 'remove!'
  apply next-method pane :items (as <stretchy-vector> items) initargs))

(defmethod gadget-items-setter
    ((items <sequence>) (gadget <list-control>))
 (declare (dylan-results (items <sequence>)))
  (funcall ; Ensure the items are in a stretchy vector so we can use 'add!' and 'remove!'
  next-method (as <stretchy-vector> items) gadget))


; The superclass of list and table items and tree nodes...
(defclass <item> (<object>) () (declare (dylan-modifiers open abstract)))

(define-protocol <<item>>
  getter (item-object
    item :: <item>) (=> object)
  getter (item-label
    item :: <item>) (=> label :: (false-or <string>))
  setter (item-label-setter
    label :: (false-or <string>) item :: <item>) (=> label :: (false-or <string>))
  getter (item-icon
    item :: <item>) (=> icon :: (false-or <image>))
  setter (item-icon-setter
    icon :: (false-or <image>) item :: <item>) (=> icon :: (false-or <image>)))

(defclass <list-item> (<item>) ((dylan-slot
  sealed constant slot item-object = nil ,
    :init-keyword :object)) (declare (dylan-modifiers open abstract)))

; This protocol is shared by list controls and table controls
(define-protocol <<list-control>>
  function (make-item control object &key &allow-other-keys) (=> item)
  function (find-item control object &key &allow-other-keys) (=> item)
  function (add-item control item &key after) (=>)
  function (remove-item control item) (=>)
  ; Back-end function to make and find an item
  function (do-make-item control item-class &key &allow-other-keys) (=> item)
  function (do-find-item control object &key &allow-other-keys) (=> item)
  ; The concrete implementation should add the list item to the
  ; list control, and then re-layout and redisplay the list control
  function (do-add-item control item &key after) (=>)
  ; The concrete implementation should remove the list item from the
  ; list control, and then re-layout and redisplay the list control
  function (do-remove-item control item) (=>)
  ; Views, etc
  getter (list-control-view
    list-control :: <list-control>) (=> view :: <list-control-view>)
  setter (list-control-view-setter
    view :: <list-control-view> list-control :: <list-control>)
 (=> view :: <list-control-view>))


(defmethod list-control-view-setter
    ((view <list-control-view>) (pane <list-control>))
 (declare (dylan-results (view <list-control-view>)))
  (setf (%list-control-view pane) view))

(defmethod make-item
    ((pane <list-control>) object &rest initargs &key) (declare (dylan-modifiers sealed))
 (declare (dylan-results (list-item <list-item>)))
  (apply do-make-item pane <list-item> :object object initargs))

(defmethod find-item
    ((pane <list-control>) object &key) (declare (dylan-modifiers sealed))
 (declare (dylan-results (node (false-or <list-item>))))
  (do-find-item pane object))

; AFTER indicates which item to place the new item after
(defmethod add-item
    ((pane <list-control>) (item <list-item>) &key after) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (%items ; Update the set of items, bypassing 'note-gadget-items-changed'
  pane)
    (add! (as <stretchy-vector> (gadget-items pane)) (item-object item)))
  ; Update the selection by incrementing the indices of anything
  ; after the newly added item
  (when after
    (let ((index (position (gadget-items pane) (item-object after)))))
    (when index
      (let ((selection (gadget-selection pane))))
      (loop for i :: <integer> from 0 below size (selection) do
        (when (> (aref selection i) index)
          (setf (aref selection i) (+ (aref selection i) 1))))
      (setf (%selection pane) selection)))
  (do-add-item pane item :after after))

(defmethod remove-item
    ((pane <list-control>) (item <list-item>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (%items pane)
    (remove! (as <stretchy-vector> (gadget-items pane)) (item-object item)))
  ; Update the selection by decrementing the indices of anything
  ; after the deleted item
  (let ((index (position (gadget-items pane) (item-object item)))))
  (when index
    (let ((selection (remove (gadget-selection pane) index))))
    (loop for i :: <integer> from 0 below size (selection) do
      (when (> (aref selection i) index)
        (setf (aref selection i) (- (aref selection i) 1))))
    (setf (%selection pane) selection))
  (do-remove-item pane item))
