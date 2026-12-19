;;; Module:       duim-gadgets-internals
;;; Synopsis:     DUIM gadgets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Table controls

(defconstant <table-control-view> (one-of :|table| :|list| :|small-icon| :|large-icon|))

; The items in a table control are layed out as a sets of rows,
; and the rows can have multiple columns
; Note that items are not modelled as sheets!
(defclass <table-control>
    (<bordered-gadget-mixin>
     <scrolling-gadget-mixin>
     <action-gadget-mixin>
     <key-press-gadget-mixin>
     <popup-menu-gadget-mixin>
     <basic-choice-gadget>) ((dylan-slot
  sealed constant slot gadget-lines :: false-or (<integer>) = nil ,
    :init-keyword :lines) (dylan-slot
  sealed slot table-control-view :: <table-control-view> = :|table| ,
    :init-keyword :view ,
    :setter %table-control-view-setter) (dylan-slot
  ; Takes an object, produces two icons -- a small and a large icon
  sealed constant slot table-control-icon-function :: false-or (<function>) = nil ,
    :init-keyword :icon-function) (dylan-slot
  ; Describes each column in the table
  sealed slot table-control-columns :: <sequence> = make (<stretchy-vector>) ,
    :init-keyword :columns)) (declare (dylan-modifiers open abstract)))

; 'columns' is a vector of <table-column> objects...
; ...or your must supply 'headings' and 'generators'
(defmethod initialize
    ((pane <table-control>)
     &rest initargs
     &key (items (vector)) columns
     headings generators widths alignments callbacks) (declare (dylan-results))
  (funcall ; Ensure the items are in a stretchy vector so we can use 'add!' and 'remove!'
  apply next-method pane :items (as <stretchy-vector> items) initargs)
  (assert (or columns (and headings generators))
         "You must supply either columns, or headings and generators")
  (unless columns
    (assert (equal (size headings) (size generators))
           "There must be as many generators as there are headings")
    (when widths
      (assert (equal (size headings) (size widths))
             "There must be as many widths as there are headings"))
    (when alignments
      (assert (equal (size headings) (size alignments))
             "There must be as many alignments as there are headings"))
    (when callbacks
      (assert (equal (size headings) (size callbacks))
             "There must be as many callbacks as there are headings"))
    (let ((columns (make <stretchy-vector>))))
    (loop for i :: <integer> from 0 below size (headings) do
      (let ((heading (aref headings i))))
      (let ((generator (aref generators i))))
      (let ((width (or (and widths (aref widths i)) 100))))
      (let ((alignment (or (and alignments (aref alignments i)) :|left|))))
      (let ((callback (or (and callbacks (aref callbacks i)) nil))))
      (add! columns (make <table-column>
                         :heading heading
                         :width width
                         :alignment alignment
                         :generator generator
                         :callback callback)))
    (setf (table-control-columns pane) columns)))

(defmethod gadget-items-setter
    ((items <sequence>) (gadget <table-control>))
 (declare (dylan-results (items <sequence>)))
  (funcall ; Ensure the items are in a stretchy vector so we can use 'add!' and 'remove!'
  next-method (as <stretchy-vector> items) gadget))


(defclass <table-column> (<object>) ((dylan-slot
  constant slot table-column-heading :: <string> ,
    :required-init-keyword :heading) (dylan-slot
  constant slot table-column-width :: <integer> = 100 ,
    :init-keyword :width) (dylan-slot
  constant slot table-column-alignment :: <x-alignment> = :|left| ,
    :init-keyword :alignment) (dylan-slot
  constant slot table-column-generator :: <function> ,
    :required-init-keyword :generator) (dylan-slot
  constant slot table-column-callback :: false-or (<function>) = nil ,
    :init-keyword :callback)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<table-column>))
(define-domain initialize sealed <table-column>)

(defclass <table-item> (<item>) ((dylan-slot
  sealed constant slot item-object = nil ,
    :init-keyword :object)) (declare (dylan-modifiers open abstract)))

(define-protocol <<table-control>> <<list-control>>
  function (add-column
    control :: <table-control> column :: <table-column> index :: <integer>) (=>)
  function (remove-column
    control :: <table-control> index :: <integer>) (=>)
  function (do-add-column
    control :: <table-control> column :: <table-column> index :: <integer>) (=>)
  function (do-remove-column
    control :: <table-control> index :: <integer>) (=>)
  ; Views, etc
  getter (table-control-view
    table-control :: <table-control>) (=> view :: <table-control-view>)
  setter (table-control-view-setter
    view :: <table-control-view> table-control :: <table-control>)
 (=> view :: <table-control-view>))


(defmethod table-control-view-setter
    ((view <table-control-view>) (pane <table-control>))
 (declare (dylan-results (view <table-control-view>)))
  (setf (%table-control-view pane) view))

(defmethod make-item
    ((pane <table-control>) object &rest initargs &key) (declare (dylan-modifiers sealed))
 (declare (dylan-results (table-item <table-item>)))
  (apply do-make-item pane <table-item> :object object initargs))

(defmethod find-item
    ((pane <table-control>) object &key) (declare (dylan-modifiers sealed))
 (declare (dylan-results (node (false-or <table-item>))))
  (do-find-item pane object))

; AFTER indicates which item to place the new item after
(defmethod add-item
    ((pane <table-control>) (item <table-item>) &key after) (declare (dylan-modifiers sealed)) (declare (dylan-results))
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
    ((pane <table-control>) (item <table-item>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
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

(defmethod add-column
    ((pane <table-control>) (column <table-column>) (index <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (insert-at! (table-control-columns pane) column index)
  (do-add-column pane column index))

(defmethod remove-column
    ((pane <table-control>) (index <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (do-remove-column pane index)
  (remove-at! (table-control-columns pane) index))


;/ Column-click callbacks

(defclass <column-click-gadget-event> (<gadget-event>) ((dylan-slot
  sealed constant slot event-column :: <table-column> ,
    :required-init-keyword :column)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<column-click-gadget-event>))
(define-domain initialize sealed <column-click-gadget-event>)

(defmethod handle-event
    ((gadget <table-control>) (event <column-click-gadget-event>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((function (table-column-callback (event-column event)))))
  ;--- Perhaps this should pass both the gadget and the column
  (when function
    (function gadget)))

(defun distribute-column-click-callback
    ((gadget <table-control>) (column <table-column>)) (declare (dylan-results))
  (distribute-event (port gadget)
                   (make <column-click-gadget-event>
                        :gadget gadget
                        :column column)))
