;;; Module:       duim-gadget-panes-internals
;;; Synopsis:     DUIM concrete gadget panes
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Simple implementation of splitter panes

(defclass <row-splitter-pane>
    (<row-splitter>
     <single-child-wrapping-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <frame-manager>) (class (eql <row-splitter>)) &key) (declare (dylan-modifiers sideways))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <row-splitter-pane> nil))

(define-domain make sealed singleton (<row-splitter-pane>))
(define-domain initialize sealed <row-splitter-pane>)

(defmethod initialize
    ((pane <row-splitter-pane>) &key children) (declare (dylan-results))
  (next-method)
  (setf (sheet-child pane)
    (splitter-pane-layout pane children
                            :child-orientation :|vertical|)))

(defmethod gadget-ratios-setter
    ((ratios <sequence>) (pane <row-splitter-pane>))
 (declare (dylan-results (ratios <sequence>)))
  (next-method)
  (let ((layout (sheet-child pane))) (declare (dylan-type layout <layout>)))
  (setf (layout-x-ratios layout) (splitter-pane-layout-ratios pane ratios))
  (cond ((sheet-layed-out? layout)
    (relayout-children layout)))
  ratios)


(defclass <column-splitter-pane>
    (<column-splitter>
     <single-child-wrapping-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <frame-manager>) (class (eql <column-splitter>)) &key) (declare (dylan-modifiers sideways))
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <column-splitter-pane> nil))

(define-domain make sealed singleton (<column-splitter-pane>))
(define-domain initialize sealed <column-splitter-pane>)

(defmethod initialize
    ((pane <column-splitter-pane>) &key children) (declare (dylan-results))
  (next-method)
  (setf (sheet-child pane)
    (splitter-pane-layout pane children
                            :child-orientation :|horizontal|)))

(defmethod gadget-ratios-setter
    ((ratios (false-or <sequence>)) (pane <column-splitter-pane>))
 (declare (dylan-results (ratios (false-or <sequence>))))
  (next-method)
  (let ((layout (sheet-child pane))) (declare (dylan-type layout <layout>)))
  (setf (layout-y-ratios layout) (splitter-pane-layout-ratios pane ratios))
  (cond ((sheet-layed-out? layout)
    (relayout-children layout)))
  ratios)


(defmethod splitter-pane-layout
    ((pane <splitter>) (children <sequence>)
     &key (child-orientation <gadget-orientation>))
 (declare (dylan-results (layout <layout>)))
  (let ((ratios (gadget-ratios pane))))
  (let ((new-children (make <vector> :size (- (* (size children) 2) 1)))) (declare (dylan-type new-children <simple-object-vector>)))
  (loop for child in children ,
       i :: <integer> from 0 by 2 do
    (setf (aref new-children i) child))
  (let ((cursor (dylan-select child-orientation
                 :|horizontal| => :|vertical-thumb|
                 :|vertical| => :|horizontal-thumb|))))
  (loop for i :: <integer> from 1 below size (children) * 2 - 1 by 2 do
    (setf (aref new-children i)
      (make <splitter-separator-pane>
              :client pane :orientation child-orientation :cursor cursor
              :pane-1 (aref new-children (- i 1)) :pane-2 (aref new-children (+ i 1)))))
  (let ((layout-class (dylan-select child-orientation
                       :|horizontal| => <column-layout>
                       :|vertical| => <row-layout>))))
  (make layout-class
       :children new-children
       :ratios (splitter-pane-layout-ratios pane ratios)))

(defmethod splitter-pane-layout-ratios
    ((pane <splitter>) (ratios (false-or <sequence>)))
 (declare (dylan-results (ratios (false-or <sequence>))))
  (cond (ratios
    (let ((new-ratios (make <vector> :size (- (* (size ratios) 2) 1) :fill nil))) (declare (dylan-type new-ratios <simple-object-vector>)))
    (loop for ratio in ratios ,
         i :: <integer> from 0 by 2 do
      (setf (aref new-ratios i) ratio))
    new-ratios)))


;/ The separator between resizable panes...

(defclass <splitter-separator-pane>
    (<oriented-gadget-mixin>
     <no-value-gadget-mixin>
     <basic-gadget>
     <mirrored-sheet-mixin>
     <standard-input-mixin>
     <leaf-pane>) ((dylan-slot
  sealed slot %initial-position :: false-or (<integer>) = nil) (dylan-slot
  sealed slot %previous-position :: false-or (<integer>) = nil) (dylan-slot
  sealed constant slot %pane-1 :: false-or (<sheet>) = nil ,
    :init-keyword :pane-1) (dylan-slot
  sealed constant slot %pane-2 :: false-or (<sheet>) = nil ,
    :init-keyword :pane-2) (dylan-slot
  keyword :cursor = :|move|)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<splitter-separator-pane>))
(define-domain initialize sealed <splitter-separator-pane>)

; This is a mirrored sheet, but we do repainting ourselves...
(defmethod port-handles-repaint?
    ((port <port>) (pane <splitter-separator-pane>)) (declare (dylan-results (true? <boolean>)))
  nil)

; ...but the repainting doesn't actually do anything!
(defmethod handle-repaint
    ((pane <splitter-separator-pane>) (medium <medium>) (region <region>)) (declare (dylan-results))
  nil)


(defconstant $splitter-separator-thickness 4 (declare (dylan-type $splitter-separator-thickness <integer>)))

(defmethod do-compose-space
    ((pane <splitter-separator-pane>) &key width height)
 (declare (dylan-results (space-requirement <space-requirement>)))
  (dylan-select gadget-orientation (pane)
    :|horizontal| =>
      (make <space-requirement>
           :min-width 1 :width (or width 1) :max-width $fill
           :height $splitter-separator-thickness)
    :|vertical| =>
      (make <space-requirement>
           :width $splitter-separator-thickness
           :min-height 1 :height (or height 1) :max-height $fill)))


(defmethod handle-event
    ((pane <splitter-separator-pane>) (event <button-press-event>)) (declare (dylan-results))
  (let ((pointer (event-pointer event))))
  (setf (pointer-grabbed? pointer) pane)
  (multiple-value-bind (x y) (sheet-position pane))
  (dylan-select gadget-orientation (pane)
    :|horizontal| =>
      (setf (%initial-position pane) y)
      (setf (%previous-position pane) y)
    :|vertical| =>
      (setf (%initial-position pane) x)
      (setf (%previous-position pane) x))
  (funcall ; Ensure the separator is at the top of the Z-order
  raise-sheet pane :activate? nil))

(defmethod handle-event
    ((pane <splitter-separator-pane>) (event <button-release-event>)) (declare (dylan-results))
  (let ((pointer (event-pointer event))))
  (setf (pointer-grabbed? pointer) nil)
  (when (%initial-position pane)
    (let ((splitter (gadget-client pane))) (declare (dylan-type splitter <splitter>)))
    (let ((layout (sheet-child splitter))) (declare (dylan-type layout <layout>)))
    (let ((pane1 (%pane-1 pane))))
    (let ((pane2 (%pane-2 pane))))
    (multiple-value-bind (x y) (sheet-position pane))
    (multiple-value-bind (tx ty) (transform-position (sheet-transform pane) (event-x event) (event-y event)))
    (multiple-value-bind (l1 t1 r1 b1) (sheet-edges pane1))
    (multiple-value-bind (l2 t2 r2 b2) (sheet-edges pane2))
    (let ((new-ratios (dylan-select gadget-orientation (pane)
          :|horizontal| =>
            (let ((dy (- ty (%initial-position pane)))))
            ; Enforce the size constraints
            ;--- We should really enforce both min and max size constraints!
            (let ((shrink (cond ((< dy 0) pane1) (t pane2)))))
            (let ((space-req (compose-space shrink))))
            (let ((min-height (space-requirement-min-height shrink space-req))))
            (multiple-value-bind (width height) (sheet-size shrink))
            (cond ((< dy 0)
              (when (< (+ height dy) min-height)
                (setf dy (- min-height height))))
            (t
              (when (< (- height dy) min-height)
                (setf dy (- height min-height)))))
            (set-sheet-edges pane1 l1 t1 r1 (+ b1 dy))
            (set-sheet-edges pane2 l2 (+ t2 dy) r2 b2)
            (set-sheet-position pane x (+ (%initial-position pane) dy))
            (local (local-method sheet-height ((sheet <sheet>)) (declare (dylan-results height))
                    (multiple-value-bind (width height) (sheet-size sheet))
                    (ignore width)
                    height))
            ; Ensure that the resized panes remain OK if the frame resizes
            (let ((ratios (map-as <vector> sheet-height (sheet-children layout)))))
            (setf (layout-y-ratios layout) ratios)
          :|vertical| =>
            (let ((dx (- tx (%initial-position pane)))))
            ; Enforce the size constraints
            ;--- We should really enforce both min and max size constraints!
            (let ((shrink (cond ((< dx 0) pane1) (t pane2)))))
            (let ((space-req (compose-space shrink))))
            (let ((min-width (space-requirement-min-width shrink space-req))))
            (multiple-value-bind (width height) (sheet-size shrink))
            (let ((new-width (max (- width (abs dx)) min-width))))
            (cond ((< dx 0)
              (when (< (+ width dx) min-width)
                (setf dx (- min-width width))))
            (t
              (when (< (- width dx) min-width)
                (setf dx (- width min-width)))))
            (set-sheet-edges pane1 l1 t1 (+ r1 dx) b1)
            (set-sheet-edges pane2 (+ l2 dx) t2 r2 b2)
            (set-sheet-position pane (+ (%initial-position pane) dx) y)
            (local (local-method sheet-width ((sheet <sheet>)) (declare (dylan-results height))
                    (multiple-value-bind (width height) (sheet-size sheet))
                    (ignore height)
                    width))
            (let ((ratios (map-as <vector> sheet-width (sheet-children layout)))))
            (setf (layout-x-ratios layout) ratios)))) (declare (dylan-type new-ratios <simple-object-vector>)))
    (let ((new-ratios-size (size new-ratios))))
    (let ((splitter-ratios (make <vector> :size (+ (floor/ new-ratios-size 2) 1)))) (declare (dylan-type splitter-ratios <simple-object-vector>)))
    (loop for i :: <integer> from 0 ,
         j :: <integer> from 0 below new-ratios-size by 2 do
      (setf (aref splitter-ratios i) (aref new-ratios j)))
    (setf (gadget-ratios splitter) splitter-ratios)
    (execute-split-bar-moved-callback
      splitter (gadget-client splitter) (gadget-id splitter) pane1 pane2)
    (setf (%initial-position pane) nil)
    (setf (%previous-position pane) nil)))

(defmethod handle-event
    ((pane <splitter-separator-pane>) (event <double-click-event>)) (declare (dylan-results))
  ; Ensure that we don't keep the mouse grabbed...
  (let ((pointer (event-pointer event))))
  (setf (pointer-grabbed? pointer) nil)
  (setf (%initial-position pane) nil)
  (setf (%previous-position pane) nil))

; Give feedback while dragging the separator
(defmethod handle-event
    ((pane <splitter-separator-pane>) (event <pointer-drag-event>)) (declare (dylan-results))
  (when (%initial-position pane)
    (multiple-value-bind (x y) (sheet-position pane))
    (multiple-value-bind (tx ty) (transform-position (sheet-transform pane) (event-x event) (event-y event)))
    (dylan-select gadget-orientation (pane)
      :|horizontal| =>
        (let ((dy (- ty (%previous-position pane)))))
        (let ((new-y (+ y dy))))
        (setf (%previous-position pane) new-y)
        (set-sheet-position pane x new-y)
      :|vertical| =>
        (let ((dx (- tx (%previous-position pane)))))
        (let ((new-x (+ x dx))))
        (setf (%previous-position pane) new-x)
        (set-sheet-position pane new-x y))))

(defmethod handle-event
    ((pane <splitter-separator-pane>) (event <key-press-event>)) (declare (dylan-results))
  ; Abort the operation if the user hits Escape
  (when (and (%initial-position pane) (eq (event-key-name event) :|escape|))
    (multiple-value-bind (x y) (sheet-position pane))
    (dylan-select gadget-orientation (pane)
      :|horizontal| =>
        (let ((y (%initial-position pane))))
        (set-sheet-position pane x y)
      :|vertical| =>
        (let ((x (%initial-position pane))))
        (set-sheet-position pane x y))
    (let ((pointer (port-pointer (port (event-sheet event))))))
    (setf (pointer-grabbed? pointer) nil)
    (setf (%initial-position pane) nil)
    (setf (%previous-position pane) nil)))
