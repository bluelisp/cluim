;;; Module:       duim-gadgets-internals
;;; Synopsis:     DUIM gadgets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Borders

; Outline panes draw a dark (foreground) border around a pane
(defclass <border>
    ; This stuff acts like <layout-pane>, but manages only a single child
    (<cached-space-requirement-mixin>
     <client-overridability-mixin>
     <wrapping-layout-mixin>
     <single-child-mixin>
     <bordered-gadget-mixin>
     <basic-gadget>) ((dylan-slot
  sealed slot border-thickness :: <integer> = 1 ,
    :init-keyword :thickness)) (declare (dylan-modifiers open abstract)))

(defmethod initialize
    ((gadget <border>) &key :type (borders nil))
  (next-method)
  (setf (border-type gadget) borders))

; Options can be any of the pane sizing options, plus THICKNESS: and TYPE:
(define-macro with-border
  (dylan-brace (with-border &rest ? options:expression
      ? child:body))
    => (dylan-brace let (equal _child ?) child                (funcall ; child is a single expression
         make <border> :child _child ? options)))

(defgeneric draw-border
    ((sheet <abstract-sheet>) (medium <abstract-medium>) (type <border-type>)
     (left <integer>) (top <integer>)
     (right <integer>) (bottom <integer>)) (declare (dylan-modifiers open))) (=>)

(defmethod draw-border
    ((sheet <sheet>) (medium <medium>) (type <border-type>)
     (left <integer>) (top <integer>)
     (right <integer>) (bottom <integer>)) (declare (dylan-results))
  (with-drawing-options medium :brush (default-foreground sheet)
    (draw-rectangle medium left top right bottom :filled? nil)))


;/ Spacing

; Spacing panes leaves whitespace (background) around a pane
(defclass <spacing>
    ;--- Like <layout-pane>, but manages only a single child
    (<cached-space-requirement-mixin>
     <client-overridability-mixin>
     <wrapping-layout-mixin>
     <single-child-mixin>
     <basic-gadget>) ((dylan-slot
  sealed slot border-thickness :: <integer> = 1 ,
    :init-keyword :thickness)) (declare (dylan-modifiers open abstract)))

(defmethod border-type
    ((pane <spacing>)) (declare (dylan-results (type (singleton nil))))
  nil)

(defmethod initialize ((sheet <spacing>) &key spacing) (declare (dylan-results))
  (next-method)
  (when spacing
    (setf (border-thickness sheet) spacing)))

; Options can be any of the pane sizing options, plus THICKNESS:
(define-macro with-spacing
  (dylan-brace (with-spacing &rest ? options:expression
      ? child:body))
    => (dylan-brace let (equal _child ?) child                (funcall ; child is a single expression
         make <spacing> :child _child ? options)))


;/ Group boxes, aka labelled borders

(defclass <group-box>
    (<labelled-gadget-mixin>
     <border>) ((dylan-slot
  sealed slot group-box-label-position :: <vertical-position> = :|top| ,
    :init-keyword :label-position)) (declare (dylan-modifiers open abstract)))

(define-macro grouping
  (dylan-brace (grouping ? label:expression)
      ? child:body
    end)
    => (dylan-brace let (equal _child ?) child                (funcall ; child is a single expression
         make <group-box> :child _child :label ? label))
  (dylan-brace (grouping ? label:expression &rest ? options:expression)
      ? child:body
    end)
    => (dylan-brace let (equal _child ?) child                (funcall ; child is a single expression
         make <group-box> ? options :child _child :label ? label)))
