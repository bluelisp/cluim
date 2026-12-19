;;; Module:       duim-layouts-internals
;;; Synopsis:     DUIM layouts
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Concrete pane classes

;/ Useful classes for building concrete panes and gadgets

; Subclass this if you want to create a basic leaf pane, that is, a sheet that
; lives at the leaf of the sheet tree that obeys the layout protocols.
; If you want to do output to it, mix in one of the <sheet-with-medium-mixin> classes.
; If you want to do input from it, min in one of the <sheet-with-event-queue> classes.
; If you want to do repaint it, mix in of the <sheet-with-repainting-mixin> classes.
(defclass <leaf-pane>
    (<cached-space-requirement-mixin>
     <client-overridability-mixin>
     <space-requirement-mixin>
     <leaf-layout-mixin>
     <basic-sheet>) () (declare (dylan-modifiers open abstract)))


; Subclass this if you want to create a basic composite pane.
; If you want to do input from it, mix in one of the <sheet-with-event-queue> classes.
; If you want to do repaint it, mix in one of the <sheet-with-repainting-mixin> classes.
(defclass <basic-composite-pane>
    (<cached-space-requirement-mixin>
     <composite-layout-mixin>
     <basic-sheet>) () (declare (dylan-modifiers open abstract)))


; Subclass this one if you want to create a composite pane with one child
(defclass <single-child-composite-pane>
    (<single-child-mixin>
     <basic-composite-pane>) () (declare (dylan-modifiers open abstract)))

; Subclass this one if you want to create a composite pane with multiple children
(defclass <multiple-child-composite-pane>
    (<multiple-child-mixin>
     <basic-composite-pane>) () (declare (dylan-modifiers open abstract)))


;/ Base class for concrete panes

(defclass <single-child-wrapping-pane>
    (<cached-space-requirement-mixin>
     <client-overridability-mixin>
     <wrapping-layout-mixin>
     <single-child-mixin>
     <basic-sheet>) () (declare (dylan-modifiers open abstract)))

(defclass <multiple-child-wrapping-pane>
    (<cached-space-requirement-mixin>
     <client-overridability-mixin>
     <wrapping-layout-mixin>
     <multiple-child-mixin>
     <basic-sheet>) () (declare (dylan-modifiers open abstract)))


;/ Support for user-defined "embedded" panes

(defclass <basic-user-pane>
    (<single-child-wrapping-pane>) ((dylan-slot
  sealed slot %pane-framem :: false-or (<frame-manager>) = nil) (dylan-slot
  sealed slot %pane-layout :: false-or (<abstract-sheet>) = nil)) (declare (dylan-modifiers open abstract)))

(defmethod initialize ((pane <basic-user-pane>) &key :frame-manager framem)
  (next-method)
  (setf (%pane-framem pane) framem)
  (unless (sheet-child pane)
    (let ((new-child (pane-layout pane))))
    (cond (new-child
      (setf (sheet-child pane) new-child)))))

(defgeneric pane-layout
    ((pane <abstract-sheet>)) (declare (dylan-modifiers open))) (=> sheet :: (false-or <abstract-sheet>))

(defmethod pane-layout
    ((pane <basic-user-pane>)) (declare (dylan-results (sheet (false-or <abstract-sheet>))))
  nil)

; The current pane in this thread
(defparameter *current-pane* nil (declare (dylan-modifiers thread)))

(defun current-pane () (declare (dylan-modifiers inline)) *current-pane*)


(define-macro pane-definer
  (dylan-brace define ? modifiers:* pane ? : (name ? superclasses:*) ? slots:* end)
    => (dylan-brace define ? modifiers pane-class ? (name ? superclasses) ? slots end
         define pane-generators ? (name ? superclasses) ? slots end
         define pane-layout ? (name ? superclasses) ? slots end))

(define-macro pane-class-definer
  (dylan-brace define ? modifiers:* pane-class ? : (name) ? slots:* end)
    => (dylan-brace define ? modifiers class ? (name <basic-user-pane>) ? slots end)
  (dylan-brace define ? modifiers:* pane-class ? : (name ? superclasses:*) ? slots:* end)
    => (dylan-brace define ? modifiers class ? (name ? superclasses <basic-user-pane>) ? slots end)
 :slots
  (dylan-brace) => (dylan-brace)
  (dylan-brace ? slot:* ...) => (dylan-brace ? slot ...)
 :slot
  (dylan-brace ? modifiers:* pane ? : (name ? pane:variable) ? : body)
    => (dylan-brace ? modifiers slot ? name ## "-pane" :: (equal (false-or <abstract-sheet>) nil))
  (dylan-brace (layout ? pane:variable) ? : body) => (dylan-brace)                ; uses %pane-layout slot
  ; Catch 'slot', 'keyword', and so forth
  (dylan-brace ? other:*) => (dylan-brace ? other))

(define-macro pane-generators-definer
  (dylan-brace define pane-generators ? (class:name ? superclasses:*) end)
    => (dylan-brace)
  (dylan-brace define pane-generators ? (class:name ? superclasses:*)
      pane ? : (name ? pane:variable) ? : body ? more-slots:*
    end)
    => (dylan-brace define (local-method ? (name) (values ? pane :: ? class)
           (let ((framem ?))) (%pane-framem pane)
           ? (? pane) name ## (or "-pane"
           (values ? (? pane) name ## (setf "-pane"
                (with-frame-manager framem
                     (dynamic-bind (equal *current-pane* ?) pane
                       ? body))))))
         define pane-generators ? (class ? superclasses) ? more-slots end)
  (dylan-brace define pane-generators ? (class:name ? superclasses:*)
      ? non-pane-slot:* ? more-slots:*
    end)
    => (dylan-brace define pane-generators ? (class ? superclasses) ? more-slots end))

(define-macro pane-layout-definer
  (dylan-brace define pane-layout ? (class:name ? superclasses:*) end)
    => (dylan-brace)
  (dylan-brace define pane-layout ? (class:name ? superclasses:*)
      (layout ? pane:variable) ? : body ? more-slots:*
    end)
    => (dylan-brace define (local-method pane-layout (? (pane ?) class) (declare (dylan-results (sheet (false-or <abstract-sheet>))))
           (let ((framem ?))) (%pane-framem pane)
           ? (or (%pane-layout pane)
           (values ? (setf (%pane-layout pane)
                (with-frame-manager framem
                     (dynamic-bind (equal *current-pane* ?) pane
                       ? body)))))))
  (dylan-brace define pane-layout ? (class:name ? superclasses:*)
      ? non-layout-slot:* ? more-slots:*
    end)
    => (dylan-brace define pane-layout ? (class ? superclasses) ? more-slots end))


;/ Top level sheets

;--- Maybe we should define <top-level-sheet> in Duim-Sheets, and
;--- this should be called <top-level-layout>?
(defclass <top-level-sheet>
    (<single-child-wrapping-pane>) ((dylan-slot
  sealed slot display :: false-or (<display>) = nil ,
    :init-keyword :display ,
    :setter %display-setter) (dylan-slot
  sealed slot sheet-frame :: false-or (<frame>) = nil ,
    :init-keyword :frame ,
    :setter %frame-setter) (dylan-slot
  sealed slot frame-manager :: false-or (<frame-manager>) = nil ,
    :init-keyword :frame-manager ,
    :setter %frame-manager-setter) (dylan-slot
  ; For use in embedded frames, e.g., OLE and Netscape.
  ; Note that the container is a native window system object.
  sealed slot sheet-container = nil ,
    :init-keyword :container) (dylan-slot
  sealed slot sheet-container-region = nil ,
    :init-keyword :container-region)) (declare (dylan-modifiers open abstract)))

(defmethod top-level-sheet
    ((sheet <top-level-sheet>)) (declare (dylan-results (sheet <top-level-sheet>)))
  sheet)

(defmethod display-setter
    ((_display (false-or <display>)) (sheet <top-level-sheet>))
 (declare (dylan-results (display (false-or <display>))))
  (setf (%display sheet) _display))

(defmethod sheet-frame-setter
    ((frame (false-or <frame>)) (sheet <top-level-sheet>))
 (declare (dylan-results (frame (false-or <frame>))))
  (setf (%frame sheet) frame))

(defmethod frame-manager-setter
    ((framem (false-or <frame-manager>)) (sheet <top-level-sheet>))
 (declare (dylan-results (framem (false-or <frame-manager>))))
  (setf (%frame-manager sheet) framem))

; When a sheet changes size, this can be used to notify its parent so
; that the new layout gets propagated up the sheet tree.  Note that this
; starts the relayout process at the sheet itself, not its parent (as the
; name of the function would seem to imply).
; "Sideways" because 'relayout-parent' is a forward reference from DUIM-Sheets.
;--- We should maybe do something to protect users from calling this
;--- before the sheets are mirrored, since 'compose-space' will blow out
(defmethod relayout-parent
    ((sheet <sheet>) &key width height) (declare (dylan-modifiers sideways)) (declare (dylan-results (did-layout? <boolean>)))
  (when (sheet-attached? sheet)                (funcall ; be forgiving
    reset-space-requirement sheet)        ; force 'compose-space' to run anew...
    (multiple-value-bind (old-width old-height) (box-size sheet))
    (let ((space-req (compose-space sheet
                                  :width (or width old-width)
                                  :height (or height old-height)))))
    (multiple-value-bind (w w- w+ h h- h+) (space-requirement-components sheet space-req))
    (ignore w- w+ h- h+)
    (let ((new-width w)) (declare (dylan-type new-width <integer>)))
    (let ((new-height h)) (declare (dylan-type new-height <integer>)))
    (unless (sheet-layed-out-to-size? sheet new-width new-height)
      (let ((parent (sheet-parent sheet))))
      (setf (sheet-layed-out? sheet) nil)
      (when (or (or (not parent) (display? parent)) (not (relayout-parent parent)))
        (set-sheet-size sheet new-width new-height)
        t))))


;/ Simple user panes

(defgeneric pane-display-function
    ((pane <abstract-sheet>)) (declare (dylan-modifiers open))) (=> function :: (false-or <function>))

(defclass <pane-display-function-mixin> (<abstract-sheet>) ((dylan-slot
  slot pane-display-function :: false-or (<function>) = nil ,
    :init-keyword :display-function)) (declare (dylan-modifiers open abstract)))

(defmethod handle-repaint
    ((pane <pane-display-function-mixin>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (let ((function (pane-display-function pane))))
  (when function
    (function pane medium region)))


;/ Simple panes

; A pane that provides event handling, but no drawing surface.  Repainting
; should get done on the medium of some parent.
;--- When unmirrored sheets like this get moved, they need to arrange for
;--- their parent to be repainted.  Where should this be done?
(defclass <simple-pane>
    (<standard-input-mixin>
     <standard-repainting-mixin>
     <pane-display-function-mixin>
     <multiple-child-wrapping-pane>) () (declare (dylan-modifiers open abstract)))

(defmethod handle-repaint
    ((sheet <simple-pane>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (ignore medium region)
  (cond ((pane-display-function sheet)
    (next-method))
  (t
    (error "The pane %= has no display function and no 'handle-repaint' method" sheet))))

(defmethod sheet-handles-keyboard?
    ((sheet <simple-pane>)) (declare (dylan-results (true? <boolean>)))
  (sheet-accepts-focus? sheet))

(defclass <concrete-simple-pane> (<simple-pane>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<concrete-simple-pane>))
(define-domain initialize sealed <concrete-simple-pane>)

(defmethod make
    ((class (eql <simple-pane>)) &rest initargs &key &allow-other-keys) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (pane <concrete-simple-pane>)))
  (apply make <concrete-simple-pane> initargs))


;/ Drawing panes

; A pane that provides event handling and a drawing surface.  Note that a
; drawing pane can be wrapped around a layout pane to provide a medium for
; all the children of the layout pane.
; Note well! Back ends must supply a 'port-handles-repaint?' method for this!
(defclass <drawing-pane>
    (<standard-input-mixin>
     <standard-repainting-mixin>
     <permanent-medium-mixin>                ; drawing panes always want a medium
     <mirrored-sheet-mixin>                ; mirroring them gives better behavior, too
     <sheet-with-caret-mixin>
     <pane-display-function-mixin>
     <multiple-child-wrapping-pane>) () (declare (dylan-modifiers open abstract)))

(defmethod sheet-handles-keyboard?
    ((sheet <drawing-pane>)) (declare (dylan-results (true? <boolean>)))
  (sheet-accepts-focus? sheet))

(defclass <concrete-drawing-pane> (<drawing-pane>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<concrete-drawing-pane>))
(define-domain initialize sealed <concrete-drawing-pane>)

(defmethod make
    ((class (eql <drawing-pane>)) &rest initargs &key &allow-other-keys) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (pane <concrete-drawing-pane>)))
  (apply make <concrete-drawing-pane> initargs))


;/ Null panes

; This acts as a filler, and nothing more
(defclass <null-pane>
    (<leaf-pane>) () (declare (dylan-modifiers open abstract)))

(defmethod default-space-requirement
    ((pane <null-pane>)
     &key width min-width max-width height min-height max-height)
 (declare (dylan-results (space-req <space-requirement>)))
  (make <space-requirement>
       :width (or width 1) :height (or height 1)
       :min-width (or min-width 0) :min-height (or min-height 0)
       :max-width (or (or max-width width) 1) :max-height (or (or max-height height) 1)))

(defclass <concrete-null-pane> (<null-pane>) ((dylan-slot
  keyword :accepts-focus? = nil)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<concrete-null-pane>))
(define-domain initialize sealed <concrete-null-pane>)

(defmethod make
    ((class (eql <null-pane>)) &rest initargs &key &allow-other-keys) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (pane <concrete-null-pane>)))
  (apply make <concrete-null-pane> initargs))
