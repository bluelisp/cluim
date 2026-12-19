;;; Module:       duim-layouts-internals
;;; Synopsis:     DUIM layouts
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(export '(leaf-pane basic-composite-pane single-child-composite-pane
          multiple-child-composite-pane single-child-wrapping-pane
          multiple-child-wrapping-pane basic-user-pane define-pane pane-layout
          current-pane top-level-sheet sheet-container sheet-container-region
          pane-display-function pane-display-function-mixin simple-pane
          drawing-pane null-pane sheet-handles-keyboard-p))

;/ Concrete pane classes

;/ Useful classes for building concrete panes and gadgets

; Subclass this if you want to create a basic leaf pane, that is, a sheet that
; lives at the leaf of the sheet tree that obeys the layout protocols.
; If you want to do output to it, mix in one of the <sheet-with-medium-mixin> classes.
; If you want to do input from it, min in one of the <sheet-with-event-queue> classes.
; If you want to do repaint it, mix in of the <sheet-with-repainting-mixin> classes.
(defclass leaf-pane
    (cached-space-requirement-mixin client-overridability-mixin
     space-requirement-mixin leaf-layout-mixin) ())


; Subclass this if you want to create a basic composite pane.
; If you want to do input from it, mix in one of the <sheet-with-event-queue> classes.
; If you want to do repaint it, mix in one of the <sheet-with-repainting-mixin> classes.
(defclass basic-composite-pane (cached-space-requirement-mixin composite-layout-mixin) ())


; Subclass this one if you want to create a composite pane with one child
(defclass single-child-composite-pane
    (single-child-mixin basic-composite-pane) ())

; Subclass this one if you want to create a composite pane with multiple children
(defclass multiple-child-composite-pane
    (multiple-child-mixin basic-composite-pane) ())


;/ Base class for concrete panes

(defclass single-child-wrapping-pane
    (cached-space-requirement-mixin wrapping-layout-mixin single-child-mixin) ())

(defclass multiple-child-wrapping-pane
    (cached-space-requirement-mixin wrapping-layout-mixin multiple-child-mixin) ())


;/ Support for user-defined "embedded" panes

(defclass basic-user-pane (single-child-wrapping-pane)
  ((%pane-framem :initform nil :initarg :frame-manager :reader frame-manager)
   (%pane-layout :initform nil)))

(defgeneric pane-layout (pane))

(defmethod initialize-instance :after ((pane basic-user-pane) &key)
  (unless (sheet-child pane)
    (let ((new-child (pane-layout pane)))
      (when new-child
        (setf (sheet-child pane) new-child)))))

(defmethod pane-layout ((pane basic-user-pane)) nil)

; The current pane in this thread
(defvar *current-pane* nil)
(defvar *current-frame-manager* nil)

(defun current-pane () *current-pane*)


(defmacro define-pane (name superclasses &body slots)
  "Define a user pane with ordinary CLOS slots, (:pane NAME (SELF) ...)
child generators and a (:layout (SELF) ...) expression. Cache each result."
  (let (fields methods)
    (dolist (slot slots)
      (case (and (consp slot) (first slot))
        ((:pane :layout)
         (let* ((layout (eq (first slot) :layout))
                (reader (if layout 'pane-layout (second slot)))
                (field (if layout '%pane-layout ; uses %pane-layout slot
                           (intern (format nil "~A-PANE" reader) *package*))))
           (unless layout (push `(,field :initform nil) fields))
           (destructuring-bind ((self) &body body) (if layout (cdr slot) (cddr slot))
             (push `(defmethod ,reader ((,self ,name))
                      (or (slot-value ,self ',field)
                          (setf (slot-value ,self ',field)
                                (let ((*current-frame-manager* (frame-manager ,self))
                                      (*current-pane* ,self))
                                  ,@body))))
                   methods))))
        ; Catch 'slot', 'keyword', and so forth
        (otherwise (push slot fields))))
    `(progn
       (defclass ,name (,@superclasses basic-user-pane) ,(nreverse fields))
       ,@(nreverse methods))))


;/ Top level sheets

;--- Maybe we should define <top-level-sheet> in Duim-Sheets, and
;--- this should be called <top-level-layout>?
(defclass top-level-sheet (single-child-wrapping-pane)
  ((display :initform nil :initarg :display :accessor display)
   (frame :initarg :frame :accessor sheet-frame)
   (frame-manager :initform nil :initarg :frame-manager :accessor frame-manager)
   ; For use in embedded frames, e.g., OLE and Netscape.
   ; Note that the container is a native window system object.
   (container :initform nil :initarg :container :accessor sheet-container)
   (container-region :initform nil :initarg :container-region :accessor sheet-container-region)))

(defmethod top-level-sheet ((sheet top-level-sheet)) sheet)

; When a sheet changes size, this can be used to notify its parent so
; that the new layout gets propagated up the sheet tree.  Note that this
; starts the relayout process at the sheet itself, not its parent (as the
; name of the function would seem to imply).
; "Sideways" because 'relayout-parent' is a forward reference from DUIM-Sheets.
;--- We should maybe do something to protect users from calling this
;--- before the sheets are mirrored, since 'compose-space' will blow out
(defmethod relayout-parent ((sheet layout-mixin) &key width height)
  (when (or (sheet-frame sheet) (port sheet)) ; be forgiving
    (reset-space-requirement sheet)        ; force 'compose-space' to run anew...
    (multiple-value-bind (new-width w- w+ new-height)
        (space-requirement-components sheet (pane-space-requirement sheet :width width :height height))
      (declare (ignore w- w+))
      (let ((parent (sheet-parent sheet)))
        (unless (sheet-laid-out-to-size-p sheet new-width new-height)
          (setf (sheet-layed-out-p sheet) nil)
          (unless (and parent (not (typep parent 'display)) (relayout-parent parent))
            (set-sheet-size sheet new-width new-height))
          t)))))


;/ Simple user panes

(defgeneric pane-display-function (pane))

(defclass pane-display-function-mixin (abstract-sheet)
  ((display-function :initarg :display-function :initform nil
                     :accessor pane-display-function :reader display-function)))

(defmethod handle-repaint ((pane pane-display-function-mixin) (medium medium) (region region))
  (paint-sheet pane medium region))

(defmethod paint-sheet ((pane pane-display-function-mixin) (medium medium) region)
  (let ((function (pane-display-function pane)))
    (when function
      (funcall function pane medium region))))


;/ Simple panes

; A pane that provides event handling, but no drawing surface.  Repainting
; should get done on the medium of some parent.
;--- When unmirrored sheets like this get moved, they need to arrange for
;--- their parent to be repainted.  Where should this be done?
(defclass simple-pane
    (standard-input-mixin standard-repainting-mixin
     pane-display-function-mixin multiple-child-wrapping-pane) ())

(defmethod paint-sheet ((sheet simple-pane) (medium medium) region)
  (declare (ignore region))
  (if (pane-display-function sheet)
      (call-next-method)
      (error "The pane ~S has no display function and no 'handle-repaint' method" sheet)))

(defmethod sheet-handles-keyboard-p ((sheet simple-pane))
  (sheet-accepts-focus-p sheet))

;; CL: the public classes are directly instantiable; no factory is needed.


;/ Drawing panes

; A pane that provides event handling and a drawing surface.  Note that a
; drawing pane can be wrapped around a layout pane to provide a medium for
; all the children of the layout pane.
; Note well! Back ends must supply a 'port-handles-repaint?' method for this!
(defclass drawing-pane
    (standard-input-mixin standard-repainting-mixin
     permanent-medium-mixin                ; drawing panes always want a medium
     mirrored-sheet-mixin                  ; mirroring them gives better behavior, too
     sheet-with-caret-mixin pane-display-function-mixin multiple-child-wrapping-pane)
  () (:default-initargs :width 280 :height 150))

(defmethod sheet-handles-keyboard-p ((sheet drawing-pane))
  (sheet-accepts-focus-p sheet))

(defmethod horizontally-elastic-p ((sheet drawing-pane)) t)
(defmethod vertically-elastic-p ((sheet drawing-pane)) t)


;/ Null panes

; This acts as a filler, and nothing more
(defclass null-pane (leaf-pane) ()
  (:default-initargs :width 1 :height 1 :accepts-focus-p nil))

(defmethod default-space-requirement
    ((pane null-pane) &key width min-width max-width height min-height max-height
                      &allow-other-keys)
  (make-space-requirement
                 :width (or width 1) :height (or height 1)
                 :min-width (or min-width 0) :min-height (or min-height 0)
                 :max-width (or max-width width 1) :max-height (or max-height height 1)))
