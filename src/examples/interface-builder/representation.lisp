;;; Module:       interface-builder
;;; Author:       Andy Armstrong
;;; Synopsis:     DUIM interface builder
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
; We need a few workarounds for DUIM version 1.0
(defconstant $duim-version 1)

;/ Representation Frame

(defclass <representation-frame> (<simple-frame>) ((dylan-slot
  slot frame-model :: <model-frame> ,
    :required-init-keyword :model) (dylan-slot
  slot frame-interface-builder :: <simple-frame> ,
    :required-init-keyword :interface-builder)))

(defmethod handle-event
    ((frame <representation-frame>) (event <frame-mapped-event>)) (declare (dylan-results))
  (next-method)
  (raise-frame (frame-interface-builder frame)))

(defmethod handle-event
    ((frame <representation-frame>) (event <frame-exited-event>)) (declare (dylan-results))
  (next-method)
  (let ((model (frame-model frame))))
  (cond ((eq frame (model-representation model))
    (destroy-representation model))))


;/ Interface builder frame handling

(defmethod find-parent-representation
    ((model <model-sheet>))
 (declare (dylan-results (representation <representation>)))
  (let ((parent (model-parent model))))
  (cond (parent
    (or (model-representation parent)
      (find-parent-representation parent)))))

(defmethod find-parent-representation
    ((model <model-frame>))
 (declare (dylan-results (representation (false-or <representation>))))
  nil)


; Ensure a representation

(defmethod ensure-representation
    ((frame <frame>) (model <model-object>))
 (declare (dylan-results (representation (false-or <representation>))))
  (or (model-representation model)
    (make-representation frame model)))

(defmethod ensure-representation
    ((frame <frame>) (model (eql nil)))
 (declare (dylan-results (representation (false-or <representation>))))
  nil)


; Make a representation

(defmethod make-representation
    ((frame <frame>) (model <model-object>) &key (add-to-parent? t))
 (declare (dylan-results (representation <representation>)))
  (do-make-representation frame model :add-to-parent? add-to-parent?)
  (loop for child in model-children (model) do
    (make-representation frame child :add-to-parent? add-to-parent?))
  (model-representation model))

(defmethod do-make-representation
    ((frame <frame>) (model <model-frame>) &key)
 (declare (dylan-results (new-frame <frame>)))
  (multiple-value-bind (x y) (frame-position frame))
  (multiple-value-bind (width height) (frame-size frame))
  (multiple-value-bind (screen-width screen-height) (sheet-size (display frame)))
  (let ((x (min (+ (+ x width) 20) (- screen-width 200)))))
  (setf (model-representation model)
    (make <representation-frame>
            :interface-builder frame
            :model model
            :x x :y y
            :title (model-title model)
            :layout (cond ((eq $duim-version 1) (make <column-layout>))))))

(defmethod do-make-representation
    ((frame <frame>) (model <model-sheet>) &key (add-to-parent? t))
 (declare (dylan-results (sheet <sheet>)))
  (with-frame-manager (frame-manager frame)
    (let ((info (model-class model))))
    (let ((class (info-class info))))
    (let ((arguments (concatenate (model-arguments model)
                    (representation-extra-arguments model class)))))
    (let ((parent-rep (find-parent-representation model))))
    (let ((pane (apply make class arguments))))
    (setf (model-representation model) pane)
    (and add-to-parent? (update-representation-parent pane parent-rep))
    pane))

(defmethod representation-extra-arguments
    ((model <model-object>) (class <class>))
 (declare (dylan-results (arguments <sequence>)))
  (vector))

;---*** This should really be on <labelled-gadget-mixin> but it
;---*** isn't exported. Should it be?
(defmethod representation-extra-arguments
    ((model <model-gadget>) (class (subclass <gadget>)))
 (declare (dylan-results (arguments <sequence>)))
  (vector :label (or (or (model-label model) (model-name model)) (class-name class))))

(defmethod representation-extra-arguments
    ((model <model-gadget>) (class (subclass <collection-gadget>)))
 (declare (dylan-results (arguments <sequence>)))
  (vector :items (range :from 1 :to 5)))

(defmethod representation-extra-arguments
    ((model <model-gadget>) (class (subclass <tree-control>)))
 (declare (dylan-results (arguments <sequence>)))
  (vector :roots (list 1)
         :children-generator (lambda ((x <integer>))
                               (vector (* x 2) (+ 1 (* x 2))))))

(defmethod update-representation-parent
    ((sheet <sheet>) (representation <representation-frame>)) (declare (dylan-results))
  (dylan-select sheet by instance?
    <menu-bar> => (setf (frame-menu-bar representation) sheet)
    <tool-bar> => (setf (frame-tool-bar representation) sheet)
    <status-bar> => (setf (frame-status-bar representation) sheet)
    ; <layout> must be last, as some of the other classes are layouts
    <layout> => (setf (frame-layout representation) sheet)))

(defmethod update-representation-parent
    ((sheet <sheet>) (parent <sheet>)) (declare (dylan-results))
  (setf (sheet-parent sheet) parent)
  (setf (sheet-mapped? sheet) (sheet-mapped? parent)))

(defmethod update-representation-parent
    ((sheet <sheet>) (parent <tab-control>)) (declare (dylan-results))
  (setf (tab-control-pages parent)
    (concatenate (tab-control-pages parent) (vector sheet)))
  (setf (sheet-mapped? sheet) (sheet-mapped? parent)))

(defmethod resize-representation
    ((model <model-sheet>) (representation <sheet>))
  (relayout-parent representation))

(defmethod resize-representation
    ((model <model-sheet>) (representation <menu-bar>))
  nil)


(defmethod resize-representation
    ((model <model-sheet>) (representation <menu>))
  nil)

(defmethod resize-representation
    ((model <model-sheet>) (representation <menu-box>))
  nil)

(defmethod resize-representation
    ((model <model-sheet>) (representation <menu-button>))
  nil)

(defmethod update-representation
    ((frame <frame>) (model <model-object>)) (declare (dylan-results))
  (let ((model-frame (find-model-frame model))))
  (let ((representation (model-representation model-frame))))
  (cond (representation
    (cond ((frame-needs-refreshing? frame model-frame)
      (refresh-representation frame model-frame))
    (t
      (call-in-frame representation do-update-representation frame model))))
  (t
    (make-representation frame model))))

(defmethod do-update-representation
    ((frame <frame>) (model <model-frame>)) (declare (dylan-results))
  (let ((rep (model-representation model))))
  (setf (frame-title rep) (model-title model))
  (let ((menu-bar (ensure-representation frame (model-menu-bar model)))))
  (let ((tool-bar (ensure-representation frame (model-tool-bar model)))))
  (let ((layout (ensure-representation frame (model-layout model)))))
  (let ((status-bar (ensure-representation frame (model-status-bar model)))))
  (setf (frame-menu-bar rep) menu-bar)
  (setf (frame-tool-bar rep) tool-bar)
  (setf (frame-layout rep) layout)
  (setf (frame-status-bar rep) status-bar))

(defmethod do-update-representation
    ((frame <frame>) (model <model-sheet>)) (declare (dylan-results))
  (let ((representation (model-representation model))))
  (cond (representation
    (do-update-representation-2 frame model representation))
  (t
    (make-representation frame model)))
  (resize-representation model (model-representation model)))

(defmethod do-update-representation-2
    ((frame <frame>) (model <model-sheet>)
     (representation <sheet>)) (declare (dylan-results))
  (let ((representation (model-representation model))))
  (let ((parent-rep (find-parent-representation model))))
  (let ((new-representation (make-representation frame model :add-to-parent? nil))))
  (dylan-select parent-rep by instance?
    <simple-frame> =>
      (update-representation-parent new-representation parent-rep)
      (relayout-parent (top-level-sheet parent-rep))
      (setf (sheet-mapped? new-representation) (frame-mapped? parent-rep))
    <basic-composite-pane> =>
      (replace-child parent-rep representation new-representation)
      (relayout-parent parent-rep)
      (setf (sheet-mapped? new-representation) (sheet-mapped? parent-rep))))

(defmethod destroy-representation
    ((model <model-object>)) (declare (dylan-results))
  (setf (model-representation model) nil)
  (do destroy-representation (model-children model)))

(defmethod destroy-representation
    ((model <model-frame>)) (declare (dylan-results))
  (let ((representation (model-representation model))))
  (cond ((and representation (eq (frame-model representation) model))
    (next-method)
    (exit-frame representation))))

(defmethod refresh-representation
    ((frame <frame>) (model <model-frame>)) (declare (dylan-results))
  (let ((old-representation (model-representation model))))
  (multiple-value-bind (x y width height) (cond (old-representation
        (multiple-value-bind (x y) (frame-position old-representation))
        (multiple-value-bind (width height) (frame-size old-representation))
        (values x y width height))))
  (destroy-representation model)
  (let ((representation (make-representation frame model))))
  (cond (old-representation
    (set-frame-position representation x y)
    (set-frame-size representation width height)))
  (make <thread>
       :name (frame-title representation)
       :function (lambda ()
                   (start-frame representation))))

;/ DUIM can't dynamically update tool bars etc (yet), so instead we
;/ have to use the refreshing code.
(defmethod frame-needs-refreshing?
    ((frame <frame>) (model <model-frame>))
 (declare (dylan-results (needs-refreshing? <boolean>)))
  (local (local-method representation-needs-refreshing?
           ((model (false-or <model-sheet>)) representation) (declare (dylan-results))
        (cond (model
          (or (not representation) (not (equal representation (model-representation model)))))
        (t
          representation))))
  (let ((representation (model-representation model))))
  (or (or (or (or (eq $duim-version 1)
    (representation-needs-refreshing? (model-menu-bar model) (frame-menu-bar representation)))
    (representation-needs-refreshing? (model-tool-bar model) (frame-tool-bar representation)))
    (representation-needs-refreshing? (model-layout model) (frame-layout representation)))
    (representation-needs-refreshing? (model-status-bar model) (frame-status-bar representation))))


;/ Class information

(defmethod class-has-children?
    ((class <class>)) (declare (dylan-results (has-children? <boolean>)))
  (or (or (or (or (or (subtype? class <layout>)
    (subtype? class <menu-bar>))
    (subtype? class <menu>))
    (subtype? class <tool-bar>))
    (subtype? class <status-bar>))
    (subtype? class <tab-control>)))

