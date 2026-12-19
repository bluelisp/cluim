;;; Module:       duim-gadgets-internals
;;; Synopsis:     DUIM gadgets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(export '(menu-box-pane make-menu-box-pane
          push-menu-box-pane radio-menu-box-pane check-menu-box-pane))

;/ Generic implementation of <menu-box> using just buttons

; This is really a mixin class, but you can do 'make-pane' on it, so
; we'll go with the more appetizing name...
(defclass menu-box-pane (gadget-box-pane-mixin abstract-sheet) ())

(defmethod initialize-instance :after ((box menu-box-pane) &key)
  ; MENU-BOX can supply portable children before the generic pane initializer.
  ; Adopt those children into the same button-index and selection protocol.
  (when (and (zerop (length (gadget-box-buttons box)))
             (plusp (length (sheet-children box))))
    (let* ((children (sheet-children box))
           (buttons (make-array (length children) :adjustable t
                                :initial-contents children)))
      (setf (gadget-box-buttons box) buttons)
      (map nil (lambda (button) (setf (gadget-client button) box)) buttons)
      (unless (eq (gadget-selection-mode box) :none)
        (update-button-selections box (gadget-selection box))))))

(defmethod button-class-for-gadget-box ((box menu-box-pane)) 'menu-button)

(defmethod gadget-pane-default-layout-class ((box menu-box-pane)) nil)

(defmethod gadget-box-buttons-parent ((box menu-box-pane)) box)

(defun menu-box-pane-selection-mode-class (selection-mode)
  (ecase selection-mode
    (:none 'push-menu-box-pane)
    (:single 'radio-menu-box-pane)
    (:multiple 'check-menu-box-pane)))

(defun make-menu-box-pane (&rest initargs &key (selection-mode :none) &allow-other-keys)
  (let ((options (copy-list initargs)))
    (remf options :selection-mode)
    (apply #'make-instance (menu-box-pane-selection-mode-class selection-mode) options)))


; Relaying-out a menu box doesn't make any sense, so just do nothing
(defmethod relayout-parent ((sheet menu-box-pane) &key width height)
  (declare (ignore width height))
  nil)


(defclass push-menu-box-pane
    (menu-box-pane push-menu-box multiple-child-composite-pane)
  ())

(defmethod button-class-for-gadget-box ((box push-menu-box-pane)) 'push-menu-button)

(defmethod class-for-make-pane
    ((framem frame-manager) (class (eql 'push-menu-box)) &rest options &key &allow-other-keys)
  (declare (ignore framem options))
  (values 'push-menu-box-pane nil))

(defmethod do-execute-activate-callback
    ((button push-menu-button) (box push-menu-box-pane) id)
  (declare (ignore id))
  (setf (gadget-value box) (gadget-value button))
  (execute-activate-callback box (gadget-client box) (gadget-id box))
  (call-next-method))


(defclass radio-menu-box-pane
    (menu-box-pane radio-menu-box multiple-child-composite-pane)
  ())

(defmethod button-class-for-gadget-box ((box radio-menu-box-pane)) 'radio-menu-button)

(defmethod class-for-make-pane
    ((framem frame-manager) (class (eql 'radio-menu-box)) &rest options &key &allow-other-keys)
  (declare (ignore framem options))
  (values 'radio-menu-box-pane nil))

(defmethod do-execute-value-changed-callback
    ((button radio-menu-button) (box radio-menu-box-pane) id)
  (declare (ignore id))
  (gadget-selection-setter
   (if (eq (gadget-value button) t)
       (vector (gadget-box-button-index box button))
       #())
   box :do-callback-p t)
  (call-next-method))


(defclass check-menu-box-pane
    (menu-box-pane check-menu-box multiple-child-composite-pane)
  ())

(defmethod button-class-for-gadget-box ((box check-menu-box-pane)) 'check-menu-button)

(defmethod class-for-make-pane
    ((framem frame-manager) (class (eql 'check-menu-box)) &rest options &key &allow-other-keys)
  (declare (ignore framem options))
  (values 'check-menu-box-pane nil))

(defmethod do-execute-value-changed-callback
    ((button check-menu-button) (box check-menu-box-pane) id)
  (declare (ignore id))
  (let* ((index (gadget-box-button-index box button))
         (old-selection (gadget-selection box))
         (new-selection
           (cond ((eq (gadget-value button) t)
                  (if (find index old-selection)
                      old-selection
                      (concatenate 'vector old-selection (vector index))))
                 (t (remove index old-selection)))))
    (gadget-selection-setter new-selection box :do-callback-p t))
  (call-next-method))
