;;; Module:       duim-gadget-panes-internals
;;; Synopsis:     DUIM concrete gadget panes
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(export '(spin-box-pane spin-box-pane-text-field spin-box-pane-up-arrow
          spin-box-pane-down-arrow spin-box-pane-up spin-box-pane-down))

;/ Generic implementation of spin boxes


;/ Arrow buttons

(defclass arrow-button-pane (push-button)
  ((arrow-direction :initarg :direction :initform :down :reader arrow-direction)))

(defmethod do-compose-space ((pane arrow-button-pane) &key width height)
  (declare (ignore width height))
  (make-space-requirement :width 12 :height 12))

(defmethod paint-sheet ((pane arrow-button-pane) (medium medium) region)
  (declare (ignore region))
  (let* ((frame (sheet-frame pane))
         (pressed (and frame (eq pane (pointer-capture frame)))))
    (paint-gadget-face pane medium)
    (draw-arrow-button pane medium :filled pressed)))

(defun draw-arrow-button (pane medium &key filled)
  (multiple-value-bind (width height) (sheet-size pane)
    (let* ((left 2) (right (- width 3))
           (top 2) (bottom (- height 3))
           (down (eq (arrow-direction pane) :down))
           (base-y (if down top bottom))
           (tip-y (if down bottom top)))
      (draw-polygon medium
                    (vector left base-y right base-y (floor (+ left right) 2) tip-y)
                    :closed t :filled filled :color (gadget-ink pane)))))

;; Pointer press, release and capture use the ordinary push-button protocol.


;/ Spin box pane

(define-pane spin-box-pane (spin-box)
  (:pane spin-box-pane-text-field (pane)
    (make-instance 'text-field
                   :client pane :value (gadget-label pane) :min-width 80
                   :enabled (gadget-enabled-p pane)
                   :foreground (default-foreground pane)
                   :background (default-background pane)
                   :text-style (default-text-style pane)
                   :value-changed-callback
                   (lambda (field)
                     (let ((index (position (gadget-text field) (gadget-items pane)
                                            :key (gadget-label-key pane) :test #'string=)))
                       (if index
                           (gadget-selection-setter (vector index) pane :do-callback-p t)
                           (setf (gadget-value field) (gadget-label pane)))))))
  (:pane spin-box-pane-up-arrow (pane)
    (make-instance 'arrow-button-pane :client pane :direction :up
                   :enabled (gadget-enabled-p pane)
                   :activate-callback (lambda (button) (declare (ignore button))
                                        (spin-box-pane-up pane))
                   :foreground (default-foreground pane) :background (default-background pane)))
  (:pane spin-box-pane-down-arrow (pane)
    (make-instance 'arrow-button-pane :client pane :direction :down
                   :enabled (gadget-enabled-p pane)
                   :activate-callback (lambda (button) (declare (ignore button))
                                        (spin-box-pane-down pane))
                   :foreground (default-foreground pane) :background (default-background pane)))
  (:layout (pane)
    (make-instance 'row-layout :spacing 2 :y-alignment :center
                   :children (list (spin-box-pane-text-field pane)
                                   (make-instance 'column-layout :spacing 2
                                                  :children (list (spin-box-pane-up-arrow pane)
                                                                  (spin-box-pane-down-arrow pane)))))))

(defmethod class-for-make-pane ((framem frame-manager) (class (eql 'spin-box)) &key &allow-other-keys)
  (values 'spin-box-pane nil))

(defun spin-box-pane-step (pane delta)
  (let ((count (length (gadget-items pane)))
        (selection (gadget-selection pane)))
    (when (and (gadget-enabled-p pane) (plusp count))
      (let ((index (if (plusp (length selection))
                       (mod (+ (aref selection 0) delta) count)
                       (if (plusp delta) 0 (1- count)))))
        (gadget-selection-setter (vector index) pane :do-callback-p t)))))

(defun spin-box-pane-down (pane)
  (spin-box-pane-step pane 1))

(defun spin-box-pane-up (pane)
  (spin-box-pane-step pane -1))

(defmethod note-gadget-selection-changed ((pane spin-box-pane))
  (call-next-method)
  (setf (gadget-value (spin-box-pane-text-field pane)) (gadget-label pane)))

(defmethod note-gadget-items-changed ((pane spin-box-pane))
  (call-next-method)
  (setf (gadget-value (spin-box-pane-text-field pane)) (gadget-label pane)))

(defmethod note-gadget-enabled (client (pane spin-box-pane))
  (declare (ignore client))
  (note-spin-box-pane-enable-state-changed pane t))

(defmethod note-gadget-disabled (client (pane spin-box-pane))
  (declare (ignore client))
  (note-spin-box-pane-enable-state-changed pane nil))

(defun note-spin-box-pane-enable-state-changed (pane enabled)
  (setf (gadget-enabled-p (spin-box-pane-text-field pane)) enabled
        (gadget-enabled-p (spin-box-pane-up-arrow pane)) enabled
        (gadget-enabled-p (spin-box-pane-down-arrow pane)) enabled))
