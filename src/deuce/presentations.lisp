;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Presentations

(define-protocol <<presentation>>
  getter (presentation-object
    presentation :: <presentation>) (=> object :: <object>)
  getter (presentation-type
    presentation :: <presentation>) (=> type :: <type>)
  function (cursor-at-position
    window :: <window> x :: <integer> y :: <integer>) (=> cursor)
  function (do-cursor-at-position
    mode :: <major-mode> window :: <window> x :: <integer> y :: <integer>) (=> cursor)
  ;---*** The division of labor between 'do-presentation-at-position',
  ;---*** 'do-handle-presentation-event', and 'handle-event' is dubious...
  function (presentation-at-position
    window :: <window> x :: <integer> y :: <integer>
     &key button modifiers event-type)
 (=> presentation :: (false-or <presentation>)
     bp :: (false-or <bp>) move-point? :: <boolean>)
  function (do-presentation-at-position
    mode :: <major-mode> window :: <window> x :: <integer> y :: <integer>
     &key button modifiers event-type)
 (=> presentation :: (false-or <presentation>)
     bp :: (false-or <bp>) move-point? :: <boolean>)
  function (handle-presentation-event
    window :: <window> object :: <object> type :: <type>
     &key bp x y button modifiers event-type) (=>)
  function (do-handle-presentation-event
    mode :: <major-mode> window :: <window> object :: <object> type :: <type>
     &key bp x y button modifiers event-type menu-function) (=>))


(defclass <basic-presentation> (<presentation>) ((dylan-slot
  sealed slot presentation-object :: <object> = nil ,
    :init-keyword :object) (dylan-slot
  sealed slot presentation-type :: <type> = <object> ,
    :init-keyword :type)) (declare (dylan-modifiers open abstract)))

(defclass <simple-presentation> (<basic-presentation>) () (declare (dylan-modifiers sealed)))

(defmethod make
    ((class (eql <presentation>)) &rest initargs &key &allow-other-keys) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (presentation <presentation>)))
  (apply make <simple-presentation> initargs))

(define-domain make sealed singleton (<simple-presentation>))
(define-domain initialize sealed <simple-presentation>)


(defmethod cursor-at-position
    ((window <basic-window>) (x <integer>) (y <integer>)) (declare (dylan-results cursor))
  (let ((buffer (window-buffer window))))
  (when buffer
    (let ((mode (buffer-major-mode buffer))))
    (do-cursor-at-position mode window x y)))

(defmethod do-cursor-at-position
    ((mode <major-mode>) (window <basic-window>) (x <integer>) (y <integer>)) (declare (dylan-results cursor))
  nil                        ; use the window's default
)


;/ Simple presentation handlers

(defclass <blank-area> (<object>) () (declare (dylan-modifiers sealed)))


(defmethod presentation-at-position
    ((window <basic-window>) (x <integer>) (y <integer>)
     &key (button $left-button) (modifiers 0) (event-type :|press|))
 (declare (dylan-results (presentation (false-or <presentation>))
     (bp (false-or <basic-bp>)) (move-point? <boolean>)))
  (let ((buffer (window-buffer window))))
  (cond (buffer
    (let ((mode (buffer-major-mode buffer))))
    (do-presentation-at-position mode window x y
                                :button button :modifiers modifiers
                                :event-type event-type))
  (t
    (values nil nil nil))))

(defmethod do-presentation-at-position
    ((mode <major-mode>) (window <basic-window>) (x <integer>) (y <integer>)
     &key (button $left-button) (modifiers 0) (event-type :|press|))
 (declare (dylan-results (presentation (false-or <presentation>))
     (bp (false-or <basic-bp>)) (move-point? <boolean>)))
  (multiple-value-bind (bp dline) (position->bp window x y))
  (let ((menu? (gesture-matches? $menu-gesture button modifiers :event-type event-type))))
  (dylan-case
    (or (gesture-matches? $move-gesture button modifiers :event-type event-type)
    (gesture-matches? $copy-gesture button modifiers :event-type event-type)) =>
      (funcall ; Copy and move happen on button press, but at a low level
      values nil bp t)
    (and (and menu? dline) (> x (+ (display-line-width dline) 10))) =>
      (funcall ; Mouse-right (press) on blank area gets a presentation for a menu
      values (make <presentation>
                  :object nil :type <blank-area>)
             bp nil)
    otherwise =>
      (funcall ; Everything else just gets a raw BP
      values nil bp t)))


(defmethod handle-presentation-event
    ((window <basic-window>) (object <object>) (type <type>)
     &key bp x y (button $left-button) (modifiers 0) (event-type :|press|)) (declare (dylan-results))
  (let ((buffer (window-buffer window))))
  (when buffer
    (let ((mode (buffer-major-mode buffer))))
    (do-handle-presentation-event mode window object type
                                 :bp bp :x x :y y
                                 :button button :modifiers modifiers
                                 :event-type event-type)))

(defmethod do-handle-presentation-event
    ((mode <major-mode>) (window <basic-window>) (object <object>) (type <type>)
     &key bp x y (button $left-button) (modifiers 0) (event-type :|press|)
          menu-function) (declare (dylan-results))
  (ignore bp x y button modifiers event-type menu-function)
  nil)


(define-macro with-temporary-selection
  (dylan-brace (with-temporary-selection ? window:name ? bp:name
      ? : body
    selecter
      ? selecter:body))
    => (dylan-brace (progn
           (local (local-method temporary-selection-body
                     (? (window <basic-window>) ? (bp <basic-bp>)) (declare (dylan-results &rest values))
                   (ignore ? window ? bp)
                   ? body)
                 (local-method temporary-selection-selecter
                     (? (window <basic-window>) ? (bp <basic-bp>)) (declare (dylan-results))
                   (ignore ? window ? bp)
                   ? selecter))
           (do-with-temporary-selection
             ? window ? bp temporary-selection-body temporary-selection-selecter))))

(defmethod do-with-temporary-selection
    ((window <basic-window>) (bp <basic-bp>)
     (continuation <function>) (selecter <function>))
 (declare (dylan-results &rest values))
  (let ((old-mark (window-mark window))))
  (let ((old-point (window-point window))))
  (let ((new-mark nil)))
  (let ((new-point nil)))
  (let ((already-in-selection? (and (and bp old-mark) (bp-within-interval? bp (make-interval old-mark old-point))))))
  (block
    (unless already-in-selection?
      (clear-mark! :window window :redisplay? t)
      (selecter window bp)
      (setf new-mark (window-mark window))
      (setf new-point (window-point window))
      (setf (window-temporary-mark? window) bp)
      (queue-redisplay window $display-point)
      (redisplay-window window))
    (continuation window bp)
  (dylan-cleanup
    (setf (window-temporary-mark? window) nil)
    (unless already-in-selection?
      (when (and (equal new-mark (window-mark window))
            (equal new-point (window-point window)))
        (funcall ; The selection hasn't changed from the one we just made, so clear
        clear-mark! :window window :redisplay? t))))))


(defmethod do-handle-presentation-event
    ((mode <major-mode>) (window <basic-window>)
     nothing (type (eql <blank-area>))
     &key bp x y (button $left-button) (modifiers 0) (event-type :|press|)
          (menu-function blank-area-menu)) (declare (dylan-results))
  (let ((menu? (gesture-matches? $menu-gesture button modifiers :event-type event-type))))
  (dylan-case
    menu? =>
      ; Pop up a menu of operations for the buffer
      (let ((old-mark (window-mark window))))
      (let ((old-point (window-point window))))
      (let ((already-in-selection? (and (and bp old-mark) (bp-within-interval? bp (make-interval old-mark old-point))))))
      (unless already-in-selection?
        (clear-mark! :window window :redisplay? t))
      (menu-function window mode nothing :bp bp :x x :y y)
    otherwise => nil))

; So other client editors can decide what to do...
(defgeneric blank-area-menu
    ((window <window>) (mode <major-mode>) nothing &key bp x y) (declare (dylan-modifiers open))) (=>)

(defmethod blank-area-menu
    ((window <basic-window>) (mode <major-mode>) nothing
     &key bp x y) (declare (dylan-results))
  (ignore nothing bp x y)
  (let ((frame (window-frame window))))
  (let ((buffer (window-buffer window))))
  ; Other back ends might choose to do this differently...
  (let ((command (choose-from-menu window
                       (buffer-command-menu-items mode buffer)
                       :label-key first :value-key second
                       :multiple-sets? t))))
  (when command
    (execute-command mode frame command)))
