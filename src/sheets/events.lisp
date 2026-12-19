;;; Module:       duim-sheets-internals
;;; Synopsis:     DUIM sheets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Input Sheets and Events

;/ Event protocol
(define-protocol <<event-protocol>>
  ; General events
  getter (event-timestamp event :: <event>) (=> integer)
  getter (event-client event :: <event>) (=> client)
  getter (event-modifier-state event :: <event>) (=> integer)
  ; Pointer events and some gadget events, too
  getter (event-button event :: <event>) (=> integer)
  getter (event-x event :: <event>) (=> x)
  getter (event-y event :: <event>) (=> y)
  ; Pointer events
  getter (event-pointer event :: <pointer-event>) (=> pointer)
  getter (boundary-event-kind event :: <pointer-event>) (=> keyword)
  ; Keyboard events and some gadget events, too
  getter (event-character event :: <event>) (=> char :: (false-or <character>))
  getter (event-key-name event :: <event>) (=> keysym)
  ; Window events
  getter (event-region event :: <window-event>) (=> region :: <region>))


;/ Event types

(defparameter *event-timestamp* 0 (declare (dylan-modifiers locked)) (declare (dylan-type *event-timestamp* <integer>)))

(defun next-event-timestamp () (declare (dylan-modifiers inline)) (declare (dylan-results (timestamp <integer>)))
  (atomic-increment! *event-timestamp*))


;--- We could implement an event resource by adding a 'make' method
;--- on <basic-event>, but that would require explicit deallocation
(defclass <basic-event> (<event>) ((dylan-slot
  sealed constant slot event-timestamp = next-event-timestamp () ,
    :init-keyword :timestamp)) (declare (dylan-modifiers open abstract primary)))

(defmethod event-client ((event <basic-event>)) (declare (dylan-results client))
  nil)


(defclass <sheet-event> (<basic-event>) ((dylan-slot
  sealed slot event-sheet :: false-or (<sheet>) ,
    :required-init-keyword :sheet)) (declare (dylan-modifiers open abstract primary)))

(defmethod event-client
    ((event <sheet-event>)) (declare (dylan-results (sheet (false-or <sheet>))))
  (event-sheet event))


(defclass <frame-event> (<basic-event>) ((dylan-slot
  sealed slot event-frame :: false-or (<frame>) ,
    :required-init-keyword :frame)) (declare (dylan-modifiers open abstract primary)))

(defmethod event-client
    ((event <frame-event>)) (declare (dylan-results (frame (false-or <frame>))))
  (event-frame event))

; This event gets sent when the entire port gets shut down
(defclass <port-terminated-event> (<frame-event>) ((dylan-slot
  sealed constant slot port-terminated-condition ,
    :required-init-keyword :condition)) (declare (dylan-modifiers sealed)))


; Note that the 'event-modifier-state' records the state at the time that
; the event occurred, and hence can be different from 'port-modifier-state'
(defclass <device-event> (<sheet-event>) ((dylan-slot
  sealed constant slot event-modifier-state :: <integer> = 0 ,
    :init-keyword :modifier-state)) (declare (dylan-modifiers open abstract primary)))

(defun event-matches-modifiers?
    ((event <device-event>) &rest modifiers) (declare (dylan-modifiers inline)) (declare (dylan-results (matches? <boolean>)))
  (dynamic-extent modifiers)
  (not (zero? (logand (event-modifier-state event) (apply make-modifier-state modifiers)))))


(defclass <input-focus-event> (<sheet-event>) () (declare (dylan-modifiers open abstract primary)))

(defclass <input-focus-in-event> (<input-focus-event>) () (declare (dylan-modifiers sealed)))

(defclass <input-focus-out-event> (<input-focus-event>) () (declare (dylan-modifiers sealed)))


(defclass <keyboard-event> (<device-event>) ((dylan-slot
  sealed constant slot event-key-name = nil ,
    :init-keyword :key-name) (dylan-slot
  ; This is #f for keyboard events that don't correspond to
  ; characters in the standard character set
  sealed constant slot event-character :: false-or (<character>) = nil ,
    :init-keyword :character)) (declare (dylan-modifiers open abstract primary)))

(defclass <key-press-event> (<keyboard-event>) () (declare (dylan-modifiers sealed)))

(defclass <key-release-event> (<keyboard-event>) () (declare (dylan-modifiers sealed)))


(defclass <pointer-event> (<device-event>) ((dylan-slot
  sealed constant slot event-x :: false-or (<integer>) = nil ,
    :init-keyword :x) (dylan-slot
  sealed constant slot event-y :: false-or (<integer>) = nil ,
    :init-keyword :y) (dylan-slot
  sealed constant slot event-pointer :: false-or (<pointer>) ,
    :required-init-keyword :pointer)) (declare (dylan-modifiers open abstract primary)))

; Note that the 'event-button' records the button state at the time that
; the event occurred, and hence can be different from 'pointer-button-state'
(defclass <pointer-button-event> (<pointer-event>) ((dylan-slot
  sealed constant slot event-button = nil ,
    :init-keyword :button)) (declare (dylan-modifiers open abstract primary)))

(defclass <button-press-event> (<pointer-button-event>) () (declare (dylan-modifiers sealed)))

(defclass <button-release-event> (<pointer-button-event>) () (declare (dylan-modifiers sealed)))

; This gets generated when a button press is seen within a certain (small)
; amount of time of a previous button press.  Generating a double click event
; resets the clock, so that the next press will be an ordinary one.
(defclass <double-click-event> (<button-press-event>) () (declare (dylan-modifiers sealed)))

(defclass <pointer-motion-event> (<pointer-event>) () (declare (dylan-modifiers sealed)))

; Like pointer motion, but with a button held down
(defclass <pointer-drag-event>
    (<pointer-motion-event> <pointer-button-event>) () (declare (dylan-modifiers sealed)))

(defconstant <boundary-event-kind> (one-of :|ancestor| :|virtual| :|inferior|
             :|nonlinear| :|nonlinear-virtual| nil))

(defclass <pointer-boundary-event> (<pointer-motion-event>) ((dylan-slot
  sealed constant slot boundary-event-kind :: <boundary-event-kind> = nil ,
    :init-keyword :kind)) (declare (dylan-modifiers sealed)))

(defclass <pointer-enter-event> (<pointer-boundary-event>) () (declare (dylan-modifiers sealed)))

(defclass <pointer-exit-event> (<pointer-boundary-event>) () (declare (dylan-modifiers sealed)))


(defclass <window-event> (<sheet-event>) ((dylan-slot
  sealed constant slot event-region :: <region> ,
    :required-init-keyword :region)) (declare (dylan-modifiers open abstract primary)))

(defclass <window-configuration-event> (<window-event>) () (declare (dylan-modifiers sealed)))

(defclass <window-repaint-event> (<window-event>) () (declare (dylan-modifiers sealed)))


(defclass <timer-event> (<frame-event>) () (declare (dylan-modifiers sealed)))


;/ Seal some domains for the concrete event classes

(define-domain make sealed singleton (<port-terminated-event>))
(define-domain initialize sealed <port-terminated-event>)

(define-domain make sealed singleton (<input-focus-in-event>))
(define-domain initialize sealed <input-focus-in-event>)

(define-domain make sealed singleton (<input-focus-out-event>))
(define-domain initialize sealed <input-focus-out-event>)

(define-domain make sealed singleton (<key-press-event>))
(define-domain initialize sealed <key-press-event>)

(define-domain make sealed singleton (<key-release-event>))
(define-domain initialize sealed <key-release-event>)

(define-domain make sealed singleton (<button-press-event>))
(define-domain initialize sealed <button-press-event>)

(define-domain make sealed singleton (<button-release-event>))
(define-domain initialize sealed <button-release-event>)

(define-domain make sealed singleton (<double-click-event>))
(define-domain initialize sealed <double-click-event>)

(define-domain make sealed singleton (<pointer-motion-event>))
(define-domain initialize sealed <pointer-motion-event>)

(define-domain make sealed singleton (<pointer-drag-event>))
(define-domain initialize sealed <pointer-drag-event>)

(define-domain make sealed singleton (<pointer-enter-event>))
(define-domain initialize sealed <pointer-enter-event>)

(define-domain make sealed singleton (<pointer-exit-event>))
(define-domain initialize sealed <pointer-exit-event>)

(define-domain make sealed singleton (<window-configuration-event>))
(define-domain initialize sealed <window-configuration-event>)

(define-domain make sealed singleton (<window-repaint-event>))
(define-domain initialize sealed <window-repaint-event>)

(define-domain make sealed singleton (<timer-event>))
(define-domain initialize sealed <timer-event>)


;/ Event processing and handling

(define-protocol <<input-sheet-protocol>> <<sheet-protocol>>
  getter (sheet-event-queue
    sheet :: <abstract-sheet>) (=> queue :: (false-or <event-queue>))
  setter (sheet-event-queue-setter
    queue :: (false-or <event-queue>) sheet :: <abstract-sheet>)
 (=> queue :: (false-or <event-queue>)))

; A "client" is typically either a sheet or a frame
(define-protocol <<event-handling-protocol>>
  ; This is called from the port event-processing loop, and run in the
  ; event thread (if there is one).  It decides which sheet the event
  ; should be dispatched to, and generates crossing events if necessary.
  function (distribute-event
    port :: (false-or <abstract-port>) event :: <event>) (=>)
  function (do-distribute-event
    port :: <abstract-port> event :: <event>) (=>)
  ; This is called by 'distribute-event' to actually send the event to
  ; right sheet in an asynchronous fashion.  This might entail handling
  ; the event immediately, or queuing it for handling in the user thread.
  function (dispatch-event client event :: <event>) (=>)
  function (do-dispatch-event client event :: <event>) (=>)
  ; Usually called from 'dispatch-event', which means that the most common
  ; way of dealing with the event "in an asynchronous fashion" is to postpone
  ; dealing with it until you can deal with it "in a synchronous fashion".
  ; The main contract of 'queue-event' is to synchronize events with the
  ; application progress, by putting the events in a queue.
  function (queue-event client event) (=>)
  ; "Do what needs to be done" to handle the event.
  getter (event-handler
    client) (=> handler :: (false-or <event-handler>))
  setter (event-handler-setter
    handler :: (false-or <event-handler>) client)
 (=> handler :: (false-or <event-handler>))
  function (handle-event
    handler :: <event-handler> event :: <event>) (=>)
  function (handle-button-event
    handler :: <event-handler> event :: <pointer-button-event> button) (=>)
  function (sheet-handles-events?
    sheet :: <abstract-sheet>) (=> true? :: <boolean>)
  function (sheet-handles-keyboard?
    sheet :: <abstract-sheet>) (=> true? :: <boolean>)
  ; Primitive event queue management
  function (read-event sheet) (=> event :: <event>)
  function (read-event-no-hang sheet) (=> event :: (false-or <event>))
  function (peek-event sheet &key event-class) (=> event :: (false-or <event>))
  function (unread-event sheet event) (=>)
  function (event-pending? sheet) (=> true? :: <boolean>)
  function (wait-for-event sheet &key timeout) (=> timed-out? :: <boolean>)
  ; Force the back-end to generate a null event so that the event loop runs
  function (generate-trigger-event
    port :: <abstract-port> sheet :: <abstract-sheet>) (=>))


(defmethod generate-trigger-event
    ((port <basic-port>) (sheet <sheet>)) (declare (dylan-results))
  nil)


(defmethod handle-event
    ((handler <event-handler>) (event <event>)) (declare (dylan-results))
  (ignore handler event)
  #| warn("Ignoring event %= for event handler %=", handler, event); |#
  nil)

(defmethod handle-event
    ((handler <event-handler>) (event <pointer-button-event>)) (declare (dylan-results))
  (handle-button-event handler event (event-button event)))

; Default method does nothing, but users can do better...
(defmethod handle-button-event
    ((handler <event-handler>) (event <pointer-button-event>) button) (declare (dylan-results))
  nil)

; Default method on non-sheet event handlers does nothing
(defmethod handle-event
    ((handler <event-handler>) (event <window-repaint-event>)) (declare (dylan-results))
  nil)

; Default method on sheets repaints the sheet, which is usually the right thing
(defmethod handle-event
    ((sheet <sheet>) (event <window-repaint-event>)) (declare (dylan-results))
  (repaint-sheet sheet (event-region event)))

(defmethod handle-event
    ((handler <event-handler>) (event <port-terminated-event>)) (declare (dylan-results))
  (error "The port for frame %= died unexpectedly" (event-frame event)))


; Having the event queue (and handler) in each sheet allows different
; sheets in the same frame to have different event queues and handlers.
;--- Would it be better to just get the event queue from the frame?
(defclass <sheet-with-event-queue-mixin> (<abstract-sheet>) ((dylan-slot
  sealed slot sheet-event-queue :: false-or (<event-queue>) = nil ,
    :init-keyword :event-queue) (dylan-slot
  sealed slot event-handler :: false-or (<event-handler>) = nil ,
    :init-keyword :event-handler)) (declare (dylan-modifiers open abstract)))

(defmethod initialize
    ((sheet <sheet-with-event-queue-mixin>) &key)
  (next-method)
  (unless (event-handler sheet)
    (setf (event-handler sheet) sheet)))

(define-thread-slot event-handler :: false-or (<event-handler>) of type-union (<abstract-sheet> , <abstract-frame>))

(defmethod event-handler
    ((sheet <sheet>)) (declare (dylan-results (handler <sheet>)))
  sheet)


(defmethod sheet-handles-events?
    ((sheet <sheet>)) (declare (dylan-results (true? <boolean>)))
  nil)

(defmethod sheet-handles-events?
    ((sheet <sheet-with-event-queue-mixin>)) (declare (dylan-results (true? <boolean>)))
  t)


(defmethod sheet-handles-keyboard?
    ((sheet <sheet>)) (declare (dylan-results (true? <boolean>)))
  nil)


(defmethod dispatch-event (client (event <event>)) (declare (dylan-results))
  (do-dispatch-event client event))

(defmethod dispatch-event
    ((sheet <sheet-with-event-queue-mixin>) (event <event>)) (declare (dylan-results))
  (do-dispatch-event sheet event))

(defmethod do-note-sheet-attached
    ((sheet <sheet-with-event-queue-mixin>)) (declare (dylan-results))
  (next-method)
  (unless (sheet-event-queue sheet)
    ;--- Maybe instead share the event queue with the nearest parent?
    (let ((top-sheet (top-level-sheet sheet))))
    (let ((queue (and top-sheet (sheet-event-queue top-sheet)))))
    (setf (sheet-event-queue sheet) queue)))

(defmethod queue-event
    ((sheet <sheet>) (event <event>)) (declare (dylan-results))
  (warn "Ignoring event %= for client %=" event sheet)
  nil)

(defmethod queue-event
    ((sheet <sheet-with-event-queue-mixin>) (event <event>)) (declare (dylan-results))
  ; Push the new event onto the tail of the event queue,
  ; or handle the event directly if there is no queue
  (let ((queue (sheet-event-queue sheet))))
  (cond (queue
    (event-queue-push-last queue event))
  (t
    (handle-event (event-handler sheet) event))))


;/ Sheet event queue hacking

(defmethod read-event
    ((sheet <sheet-with-event-queue-mixin>)) (declare (dylan-results (event <event>)))
  (funcall ; Get the first event in the event queue
  wait-for-event sheet)
  (let ((queue (sheet-event-queue sheet))) (declare (dylan-type queue <event-queue>)))
  (let ((event (event-queue-pop queue))))
  (unless (instance? event <pointer-motion-event>)
    (duim-debug-message "  Read event %=, client %=" event (event-client event)))
  event)

(defmethod unread-event
    ((sheet <sheet-with-event-queue-mixin>) event) (declare (dylan-results))
  ; Put the event back at the head of the queue
  (let ((queue (sheet-event-queue sheet))) (declare (dylan-type queue <event-queue>)))
  (event-queue-push queue event))

(defmethod peek-event
    ((sheet <sheet-with-event-queue-mixin>) &key event-class)
 (declare (dylan-results (event (false-or <event>))))
  (wait-for-event sheet)
  (let ((queue (sheet-event-queue sheet))) (declare (dylan-type queue <event-queue>)))
  (let ((event (event-queue-top queue))))
  (when (or (not event-class) (instance? event event-class))
    event))

(defmethod read-event-no-hang
    ((sheet <sheet-with-event-queue-mixin>)) (declare (dylan-results (event (false-or <event>))))
  ;--- This knows too much about event queues, but we need to avoid race conditions
  (let ((queue (sheet-event-queue sheet))) (declare (dylan-type queue <event-queue>)))
  (with-lock (associated-lock (%non-empty queue))
    (unless (empty? (%deque queue))
      (pop (%deque queue)))))

(defmethod event-pending?
    ((sheet <sheet-with-event-queue-mixin>)) (declare (dylan-results (true? <boolean>)))
  (let ((queue (sheet-event-queue sheet))) (declare (dylan-type queue <event-queue>)))
  (not (event-queue-empty? queue)))

(defmethod wait-for-event
    ((sheet <sheet-with-event-queue-mixin>) &key timeout)
 (declare (dylan-results (timed-out? <boolean>)))
  (let ((_port (port sheet))))
  (loop until (event-pending? sheet) do
    (dylan-select port-event-processor-type (_port)
      :|n| =>
        (funcall ; Single threaded, so run the event processing loop right here
        process-next-event _port :timeout timeout)
      :|n+1| =>
        (event-queue-wait (sheet-event-queue sheet) :timeout timeout)
      :|2n| =>
        (event-queue-wait (sheet-event-queue sheet) :timeout timeout))))


;/ Standard input

; Standard input model is to queue most events,
; but to handle window configuration events immediately
(defclass <standard-input-mixin> (<sheet-with-event-queue-mixin>) () (declare (dylan-modifiers open abstract)))

(defmethod do-dispatch-event
    ((sheet <standard-input-mixin>) (event <event>)) (declare (dylan-results))
  (queue-event sheet event))

(defmethod do-dispatch-event
    ((sheet <standard-input-mixin>) (event <window-configuration-event>)) (declare (dylan-results))
  (when (sheet-direct-mirror sheet)
    (funcall ; Configuration events on mirrored sheets must update the mirror
    note-mirror-geometry-changed (port sheet) sheet (event-region event)))
  (handle-event (event-handler sheet) event))


;/ Immediate input

(defclass <immediate-input-mixin> (<sheet-with-event-queue-mixin>) () (declare (dylan-modifiers open abstract)))

(defmethod do-dispatch-event
    ((sheet <immediate-input-mixin>) (event <event>)) (declare (dylan-results))
  (handle-event (event-handler sheet) event))


;/ Delegate input

(defclass <delegate-input-mixin> (<abstract-sheet>) ((dylan-slot
  sealed slot delegate-sheet-delegate = nil ,
    :init-keyword :delegate)) (declare (dylan-modifiers open abstract)))

(defmethod do-dispatch-event
    ((sheet <delegate-input-mixin>) (event <event>)) (declare (dylan-results))
  (let ((delegate (delegate-sheet-delegate sheet))))
  (when delegate
    (dispatch-event delegate event)))


;/ Null input

(defclass <null-input-mixin> (<abstract-sheet>) () (declare (dylan-modifiers open abstract)))

(defmethod do-dispatch-event
    ((sheet <null-input-mixin>) (event <event>)) (declare (dylan-results))
  nil)


;/ Default input behavior

(defmethod do-dispatch-event
    ((sheet <sheet>) (event <event>)) (declare (dylan-results))
  (let ((parent (sheet-parent sheet))))
  (when parent
    (setf (funcall ; If this sheet doesn't handle events, maybe its parent does...
    event-sheet event) parent)
    (do-dispatch-event parent event)))


;/ Repaint protocol

(define-protocol <<repaint-handling-protocol>>
  function (repaint-sheet
    sheet :: <abstract-sheet> region :: <region> &key medium force?) (=>)
  function (queue-repaint
    sheet :: <abstract-sheet> region :: <region>) (=>)
  function (do-queue-repaint
    port :: <abstract-port> sheet :: <abstract-sheet> region :: <region>) (=>)
  function (handle-repaint
    sheet :: <abstract-sheet> medium :: <abstract-medium> region :: <region>) (=>)
  ; When this returns #f, it means that 'repaint-sheet' will never call
  ; 'handle-repaint' to paint this sheet
  function (sheet-handles-repaint?
    sheet :: <abstract-sheet>) (=> true? :: <boolean>)
  function (do-with-atomic-redisplay
    sheet :: <abstract-sheet> continuation :: <function>)
 (=> &rest values))

; REGION is in the coordinate system of SHEET
(defmethod repaint-sheet
    ((sheet <sheet>) (region <region>) &key medium force?) (declare (dylan-results))
  ; Don't try to repaint before the whole hierarchy is complete
  (when (or (sheet-mapped? sheet) force?)
    (unless (region-empty? region)
      (when (sheet-handles-repaint? sheet)
        (with-caret-hidden sheet
          (let ((repaint-region (cond ((everywhere? region) (sheet-region sheet)) (t region)))))
          (cond (medium
            (let ((old-transform (medium-device-transform medium))))
            (block
              (setf (medium-device-transform medium) (sheet-device-transform sheet))
              (handle-repaint sheet medium repaint-region)
            (dylan-cleanup
              (setf (medium-device-transform medium) old-transform))))
          (t
            (with-sheet-medium (equal medium sheet)
              (handle-repaint sheet medium repaint-region))))))
      (when (not (empty? (sheet-children sheet)))
        (repaint-children sheet region :medium medium :force? force?)))))

(defmethod repaint-children
    ((sheet <sheet>) (region <region>) &key medium force?) (declare (dylan-results))
  (let ((_port (port sheet))))
  (loop for child :: <basic-sheet> in sheet-children (sheet) do
    (unless (port-handles-repaint? _port child)
      (let ((transform (sheet-transform child))))
      (let ((child-region (transform-region transform (sheet-region child)))))
      (let ((intersecting-region (region-intersection region child-region))))
      (unless (region-empty? intersecting-region)
        (let ((exposed-region (untransform-region transform intersecting-region))))
        (repaint-sheet child exposed-region
                      :medium medium :force? force?)))))

; When the region is a bounding box, we cons fewer intermediate regions
(defmethod repaint-children
    ((sheet <sheet>) (region <bounding-box>) &key medium force?) (declare (dylan-results))
  (let ((_port (port sheet))))
  (let ((intersecting-region (make <general-box> :left 0 :top 0 :right 0 :bottom 0))) (declare (dylan-type intersecting-region <general-box>)))
  (multiple-value-bind (l1 t1 r1 b1) (box-edges region))
  (loop for child :: <basic-sheet> in sheet-children (sheet) do
    (unless (port-handles-repaint? _port child)
      (let ((transform (sheet-transform child))))
      (multiple-value-bind (cl ct cr cb) (box-edges (sheet-region child)))
      (multiple-value-bind (l2 t2 r2 b2) (transform-box transform cl ct cr cb))
      (multiple-value-bind (intersects? l3 t3 r3 b3) (ltrb-intersects-ltrb? l1 t1 r1 b1 l2 t2 r2 b2))
      (cond (intersects?
        (multiple-value-bind (l4 t4 r4 b4) (untransform-box transform l3 t3 r3 b3))
        (set-box-edges intersecting-region l4 t4 r4 b4)
        (repaint-sheet child intersecting-region
                      :medium medium :force? force?))))))

(defmethod queue-repaint
    ((sheet <sheet>) (region <region>)) (declare (dylan-results))
  (let ((_port (port sheet))))
  (when _port
    (do-queue-repaint _port sheet region)))

(defmethod handle-repaint
    ((sheet <sheet>) (medium <medium>) (region <region>)) (declare (dylan-results))
  (ignore region)
  nil)


(defclass <sheet-with-repainting-mixin> (<abstract-sheet>) () (declare (dylan-modifiers open abstract)))

(defmethod sheet-handles-repaint?
    ((sheet <sheet>)) (declare (dylan-results (true? <boolean>)))
  nil)

(defmethod sheet-handles-repaint?
    ((sheet <sheet-with-repainting-mixin>)) (declare (dylan-results (true? <boolean>)))
  t)


;/ Standard repainting

(defclass <standard-repainting-mixin> (<sheet-with-repainting-mixin>) () (declare (dylan-modifiers open abstract)))

(defmethod queue-repaint
    ((sheet <standard-repainting-mixin>) (region <region>)) (declare (dylan-results))
  (let ((_port (port sheet))))
  (when _port
    (do-queue-repaint _port sheet region)))


;/ Immediate repainting

(defclass <immediate-repainting-mixin> (<sheet-with-repainting-mixin>) () (declare (dylan-modifiers open abstract)))

(defmethod queue-repaint
    ((sheet <immediate-repainting-mixin>) (region <region>)) (declare (dylan-results))
  (repaint-sheet sheet region))


;/ Null repainting

(defclass <null-repainting-mixin> (<abstract-sheet>) () (declare (dylan-modifiers open abstract)))

(defmethod queue-repaint
    ((sheet <null-repainting-mixin>) (region <region>)) (declare (dylan-results))
  nil)

(defmethod handle-repaint
    ((sheet <null-repainting-mixin>) (medium <medium>) (region <region>)) (declare (dylan-results))
  nil)


;/ Default repainting

; Default method just queues a DUIM repaint event
(defmethod do-queue-repaint
    ((_port <port>) (sheet <sheet>) (region <region>)) (declare (dylan-results))
  ;--- This could try to merge the new damage region with any previously
  ;--- queued repaint events
  (multiple-value-bind (left top right bottom) (box-edges region))
  (queue-event sheet (make <window-repaint-event>
                          :sheet sheet
                          :region (make-bounding-box left top right bottom))))


;/ "Atomic" redisplay

; Default method is a no-op
(defmethod do-with-atomic-redisplay
    ((sheet <basic-sheet>) (continuation <function>))
 (declare (dylan-results &rest values))
  (continuation sheet))


;/ Crossing events

; We have fun here to generate enter/exit events for unmirrored sheets.
; Three cases:
; 1. Mouse motion event:
;    [Last mirrored sheet, position] --> [new mirrored sheet, position]
; 2. Enter: [last-mirrored sheet, position] -> [new sheet]
; 3. Exit: [last-mirrored sheet, position] -> [new sheet]
;
; Note that exit events on the parent are generated when the pointer goes
; from a parent to a child, and that enter events on the parent are generated
; when the pointer goes back from the child to the parent again.  If these
; events are not interesting, the user should ignore all pointer enter and
; exit events that have a kind of #"inferior".
;
; We boil this down to mouse moved to [new mirrored sheet, position]
;  We have a current stack of sheets 0...n
;  Find m such that 0...m - 1 contain the mouse
;  m...n require exit events
; We can then go deep down inside m sheet generating enter events.
; When we exit, the trace stack has been updated.
;
; The 0th element of the trace is the top level mirrored sheet.
;
; Cases:
; 1. It is the mirrored sheet.
; 2. Ancestor: We have gone deeper.  Perhaps it still counts as exiting.
;    We should just exit from the innermost sheet that encloses the new mirror.
;    We should enter/exit intermediate ancestors.
;    Ancestor-x,y,z --> sheet
; 3. Child: We have gone shallower.  Exit from all of the sheets.
;    We should probably exit from intermediate descendents.
;    Sheet-x,y,z --> child
; 4. Share a common ancestor: exit from all of the sheets.

; This supports deep mirroring, that is, ports where there can be mirrors at
; any level of the sheet hierarchy.  There's a lot of seemingly unnecessary hair
; in this code because a sheet's region isn't always definitively correct...
(defmethod generate-crossing-events
    ((_port <basic-port>) (event <pointer-event>)) (declare (dylan-results (sheet (false-or <sheet>))))
  (with-port-locked _port
    (let ((mirrored-sheet (event-sheet event))))
    (let ((top-sheet mirrored-sheet)))
    ; X and Y are in "native" coordinates, that is, in the coordinates
    ; of the mirrored sheet
    (let ((x (event-x event))))
    (let ((y (event-y event))))
    (let ((modifiers (event-modifier-state event))))
    (let ((pointer (event-pointer event))))
    (let ((mirrored-sheet-ancestors (progn
          (let ((sheets (%ancestor-stack _port))) (declare (dylan-type sheets <stretchy-object-vector>)))
          (setf (size sheets) 0)
          ;---*** Suspicious! Should maybe use 'sheet-device-parent'
          (loop for sheet = sheet-parent (mirrored-sheet) then sheet-parent (sheet) ,
               ; Null test in case the event thread is running behind and
               ; the mouse moved off of all known sheets in the meanwhile
               :until display? (sheet) | ~ sheet do
            (add! sheets sheet)
          finally
            sheets)))))
    (local (local-method generate-enter-event (sheet kind update?) (declare (dylan-results))
            (when update?
              (update-focus-for-enter-event _port sheet pointer))
            (dispatch-event sheet (make <pointer-enter-event>
                                       :sheet sheet
                                       :x x :y y
                                       :kind kind
                                       :modifier-state modifiers
                                       :pointer pointer)))
          (local-method generate-exit-event (sheet kind update?) (declare (dylan-results))
            (when update?
              (update-focus-for-exit-event _port sheet pointer))
            (dispatch-event sheet (make <pointer-exit-event>
                                       :sheet sheet
                                       :x x :y y
                                       :kind kind
                                       :modifier-state modifiers
                                       :pointer pointer))))
    ; Walk from the mirrored sheet up to the top level sheet,
    ; getting X and Y into the top level sheet's coordinate system
    (unless (display? (sheet-parent mirrored-sheet))
      (let ((new-x x)))
      (let ((new-y y)))
      (block return
        (local (local-method transform-xy ((sheet <basic-sheet>)) (declare (dylan-results))
                (when (display? (sheet-parent sheet))
                  (setf x new-x)
                  (setf y new-y)
                  (setf top-sheet sheet)
                  (return))
                (multiple-value-bind (_new-x _new-y) (transform-position (sheet-transform sheet) new-x new-y))
                (setf new-x _new-x)
                (setf new-y _new-y)))
        (transform-xy mirrored-sheet)
        (loop for sheet in mirrored-sheet-ancestors do
          (transform-xy sheet))))
    (let ((trace-stack (%trace-stack _port))) (declare (dylan-type trace-stack <stretchy-object-vector>)))
    (let ((exited-sheet? (and (instance? event <pointer-exit-event>)
        (not (eq (boundary-event-kind event) :|inferior|))))))
    (let ((entered-from-child? (and (instance? event <pointer-enter-event>)
        (eq (boundary-event-kind event) :|inferior|)))))
    (let ((exited-top-level-sheet? (and exited-sheet? (eq top-sheet mirrored-sheet)))))
    (when (or (not exited-sheet?) exited-top-level-sheet?)
      ; Pop up the stack of sheets
      (unless (empty? trace-stack)
        (let ((m (cond ((and (not exited-top-level-sheet?) (eq (aref trace-stack 0) top-sheet))
              (let ((new-x x)))
              (let ((new-y y)))
              (let ((mirrored-sheet-in-trace (position trace-stack mirrored-sheet))))
              (let ((sheet nil)))
              (when (and mirrored-sheet-in-trace (> mirrored-sheet-in-trace 1))
                (without-bounds-checks
                  (loop for i :: <integer> = 1 then i + 1 ,
                       :until i > mirrored-sheet-in-trace do
                    (multiple-value-bind (_new-x _new-y) (untransform-position (sheet-transform (aref trace-stack i)) new-x new-y))
                    (setf new-x _new-x)
                    (setf new-y _new-y))))
              (block return
                (without-bounds-checks
                  (loop for i :: <integer>
                         = if (mirrored-sheet-in-trace) mirrored-sheet-in-trace + 1 else 0 end
                         then i + 1 ,
                       :until i >= size (trace-stack) do
                    (setf sheet (aref trace-stack i))
                    (unless (zero? i)
                      (multiple-value-bind (_new-x _new-y) (untransform-position (sheet-transform sheet) new-x new-y))
                      (setf new-x _new-x)
                      (setf new-y _new-y))
                    (when (or (or (and (not mirrored-sheet-in-trace)
                           (not (member? sheet mirrored-sheet-ancestors)))
                          (not (sheet-mapped? sheet)))
                          (not (region-contains-position? (sheet-region sheet) new-x new-y)))
                      (return i))
                  finally
                    (size trace-stack)))))
            (t
              0)))) (declare (dylan-type m <integer>)))
        (without-bounds-checks
          (let ((n (- (size trace-stack) 1))) (declare (dylan-type n <integer>)))
          (loop for i :: <integer> = n then i - 1 , :until i < m do
            (generate-exit-event (aref trace-stack i) :|ancestor| (equal i n))
            (unless (zero? i)
              (generate-enter-event (aref trace-stack (- i 1)) :|inferior| (equal i m)))))
        (setf (size trace-stack) m)))
    (when (and (and (not exited-sheet?)
          (not entered-from-child?))
          (region-contains-position? (sheet-region top-sheet) x y))
      ; If it's empty initialize it with the top level sheet
      (when (empty? trace-stack)
        (add! trace-stack top-sheet)
        (generate-enter-event top-sheet :|ancestor| t))
      ; Now add all sheets between the last sheet on the trace
      ; and the mirrored sheet
      (unless (position trace-stack mirrored-sheet)
        (let ((last-sheet (aref trace-stack (- (size trace-stack) 1)))))
        (let ((sheets (list))))
        (let ((n 0)) (declare (dylan-type n <integer>)))
        (loop for sheet = mirrored-sheet then sheet-parent (sheet) ,
             :until sheet == last-sheet
                    | when (display? (sheet))
                        sheets := #() dylan:semicolon
                        t
                      end do
          (push! sheets sheet)
          (inc! n))
        (loop for sheet in sheets ,
             i :: <integer> from 0 ,
             first? = t then nil do
          (generate-exit-event (aref trace-stack (- (size trace-stack) 1)) :|inferior| first?)
          (generate-enter-event sheet :|ancestor| (equal i n))
          (add! trace-stack sheet)))
      ; We have to get the sheets into the correct coordinate space
      (without-bounds-checks
        (loop for i :: <integer> from 1 below size (trace-stack) do
          (multiple-value-bind (_x _y) (untransform-position (sheet-transform (aref trace-stack i)) x y))
          (setf x _x)
          (setf y _y)))
      ; Finally add progeny of the mirrored sheet
      (let ((new-x x)))
      (let ((new-y y)))
      (let ((sheet (aref trace-stack (- (size trace-stack) 1)))))
      (let ((child nil)))
      (block return
        (loop while t do
          (when (empty? (sheet-children sheet))
            (return nil))
          (setf child (child-containing-position sheet new-x new-y))
          (unless child
            (return nil))
          (generate-exit-event sheet :|inferior| t)
          (generate-enter-event child :|ancestor| t)
          (multiple-value-bind (_new-x _new-y) (untransform-position (sheet-transform child) new-x new-y))
          (setf new-x _new-x)
          (setf new-y _new-y)
          (setf sheet child)
          (add! trace-stack child))))
    (and ; Return the top sheet on the trace stack
    (not (empty? trace-stack)) (aref trace-stack (- (size trace-stack) 1)))))


;/ Event distribution

; This and the other methods here could be on <port>, but we keep them
; on <basic-port> so that we can get fast slot access
(defmethod distribute-event
    ((_port <basic-port>) (event <event>)) (declare (dylan-results))
  (unless (instance? event <pointer-motion-event>)
    (duim-debug-message "Distributing event %= for %=" event (event-client event)))
  (do-distribute-event _port event))

(defmethod distribute-event ((_port (eql nil)) (event <event>)) (declare (dylan-results))
  (warn "Trying to distribute event %= for a null port" event))

(defmethod do-distribute-event
    ((_port <basic-port>) (event <event>)) (declare (dylan-results))
  (funcall ; Catch all for most events, including <sheet-event> and <frame-event>
  dispatch-event (event-client event) event))

(defmethod do-distribute-event
    ((_port <basic-port>) (event <keyboard-event>)) (declare (dylan-results))
  ; Keyboard events go to the sheet with the input focus
  (let ((sheet (event-sheet event))))
  (let ((focus (sheet-input-focus (or (port-input-focus _port) sheet)))))
  (setf (event-sheet event) focus)
  (dispatch-event focus event))

(defmethod do-distribute-event
    ((_port <basic-port>) (event <pointer-event>)) (declare (dylan-results))
  ; First generate all the correct enter/exit events, and get
  ; the trace stack updated
  (let ((pointer (event-pointer event))))
  (let ((grabbed? (pointer-grabbed? pointer))))
  (let ((sheet (or grabbed? (generate-crossing-events _port event)))))
  ; Now dispatch this event to the topmost sheet.
  ; X and Y are in "native" coordinates, that is, in the coordinates
  ; of the mirrored sheet
  ;--- This is not quite right.  We need to transform the coordinates better.
  ;--- Also it should probably override the sheet in the trace-stack.
  (when (and sheet (sheet-mapped? sheet))
    (let ((x (event-x event))))
    (let ((y (event-y event))))
    (let ((modifiers (event-modifier-state event))))
    (multiple-value-bind (tx ty) (untransform-position (sheet-device-transform sheet) x y))
    (setf (%x-position ; Update the pointer object the primitive way
    pointer) tx)
    (setf (%y-position pointer) ty)
    (setf (%position-changed? pointer) t)
    (dylan-select event by instance?
      <pointer-enter-event> =>
        (update-focus-for-enter-event _port sheet pointer)
      <pointer-exit-event> =>
        (update-focus-for-exit-event _port sheet pointer)
      <pointer-drag-event> =>
        (dispatch-event sheet (make <pointer-drag-event>
                                   :sheet sheet
                                   :x tx :y ty
                                   :modifier-state modifiers
                                   :button (event-button event)
                                   :pointer pointer))
      <pointer-motion-event> =>
        (dispatch-event sheet (make <pointer-motion-event>
                                   :sheet sheet
                                   :x tx :y ty
                                   :modifier-state modifiers
                                   :pointer pointer))
      <pointer-button-event> =>
        (let ((event-class (object-class event))))
        (let ((new-focus sheet)))
        (let ((old-focus (port-input-focus _port))))
        (when (and (and (and (not (eq new-focus old-focus))
              (eq event-class <button-press-event>))
              (eq (port-focus-policy _port) :|click-to-select|))
              (sheet-handles-keyboard? new-focus))
          (setf (port-input-focus _port) new-focus))
        (when (and (%double-click-interval _port)
              (eq event-class <button-press-event>))
          ; If the port is supposed to be generating double click
          ; events itself, this is where it happens
          (let ((last-time (%last-button-press-time _port))))
          (let ((time (get-internal-real-time))))
          (cond ((< time (+ last-time (%double-click-interval _port)))
            (setf event-class <double-click-event>)
            (setf (%last-button-press-time _port) 0))
          (t
            (setf (%last-button-press-time _port) time))))
        (dispatch-event sheet (make event-class
                                   :sheet sheet
                                   :x tx :y ty
                                   :modifier-state modifiers
                                   :button (event-button event)
                                   :pointer pointer))
      otherwise => nil)))

(defmethod update-focus-for-enter-event
    ((_port <basic-port>) (sheet <sheet>) (pointer <pointer>))
  (let ((new-focus sheet)))
  (let ((old-focus (port-input-focus _port))))
  (when (and (and (not (eq new-focus old-focus))
        (eq (port-focus-policy _port) :|sheet-under-pointer|))
        (sheet-handles-keyboard? new-focus))
    (setf (port-input-focus _port) new-focus))
  (unless (eq sheet (pointer-sheet pointer))
    (setf (funcall ; Change the cursor if we moved to a new sheet
    pointer-sheet pointer) sheet)
    (update-pointer-cursor pointer)))

(defmethod update-focus-for-exit-event
    ((_port <basic-port>) (sheet <sheet>) (pointer <pointer>))
  (let ((old-focus (port-input-focus _port))))
  (when (and old-focus
        (eq (port-focus-policy _port) :|sheet-under-pointer|))
    (setf (port-input-focus _port) nil))
  (setf (pointer-sheet pointer) nil))


;/ Function events

(defclass <function-event> (<frame-event>) ((dylan-slot
  sealed constant slot event-function :: <function> ,
    :required-init-keyword :function)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<function-event>))
(define-domain initialize sealed <function-event>)

(defmethod handle-event
    ((handler <event-handler>) (event <function-event>)) (declare (dylan-results))
  (funcall (event-function event)))

(defmethod distribute-function-event
    ((sheet <sheet>) (function <function>)) (declare (dylan-results))
  (let ((_port (port sheet))))
  (when _port
    (distribute-event _port (make <function-event>
                                 :frame (sheet-frame sheet)
                                 :function function))
    (let ((top-sheet (top-level-sheet sheet))))
    (when top-sheet
      (generate-trigger-event _port top-sheet))))

(defmethod distribute-function-event
    ((frame <frame>) (function <function>)) (declare (dylan-results))
  (let ((_port (port frame))))
  (when _port
    (distribute-event _port (make <function-event>
                                 :frame frame
                                 :function function))
    (let ((top-sheet (top-level-sheet frame))))
    (when top-sheet
      (generate-trigger-event _port top-sheet))))

; Unattached Dylan comments
        ; transform to child coordinate space
                      
        ; transform to child coordinate space
                        
        ; transform to child coordinate space
            
        ; transform to child coordinate space
            
