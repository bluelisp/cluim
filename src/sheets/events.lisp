;;; Module:       duim-sheets-internals
;;; Synopsis:     DUIM sheets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

;/ Input Sheets and Events

(export '(event event-p event-timestamp event-client event-sheet event-modifier-state
          input-focus-event input-focus-in-event input-focus-out-event
          keyboard-event key-press-event key-release-event event-key-name event-character event-text
          pointer-event pointer-motion-event button-press-event button-release-event
          event-button event-x event-y +shift-key+ +control-key+ +alt-key+ modifier-state
          handle-event dispatch-event frame-input-focus frame-command-table
          move-focus capture-pointer release-pointer pointer-capture gadget-enabled-p))

;/ Event protocol
  ; General events
  (defgeneric event-timestamp (event))
  (defgeneric event-client (event))
  (defgeneric event-modifier-state (event))
  ; Pointer events and some gadget events, too
  (defgeneric event-button (event))
  (defgeneric event-x (event))
  (defgeneric event-y (event))
  ; Pointer events
  (defgeneric event-pointer (event))
  (defgeneric boundary-event-kind (event))
  ; Keyboard events and some gadget events, too
  (defgeneric event-character (event))
  (defgeneric event-key-name (event))
  ; Window events
  (defgeneric event-region (event))


;/ Event types

(defvar *event-timestamp* 0)
(defvar *event-timestamp-lock*
  #+sb-thread (sb-thread:make-mutex :name "Event timestamps")
  #+ccl (ccl:make-lock "Event timestamps")
  #-(or sb-thread ccl) nil)

(defun next-event-timestamp ()
  #+sb-thread (sb-thread:with-mutex (*event-timestamp-lock*) (incf *event-timestamp*))
  #+ccl (ccl:with-lock-grabbed (*event-timestamp-lock*) (incf *event-timestamp*))
  #-(or sb-thread ccl) (incf *event-timestamp*))

;; The CL entry point also accepts synthetic events without an initial target.
(defclass event ()
  ((timestamp :initarg :timestamp :initform (next-event-timestamp) :reader event-timestamp)
   (sheet :initarg :sheet :initform nil :accessor event-sheet)
   (modifier-state :initarg :modifier-state :initform 0 :reader event-modifier-state)))

(defun event-p (object)
  (typep object 'event))

(defmethod event-client ((event event))
  (event-sheet event))


;--- We could implement an event resource by adding a 'make' method
;--- on <basic-event>, but that would require explicit deallocation
(defclass basic-event (event) ())

(defmethod event-client ((event basic-event))
  nil)


(defclass sheet-event (basic-event) ())

(defmethod event-client
    ((event sheet-event))
  (event-sheet event))


(defclass frame-event (basic-event)
  ((frame :accessor event-frame
    :initarg :frame :initform (error "A frame event requires :frame."))))

(defmethod event-client
    ((event frame-event))
  (event-frame event))

; This event gets sent when the entire port gets shut down
(defclass port-terminated-event (frame-event)
  ((condition :reader port-terminated-condition
    :initarg :condition :initform (error "A port termination requires :condition."))))


; Note that the 'event-modifier-state' records the state at the time that
; the event occurred, and hence can be different from 'port-modifier-state'
(defclass device-event (sheet-event) ())

(defconstant +shift-key+ 1)
(defconstant +control-key+ 2)
(defconstant +alt-key+ 4)

(defun modifier-state (modifiers)
  (logior (if (member :shift modifiers) +shift-key+ 0)
          (if (member :control modifiers) +control-key+ 0)
          (if (or (member :alt modifiers) (member :meta modifiers)) +alt-key+ 0)))

(defun event-matches-modifiers-p
    (event &rest modifiers)
  (declare (dynamic-extent modifiers))
  (logtest (event-modifier-state event) (apply #'make-modifier-state modifiers)))


(defclass input-focus-event (sheet-event) ())

(defclass input-focus-in-event (input-focus-event) ())

(defclass input-focus-out-event (input-focus-event) ())


(defclass keyboard-event (device-event)
  ((key-name :reader event-key-name :initform nil
    :initarg :key-name)
  ; This is #f for keyboard events that don't correspond to
  ; characters in the standard character set
   (character :initarg :character)
   (text :initarg :text :initform nil :reader event-text)))

(defmethod event-character ((event keyboard-event))
  (if (slot-boundp event 'character)
      (slot-value event 'character)
      (let ((text (event-text event)))
        (when (= 1 (length text)) (char text 0)))))

(defclass key-press-event (keyboard-event) ())

(defclass key-release-event (keyboard-event) ())


(defclass pointer-event (device-event)
  ((x :reader event-x :initform nil
    :initarg :x)
   (y :reader event-y :initform nil
    :initarg :y)
   (pointer :reader event-pointer :initform nil
    :initarg :pointer)
   ;; Synthetic motion events may also supply a button.
   (button :initarg :button :initform nil :reader event-button)))

; Note that the 'event-button' records the button state at the time that
; the event occurred, and hence can be different from 'pointer-button-state'
(defclass pointer-button-event (pointer-event) ())

(defclass button-press-event (pointer-button-event) ())

(defclass button-release-event (pointer-button-event) ())

; This gets generated when a button press is seen within a certain (small)
; amount of time of a previous button press.  Generating a double click event
; resets the clock, so that the next press will be an ordinary one.
(defclass double-click-event (button-press-event) ())

(defclass pointer-motion-event (pointer-event) ())

; Like pointer motion, but with a button held down
(defclass pointer-drag-event
    (pointer-motion-event pointer-button-event) ())

(deftype boundary-event-kind ()
  '(member :ancestor :virtual :inferior
           :nonlinear :nonlinear-virtual nil))

(defclass pointer-boundary-event (pointer-motion-event)
  ((kind :reader boundary-event-kind :type boundary-event-kind :initform nil
    :initarg :kind)))

(defclass pointer-enter-event (pointer-boundary-event) ())

(defclass pointer-exit-event (pointer-boundary-event) ())


(defclass window-event (sheet-event)
  ((region :reader event-region
    :initarg :region :initform (error "A window event requires :region."))))

(defclass window-configuration-event (window-event) ())

(defclass window-repaint-event (window-event) ())


(defclass timer-event (frame-event) ())


;/ Seal some domains for the concrete event classes

;; CLOS leaves construction and initialization open to specialization.


;/ Event processing and handling

(export '(basic-event sheet-event frame-event event-frame port-terminated-event
          port-terminated-condition device-event event-matches-modifiers-p
          pointer-button-event double-click-event pointer-drag-event pointer-boundary-event
          boundary-event-kind pointer-enter-event pointer-exit-event event-pointer
          window-event event-region window-configuration-event window-repaint-event timer-event
          sheet-event-queue event-handler distribute-event do-distribute-event do-dispatch-event
          queue-event handle-button-event sheet-handles-events-p sheet-handles-keyboard-p
          read-event read-event-no-hang peek-event unread-event event-pending-p wait-for-event
          generate-trigger-event sheet-with-event-queue-mixin standard-input-mixin
          immediate-input-mixin delegate-input-mixin delegate-sheet-delegate null-input-mixin
          repaint-sheet repaint-sheet-region repaint-children queue-repaint do-queue-repaint
          handle-repaint sheet-handles-repaint-p do-with-atomic-redisplay
          sheet-with-repainting-mixin standard-repainting-mixin immediate-repainting-mixin
          null-repainting-mixin generate-crossing-events function-event event-function
          distribute-function-event))

(defgeneric sheet-event-queue (sheet))
(defgeneric (setf sheet-event-queue) (queue sheet))

; A "client" is typically either a sheet or a frame
  ; This is called from the port event-processing loop, and run in the
  ; event thread (if there is one).  It decides which sheet the event
  ; should be dispatched to, and generates crossing events if necessary.
(defgeneric distribute-event (port event))
(defgeneric do-distribute-event (port event))
  ; This is called by 'distribute-event' to actually send the event to
  ; right sheet in an asynchronous fashion.  This might entail handling
  ; the event immediately, or queuing it for handling in the user thread.
(defgeneric dispatch-event (client event)
  (:documentation "Dispatch once. Frame pointer input uses window coordinates; handlers see target-local coordinates."))
(defgeneric do-dispatch-event (client event))
  ; Usually called from 'dispatch-event', which means that the most common
  ; way of dealing with the event "in an asynchronous fashion" is to postpone
  ; dealing with it until you can deal with it "in a synchronous fashion".
  ; The main contract of 'queue-event' is to synchronize events with the
  ; application progress, by putting the events in a queue.
(defgeneric queue-event (client event))
  ; "Do what needs to be done" to handle the event.
(defgeneric handle-event (client event)
  (:documentation "Return true to consume EVENT, otherwise frame dispatch continues up the sheet tree."))
(defgeneric handle-button-event (handler event button))
(defgeneric sheet-handles-events-p (sheet))
(defgeneric sheet-handles-keyboard-p (sheet))
  ; Primitive event queue management
(defgeneric read-event (sheet))
(defgeneric read-event-no-hang (sheet))
(defgeneric peek-event (sheet &key event-class))
(defgeneric unread-event (sheet event))
(defgeneric event-pending-p (sheet))
(defgeneric wait-for-event (sheet &key timeout))
  ; Force the back-end to generate a null event so that the event loop runs
(defgeneric generate-trigger-event (port sheet))

(defmethod generate-trigger-event ((port port) (sheet sheet)) nil)

(defmethod handle-event ((handler event-handler) (event event))
  #| warn("Ignoring event %= for event handler %=", handler, event); |#
  nil)

(defmethod handle-event ((handler event-handler) (event pointer-button-event))
  (handle-button-event handler event (event-button event)))

; Default method does nothing, but users can do better...
(defmethod handle-button-event ((handler event-handler) (event pointer-button-event) button)
  (declare (ignore button))
  nil)

; Default method on non-sheet event handlers does nothing
(defmethod handle-event ((handler event-handler) (event window-repaint-event)) nil)

; Default method on sheets repaints the sheet, which is usually the right thing
(defmethod handle-event ((sheet sheet) (event window-repaint-event))
  (repaint-sheet sheet (event-region event)))

(defmethod handle-event ((handler event-handler) (event port-terminated-event))
  (error "The port for frame ~S died unexpectedly: ~A" (event-frame event)
         (port-terminated-condition event)))


; Having the event queue (and handler) in each sheet allows different
; sheets in the same frame to have different event queues and handlers.
;--- Would it be better to just get the event queue from the frame?
(defclass sheet-with-event-queue-mixin (abstract-sheet)
  ((event-handler :initarg :event-handler :initform nil :accessor event-handler)))

(defmethod initialize-instance :after ((sheet sheet-with-event-queue-mixin) &key)
  (unless (event-handler sheet) (setf (event-handler sheet) sheet)))

(defmethod event-handler ((sheet sheet)) sheet)
(defmethod event-handler :around ((sheet sheet-with-event-queue-mixin))
  (or (slot-value sheet 'event-handler) sheet))
;; BASIC-FRAME supplies its event-handler default with the frame protocol.

(defmethod sheet-handles-events-p ((sheet abstract-sheet)) nil)
(defmethod sheet-handles-events-p ((sheet sheet-with-event-queue-mixin)) t)
(defmethod sheet-handles-keyboard-p ((sheet sheet)) nil)

(defmethod dispatch-event (client (event event)) (do-dispatch-event client event))

;; Resolve the queue lazily so regrafting also changes the inherited queue.
(defmethod sheet-event-queue ((sheet sheet))
  (or (slot-value sheet 'event-queue)
    ;--- Maybe instead share the event queue with the nearest parent?
      (let ((top (top-level-sheet sheet)))
        (and top (not (eq top sheet)) (sheet-event-queue top)))
      (let ((frame (sheet-frame sheet))) (and frame (frame-event-queue frame)))))

(defmethod (setf sheet-event-queue) (queue (sheet sheet))
  (setf (slot-value sheet 'event-queue) queue))

(defmethod queue-event ((sheet sheet) (event event))
  ; Push the new event onto the tail of the event queue,
  ; or handle the event directly if there is no queue
  (let ((queue (sheet-event-queue sheet)))
    (cond (queue (event-queue-push-last queue event))
          ((sheet-handles-events-p sheet) (handle-event (event-handler sheet) event))
          (t (warn "Ignoring event ~S for client ~S" event sheet) nil))))


;/ Sheet event queue hacking

(defmethod read-event ((sheet sheet))
  ; Get the first event in the event queue
  (wait-for-event sheet)
  (let ((event (event-queue-pop (sheet-event-queue sheet))))
    (unless (typep event 'pointer-motion-event)
      (duim-debug-message "  Read event ~S, client ~S" event (event-client event)))
    event))

(defmethod unread-event ((sheet sheet) event)
  ; Put the event back at the head of the queue
  (event-queue-push (sheet-event-queue sheet) event))

(defmethod peek-event ((sheet sheet) &key event-class)
  (wait-for-event sheet)
  (let ((event (event-queue-top (sheet-event-queue sheet))))
    (when (or (null event-class) (typep event event-class)) event)))

(defmethod read-event-no-hang ((sheet sheet))
  ;--- This knows too much about event queues, but we need to avoid race conditions
  (event-queue-pop-no-hang (sheet-event-queue sheet)))

(defmethod event-pending-p ((sheet sheet))
  (let ((queue (sheet-event-queue sheet))) (and queue (not (event-queue-empty-p queue)))))

(defmethod wait-for-event ((sheet sheet) &key timeout)
  (let ((queue (or (sheet-event-queue sheet) (error "No event queue for ~S" sheet))))
    (unless (event-queue-empty-p queue) (return-from wait-for-event nil))
    (let ((port (port sheet)))
      (if (and port (eq (port-event-processor-type port) :n))
          ; Single threaded, so run the event processing loop right here
          (loop with deadline = (event-deadline timeout)
                for remaining = (event-time-remaining deadline)
                while (event-queue-empty-p queue)
                when (or (eql remaining 0) (process-next-event port :timeout remaining))
                  return (event-queue-empty-p queue))
          (event-queue-wait queue :timeout timeout)))))


;/ Standard input

; Standard input model is to queue most events,
; but to handle window configuration events immediately
(defclass standard-input-mixin (sheet-with-event-queue-mixin) ())

(defmethod do-dispatch-event ((sheet standard-input-mixin) (event event))
  (queue-event sheet event))

(defmethod do-dispatch-event ((sheet standard-input-mixin) (event window-configuration-event))
  (when (sheet-direct-mirror sheet)
    ; Configuration events on mirrored sheets must update the mirror
    (note-mirror-geometry-changed (port sheet) sheet (event-region event)))
  (handle-event (event-handler sheet) event))


;/ Immediate input

(defclass immediate-input-mixin (sheet-with-event-queue-mixin) ())

(defmethod do-dispatch-event ((sheet immediate-input-mixin) (event event))
  (handle-event (event-handler sheet) event))


;/ Delegate input

(defclass delegate-input-mixin (abstract-sheet)
  ((delegate :initform nil :initarg :delegate :accessor delegate-sheet-delegate)))

(defmethod do-dispatch-event ((sheet delegate-input-mixin) (event event))
  (let ((delegate (delegate-sheet-delegate sheet)))
    (when delegate (dispatch-event delegate event))))


;/ Null input

(defclass null-input-mixin (abstract-sheet) ())

(defmethod do-dispatch-event ((sheet null-input-mixin) (event event)) nil)


;/ Default input behavior

(defmethod do-dispatch-event ((sheet abstract-sheet) (event event))
  (if (or (sheet-handles-events-p sheet) (slot-value sheet 'event-queue))
      (queue-event sheet event)
      (let ((parent (sheet-parent sheet)))
        (when parent
          ; If this sheet doesn't handle events, maybe its parent does...
          (setf (event-sheet event) parent)
          (do-dispatch-event parent event)))))


;/ Repaint protocol

;; REPAINT-SHEET also has a two-argument backend protocol (port, sheet).
;; Keep existing backend methods congruent; pass optional arguments here.
(defgeneric repaint-sheet-region (sheet region &key medium force-p))
(defgeneric repaint-children (sheet region &key medium force-p))
(defgeneric queue-repaint (sheet region))
(defgeneric do-queue-repaint (port sheet region))
  ; When this returns #f, it means that 'repaint-sheet' will never call
  ; 'handle-repaint' to paint this sheet
(defgeneric sheet-handles-repaint-p (sheet))
(defgeneric do-with-atomic-redisplay (sheet continuation))

; REGION is in the coordinate system of SHEET
(defmethod repaint-sheet ((sheet sheet) (region region))
  (repaint-sheet-region sheet region))

(defmethod repaint-sheet-region ((sheet sheet) (region region) &key medium force-p)
  ; Don't try to repaint before the whole hierarchy is complete
  (when (and (or (sheet-mapped-p sheet) force-p) (not (region-empty-p region)))
    (when (sheet-handles-repaint-p sheet)
      (with-caret-hidden (sheet)
        (let ((damage (if (everywhere-p region) (sheet-region sheet) region)))
          (if medium
              (let ((old-transform (medium-device-transform medium)))
                (unwind-protect
                     (progn
                       (setf (medium-device-transform medium) (sheet-device-transform sheet))
                       (handle-repaint sheet medium damage))
                  (setf (medium-device-transform medium) old-transform)))
              (with-sheet-medium (medium sheet)
                (handle-repaint sheet medium damage))))))
    (when (plusp (length (sheet-children sheet)))
      (repaint-children sheet region :medium medium :force-p force-p))))

(defmethod repaint-children ((sheet sheet) (region region) &key medium force-p)
  (let ((port (port sheet)))
    (map nil (lambda (child)
               (unless (and port (port-handles-repaint-p port child))
                 (let* ((transform (sheet-transform child))
                        (child-region (transform-region transform (sheet-region child)))
                        (damage (region-intersection region child-region)))
                   (unless (region-empty-p damage)
                     (repaint-sheet-region child (untransform-region transform damage)
                                           :medium medium :force-p force-p)))))
         (sheet-children sheet))))

; When the region is a bounding box, we cons fewer intermediate regions
(defmethod repaint-children ((sheet sheet) (region bounding-box) &key medium force-p)
  (let ((port (port sheet))
        (damage (make-instance 'general-box :left 0 :top 0 :right 0 :bottom 0)))
    (multiple-value-bind (l1 t1 r1 b1) (box-edges region)
      (map nil (lambda (child)
                 (unless (and port (port-handles-repaint-p port child))
                   (multiple-value-bind (l2 t2 r2 b2) (sheet-edges child)
                     (multiple-value-bind (hit l3 t3 r3 b3)
                         (ltrb-intersects-ltrb-p l1 t1 r1 b1 l2 t2 r2 b2)
                       (when hit
                         (multiple-value-call #'set-box-edges damage
                           (untransform-box (sheet-transform child) l3 t3 r3 b3))
                         (repaint-sheet-region child damage :medium medium :force-p force-p))))))
           (sheet-children sheet)))))

(defmethod queue-repaint ((sheet abstract-sheet) (region region))
  (let ((port (port sheet))) (when port (do-queue-repaint port sheet region))))

(defmethod handle-repaint ((sheet abstract-sheet) (medium medium) (region region)) nil)


(defclass sheet-with-repainting-mixin (abstract-sheet) ())

(defmethod sheet-handles-repaint-p ((sheet abstract-sheet)) nil)
(defmethod sheet-handles-repaint-p ((sheet sheet-with-repainting-mixin)) t)


;/ Standard repainting

(defclass standard-repainting-mixin (sheet-with-repainting-mixin) ())

(defmethod queue-repaint ((sheet standard-repainting-mixin) (region region))
  (call-next-method))


;/ Immediate repainting

(defclass immediate-repainting-mixin (sheet-with-repainting-mixin) ())

(defmethod queue-repaint ((sheet immediate-repainting-mixin) (region region))
  (repaint-sheet sheet region))


;/ Null repainting

(defclass null-repainting-mixin (abstract-sheet) ())

(defmethod queue-repaint ((sheet null-repainting-mixin) (region region)) nil)
(defmethod handle-repaint ((sheet null-repainting-mixin) (medium medium) (region region)) nil)


;/ Default repainting

; Default method just queues a DUIM repaint event
(defmethod do-queue-repaint ((port port) (sheet sheet) (region region))
  ;--- This could try to merge the new damage region with any previously
  ;--- queued repaint events
  (queue-event sheet (make-instance 'window-repaint-event :sheet sheet
                                    :region (multiple-value-call #'make-bounding-box
                                              (box-edges region)))))


;/ "Atomic" redisplay

; Default method is a no-op
(defmethod do-with-atomic-redisplay ((sheet sheet) continuation)
  (funcall continuation sheet))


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
(defgeneric generate-crossing-events (port event))
(defgeneric update-focus-for-enter-event (port sheet pointer))
(defgeneric update-focus-for-exit-event (port sheet pointer))

(defmethod generate-crossing-events ((port basic-port) (event pointer-event))
  (with-port-locked (port)
    (let* ((mirror (event-sheet event))
    ; X and Y are in "native" coordinates, that is, in the coordinates
    ; of the mirrored sheet
           (x (event-x event)) (y (event-y event))
           (pointer (or (event-pointer event) (port-pointer port)))
           (path (%ancestor-stack port)) (trace (%trace-stack port))
           (exit-p (and (typep event 'pointer-exit-event)
                        (not (eq (boundary-event-kind event) :inferior))))
           (from-child-p (and (typep event 'pointer-enter-event)
                              (eq (boundary-event-kind event) :inferior))))
      (setf (fill-pointer path) 0)
          ;---*** Suspicious! Should maybe use 'sheet-device-parent'
               ; Null test in case the event thread is running behind and
               ; the mouse moved off of all known sheets in the meanwhile
      (loop for sheet = mirror then (sheet-parent sheet)
            while (and sheet (not (typep sheet 'display)))
            do (vector-push-extend sheet path))
      (when (zerop (length path)) (return-from generate-crossing-events nil))
      (setf path (nreverse path))
      (labels ((cross (class sheet kind update-p)
                 (when update-p
                   (if (eq class 'pointer-enter-event)
                       (update-focus-for-enter-event port sheet pointer)
                       (update-focus-for-exit-event port sheet pointer)))
                 (dispatch-event sheet (make-instance class :sheet sheet :x x :y y :kind kind
                                                      :modifier-state (event-modifier-state event)
                                                      :pointer pointer))))
    ; Walk from the mirrored sheet up to the top level sheet,
    ; getting X and Y into the top level sheet's coordinate system
        (loop for i downfrom (1- (length path)) above 0
              do (setf (values x y) (transform-position (sheet-transform (aref path i)) x y)))
        (let* ((top (aref path 0))
               (inside (and (not exit-p) (region-contains-position-p (sheet-region top) x y))))
          ;; A child mirror exit is followed by its parent's enter notification.
          (unless (and exit-p (not (eq top mirror)))
            (unless inside (setf (fill-pointer path) 0))
            (when inside
              (setf (values x y) (values (event-x event) (event-y event)))
              (unless from-child-p
                (loop for sheet = mirror then child
                      for child = (child-containing-position sheet x y)
                      while child
                      do (vector-push-extend child path)
                         ; transform to child coordinate space
                         (setf (values x y) (untransform-position (sheet-transform child) x y)))))
            ;; Comparing the complete old and new paths handles siblings as well
            ;; as deep mirrors; every removed edge has a matching inferior enter.
            (let ((m (mismatch trace path :test #'eq)))
              (when m
      ; Pop up the stack of sheets
                (loop for i downfrom (1- (length trace)) to m
                      for first-p = t then nil
                      do (cross 'pointer-exit-event (aref trace i) :ancestor first-p)
                         (unless (zerop i)
                           (cross 'pointer-enter-event (aref trace (1- i)) :inferior (= i m))))
                (setf (fill-pointer trace) m)
      ; If it's empty initialize it with the top level sheet
                (when (and (zerop m) (plusp (length path)))
                  (vector-push-extend top trace)
                  (cross 'pointer-enter-event top :ancestor t))
      ; Now add all sheets between the last sheet on the trace
      ; and the mirrored sheet
      ; We have to get the sheets into the correct coordinate space
      ; Finally add progeny of the mirrored sheet
                (loop for i from (length trace) below (length path)
                      do (cross 'pointer-exit-event (aref trace (1- i)) :inferior t)
                         (cross 'pointer-enter-event (aref path i) :ancestor t)
                         (vector-push-extend (aref path i) trace))))))
        ; Return the top sheet on the trace stack
        (when (plusp (length trace)) (aref trace (1- (length trace))))))))


;/ Event distribution

; Original Dylan implementation note:
; This and the other methods here could be on <port>, but we keep them
; on <basic-port> so that we can get fast slot access
(defmethod distribute-event ((port port) (event event))
  (unless (typep event 'pointer-motion-event)
    (duim-debug-message "Distributing event ~S for ~S" event (event-client event)))
  (do-distribute-event port event))

(defmethod distribute-event ((port null) (event event))
  (warn "Trying to distribute event ~S for a null port" event))

(defmethod do-distribute-event ((port port) (event event))
  ; Catch all for most events, including <sheet-event> and <frame-event>
  (dispatch-event (event-client event) event))

(defmethod do-distribute-event ((port basic-port) (event keyboard-event))
  ; Keyboard events go to the sheet with the input focus
  (let ((focus (sheet-input-focus (or (port-input-focus port) (event-sheet event)))))
    (setf (event-sheet event) focus)
    (dispatch-event focus event)))

(defmethod do-distribute-event ((port basic-port) (event pointer-event))
  ; First generate all the correct enter/exit events, and get
  ; the trace stack updated
  (let* ((pointer (or (event-pointer event) (port-pointer port)))
         (sheet (or (pointer-grabbed-p pointer) (generate-crossing-events port event))))
  ; Now dispatch this event to the topmost sheet.
  ; X and Y are in "native" coordinates, that is, in the coordinates
  ; of the mirrored sheet
  ;--- This is not quite right.  We need to transform the coordinates better.
  ;--- Also it should probably override the sheet in the trace-stack.
    (when (and sheet (sheet-mapped-p sheet))
      (multiple-value-bind (tx ty) (event-position-in-sheet event sheet)
        ; Update the pointer object the primitive way
        (set-pointer-position pointer tx ty)
        (typecase event
          (pointer-enter-event (update-focus-for-enter-event port sheet pointer))
          (pointer-exit-event (update-focus-for-exit-event port sheet pointer))
          ((or pointer-motion-event pointer-button-event)
           (let ((class (class-name (class-of event))))
             (when (eq class 'button-press-event)
               (when (and (not (eq sheet (port-input-focus port)))
                          (eq (port-focus-policy port) :click-to-select)
                          (sheet-handles-keyboard-p sheet))
                 (setf (port-input-focus port) sheet))
               (when (%double-click-interval port)
          ; If the port is supposed to be generating double click
          ; events itself, this is where it happens
                 (let ((last (%last-button-press-time port)) (now (get-internal-real-time)))
                   (if (and (plusp last) (< now (+ last (%double-click-interval port))))
                       (setf class 'double-click-event (%last-button-press-time port) 0)
                       (setf (%last-button-press-time port) now)))))
             (dispatch-event sheet (make-instance class :sheet sheet :x tx :y ty
                                                  :modifier-state (event-modifier-state event)
                                                  :button (event-button event) :pointer pointer)))))))))

(defmethod update-focus-for-enter-event ((port basic-port) (sheet sheet) (pointer pointer))
  (when (and (not (eq sheet (port-input-focus port)))
             (eq (port-focus-policy port) :sheet-under-pointer)
             (sheet-handles-keyboard-p sheet))
    (setf (port-input-focus port) sheet))
  (unless (eq sheet (pointer-sheet pointer))
    ; Change the cursor if we moved to a new sheet
    (setf (pointer-sheet pointer) sheet)
    (update-pointer-cursor pointer)))

(defmethod update-focus-for-exit-event ((port basic-port) (sheet sheet) (pointer pointer))
  (when (and (port-input-focus port) (eq (port-focus-policy port) :sheet-under-pointer))
    (setf (port-input-focus port) nil))
  (setf (pointer-sheet pointer) nil))


;/ Function events

(defclass function-event (frame-event)
  ((function :reader event-function :initarg :function :initform (error "Missing :function"))))

(defmethod handle-event ((handler event-handler) (event function-event))
  (funcall (event-function event)))

(defgeneric distribute-function-event (client function))

(defmethod distribute-function-event ((sheet sheet) function)
  (let ((port (port sheet)))
    (when port
      (distribute-event port (make-instance 'function-event :frame (sheet-frame sheet)
                                            :function function))
      (let ((top (top-level-sheet sheet))) (when top (generate-trigger-event port top))))))

;; The BASIC-FRAME method is defined with the frame event protocol.

; Unattached Dylan comments
;; Reconcile a native event with a target on either side of a pointer grab.
(defun event-position-in-sheet (event target)
  (let ((source (event-sheet event)) (x (event-x event)) (y (event-y event)))
    (cond ((eq source target) (values x y))
          ((sheet-ancestor-p target source)
           ; transform to child coordinate space
           (untransform-position (sheet-delta-transform target source) x y))
          (t
           ; transform to child coordinate space
           ;; Cross-branch capture uses the window as the common coordinate system.
           (multiple-value-bind (wx wy) (sheet-to-window source x y)
             ; transform to child coordinate space
             (window-to-sheet target wx wy))))))

;/ Portable frame dispatch

(defgeneric focus-targets (sheet))
(defmethod focus-targets ((sheet null)) nil)
(defun displayed-focus-sheet-p (sheet)
  (let ((frame (and sheet (sheet-frame sheet))))
    (and frame
         (loop for node = sheet then (sheet-parent node)
               while node
               always (let ((parent (sheet-parent node)))
                        (and (not (sheet-withdrawn-p node))
                             (not (sheet-destroyed-p node))
                             (not (typep node 'menu-bar))
                             (or (not (frame-mapped-p frame)) (sheet-mapped-p node))
                             (or (not (typep node 'gadget)) (gadget-enabled-p node))
                             (or (not parent) (find node (layout-visible-children parent)))))))))

(defmethod focus-targets ((sheet sheet))
  (let ((frame (sheet-frame sheet)))
    (unless (or (sheet-withdrawn-p sheet) (sheet-destroyed-p sheet)
                (and frame (frame-mapped-p frame) (not (sheet-mapped-p sheet)))
                (and (typep sheet 'gadget) (not (gadget-enabled-p sheet)))
                (typep sheet 'menu-bar))
      (if (and (sheet-accepts-focus-p sheet) (sheet-handles-keyboard-p sheet)
               (sheet-tab-stop-p sheet))
          (list sheet)
          (mapcan #'focus-targets (coerce (layout-visible-children sheet) 'list))))))

(defun check-target (frame sheet)
  (when (and sheet (not (eq frame (sheet-frame sheet))))
    (error "Sheet ~S does not belong to ~S." sheet frame)))

(defun deliver-frame-focus-event (sheet event-type)
  (let ((event (make-instance event-type :sheet sheet)))
    (if (sheet-event-queue sheet)
        (dispatch-event sheet event)
        (handle-event (event-handler sheet) event))))

;; The full frame focus transition, including FRAME-INPUT-FOCUS-CHANGED-EVENT,
;; is implemented in frames.lisp.

(defgeneric focus-traversal-anchor (sheet))
(defmethod focus-traversal-anchor (sheet) sheet)

(defun move-focus (frame &key backwards)
  (let* ((targets (focus-targets (top-level-sheet frame)))
         (order (if backwards (reverse targets) targets))
         (current (member (focus-traversal-anchor (frame-input-focus frame)) order)))
    (setf (frame-input-focus frame) (or (second current) (first order)))))

(defun capture-pointer (sheet)
  (let ((frame (or (sheet-frame sheet) (error "Cannot capture on an unattached sheet."))))
    (setf (pointer-capture frame) sheet)))

(defun release-pointer (sheet)
  (let ((frame (sheet-frame sheet)))
    (when (and frame (eq sheet (pointer-capture frame)))
      (setf (pointer-capture frame) nil))))

(defun sheet-at-position (sheet window-x window-y)
  (multiple-value-bind (left top width height) (sheet-bounds sheet)
    (when (and (<= left window-x) (< window-x (+ left width))
               (<= top window-y) (< window-y (+ top height)))
      (or (some (lambda (child) (sheet-at-position child window-x window-y))
                (reverse (layout-visible-children sheet)))
          sheet))))

(defun bubble-frame-event (frame target event)
  (or (loop for client = target then (sheet-parent client) while client
            thereis (handle-event (event-handler client) event))
      (handle-event (event-handler frame) event)))

;; Native simple frames are not grafted onto a DUIM display. Hit-test their
;; portable layout, but honor the target sheet's input protocol and queue.
(defun deliver-frame-device-event (frame target event)
  (setf (event-sheet event) target)
  (cond ((typep target '(or standard-input-mixin immediate-input-mixin
                           delegate-input-mixin null-input-mixin))
         ;; Preserve synchronous frame bubbling for standard input without a
         ;; queue; the other mixins explicitly select their own dispatch policy.
         (if (and (typep target 'standard-input-mixin)
                  (not (sheet-event-queue target)))
             (bubble-frame-event frame target event)
             (dispatch-event target event)))
        ((sheet-event-queue target) (queue-event target event))
        (t (bubble-frame-event frame target event))))

(defun distribute-frame-keyboard-event (frame event)
  (let* ((root (or (frame-layout frame) (top-level-sheet frame)))
         (focus (frame-input-focus frame))
         (target (or (sheet-input-focus (if (displayed-focus-sheet-p focus) focus root)) root)))
    (deliver-frame-device-event frame target event)))

(defvar *pointer-focus-change-p* nil)

(defun distribute-frame-pointer-event (port frame event frame-live-p)
  (let* ((*pointer-focus-change-p* t)
         (pointer (or (event-pointer event) (port-pointer port)))
         (source (event-sheet event))
         (root (top-level-sheet frame))
         (old (pointer-sheet pointer))
         (grab (pointer-grabbed-p pointer))
         (capture (pointer-capture frame)))
    (multiple-value-bind (wx wy) (sheet-to-window source (event-x event) (event-y event))
      (let* ((physical (unless (and (typep event 'pointer-exit-event)
                                    (eq :ancestor (boundary-event-kind event)))
                         (sheet-at-position root wx wy)))
             (target (or grab capture physical)))
        (labels ((live-frame (sheet)
                   (let ((owner (and sheet (sheet-frame sheet))))
                     (and owner (eq port (frame-port owner))
                          (funcall frame-live-p owner) owner)))
                 (deliver (sheet event)
                   (let ((owner (live-frame sheet)))
                     (when owner
                       (setf (values (slot-value event 'x) (slot-value event 'y))
                             (window-to-sheet sheet wx wy))
                       (deliver-frame-device-event owner sheet event))))
                 (cross (sheet class kind)
                   (deliver sheet (make-instance class :pointer pointer :kind kind
                                                      :modifier-state (event-modifier-state event))))
                 (track (sheet)
                   (when sheet
                     (multiple-value-call #'set-pointer-position pointer (window-to-sheet sheet wx wy)))
                   (unless (eq sheet (pointer-sheet pointer))
                     (setf (pointer-sheet pointer) sheet)
                     (update-pointer-cursor pointer))))
          (unless (or grab capture (eq old physical))
            (when old
              (let ((owner (live-frame old)))
                (when (and owner (eq :sheet-under-pointer (port-focus-policy port))
                           (eq old (frame-input-focus owner)))
                  (setf (frame-input-focus owner) nil)))
              (cross old 'pointer-exit-event
                     (if (and physical (sheet-ancestor-p physical old)) :inferior :ancestor)))
            ;; Exit and focus handlers may remove or hide the incoming sheet.
            (unless (and (eq frame (live-frame physical))
                         (eq physical (sheet-at-position root wx wy)))
              (setf physical nil target nil))
            (track physical)
            (when physical
              (when (and (eq :sheet-under-pointer (port-focus-policy port))
                         (sheet-handles-keyboard-p physical))
                (setf (frame-input-focus frame) physical))
              (when (eq physical (sheet-at-position root wx wy))
                (cross physical 'pointer-enter-event
                       (if (and old (sheet-ancestor-p old physical)) :inferior :ancestor)))))
          (cond ((and (live-frame target)
                      (or grab capture (eq target (sheet-at-position root wx wy))))
                 (track target)
                 (unless (typep event 'pointer-boundary-event)
                   (when (and (typep event 'button-press-event)
                              (eq :click-to-select (port-focus-policy port))
                              (sheet-handles-keyboard-p target))
                     (setf (frame-input-focus (sheet-frame target)) target))
                   (when (or grab capture (eq target (sheet-at-position root wx wy)))
                     (deliver target event))
                   (when (and (eq (pointer-sheet pointer) target)
                              (not (live-frame target)))
                     (track nil))))
                ((eq (pointer-sheet pointer) target) (track nil))))))))

;; Frame dispatch and command/default-button keyboard handling live in
;; frames.lisp, after the frame event classes and command tables are available.
