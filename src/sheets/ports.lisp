;;; Module:       duim-sheets-internals
;;; Synopsis:     DUIM sheets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Ports

(defconstant <focus-policy> (one-of :|sheet-under-pointer| :|click-to-select|))

(defconstant <event-processor-type> (one-of :|n| :|n+1| :|2n|))

(define-protocol <<port-protocol>>
  ; Making and destroying ports
  function (class-for-make-port
    type-name &rest initargs &key &allow-other-keys)
 (=> class :: <class> initargs :: (false-or <sequence>))
  function (destroy-port port :: <abstract-port>) (=>)
  function (port-matches-server-path?
    port :: <abstract-port> server-path) (=> true? :: <boolean>)
  function (restart-port port :: <abstract-port>) (=>)
  ; The contract of 'process-next-event' is to handle a single "raw"
  ; event at the back-end.  Note that this will not necessarily result
  ; in the distribution of a DUIM <event> object.
  function (process-next-event
      port :: <abstract-port> &key timeout)
   (=> timed-out? :: <boolean>)
  ; Accessors
  getter (port-modifier-state
    port :: <abstract-port>) (=> state :: <integer>)
  getter (port-pointer
    port :: <abstract-port>) (=> pointer :: <pointer>)
  setter (port-pointer-setter
    pointer :: <pointer> port :: <abstract-port>) (=> pointer :: <pointer>)
  getter (port-input-focus
    port :: <abstract-port>) (=> focus :: (false-or <abstract-sheet>))
  setter (port-input-focus-setter
    focus :: (false-or <abstract-sheet>) port :: <abstract-port>)
 (=> focus :: (false-or <abstract-sheet>))
  getter (port-focus-policy
    port :: <abstract-port>) (=> policy :: <focus-policy>)
  function (note-focus-in
    port :: <abstract-port> sheet :: <abstract-sheet>) (=>)
  function (note-focus-out
    port :: <abstract-port> sheet :: <abstract-sheet>) (=>)
  getter (port-frame-managers
    port :: <abstract-port>) (=> framems :: <stretchy-vector>)
  getter (port-default-frame-manager
    port :: <abstract-port>) (=> framem :: (false-or <abstract-frame-manager>))
  setter (port-default-frame-manager-setter
    framem :: (false-or <abstract-frame-manager>) port :: <abstract-port>)
 (=> framem :: (false-or <abstract-frame-manager>))
  getter (port-default-palette
    port :: <abstract-port>) (=> palette :: (false-or <palette>))
  setter (port-default-palette-setter
    palette :: (false-or <palette>) port :: <abstract-port>)
 (=> palette :: (false-or <palette>))
  getter (port-name
    port :: <abstract-port>) (=> name :: (false-or <string>))
  getter (port-type
    port :: <abstract-port>) (=> type :: <symbol>)
  getter (port-server-path
    port :: <abstract-port>) (=> server-path)
  getter (port-properties
    port :: <abstract-port>) (=> properties :: <sequence>)
  setter (port-properties-setter
    properties :: <sequence> port :: <abstract-port>) (=> properties :: <sequence>)
  getter (port-displays
    port :: <abstract-port>) (=> displays :: <stretchy-vector>)
  setter (port-displays-setter
    displays :: <stretchy-vector> port :: <abstract-port>) (=> displays :: <stretchy-vector>)
  ; Text style mapping
  getter (port-font-mapping-table
    port :: <abstract-port>) (=> table :: <table>)
  getter (port-font-mapping-cache
    port :: <abstract-port>) (=> pair :: <pair>)
  getter (port-undefined-text-style
    port :: <abstract-port>) (=> text-style :: <text-style>)
  setter (port-undefined-text-style-setter
    text-style :: <text-style> port :: <abstract-port>)
 (=> text-style :: <text-style>)
  ; Ports can specialize these to compute foreground and background
  ; brush based on X resource files or whatever
  function (get-default-foreground
    port :: <abstract-port> sheet :: <abstract-sheet> &key foreground default)
 (=> foreground :: (false-or <ink>))
  function (port-default-foreground
    port :: <abstract-port> sheet :: <abstract-sheet>)
 (=> foreground :: (false-or <ink>))
  function (get-default-background
    port :: <abstract-port> sheet :: <abstract-sheet> &key background default)
 (=> background :: (false-or <ink>))
  function (port-default-background
    port :: <abstract-port> sheet :: <abstract-sheet>)
 (=> background :: (false-or <ink>))
  function (get-default-text-style
    port :: <abstract-port> sheet :: <abstract-sheet> &key text-style default)
 (=> text-style :: (false-or <text-style>))
  function (port-default-text-style
    port :: <abstract-port> sheet :: <abstract-sheet>)
 (=> text-style :: (false-or <text-style>)))


(defclass <basic-port> (<port>) ((dylan-slot
  sealed slot port-server-path) (dylan-slot
  sealed constant slot port-lock :: <simple-lock> = make (<simple-lock>)) (dylan-slot
  sealed slot port-properties :: <stretchy-object-vector> = make (<stretchy-vector>)) (dylan-slot
  sealed slot port-displays :: <stretchy-object-vector> = make (<stretchy-vector>)) (dylan-slot
  ; This tells us what policy we use for event processing:
  ;  - #"n" means event processing happens in each user thread
  ;  - #"n+1" means there's a single event processing thread that
  ;    distributes events to each user thread
  ;  - #"2n" means there's an event processing thread for each and
  ;    every user thread
  sealed constant slot port-event-processor-type :: <event-processor-type> = :|n| ,
    :init-keyword :event-processor-type) (dylan-slot
  sealed slot port-event-thread = nil) (dylan-slot
  sealed slot port-frame-managers :: <stretchy-object-vector> = make (<stretchy-vector>)) (dylan-slot
  sealed slot port-input-focus :: false-or (<sheet>) = nil ,
    :setter %input-focus-setter) (dylan-slot
  sealed constant slot port-focus-policy :: <focus-policy> = :|sheet-under-pointer| ,
    :init-keyword :focus-policy) (dylan-slot
  sealed slot %pointer = nil) (dylan-slot
  ; The modifier state gets maintained by each back-end
  sealed slot port-modifier-state :: <integer> = make-modifier-state ()) (dylan-slot
  sealed constant slot %trace-stack :: <stretchy-object-vector> = make (<stretchy-vector>)) (dylan-slot
  sealed constant slot %ancestor-stack :: <stretchy-object-vector> = make (<stretchy-vector>)) (dylan-slot
  ; The next two are for when the port is generating double click
  ; events itself.  When the interval is #f, the underlying platform
  ; may still generate double click events
  sealed slot %double-click-interval = nil ,
    :init-keyword :double-click-interval) (dylan-slot
  sealed slot %last-button-press-time = 0) (dylan-slot
  ;--- The next two should really be in the display, no?
  ;--- Fix this when you change sheet.%port to sheet.%display
  sealed slot port-default-palette :: false-or (<palette>) = nil) (dylan-slot
  sealed slot %medium-cache :: <object-deque> = make (<object-deque>)) (dylan-slot
  ; Text style -> font mapping tables and one-element cache
  sealed constant slot port-font-mapping-table :: <object-table> = make (<table>)) (dylan-slot
  sealed constant slot port-font-mapping-cache :: <pair> = pair (nil , nil)) (dylan-slot
  sealed slot port-undefined-text-style :: <text-style> = $undefined-text-style) (dylan-slot
  ; This specifies how size mapping is done.
  ;  - #"exact" -- the size given in the text style is exactly the size
  ;    that should be used during mapping.
  ;  - #"loose" -- the font whose size is closest to the size in the text
  ;    style is used.  (In this case, the mapping table ignores the size
  ;    and each bucket in the table is a list sorted by size.)
  ;  - #"scalable" -- the size is ignored in the cache, and the back-end
  ;    takes care of scaling the font
  sealed constant slot %text-style-size-mapping = :|loose| ,
    :init-keyword :text-style-size-mapping) (dylan-slot
  sealed slot port-alive? :: <boolean> = nil)) (declare (dylan-modifiers open abstract primary)))

(define-thread-slot port-alive? :: <boolean> of <abstract-port>)

(defmethod port ((_port <port>)) (declare (dylan-results (port <port>)))
  _port)

(defmethod port (object) (declare (dylan-results (port (singleton nil))))
  nil)

(defmethod port-default-frame-manager
    ((_port <port>)) (declare (dylan-results (framem (false-or <frame-manager>))))
  (let ((framems (port-frame-managers _port))))
  (cond ((empty? framems)
    (find-frame-manager :port _port))
  (t
    (aref framems 0))))

; Default port method uses just gets the color from the port's default palette
(defmethod find-color
    (name (port <basic-port>) &key (error? t)) (declare (dylan-results (color <color>)))
  (find-color name (port-default-palette port) :error? error?))

(defparameter *default-port-class-name* nil (declare (dylan-type *default-port-class-name* (false-or <symbol>))))
(defparameter *port-classes* (make <object-table>) (declare (dylan-type *port-classes* <object-table>)))
(defparameter *ports* (make <stretchy-vector>) (declare (dylan-type *ports* <stretchy-object-vector>)))

(defmethod initialize ((_port <port>) &key)
  (next-method)
  (add! *ports* _port)
  (restart-port _port))

(defmethod initialize ((_port <basic-port>) &key server-path)
  (setf (port-server-path _port) (and server-path (copy-sequence server-path)))
  (next-method))

(defmethod register-port-class
    ((name <symbol>) (class (subclass <port>)) &key (default? <boolean> nil)) (declare (dylan-results))
  (setf (aref *port-classes* name) class)
  (cond (default?
    (setf *default-port-class-name* name))))


;/ Making ports

(define-macro with-port-locked
  (dylan-brace (with-port-locked ? object:expression ? : body))
    => (dylan-brace (progn
           (let ((_port (port ? object))))
           (with-lock (port-lock _port)
             ? body
           failure
             (error "Couldn't get port lock for %=" _port)))))

(defun do-ports ((function <function>)) (declare (dylan-modifiers inline)) (declare (dylan-results))
  (dynamic-extent function)
  (do function *ports*))

(defparameter *default-port* nil (declare (dylan-type *default-port* (false-or <port>))))

(defmethod default-port (&key server-path) (declare (dylan-results (_port (false-or <port>))))
  (or *default-port*
  (setf *default-port* (find-port :server-path (or server-path *default-server-path*)))))

(defmethod default-port-setter ((_port <port>)) (declare (dylan-results (_port <port>)))
  (setf *default-port* _port))

; "Primary" back-ends will supply a 'class-for-make-port' method
; that maps "local" to something more interesting...
(defparameter *default-server-path* (list :|local|))

(defparameter *global-lock* (make <simple-lock>) (declare (dylan-type *global-lock* <simple-lock>)))

(defmethod find-port
    (&rest initargs
     &key (server-path *default-server-path*) &allow-other-keys)
 (declare (dylan-results (port <port>)))
  (dynamic-extent initargs)
  (with-lock *global-lock*
    (block return
      (local (local-method match-port (_port) (declare (dylan-results))
              (when (port-matches-server-path? _port server-path)
                (return _port))))
      (dynamic-extent match-port)
      (do-ports match-port)
      (with-keywords-removed (equal initargs initargs) (vector :server-path)
        (apply make <port> :server-path server-path initargs)))
  failure
    (error "Couldn't get the global lock")))

;--- How should server path matching really work?.  For instance, should an
;--- unspecified option match any value, or should there be some protocol for
;--- getting at the port-specific default value (noting that we may not have
;--- made any port with the default value yet).  For now, we just do a
;--- strict value-by-value-match.
(defmethod port-matches-server-path?
    ((_port <port>) server-path) (declare (dylan-results (true? <boolean>)))
  (destructuring-let (equal (values type &rest options) server-path)
    (destructuring-let (equal (values port-type &rest port-options) (port-server-path _port))
      (and (eq type port-type)
      ; Now verify that the options are equivalent, ignoring ordering.
      ; Copy the options so we can keep the lists in sync easily.
      (progn
          (let ((port-options (copy-sequence port-options))))
          (let ((options (concatenate-as <list> options))))
          (block return
            (loop while t do
              (when (empty? options)
                (return (empty? port-options)))
              (let ((indicator (pop! options))))
              (let ((value (pop! options))))
              (unless (equal (get-property port-options indicator) value)
                (return nil))
              (remove-property! port-options indicator))))))))

(defmethod make
    ((class (eql <port>)) &rest initargs &key server-path &allow-other-keys) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (port <port>)))
  (dynamic-extent initargs)
  (multiple-value-bind (port-class new-initargs) (apply class-for-make-port (first server-path) initargs))
  (apply make port-class (or new-initargs initargs)))

; If a class came in, send it back out
(defmethod class-for-make-port
    ((type <class>) &key)
 (declare (dylan-results (class <class>) (initargs (false-or <sequence>))))
  (values type nil))

(defmethod class-for-make-port
    ((type (eql :|local|)) &rest initargs &key)
 (declare (dylan-results (class <class>) (initargs (false-or <sequence>))))
  (unless *default-port-class-name*
    (error "Cannot create a port, as no port classes were registered"))
  (apply class-for-make-port *default-port-class-name* initargs))

(defmethod class-for-make-port
    (type &key)
 (declare (dylan-results (class <class>) (initargs (false-or <sequence>))))
  (error "Cannot create a port of type %=" type))

(defmethod destroy-port ((_port <port>)) (declare (dylan-results))
  (when (port-event-thread _port)
    (destroy-thread (port-event-thread _port)))
  (loop while (not (empty? (port-frame-managers _port))) do
    (destroy-frame-manager (aref (port-frame-managers _port) 0)))
  (do destroy-sheet (port-displays _port))
  (setf (size (port-displays _port)) 0)
  (remove! *ports* _port))

(defmethod destroy-port ((_port <basic-port>)) (declare (dylan-results))
  (do destroy-medium (%medium-cache _port))
  (next-method))


;/ Ports vs. pointers

(defmethod port-pointer
    ((_port <basic-port>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (pointer <pointer>)))
  (or (%pointer _port)
  (setf (%pointer _port)
       (make <pointer> :port _port))))

(defmethod port-pointer-setter
    ((pointer <pointer>) (_port <basic-port>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (pointer <pointer>)))
  (setf (%pointer _port) pointer))


;/ Input focus handling

(defmethod port-input-focus-setter
    ((new (false-or <sheet>)) (_port <basic-port>))
 (declare (dylan-results (new (false-or <sheet>))))
  (let ((old (port-input-focus _port))))
  (unless (eq new old)
    (let ((new-frame (and new (sheet-frame new)))))
    (setf (%input-focus _port) new)
    (cond (new-frame
      (setf (frame-input-focus new-frame) new)))
    (when old
      (note-focus-out _port old))
    (when new
      (note-focus-in _port new)))
  new)

(defmethod note-focus-out
    ((_port <basic-port>) (sheet <sheet>)) (declare (dylan-results))
  (distribute-event _port (make <input-focus-out-event> :sheet sheet)))

(defmethod note-focus-in
    ((_port <basic-port>) (sheet <sheet>)) (declare (dylan-results))
  (distribute-event _port (make <input-focus-in-event> :sheet sheet)))


;/ Port event loop

(defmethod restart-port ((_port <port>)) (declare (dylan-results))
  ; If the event processing loop is supposed to run in it's own
  ; thread, start it up now
  (dylan-select port-event-processor-type (_port)
    :|n| => nil
    :|n+1| =>
      (when (port-event-thread _port)
        (destroy-thread (port-event-thread _port)))
      (setf (port-event-thread _port)
        (make <thread>
                :function (lambda () (port-event-loop _port))
                :name (format-to-string "DUIM Event Dispatcher for %="
                                       (port-server-path _port))))
    :|2n| => nil        ;---*** what do we do about this case?
  ))

(defmethod port-event-loop
    ((_port <port>)) (declare (dylan-results))
  (block return
    (dynamic-bind (equal (port-alive? _port) t)
      (simple-restart-loop "Exit event loop for port %a" (port-name _port)
        (simple-restart-loop "Restart event loop for port %a" (port-name _port)
          (process-next-event _port))))))

(defmethod note-port-terminated ((_port <port>) condition) (declare (dylan-results))
  (setf (port-alive? _port) nil)
  (loop for framem in port-frame-managers (_port) do
    (loop for frame in frame-manager-frames (framem) do
      (distribute-event _port (make <port-terminated-event>
                                   :condition condition :frame frame))
      (let ((sheet (top-level-sheet frame))))
      (when sheet
        (generate-trigger-event _port sheet))))
  (remove! *ports* _port))


;/ "Resources"

(defmethod get-default-foreground
    ((_port <port>) (sheet <sheet>) &key foreground (default $default-foreground)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (foreground <ink>)))
  (or (or (or (or foreground
  (default-foreground sheet))
  (and (sheet-frame sheet) (default-foreground (sheet-frame sheet))))
  (port-default-foreground _port sheet))        ; consult resources here...
  default))

(defmethod port-default-foreground
    ((_port <port>) (sheet <sheet>)) (declare (dylan-results (foreground (false-or <ink>))))
  nil)


(defmethod get-default-background
    ((_port <port>) (sheet <sheet>) &key background (default $default-background)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (background <ink>)))
  (or (or (or (or background
  (default-background sheet))
  (and (sheet-frame sheet) (default-background (sheet-frame sheet))))
  (port-default-background _port sheet))        ; consult resources here...
  default))

(defmethod port-default-background
    ((_port <port>) (sheet <sheet>)) (declare (dylan-results (background (false-or <ink>))))
  nil)


(defmethod get-default-text-style
    ((_port <port>) (sheet <sheet>) &key text-style (default $null-text-style)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (text-style (false-or <text-style>))))
  (let ((style (or (or (or text-style
      (default-text-style sheet))
      (and (sheet-frame sheet) (default-text-style (sheet-frame sheet))))
      default))))
  (cond ((and style (fully-merged-text-style? style))
    style)
  (t
    (let ((default-style (or (port-default-text-style _port sheet) $default-text-style))))
    (and style (merge-text-styles style default-style)))))

(defmethod port-default-text-style
    ((_port <port>) (sheet <sheet>)) (declare (dylan-results (text-style (false-or <text-style>))))
  nil)
