;;; Module:       duim-sheets-internals
;;; Synopsis:     DUIM sheets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Ports

(in-package #:cluim)

(export '(basic-port focus-policy event-processor-type make-port register-port-class
          class-for-make-port find-port default-port do-ports destroy-port restart-port
          *default-server-path* *global-lock* port-lock with-port-locked
          port-name port-type port-server-path port-matches-server-path-p
          port-properties port-displays port-default-palette port-frame-managers
          port-default-frame-manager port-font-mapping-table port-font-mapping-cache
          port-undefined-text-style port-event-processor-type port-event-thread
          port-alive-p port-event-loop process-next-event call-after-port-delay note-port-terminated
          port-pointer port-modifier-state port-focus-policy port-input-focus
          note-focus-in note-focus-out get-default-background get-default-foreground
          get-default-text-style port-default-background port-default-foreground
          port-default-text-style))

(deftype focus-policy () '(member :sheet-under-pointer :click-to-select))

(deftype event-processor-type () '(member :n :n+1 :2n))

  ; Making and destroying ports
(defgeneric class-for-make-port (type-name &rest initargs &key &allow-other-keys))
(defgeneric destroy-port (port))
(defgeneric port-matches-server-path-p (port server-path))
(defgeneric restart-port (port))
  ; The contract of 'process-next-event' is to handle a single "raw"
  ; event at the back-end.  Note that this will not necessarily result
  ; in the distribution of a DUIM <event> object.
(defgeneric process-next-event (port &key timeout))
(defgeneric call-after-port-delay (port seconds function)
  (:documentation "Schedule FUNCTION on PORT's event loop. Return a cancellation function."))
  ; Accessors
(defgeneric port-pointer (port))
(defgeneric (setf port-pointer) (pointer port))
(defgeneric (setf port-input-focus) (focus port))
(defgeneric note-focus-in (port sheet))
(defgeneric note-focus-out (port sheet))
(defgeneric port-default-frame-manager (port))
(defgeneric (setf port-default-frame-manager) (framem port))
(defgeneric port-name (port))
(defgeneric port-type (port))
  ; Text style mapping
;; The remaining accessor generics are introduced by BASIC-PORT below.
  ; Ports can specialize these to compute foreground and background
  ; brush based on X resource files or whatever
(defgeneric get-default-foreground (port sheet &key foreground default))
(defgeneric port-default-foreground (port sheet))
(defgeneric get-default-background (port sheet &key background default))
(defgeneric port-default-background (port sheet))
(defgeneric get-default-text-style (port sheet &key text-style default))
(defgeneric port-default-text-style (port sheet))

(defun %make-sheet-lock (name)
  #+sb-thread (sb-thread:make-mutex :name name)
  #+ccl (ccl:make-lock name)
  #-(or sb-thread ccl) (error "No locking implementation for ~A" name))

(defmacro %with-sheet-lock ((lock) &body body)
  #+sb-thread `(sb-thread:with-recursive-lock (,lock) ,@body)
  #+ccl `(ccl:with-lock-grabbed (,lock) ,@body))

(defun %stretchy-vector () (make-array 0 :adjustable t :fill-pointer 0))

(defclass basic-port (port) ())

;; Keep the storage available to existing backends derived directly from PORT.
(defstruct port-state
  (server-path nil)
  (lock (%make-sheet-lock "DUIM port"))
  (properties (%stretchy-vector))
  (displays (%stretchy-vector))
  ; This tells us what policy we use for event processing:
  ;  - #"n" means event processing happens in each user thread
  ;  - #"n+1" means there's a single event processing thread that
  ;    distributes events to each user thread
  ;  - #"2n" means there's an event processing thread for each and
  ;    every user thread
  (event-processor-type :n)
  (event-thread nil)
  (frame-managers (%stretchy-vector))
  (input-focus nil)
  (focus-policy :sheet-under-pointer)
  (pointer nil)
  ; The modifier state gets maintained by each back-end
  (modifier-state 0)
  (trace-stack (%stretchy-vector))
  (ancestor-stack (%stretchy-vector))
  ; The next two are for when the port is generating double click
  ; events itself.  When the interval is #f, the underlying platform
  ; may still generate double click events
  (double-click-interval nil)
  (last-button-press-time 0)
  ;--- The next two should really be in the display, no?
  ;--- Fix this when you change sheet.%port to sheet.%display
  (default-palette nil)
  (medium-cache nil)
  ; Text style -> font mapping tables and one-element cache
  (font-mapping-table (make-hash-table))
  (font-mapping-cache (cons nil nil))
  (undefined-text-style +undefined-text-style+)
  ; This specifies how size mapping is done.
  ;  - #"exact" -- the size given in the text style is exactly the size
  ;    that should be used during mapping.
  ;  - #"loose" -- the font whose size is closest to the size in the text
  ;    style is used.  (In this case, the mapping table ignores the size
  ;    and each bucket in the table is a list sorted by size.)
  ;  - #"scalable" -- the size is ignored in the cache, and the back-end
  ;    takes care of scaling the font
  (text-style-size-mapping :loose)
  (alive nil))

(defun %port-state (port)
  (slot-value port 'port-state))

(defmacro define-port-accessor (name reader &optional writable)
  `(progn
     (defgeneric ,name (port))
     (defmethod ,name ((port port)) (,reader (%port-state port)))
     ,@(when writable
         `((defgeneric (setf ,name) (value port))
           (defmethod (setf ,name) (value (port port))
             (setf (,reader (%port-state port)) value))))))

(define-port-accessor port-server-path port-state-server-path t)
(define-port-accessor port-lock port-state-lock)
(define-port-accessor port-properties port-state-properties t)
(define-port-accessor port-displays port-state-displays t)
(define-port-accessor port-event-processor-type port-state-event-processor-type)
(define-port-accessor port-event-thread port-state-event-thread t)
(define-port-accessor port-frame-managers port-state-frame-managers t)
(define-port-accessor port-input-focus port-state-input-focus)
(define-port-accessor port-focus-policy port-state-focus-policy)
(define-port-accessor %pointer port-state-pointer t)
(define-port-accessor port-modifier-state port-state-modifier-state t)
(define-port-accessor %trace-stack port-state-trace-stack)
(define-port-accessor %ancestor-stack port-state-ancestor-stack)
(define-port-accessor %double-click-interval port-state-double-click-interval t)
(define-port-accessor %last-button-press-time port-state-last-button-press-time t)
(define-port-accessor port-default-palette port-state-default-palette t)
(define-port-accessor %medium-cache port-state-medium-cache t)
(define-port-accessor port-font-mapping-table port-state-font-mapping-table)
(define-port-accessor port-font-mapping-cache port-state-font-mapping-cache)
(define-port-accessor port-undefined-text-style port-state-undefined-text-style t)
(define-port-accessor %text-style-size-mapping port-state-text-style-size-mapping)
(define-port-accessor port-alive-p port-state-alive t)

(define-thread-slot port-alive-p :type boolean :class abstract-port)

(defmethod port ((port port)) port)

(defmethod port (object)
  (declare (ignore object))
  nil)

(defmethod port-default-frame-manager ((port port))
  (let ((framems (port-frame-managers port)))
    (if (zerop (length framems))
        (find-frame-manager :port port)
        (aref framems 0))))

(defmethod (setf port-default-frame-manager) ((framem frame-manager) (port port))
  (unless (eq port (port framem)) (error "Frame manager belongs to another port."))
  (let ((managers (port-frame-managers port)))
    (setf (port-frame-managers port) (delete framem managers))
    (vector-push-extend framem managers)
    (replace managers managers :start1 1)
    (setf (aref managers 0) framem)))

; Default port method uses just gets the color from the port's default palette
(defmethod find-color (name (port port) &key (error-p t))
  (find-color name (port-default-palette port) :error-p error-p))

(defvar *default-port-class-name* nil)
(defvar *port-classes* (make-hash-table))
(defvar *ports* (%stretchy-vector))
(defvar *global-lock* (%make-sheet-lock "DUIM ports"))

(defmethod initialize-instance :after
    ((port port) &key server-path palette (event-processor-type :n)
                      (focus-policy :sheet-under-pointer) double-click-interval
                      (text-style-size-mapping :loose))
  (check-type event-processor-type event-processor-type)
  (check-type focus-policy focus-policy)
  (setf (slot-value port 'port-state)
        (make-port-state :server-path (copy-seq server-path)
                         :event-processor-type event-processor-type
                         :focus-policy focus-policy :double-click-interval double-click-interval
                         :text-style-size-mapping text-style-size-mapping
                         :default-palette palette))
  ;; Do not globally retain legacy ad hoc ports without server paths.
  (when (or server-path (typep port 'basic-port))
    (%with-sheet-lock (*global-lock*)
      (restart-port port)
      (vector-push-extend port *ports*))))

(defun register-port-class (name class &key default-p)
  (check-type name symbol)
  (unless (subtypep class 'port) (error "Not a port class: ~S" class))
  (%with-sheet-lock (*global-lock*)
    (setf (gethash name *port-classes*) (if (symbolp class) (find-class class) class))
    (when default-p (setf *default-port-class-name* name)))
  (values))


;/ Making ports

(defmacro with-port-locked ((object) &body body)
  `(%with-sheet-lock ((port-lock (port ,object))) ,@body))

(defun do-ports (function)
  (map nil function (%with-sheet-lock (*global-lock*) (copy-seq *ports*)))
  (values))

(defvar *default-port* nil)
(defvar *default-server-path* (list :local))

(defun default-port (&key server-path)
  (or *port* *default-port*
      (setf *default-port* (find-port :server-path (or server-path *default-server-path*)))))

(defun (setf default-port) (port)
  (check-type port (or null port))
  (setf *default-port* port))

; "Primary" back-ends will supply a 'class-for-make-port' method
; that maps "local" to something more interesting...
(defun find-port (&rest initargs &key (server-path *default-server-path*) &allow-other-keys)
  (%with-sheet-lock (*global-lock*)
    (or (find-if (lambda (port) (port-matches-server-path-p port server-path)) *ports*)
        (apply #'make-port initargs))))

;--- How should server path matching really work?.  For instance, should an
;--- unspecified option match any value, or should there be some protocol for
;--- getting at the port-specific default value (noting that we may not have
;--- made any port with the default value yet).  For now, we just do a
;--- strict value-by-value-match.
(defmethod port-matches-server-path-p ((port port) server-path)
  (let ((path (port-server-path port)))
    (and path (eq (elt path 0) (elt server-path 0))
      ; Now verify that the options are equivalent, ignoring ordering.
      ; Copy the options so we can keep the lists in sync easily.
         (let ((port-options (coerce (subseq path 1) 'list))
               (options (coerce (subseq server-path 1) 'list))
               (absent (gensym)))
           (loop for (key value) on options by #'cddr
                 always (and (equal (getf port-options key absent) value)
                             (remf port-options key))
                 finally (return (null port-options)))))))

(defun make-port (&rest initargs &key (server-path *default-server-path*) &allow-other-keys)
  (unless (oddp (length server-path)) (error "Invalid server path ~S" server-path))
  (unless (getf initargs :server-path) (setf initargs (list* :server-path server-path initargs)))
  (multiple-value-bind (class options)
      (apply #'class-for-make-port (elt server-path 0) initargs)
    (apply #'make-instance class (or options initargs))))

; If a class came in, send it back out
(defmethod class-for-make-port ((type class) &key &allow-other-keys)
  (values type nil))

(defmethod class-for-make-port ((type (eql :local)) &rest initargs &key &allow-other-keys)
  (cond (*default-port-class-name*
         (apply #'class-for-make-port *default-port-class-name* initargs))
        (*default-port-class* (values *default-port-class* nil))
        (t (error "Cannot create a port, as no port classes were registered"))))

(defmethod class-for-make-port (type &key &allow-other-keys)
  (values (or (gethash type *port-classes*) (error "Cannot create a port of type ~S" type)) nil))

(defmethod port-type ((port port))
  (let ((path (port-server-path port))) (if path (elt path 0) (class-name (class-of port)))))

(defmethod port-name ((port port)) (princ-to-string (port-type port)))

(defun %forget-port (port)
  (%with-sheet-lock (*global-lock*)
    (setf *ports* (delete port *ports*))
    (when (eq port *default-port*) (setf *default-port* nil))))

(defmethod destroy-port ((port port))
  (when (port-event-thread port)
    (destroy-thread (port-event-thread port))
    (setf (port-event-thread port) nil))
  (map nil #'destroy-frame-manager (copy-seq (port-frame-managers port)))
  (map nil #'destroy-sheet (copy-seq (port-displays port)))
  (setf (fill-pointer (port-displays port)) 0)
  (%forget-port port)
  (values))

(defmethod destroy-port :before ((port port))
  (map nil #'destroy-medium (%medium-cache port))
  (setf (%medium-cache port) nil))


;/ Ports vs. pointers

(defmethod port-pointer ((port port))
  (or (%pointer port)
      (setf (%pointer port) (make-instance 'standard-pointer :port port))))

(defmethod (setf port-pointer) ((pointer pointer) (port port))
  (setf (%pointer port) pointer))


;/ Input focus handling

(defvar *setting-port-input-focus* nil)
(defmethod (setf port-input-focus) (new (port port))
  (check-type new (or null sheet))
  (let ((old (port-input-focus port)))
    (unless (eq new old)
      (let ((new-frame (and new (sheet-frame new))))
        (setf (port-state-input-focus (%port-state port)) new)
        (when new-frame
          (let ((*setting-port-input-focus* port))
            (setf (frame-input-focus new-frame) new)))
        (when old (note-focus-out port old))
        (when new (note-focus-in port new)))))
  new)

(defmethod note-focus-out ((port port) (sheet sheet))
  (distribute-event port (make-instance 'input-focus-out-event :sheet sheet)))

(defmethod note-focus-in ((port port) (sheet sheet))
  (distribute-event port (make-instance 'input-focus-in-event :sheet sheet)))


;/ Port event loop

(defmethod restart-port ((port port))
  ; If the event processing loop is supposed to run in it's own
  ; thread, start it up now
  (ecase (port-event-processor-type port)
    (:n nil)
    (:n+1
     (when (port-event-thread port) (destroy-thread (port-event-thread port)))
     (let ((name (format nil "DUIM Event Dispatcher for ~S" (port-server-path port))))
       (setf (port-event-thread port)
             #+sb-thread (sb-thread:make-thread (lambda () (port-event-loop port)) :name name)
             #+ccl (ccl:process-run-function name #'port-event-loop port))))
    (:2n nil))        ;---*** what do we do about this case?
  (values))

(defmethod port-event-loop ((port port))
  (port-alive-p-dynamic-binder
   t (lambda ()
       (simple-restart-loop (exit-port-loop "Exit event loop for port ~A" (port-name port))
         (simple-restart-loop (restart-port-loop "Restart event loop for port ~A" (port-name port))
           (unless (port-alive-p port) (return-from port-event-loop (values)))
           (process-next-event port))))
   port))

(defmethod note-port-terminated ((port port) condition)
  (setf (port-alive-p port) nil)
  (loop for framem across (port-frame-managers port) do
    (loop for frame across (frame-manager-frames framem) do
      (distribute-event port (make-instance 'port-terminated-event
                                            :condition condition :frame frame))
      (let ((sheet (top-level-sheet frame)))
        (when sheet (generate-trigger-event port sheet)))))
  (%forget-port port)
  (values))


;/ "Resources"

(defmethod get-default-foreground
    ((port port) (sheet sheet) &key foreground (default +default-foreground+))
  (or foreground
      (default-foreground sheet)
      (and (sheet-frame sheet) (default-foreground (sheet-frame sheet)))
      (port-default-foreground port sheet)        ; consult resources here...
      default))

(defmethod port-default-foreground ((port port) (sheet sheet)) nil)


(defmethod get-default-background
    ((port port) (sheet sheet) &key background (default +default-background+))
  (or background
      (loop for ancestor = sheet then (sheet-parent ancestor)
            while ancestor
            thereis (default-background ancestor))
      (and (sheet-frame sheet) (default-background (sheet-frame sheet)))
      (port-default-background port sheet)        ; consult resources here...
      default))

(defmethod port-default-background ((port port) (sheet sheet)) nil)


(defmethod get-default-text-style
    ((port port) (sheet sheet) &key text-style (default +null-text-style+))
  (let ((style (or text-style
                   (default-text-style sheet)
                   (and (sheet-frame sheet) (default-text-style (sheet-frame sheet)))
                   default)))
    (if (and style (fully-merged-text-style-p style))
        style
        (let ((default-style (or (port-default-text-style port sheet) +default-text-style+)))
          (and style (merge-text-styles style default-style))))))

(defmethod port-default-text-style ((port port) (sheet sheet)) nil)
