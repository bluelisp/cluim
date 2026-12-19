;;; Module:       duim-frames-internals
;;; Synopsis:     DUIM frames
;;; Author:       Jason Trenouth, Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(export '(help-system help-system-name help-system-installed-p *default-help-system*
          frame-manager-help-system help-system-error help-system-not-installed
          no-help-system help-source help-source-name help-source-locator
          help-source-context-map define-help-source find-help-source
          help-command help-on-subject help-on-help help-on-version help-from-source
          help-on-topics help-on-index help-on-contents help-on-pane help-on-context
          help-on-keyword help-run-macro help-reposition help-quit
          help-source help-secondary-window help-pane help-context help-topic-id
          help-popup-p help-keyword help-macro help-window-region initialize-help-pane
          initialize-help display-help frame-help-source-locator frame-help-source
          frame-help-context frame-help-topic-id frame-help-keyword
          find-pane-by-gesture find-pane-by-focus default-from-sheet))

;/ Help systems

(defclass help-system ()
  ((name :initarg :name :initform (error "Help system requires :NAME.")
         :reader help-system-name)))

(defvar *default-help-system* nil)

; NB: This is for testing the installation of a Help System (viewer) and
; not any particular form of Help content
(defgeneric help-system-installed-p (system))
(defmethod help-system-installed-p ((system help-system)) t)

(defgeneric frame-manager-help-system (framem))
(defgeneric (setf frame-manager-help-system) (system framem))
(defmethod frame-manager-help-system ((framem frame-manager))
  (declare (ignore framem))
  *default-help-system*)
(defmethod (setf frame-manager-help-system) (system (framem frame-manager))
  (declare (ignore framem))
  (setf *default-help-system* system))


;/ Help systems errors

(define-condition help-system-error (simple-error) ())
(define-condition help-system-not-installed (help-system-error)
  ((system :initarg :system :reader help-system))
  (:default-initargs :format-control "~A is not installed")
  (:report (lambda (condition stream)
             (format stream "~A is not installed"
                     (help-system-name (help-system condition))))))
(define-condition no-help-system (help-system-error) ()
  (:default-initargs :format-control "There is no help system defined."))


;/ Help

(deftype help-pane-type () '(or null sheet (member :by-gesture :by-focus)))
(deftype named-help-source () '(or symbol help-source))

(defgeneric help-source (command))
(defgeneric help-secondary-window (command))
(defgeneric help-pane (command))
(defgeneric help-context (command))
(defgeneric help-topic-id (command))
(defgeneric help-popup-p (command))
(defgeneric help-keyword (command))
(defgeneric help-macro (command))
(defgeneric help-window-region (command))
; Initialization
(defgeneric initialize-help-pane (command frame))
(defgeneric initialize-help (command frame))
; Glue to commands
(defgeneric display-help (framem frame command))
; Glue to frames
(defgeneric frame-help-source-locator (frame source))
(defgeneric frame-help-source (frame command))
(defgeneric frame-help-context (frame command))
(defgeneric frame-help-topic-id (frame command))
(defgeneric frame-help-keyword (frame command))


;/ Help Sources

; Reify entity for refering to a help source file and its mapping
; from symbolic help contexts to whatever identifiers are required
; by the help system: eg integers, strings, urls, or whatever.
(defvar $help-sources (make-hash-table :test #'eq))

(defclass help-source ()
  ((name :initarg :name :initform (error "Help source requires :NAME.")
         :reader help-source-name)
   (locator :initarg :locator :initform nil :accessor help-source-locator)
   (contexts :initarg :contexts :initform nil :reader help-source-context-map)))

(defmethod initialize-instance :after ((source help-source) &key)
  (setf (gethash (help-source-name source) $help-sources) source))

(defmacro define-help-source (name locator &body entries)
  `(make-instance 'help-source :name ',name :locator ,locator
                  :contexts (let ((table (make-hash-table :test #'equal)))
                              ,@(loop for (key value) in entries collect
                                      `(setf (gethash ,key table) ,value))
                              table)))

(defun find-help-source (source)
  (etypecase source
    (help-source source)
    (null nil)
    (symbol (gethash source $help-sources))))


;/ Help Commands

; <help-command> and its subclasses model the standard kinds of help that
; users are normally able to invoke.  Most classes have a 'help-source'
; associated with them.  Some have additional state, such as a 'help-context'.
(defclass help-command (basic-command) ())

; Help on a specific subject
(defclass help-on-subject (help-command) ())

; Help about using the help system itself
(defclass help-on-help (help-on-subject) ())

; "About" box help
(defclass help-on-version (help-on-subject) ())

; Help on something with an explicit source
(defclass help-from-source (help-on-subject)
  ((source :initarg :source :initform nil :accessor help-source)
   (secondary-window :initarg :secondary-window :initform nil
                     :accessor help-secondary-window)))

; Help topics page (supersedes index and contents in Win95)
(defclass help-on-topics (help-from-source) ())
; Help index page
(defclass help-on-index (help-from-source) ())
; Help contents page
(defclass help-on-contents (help-from-source) ())

; Help on some UI element
(defclass help-on-pane (help-from-source)
  ((pane :initarg :pane :initform nil :accessor help-pane)))

(defgeneric find-pane-by-gesture (frame))
(defmethod find-pane-by-gesture ((frame basic-frame))
  (declare (ignore frame))
  ; Go into special mode so user can select pane they are interested in
  ;---*** Do this
  (error "Not implemented yet!"))

(defgeneric find-pane-by-focus (frame))
(defmethod find-pane-by-focus ((frame basic-frame))
  (and (frame-mapped-p frame) (frame-input-focus frame)))

(defun default-from-sheet (sheet getter)
  (loop for current = sheet then (sheet-parent current)
        while current
        for value = (funcall getter current)
        when value return value
        finally (return nil)))

; Help on predefined topic
; Sometimes called "What is this?"
(defclass help-on-context (help-on-pane)
  ((context :initarg :context :initform nil :accessor help-context)
   (topic-id :initarg :topic-id :initform nil :accessor help-topic-id)
   (popup-p :initarg :popup-p :initform nil :accessor help-popup-p)))

; Help on arbitrary string
(defclass help-on-keyword (help-on-pane)
  ((keyword :initarg :keyword :initform nil :accessor help-keyword)))

; Help system macro
(defclass help-run-macro (help-from-source)
  ((macro :initarg :macro :initform (error "Help macro requires :MACRO.")
          :reader help-macro)))

; Help window can be repositioned
(defclass help-reposition (help-from-source)
  ((region :initarg :region :initform (error "Help reposition requires :REGION.")
           :reader help-window-region)))

; Help system is no longer needed
;---*** Needs to register a callback with DUIM exiting mechanism
(defclass help-quit (help-command) ())


; Initializes command pane
(defmethod initialize-help-pane ((command help-command) (frame basic-frame))
  (declare (ignore command frame))
  (values))
(defmethod initialize-help-pane ((command help-on-pane) (frame basic-frame))
  (case (help-pane command)
    (:by-gesture (setf (help-pane command) (find-pane-by-gesture frame)))
    (:by-focus (setf (help-pane command) (find-pane-by-focus frame))))
  (values))

; Initializes command from frame
(defmethod initialize-help ((command help-command) (frame basic-frame))
  (declare (ignore command frame))
  (values))
(defmethod initialize-help ((command help-from-source) (frame basic-frame))
  (call-next-method)
  (setf (help-source command)
        (find-help-source (or (help-source command) (frame-help-source frame command))))
  (when (help-source command)
    (setf (help-source-locator (help-source command))
          (or (help-source-locator (help-source command))
              (frame-help-source-locator frame (help-source command)))))
  (values))

(defmethod initialize-help ((command help-on-context) (frame basic-frame))
  (call-next-method)
  (setf (help-context command) (or (help-context command) (frame-help-context frame command)))
  (setf (help-topic-id command) (or (help-topic-id command) (frame-help-topic-id frame command)))
  (values))

(defmethod initialize-help ((command help-on-keyword) (frame basic-frame))
  (call-next-method)
  (setf (help-keyword command) (or (help-keyword command) (frame-help-keyword frame command)))
  (values))


;/ Glue to Commands

(defmethod do-execute-command ((frame basic-frame) (command help-command))
  (initialize-help-pane command frame)
  (initialize-help command frame)
  (display-help (frame-manager frame) frame command))

(defmethod do-execute-command ((frame basic-frame) (command help-on-version))
  ; The idea here is that hackers write their own method for this...
  nil)


;/ Glue to Frames

(defmethod frame-help-source-locator ((frame basic-frame) (source help-source))
  (declare (ignore frame source))
  nil)
(defmethod frame-help-source ((frame basic-frame) (command help-from-source))
  (declare (ignore frame command))
  nil)
(defmethod frame-help-source ((frame basic-frame) (command help-on-pane))
  (declare (ignore frame))
  (default-from-sheet (help-pane command) #'sheet-help-source))
(defmethod frame-help-context ((frame basic-frame) (command help-on-context))
  (declare (ignore frame))
  (default-from-sheet (help-pane command) #'sheet-help-context))
(defmethod frame-help-keyword ((frame basic-frame) (command help-on-keyword))
  (declare (ignore frame))
  (default-from-sheet (help-pane command) #'selected-text))
(defmethod frame-help-topic-id ((frame basic-frame) (command help-on-context))
  (declare (ignore frame))
  (let ((source (help-source command)))
    (and source (help-source-context-map source)
         (gethash (help-context command) (help-source-context-map source)))))
