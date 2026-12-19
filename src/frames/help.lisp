;;; Module:       duim-frames-internals
;;; Synopsis:     DUIM frames
;;; Author:       Jason Trenouth, Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Help systems

(defclass <help-system> (<object>) ((dylan-slot
  sealed constant slot help-system-name :: <string> ,
    :required-init-keyword :name)) (declare (dylan-modifiers open abstract)))

(defparameter *default-help-system* nil (declare (dylan-type *default-help-system* (false-or <help-system>))))


; NB: This is for testing the installation of a Help System (viewer) and
; not any particular form of Help content
(defgeneric help-system-installed?
    ((system <help-system>)) (declare (dylan-modifiers open))) (=> installed? :: <boolean>)

(defmethod help-system-installed?
    ((system <help-system>)) (declare (dylan-results (installed? <boolean>)))
  t)


(defgeneric frame-manager-help-system
    ((framem <abstract-frame-manager>)) (declare (dylan-modifiers open)))
 (=> system :: (false-or <help-system>))

(defgeneric frame-manager-help-system-setter
    ((system (false-or <help-system>)) (framem <abstract-frame-manager>)) (declare (dylan-modifiers open)))
 (=> system :: (false-or <help-system>))

(defmethod frame-manager-help-system
    ((framem <frame-manager>))
 (declare (dylan-results (system (false-or <help-system>))))
  *default-help-system*)

(defmethod frame-manager-help-system-setter
    ((system (false-or <help-system>)) (framem <frame-manager>))
 (declare (dylan-results (system (false-or <help-system>))))
  (setf *default-help-system* system))


;/ Help systems errors

(defclass <help-system-error> (<simple-error>) ())

(defclass <help-system-not-installed> (<help-system-error>) ((dylan-slot
  keyword :format-string = "%s is not installed")))

(defmethod make
    ((class (eql <help-system-not-installed>)) &key system)
 (declare (dylan-results (condition <help-system-not-installed>)))
  (next-method class :format-arguments (vector (help-system-name system))))

(defclass <no-help-system> (<help-system-error>) ((dylan-slot
  keyword :format-string = "There is no help system defined.")))


;/ Help

(defconstant <help-pane-type> (false-or (type-union <abstract-sheet> (one-of :|by-gesture| :|by-focus|))))

(defconstant <named-help-source> (type-union <symbol> <help-source>))

(define-protocol <<help-protocol>>
  getter (help-source command :: <help-command>)
 (=> source :: (false-or <named-help-source>))
  getter (help-secondary-window command :: <help-command>)
 (=> window-name :: (false-or <string>))
  getter (help-pane command :: <help-command>)
 (=> pane :: <help-pane-type>)
  getter (help-context command :: <help-command>)
 (=> context :: (false-or <symbol>))
  getter (help-topic-id command :: <help-command>)
 (=> topic-id)
  getter (help-popup? command :: <help-command>)
 (=> pop-up? :: <boolean>)
  getter (help-keyword command :: <help-command>)
 (=> keyword :: (false-or <string>))
  getter (help-macro command :: <help-command>)
 (=> _macro :: <string>)
  getter (help-window-region command :: <help-command>)
 (=> region :: <region>)
  ; Initialization
  function (initialize-help-pane
    command :: <help-command> frame :: <abstract-frame>) (=>)
  function (initialize-help
    command :: <help-command> frame :: <abstract-frame>) (=>)
  ; Glue to commands
  function (display-help
    framem :: <abstract-frame-manager> frame :: <abstract-frame>
     command :: <help-command>) (=>)
  ; Glue to frames
  function (frame-help-source-locator
    frame :: <abstract-frame> source :: <help-source>)
 (=> locator)
  function (frame-help-source
    frame :: <abstract-frame> command :: <help-command>)
 (=> source :: (false-or <named-help-source>))
  function (frame-help-context
    frame :: <abstract-frame> command :: <help-command>)
 (=> context :: (false-or <symbol>))
  function (frame-help-topic-id
    frame :: <abstract-frame> command :: <help-command>)
 (=> topic-id)
  function (frame-help-keyword
    frame :: <abstract-frame> command :: <help-command>)
 (=> keyword :: (false-or <string>)))


;/ Help Sources

; Reify entity for refering to a help source file and its mapping
; from symbolic help contexts to whatever identifiers are required
; by the help system: eg integers, strings, urls, or whatever.
(defconstant $help-sources (make <table>) (declare (dylan-type $help-sources <object-table>)))

(defclass <help-source> (<object>) ((dylan-slot
  sealed constant slot help-source-name :: <symbol> ,
    :required-init-keyword :name) (dylan-slot
  sealed slot help-source-locator :: false-or (<string>) = nil ,
    :init-keyword :locator) (dylan-slot
  sealed constant slot help-source-context-map :: false-or (<object-table>) = nil ,
    :init-keyword :contexts)) (declare (dylan-modifiers sealed)))

(defmethod initialize
    ((source <help-source>) &key (name <symbol>)) (declare (dylan-modifiers sealed))
  (next-method)
  (setf (aref $help-sources name) source))

(define-macro help-source-definer
  (dylan-brace define help-source ? name:name ? locator:expression ? entries:* end)
    => (dylan-brace (make <help-source>
              :name ? :|name|
              :locator ? locator
              :contexts (initialize-table (make <table>)) ? entries end)))

(define-macro initialize-table
  (dylan-brace (initialize-table ? table-name:expression) ? entries:* end)
    => (dylan-brace let (equal the-table ?) table-name ? entries the-table)
 :entries
  (dylan-brace) => (dylan-brace)
  (dylan-brace ? (=> key:expression ?) value:expression ...)
    => (dylan-brace (setf (aref the-table ? key) ?) value ...))

(defmethod as
    ((class (eql <help-source>)) (source <help-source>)) (declare (dylan-results (source <help-source>)))
  source)

(defmethod as
    ((class (eql <help-source>)) (name <symbol>)) (declare (dylan-results (source <help-source>)))
  (aref $help-sources name))


;/ Help Commands

; <help-command> and its subclasses model the standard kinds of help that
; users are normally able to invoke.  Most classes have a 'help-source'
; associated with them.  Some have additional state, such as a 'help-context'.
(defclass <help-command> (<basic-command>) () (declare (dylan-modifiers open abstract primary)))

; Help on a specific subject
(defclass <help-on-subject> (<help-command>) () (declare (dylan-modifiers open abstract primary)))

; Help about using the help system itself
(defclass <help-on-help> (<help-on-subject>) () (declare (dylan-modifiers sealed)))

; "About" box help
(defclass <help-on-version> (<help-on-subject>) () (declare (dylan-modifiers sealed)))

; Help on something with an explicit source
(defclass <help-from-source> (<help-on-subject>) ((dylan-slot
  sealed slot help-source :: false-or (<named-help-source>) = nil ,
    :init-keyword :source) (dylan-slot
  sealed slot help-secondary-window :: false-or (<string>) = nil ,
    :init-keyword :secondary-window)) (declare (dylan-modifiers open abstract primary)))

; Help topics page (supersedes index and contents in Win95)
(defclass <help-on-topics> (<help-from-source>) () (declare (dylan-modifiers sealed)))

; Help index page
(defclass <help-on-index> (<help-from-source>) () (declare (dylan-modifiers sealed)))

; Help contents page
(defclass <help-on-contents> (<help-from-source>) () (declare (dylan-modifiers sealed)))

; Help on some UI element
(defclass <help-on-pane> (<help-from-source>) ((dylan-slot
  sealed slot help-pane :: false-or (<help-pane-type>) = nil ,
    :init-keyword :pane)) (declare (dylan-modifiers open abstract primary)))

(defmethod find-pane-by-gesture
    ((frame <basic-frame>)) (declare (dylan-results (pane (false-or <sheet>))))
  (funcall ; Go into special mode so user can select pane they are interested in
  ;---*** Do this
  error "Not implemented yet!"))

(defmethod find-pane-by-focus
    ((frame <basic-frame>)) (declare (dylan-results (pane (false-or <sheet>))))
  (and (frame-mapped? frame) (frame-input-focus frame)))

(defmethod default-from-sheet
    ((sheet (false-or <sheet>)) (getter <function>)) (declare (dylan-results default))
  (block return
    (loop for sh = sheet then sheet-parent (sh) ,
         :until ~ sh do
      (let ((value (getter sh))))
      (when value
        (return value)))
    nil))

; Help on predefined topic
; Sometimes called "What is this?"
(defclass <help-on-context> (<help-on-pane>) ((dylan-slot
  sealed slot help-context :: false-or (<symbol>) = nil ,
    :init-keyword :context) (dylan-slot
  sealed slot help-topic-id = nil ,
    :init-keyword :topic-id) (dylan-slot
  sealed slot help-popup? :: <boolean> = nil ,
    :init-keyword :popup?)) (declare (dylan-modifiers sealed)))

; Help on arbitrary string
(defclass <help-on-keyword> (<help-on-pane>) ((dylan-slot
  sealed slot help-keyword :: false-or (<string>) = nil ,
    :init-keyword :keyword)) (declare (dylan-modifiers sealed)))

; Help system macro
(defclass <help-run-macro> (<help-from-source>) ((dylan-slot
  sealed slot help-macro :: <string> ,
    :required-init-keyword :macro)) (declare (dylan-modifiers sealed)))

; Help window can be repositioned
(defclass <help-reposition> (<help-from-source>) ((dylan-slot
  sealed slot help-window-region :: <bounding-box> ,
    :required-init-keyword :region)) (declare (dylan-modifiers sealed)))

; Help system is no longer needed
;---*** Needs to register a callback with DUIM exiting mechanism
(defclass <help-quit> (<help-command>) () (declare (dylan-modifiers sealed)))


; Initializes command pane
(defmethod initialize-help-pane
    ((command <help-command>) (frame <basic-frame>)) (declare (dylan-results))
  nil)

(defmethod initialize-help-pane
    ((command <help-on-pane>) (frame <basic-frame>)) (declare (dylan-results))
  (dylan-select help-pane (command)
    :|by-gesture| =>
      (setf (help-pane command) (find-pane-by-gesture frame))
    :|by-focus| =>
      (setf (help-pane command) (find-pane-by-focus frame))
    otherwise => nil))

; Initializes command from frame
(defmethod initialize-help
    ((command <help-command>) (frame <basic-frame>)) (declare (dylan-results))
  nil)

(defmethod initialize-help
    ((command <help-from-source>) (frame <basic-frame>)) (declare (dylan-results))
  (next-method)
  (setf (help-source command)
    (as <help-source>
          (or (help-source command)
          (frame-help-source frame command))))
  (setf (help-source-locator (help-source command))
    (or (help-source-locator (help-source command))
       (frame-help-source-locator frame (help-source command)))))

(defmethod initialize-help
    ((command <help-on-context>) (frame <basic-frame>)) (declare (dylan-results))
  (next-method)
  (setf (help-context command)
    (or (help-context command)
       (frame-help-context frame command)))
  (setf (help-topic-id command)
    (or (help-topic-id command)
       (frame-help-topic-id frame command))))

(defmethod initialize-help
    ((command <help-on-keyword>) (frame <basic-frame>)) (declare (dylan-results))
  (next-method)
  (setf (help-keyword command)
    (or (help-keyword command)
       (frame-help-keyword frame command))))


;/ Glue to Commands

(defmethod do-execute-command
    ((frame <basic-frame>) (command <help-command>)) (declare (dylan-results))
  (initialize-help-pane command frame)
  (initialize-help command frame)
  (display-help (frame-manager frame) frame command))

(defmethod do-execute-command
    ((frame <basic-frame>) (command <help-on-version>)) (declare (dylan-results))
  ; The idea here is that hackers write their own method for this...
  nil)


;/ Glue to Frames

(defmethod frame-help-source-locator
    ((frame <basic-frame>) (source <help-source>))
 (declare (dylan-results (locator (singleton nil))))
  nil)

(defmethod frame-help-source
    ((frame <basic-frame>) (command <help-from-source>))
 (declare (dylan-results (source (singleton nil))))
  nil)

(defmethod frame-help-source
    ((frame <basic-frame>) (command <help-on-pane>))
 (declare (dylan-results (source (false-or <named-help-source>))))
  (default-from-sheet (help-pane command) sheet-help-source))


(defmethod frame-help-context
    ((frame <basic-frame>) (command <help-on-context>))
 (declare (dylan-results (context (false-or <symbol>))))
  (default-from-sheet (help-pane command) sheet-help-context))


(defmethod frame-help-keyword
    ((frame <basic-frame>) (command <help-on-keyword>))
 (declare (dylan-results (keyword (false-or <string>))))
  (default-from-sheet (help-pane command) selected-text))

(defmethod frame-help-topic-id
    ((frame <basic-frame>) (command <help-on-context>))
 (declare (dylan-results object))
  (aref (help-source-context-map (help-source command)) (help-context command)))
