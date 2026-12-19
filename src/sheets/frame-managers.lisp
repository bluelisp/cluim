;;; Module:       duim-sheets-internals
;;; Synopsis:     DUIM sheets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Frame Managers

;--- Should these be added to the display instead of the port?
(defclass <basic-frame-manager> (<frame-manager>) ((dylan-slot
  sealed slot port :: false-or (<port>) = nil ,
    :init-keyword :port ,
    :setter %port-setter) (dylan-slot
  sealed slot frame-manager-frames :: <stretchy-object-vector> = make (<stretchy-vector>)) (dylan-slot
  sealed slot frame-manager-palette :: false-or (<palette>) = nil ,
    :init-keyword :palette)) (declare (dylan-modifiers open abstract primary)))

(defclass <portable-frame-manager> (<basic-frame-manager>) () (declare (dylan-modifiers sealed)))

;---*** This is most likely wrong, since it forces a 1-to-1 mapping
;---*** between ports and displays
(defmethod display ((framem <basic-frame-manager>)) (declare (dylan-results (display (false-or <display>))))
  (let ((displays (port-displays (port framem)))))
  (and (not (empty? displays)) (aref displays 0)))

(defmethod initialize ((framem <frame-manager>) &key)
  (next-method)
  (unless (frame-manager-palette framem)
    (setf (frame-manager-palette framem) (port-default-palette (port framem)))))


(defmethod find-color
    (name (framem <basic-frame-manager>) &key (error? t)) (declare (dylan-results (color <color>)))
  (find-color name (frame-manager-palette framem) :error? error?))


;/ Frame manager creation

(defmethod find-frame-manager
    (&rest options
     &key :port _port server-path class palette &allow-other-keys)
 (declare (dylan-results (framem <frame-manager>)))
  (dynamic-extent options)
  (block return
    (with-keywords-removed (equal new-options options) (vector :port :server-path :palette)
      (unless _port
        (setf _port (default-port :server-path server-path)))
      (unless palette
        (setf palette (port-default-palette _port)))
      ; Don't call 'port-default-frame-manager', because that can
      ; get us into a loop...
      (let ((default-framem (progn
            (let ((framems (port-frame-managers _port))))
            (dylan-case
              (empty? framems) => nil
              (not class) => (aref framems 0)
              otherwise => (find-element framems (lambda (f) (eq (object-class f) class))))))))
      (dylan-case
        (and ; 'find-frame-manager' -> default one
        default-framem (empty? options)) =>
          default-framem
        (and ; We specified a port, so make sure the default framem matches it
        default-framem
        (apply frame-manager-matches-options? default-framem _port new-options)) =>
          default-framem
        ; No default, look for one in the port, or create a new one;
        otherwise =>
          (loop for framem in port-frame-managers (_port) do
            (when (apply frame-manager-matches-options? framem _port
                        :palette palette new-options)
              (return framem)))
          (let ((framem (apply make-frame-manager _port
                    :palette palette new-options))))
          (add! (port-frame-managers _port) framem)
          framem))))

(defgeneric make-frame-manager
    ((port <port>) &key class palette &allow-other-keys) (declare (dylan-modifiers open)))
 (=> framem :: <frame-manager>)

(defmethod make-frame-manager
    ((_port <port>)
     &key palette (class <portable-frame-manager>) &allow-other-keys)
 (declare (dylan-results (framem <frame-manager>)))
  (make class :port _port :palette palette))

(defmethod make
    ((class (eql <frame-manager>)) &rest initargs &key :port _port &allow-other-keys) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (framem <frame-manager>)))
  (dynamic-extent initargs)
  (apply make-frame-manager _port initargs))

(defmethod frame-manager-matches-options?
    ((framem <frame-manager>) _port &key palette class &allow-other-keys)
 (declare (dylan-results (true? <boolean>)))
  (ignore palette)
  (and (eq (port framem) _port)
  (or (not class) (eq (object-class framem) class))))

(defmethod destroy-frame-manager ((framem <frame-manager>)) (declare (dylan-results))
  (loop while (not (empty? (frame-manager-frames framem))) do
    (destroy-frame (aref (frame-manager-frames framem) 0)))
  (let ((_port (port framem))))
  (remove! (port-frame-managers _port) framem))


;/ Frame protocol

;--- These are all forward references into 'duim-frames'

; The current application frame in this thread
(defparameter *current-frame* nil (declare (dylan-modifiers thread)))

(defun current-frame () (declare (dylan-modifiers inline)) *current-frame*)

(defgeneric destroy-frame ((frame <abstract-frame>)) (declare (dylan-modifiers open))) (=>)

(defgeneric frame-input-focus
    ((frame <abstract-frame>)) (declare (dylan-modifiers open))) (=> sheet :: (false-or <abstract-sheet>))

(defgeneric frame-input-focus-setter
    ((sheet (false-or <abstract-sheet>)) (frame <abstract-frame>)) (declare (dylan-modifiers open)))
 (=> sheet :: (false-or <abstract-sheet>))

(defgeneric frame-cursor-override
    ((frame <abstract-frame>)) (declare (dylan-modifiers open))) (=> cursor :: (false-or <cursor>))

(defgeneric frame-cursor-override-setter
    ((cursor (false-or <cursor>)) (frame <abstract-frame>)) (declare (dylan-modifiers open)))
 (=> cursor :: (false-or <cursor>))

(defun do-frames
    ((function <function>)
     &key :port _port :frame-manager framem (z-order <z-order> nil)) (declare (dylan-results))
  (dynamic-extent function)
  (local (local-method do-port-frames ((_port <port>)) (declare (dylan-results))
          (loop for framem in port-frame-managers (_port) do
            (frame-manager-do-frames function framem :z-order z-order))))
  (dylan-case
    framem =>
      (funcall ; Frame manager specified, so map over all the frames for
      ; just this frame manager
      frame-manager-do-frames function framem :z-order z-order)
    _port =>
      (funcall ; Port specified, map over all of the frames for all of the
      ; frame managers on the port
      do-port-frames _port)
    otherwise =>
      ; Map over all of the port...
      (loop for _port in *ports* do
        (do-port-frames _port))))

(defgeneric frame-manager-do-frames
    ((function <function>) (framem <frame-manager>) &key (z-order <z-order>)) (declare (dylan-modifiers open))) (=>)

(defmethod frame-manager-do-frames
    ((function <function>) (framem <frame-manager>)
     &key (z-order <z-order> nil)) (declare (dylan-results))
  (ignore z-order)
  ; Copy the sequence of frame manager's frames in case the function
  ; modifies the sequence, e.g., 'do-frames(exit-frame, port: _port)'
  (let ((frames (copy-sequence (frame-manager-frames framem)))))
  (do function frames))


;/ Pane creation

; The current application frame in this thread
(defparameter *current-frame-manager* nil (declare (dylan-modifiers thread)) (declare (dylan-type *current-frame-manager* (false-or <frame-manager>))))

(defun current-frame-manager () (declare (dylan-modifiers inline)) *current-frame-manager*)

; Here for compatibility and self-documentation...
(defmethod make-pane
    ((pane-class <class>) &rest pane-options &key &allow-other-keys)
 (declare (dylan-results (pane <sheet>)))
  (dynamic-extent pane-options)
  (apply make pane-class pane-options))

;--- If you change this method, change the one in gadgets/gadget-mixins
(defmethod make
    ((pane-class (subclass <sheet>))
     &rest pane-options
     &key port :frame-manager framem &allow-other-keys)
 (declare (dylan-results (pane <sheet>)))
  (dynamic-extent pane-options)
  (let ((framem (or (or (or framem
               *current-frame-manager*)
               (port-default-frame-manager (or port (default-port))))
               (error "Can't find a frame manager to use with 'make-pane'")))))
  (multiple-value-bind (concrete-class concrete-options) (apply class-for-make-pane framem pane-class pane-options))
  ; If there's a mapping from the abstract pane class to a concrete pane
  ; class, then use it.  Otherwise just try to create a class named by the
  ; abstract pane class.
  (cond ((eq concrete-class pane-class)
    (apply next-method pane-class
          :frame-manager framem pane-options))
  (t
    (funcall ;---*** Unfortunately, this recursive call to make will call
    ;---*** 'class-for-make-pane' again.  How to speed this up?
    apply make concrete-class
          :frame-manager framem
          (or concrete-options pane-options)))))

; Platform-specific back-ends must supply methods for:
;  - <top-level-sheet>
;  - <viewport>
;  - <scroll-bar>
;  - <push-button>
;  - <radio-button>
;  - <check-button>
;  - <menu>
;  - <menu-bar>
;  - <push-menu-button>
;  - <radio-menu-button>
;  - <check-menu-button>
;  - <slider>
;  - <list-box>
;  - <option-box>
;  - <text-field>
;  - <password-field>
;  - <text-editor>
;  - <splitter>
; The DUIM gadgets library provides methods for:
;  - <label>
;  - <separator>
;  - <tool-bar>
;  - <status-bar>
;  - <scroller>
;  - <push-box>
;  - <radio-box>
;  - <check-box>
;  - <push-menu-box>
;  - <radio-menu-box>
;  - <check-menu-box>
;  - <property-page>
; The DUIM layouts library provides methods for:
;  - <row-layout>        (default method supplied by DUIM core)
;  - <column-layout>        (default method supplied by DUIM core)
;  - <table-layout>        (default method supplied by DUIM core)
;  - <grid-layout>        (default method supplied by DUIM core)
;  - <pinboard-layout>        (default method supplied by DUIM core)
; The DUIM gadget panes library optionally provides methods for:
;  - <border>
;  - <spacing>
;  - <group-box>
;  - <progress-bar>
;  - <spin-box>
;  - <tab-control>
;  - <list-control>
;  - <table-control>
;  - <tree-control>
(defgeneric class-for-make-pane
    ((framem <abstract-frame-manager>) pane-class
     &rest pane-options &key &allow-other-keys) (declare (dylan-modifiers open)))
 (=> class :: <class> options :: (false-or <sequence>))

; Default method just uses the abstract pane class as the concrete pane class,
; e.g., <row-layout-pane> -> <row-layout-pane>
(defmethod class-for-make-pane
    ((framem <frame-manager>) (pane-class <class>) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values pane-class nil))


;/ Some high level "chooser" functions

(defconstant <notification-style> (one-of :|information| :|question| :|warning|
             :|error| :|serious-error| :|fatal-error|))

(defconstant <notification-exit-style> (one-of :|ok| :|ok-cancel|
             :|yes-no| :|yes-no-cancel|))

; Returns #t on normal exit, or #f on "cancel"
; STYLE is one of #"error", #"warning", #"information", #"question", etc.
(defmethod notify-user
    ((message-string <string>) &rest options
     &key frame owner title documentation exit-boxes name
          (style <notification-style> :|information|)
          (exit-style (false-or <notification-exit-style>) nil)
          foreground background text-style)
 (declare (dylan-results (value <boolean>) exit-type))
  (dynamic-extent options)
  (ignore title documentation exit-boxes name exit-style
         foreground background text-style)
  (multiple-value-bind (framem owner) (get-frame-manager-and-owner frame owner))
  (with-keywords-removed (equal options options) (vector :frame :owner)
    (apply do-notify-user framem owner message-string style options)))

(defgeneric do-notify-user
    ((framem <abstract-frame-manager>) (owner <sheet>)
     (message-string <string>) (style <notification-style>)
     &key title documentation name exit-style
     &allow-other-keys) (declare (dylan-modifiers open)))
 (=> value :: <boolean> exit-type)


; ITEMS can be a sequence or a <menu>
(defmethod choose-from-menu
    (items &rest options
     &key frame owner
          title value default-item label-key value-key
          width height foreground background text-style
          multiple-sets?)
 (declare (dylan-results value (success? <boolean>)))
  (dynamic-extent options)
  (ignore title label-key value-key
         width height foreground background text-style multiple-sets?)
  (multiple-value-bind (framem owner) (get-frame-manager-and-owner frame owner))
  (with-keywords-removed (equal options options) (vector :frame :owner :default-item :value)
    (apply do-choose-from-menu framem owner items
          :value (or value default-item)
          options)))

(defgeneric do-choose-from-menu
    ((framem <abstract-frame-manager>) (owner <sheet>) items
     &key title value label-key value-key
          width height foreground background text-style
          multiple-sets?
     &allow-other-keys) (declare (dylan-modifiers open)))
 (=> value success? :: <boolean>)


; ITEMS can be a sequence or a <menu>
(defmethod choose-from-dialog
    (items &rest options
     &key frame owner
          title value default-item label-key value-key
          (selection-mode :|single|) gadget-class gadget-options
          width height foreground background text-style)
 (declare (dylan-results value (success? <boolean>)
     (width (false-or <integer>)) (height (false-or <integer>))))
  (dynamic-extent options)
  (ignore title label-key value-key
         selection-mode gadget-class gadget-options
         width height foreground background text-style)
  (multiple-value-bind (framem owner) (get-frame-manager-and-owner frame owner))
  (with-keywords-removed (equal options options) (vector :frame :owner :default-item :value)
    (apply do-choose-from-dialog framem owner items
          :value (or value default-item)
          options)))

(defgeneric do-choose-from-dialog
    ((framem <abstract-frame-manager>) (owner <sheet>) items
     &key title value label-key value-key
          selection-mode gadget-class gadget-options
          width height foreground background text-style
     &allow-other-keys) (declare (dylan-modifiers open)))
 (=> value success? :: <boolean>
     width :: (false-or <integer>) height :: (false-or <integer>))


; Returns the pathname (or pathnames!) on normal exit, or #f on "cancel"
; The 'filters' argument is a bit weird; it takes the form:
;  #[#["Text files", "*.txt", "*.text"],
;    #["Dylan files", "*.dylan"],
;    ...]
; 'filter-index' is an index into the set of filters
(defmethod choose-file
    (&rest options
     &key frame owner title documentation exit-boxes
          (direction :|input|) (if-exists :|ask|) (if-does-not-exist :|ask|)
          default default-type filters default-filter (selection-mode :|single|))
 (declare (dylan-results (locator (false-or (type-union <string> <sequence>)))
     (filter (false-or <integer>))))
  (dynamic-extent options)
  (ignore title documentation exit-boxes
         default if-exists if-does-not-exist
         default-type filters default-filter selection-mode)
  (multiple-value-bind (framem owner) (get-frame-manager-and-owner frame owner))
  (with-keywords-removed (equal options options) (vector :frame :owner)
    (apply do-choose-file framem owner direction options)))

(defgeneric do-choose-file
    ((framem <abstract-frame-manager>) (owner <sheet>)
     (direction (one-of :|input| :|output|))
     &key title documentation exit-boxes
          if-exists if-does-not-exist
          default default-type filters default-filter selection-mode
     &allow-other-keys) (declare (dylan-modifiers open)))
 (=> locator :: (false-or (type-union <string> <sequence>))
     filter :: (false-or <integer>))


; Returns the pathname on normal exit, or #f on "cancel"
(defmethod choose-directory
    (&rest options
     &key frame owner title documentation exit-boxes default)
 (declare (dylan-results locator))
  (dynamic-extent options)
  (ignore title documentation exit-boxes default)
  (multiple-value-bind (framem owner) (get-frame-manager-and-owner frame owner))
  (with-keywords-removed (equal options options) (vector :frame :owner)
    (apply do-choose-directory framem owner options)))

(defgeneric do-choose-directory
    ((framem <abstract-frame-manager>) (owner <sheet>)
     &key title documentation exit-boxes default
     &allow-other-keys) (declare (dylan-modifiers open)))
 (=> locator)


; Values are (printer, n-copies :: <integer>, print-to-file? :: <boolean>)
; when choosing a printer, or no values when doing print setup
(defmethod choose-printer
    (&rest options
     &key frame owner title documentation exit-boxes default setup?)
 (declare (dylan-results &rest values))
  (dynamic-extent options)
  (ignore title documentation exit-boxes default setup?)
  (multiple-value-bind (framem owner) (get-frame-manager-and-owner frame owner))
  (with-keywords-removed (equal options options) (vector :frame :owner)
    (apply do-choose-printer framem owner options)))

(defgeneric do-choose-printer
    ((framem <abstract-frame-manager>) (owner <sheet>)
     &key title documentation exit-boxes default setup?
     &allow-other-keys) (declare (dylan-modifiers open)))
 (=> &rest values)


; Returns the color on normal exit, or #f on "cancel"
(defmethod choose-color
    (&rest options
     &key frame owner title documentation exit-boxes default)
 (declare (dylan-results (color (false-or <color>))))
  (dynamic-extent options)
  (ignore title documentation exit-boxes default)
  (multiple-value-bind (framem owner) (get-frame-manager-and-owner frame owner))
  (with-keywords-removed (equal options options) (vector :frame :owner)
    (apply do-choose-color framem owner options)))

(defgeneric do-choose-color
    ((framem <abstract-frame-manager>) (owner <sheet>)
     &key title documentation exit-boxes default
     &allow-other-keys) (declare (dylan-modifiers open)))
 (=> color :: (false-or <color>))


; Returns the text-style on normal exit, or #f on "cancel"
;---*** hughg, 1999/08/12: The following keywords have been added for
; controlling the Win32 backend, but may not be portable to other GUI
; toolkit backends, in which case a redesign to achieve a unified
; interface might be a good idea!
;   fixed-width-only?, show-help?, show-apply?,
;   choose-character-set?, choose-effects?
(defmethod choose-text-style
    (&rest options
     &key frame owner title documentation exit-boxes default
          (fixed-width-only? <boolean> nil)
          (show-help? <boolean> nil) (show-apply? <boolean> nil)
          (choose-character-set? <boolean> nil)
          (choose-effects? <boolean> nil))
 (declare (dylan-results (text-style (false-or <text-style>))))
  (dynamic-extent options)
  (ignore title documentation exit-boxes default)
  (multiple-value-bind (framem owner) (get-frame-manager-and-owner frame owner))
  (with-keywords-removed (equal options options) (vector :frame :owner)
    (apply do-choose-text-style framem owner options)))

(defgeneric do-choose-text-style
    ((framem <abstract-frame-manager>) (owner <sheet>)
     &key title documentation exit-boxes default
     &allow-other-keys) (declare (dylan-modifiers open)))
 (=> text-style :: (false-or <text-style>))


(defmethod get-frame-manager-and-owner
    ((frame (false-or <frame>)) owner)
 (declare (dylan-results (framem <frame-manager>) (owner <sheet>)))
  (let ((frame (or (or (or frame
              (and (sheet? owner) (sheet-frame owner)))
              (and (frame? owner) owner))
              (current-frame)))))
  (let ((owner (or owner frame))))
  (cond (owner
    (let ((framem (and frame (frame-manager frame)))))
    (values framem (cond ((frame? owner) (top-level-sheet owner)) (t owner))))
  (t
    (let ((_port (default-port))))
    (let ((framem (port-default-frame-manager _port))))
    (values framem (find-display :port _port)))))
