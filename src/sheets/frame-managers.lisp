;;; Module:       duim-sheets-internals
;;; Synopsis:     DUIM sheets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Frame Managers

(in-package #:cluim)

(export '(basic-frame-manager portable-frame-manager
          frame-manager-frames frame-manager-palette
          find-frame-manager make-frame-manager frame-manager-matches-options-p
          destroy-frame-manager *current-frame* current-frame destroy-frame
          frame-input-focus frame-cursor-override do-frames frame-manager-do-frames
          *current-frame-manager* current-frame-manager make-pane class-for-make-pane
          notification-style notification-exit-style notify-user do-notify-user
          choose-from-menu do-choose-from-menu choose-from-dialog do-choose-from-dialog
          choose-file do-choose-file choose-directory do-choose-directory
          choose-printer do-choose-printer choose-color do-choose-color
          choose-text-style do-choose-text-style))

;--- Should these be added to the display instead of the port?
(defclass basic-frame-manager (frame-manager)
  ((port :initarg :port :initform nil
         :reader port :writer (setf %port))
   (frame-manager-frames :reader frame-manager-frames
                         :initform (%stretchy-vector))
   (frame-manager-palette :initarg :palette :initform nil
                          :accessor frame-manager-palette)))

(defclass portable-frame-manager (basic-frame-manager) ())

;---*** This is most likely wrong, since it forces a 1-to-1 mapping
;---*** between ports and displays
(defmethod display ((framem basic-frame-manager))
  (let ((displays (port-displays (port framem))))
    (unless (zerop (length displays))
      (aref displays 0))))

(defmethod initialize-instance :after ((framem frame-manager) &key)
  (unless (frame-manager-palette framem)
    (setf (frame-manager-palette framem)
          (port-default-palette (port framem)))))


(defmethod find-color
    (name (framem basic-frame-manager) &key (error-p t))
  (find-color name (frame-manager-palette framem) :error-p error-p))


;/ Frame manager creation

(defun %remove-plist-keys (plist keys)
  (assert (evenp (length plist)) () "Invalid keyword argument list: ~S" plist)
  (loop for (key value) on plist by #'cddr
        unless (member key keys :test #'eq)
          append (list key value)))

(defun %object-matches-class-p (object class)
  (eq (class-of object)
      (if (symbolp class) (find-class class) class)))

(defun find-frame-manager
    (&rest options
     &key port server-path class palette &allow-other-keys)
  (declare (dynamic-extent options))
  (block return
    (let ((new-options
            (%remove-plist-keys options '(:port :server-path :palette))))
      (unless port
        (setf port (default-port :server-path server-path)))
      (unless palette
        (setf palette (port-default-palette port)))
      ; Don't call 'port-default-frame-manager', because that can
      ; get us into a loop...
      (let ((default-framem
              (let ((framems (port-frame-managers port)))
                (cond ((zerop (length framems)) nil)
                      ((not class) (aref framems 0))
                      (t (find-if (lambda (framem)
                                    (%object-matches-class-p framem class))
                                  framems))))))
        (cond
          ((and ; 'find-frame-manager' -> default one
                default-framem (null options))
           default-framem)
          ((and ; We specified a port, so make sure the default framem matches it
                default-framem
                (apply #'frame-manager-matches-options-p
                       default-framem port new-options))
           default-framem)
          ; No default, look for one in the port, or create a new one;
          (t
           (loop for framem across (port-frame-managers port) do
             (when (apply #'frame-manager-matches-options-p framem port
                          :palette palette new-options)
               (return-from return framem)))
           (let ((framem (apply #'make-frame-manager port
                                :palette palette new-options)))
             (vector-push-extend framem (port-frame-managers port))
             framem)))))))

(defgeneric make-frame-manager
    (port &key class palette &allow-other-keys))

(defmethod make-frame-manager
    ((port port)
     &key palette (class 'portable-frame-manager) &allow-other-keys)
  (make-instance class :port port :palette palette))

(defmethod make-instance
    ((class (eql (find-class 'frame-manager))) &rest initargs
     &key port &allow-other-keys)
  (declare (dynamic-extent initargs))
  (apply #'make-frame-manager port initargs))

(defgeneric frame-manager-matches-options-p
    (framem port &key palette class &allow-other-keys))

(defmethod frame-manager-matches-options-p
    ((framem frame-manager) port &key palette class &allow-other-keys)
  (declare (ignore palette))
  (and (eq (port framem) port)
       (or (not class) (%object-matches-class-p framem class))))

(defmethod destroy-frame-manager ((framem frame-manager))
  (loop until (zerop (length (frame-manager-frames framem))) do
    (destroy-frame (aref (frame-manager-frames framem) 0)))
  (let ((port (port framem)))
    (setf (port-frame-managers port)
          (delete framem (port-frame-managers port) :test #'eq)))
  (values))


;/ Frame protocol

;--- These are all forward references into 'duim-frames'

; The current application frame in this thread
(defvar *current-frame* nil)

(defun current-frame () *current-frame*)

(defgeneric destroy-frame (frame))

;; The portable frame and pointer implementations supply focus and cursor access.

(defun do-frames
    (function &key port frame-manager (z-order nil))
  (check-type function function)
  (labels ((do-port-frames (port)
             (loop for framem across (port-frame-managers port) do
               (frame-manager-do-frames function framem :z-order z-order))
             (values)))
    (cond
      (frame-manager
       ; Frame manager specified, so map over all the frames for
       ; just this frame manager
       (frame-manager-do-frames function frame-manager :z-order z-order))
      (port
       ; Port specified, map over all of the frames for all of the
       ; frame managers on the port
       (do-port-frames port))
      (t
       ; Map over all of the port...
       (loop for port across *ports* do
         (do-port-frames port)))))
  (values))

(defgeneric frame-manager-do-frames
    (function framem &key z-order))

(defmethod frame-manager-do-frames
    (function (framem frame-manager) &key (z-order nil))
  (declare (ignore z-order))
  ; Copy the sequence of frame manager's frames in case the function
  ; modifies the sequence, e.g., 'do-frames(exit-frame, port: _port)'
  (let ((frames (copy-seq (frame-manager-frames framem))))
    (map nil function frames))
  (values))


;/ Pane creation

; The current application frame in this thread
(defvar *current-frame-manager* nil)

(defun current-frame-manager () *current-frame-manager*)

;; MAKE-PANE supplies this common construction option even for sheets which
;; do not store it themselves. Naming it here retains Dylan MAKE's keyword
;; behavior without disabling validation of other CLOS initialization args.
(defmethod initialize-instance
    ((sheet sheet) &key frame-manager &allow-other-keys)
  (declare (ignore frame-manager))
  (call-next-method))

; Here for compatibility and self-documentation...
;--- If you change this method, change the one in gadgets/gadget-mixins
(defun make-pane
    (pane-class &rest pane-options &key port frame-manager
     &allow-other-keys)
  (declare (dynamic-extent pane-options))
  (let ((framem (or frame-manager
                    *current-frame-manager*
                    (port-default-frame-manager (or port (default-port)))
                    (error "Can't find a frame manager to use with 'make-pane'"))))
    (multiple-value-bind (concrete-class concrete-options)
        (apply #'class-for-make-pane framem pane-class pane-options)
      ; If there's a mapping from the abstract pane class to a concrete pane
      ; class, then use it.  Otherwise just try to create a class named by the
      ; abstract pane class.
      (cond ((eq concrete-class pane-class)
             (apply #'make-instance pane-class
                    :frame-manager framem pane-options))
            (t
             ;---*** Unfortunately, this recursive call to make will call
             ;---*** 'class-for-make-pane' again.  How to speed this up?
             (apply #'make-pane concrete-class
                    :frame-manager framem
                    (or concrete-options pane-options)))))))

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
    (framem pane-class &rest pane-options &key &allow-other-keys))

; Default method just uses the abstract pane class as the concrete pane class,
; e.g., <row-layout-pane> -> <row-layout-pane>
(defmethod class-for-make-pane
    ((framem frame-manager) pane-class &key &allow-other-keys)
  (values pane-class nil))


;/ Some high level "chooser" functions

(deftype notification-style ()
  '(member :information :question :warning
           :error :serious-error :fatal-error))

(deftype notification-exit-style ()
  '(member :ok :ok-cancel :yes-no :yes-no-cancel))

; Returns #t on normal exit, or #f on "cancel"
; STYLE is one of #"error", #"warning", #"information", #"question", etc.
(defun notify-user
    (message-string &rest options
     &key frame owner title documentation exit-boxes name
          (style :information)
          (exit-style nil)
          foreground background text-style)
  (declare (dynamic-extent options))
  (declare (ignore title documentation exit-boxes name
                   foreground background text-style))
  (check-type message-string string)
  (check-type style notification-style)
  (check-type exit-style (or null notification-exit-style))
  (multiple-value-bind (framem owner)
      (get-frame-manager-and-owner frame owner)
    (apply #'do-notify-user framem owner message-string style
           (%remove-plist-keys options '(:frame :owner)))))

(defgeneric do-notify-user
    (framem owner message-string style
     &key title documentation name exit-style
     &allow-other-keys))


; ITEMS can be a sequence or a <menu>
(defun choose-from-menu
    (items &rest options
     &key frame owner
          title value default-item label-key value-key
          width height foreground background text-style
          multiple-sets-p)
  (declare (dynamic-extent options))
  (declare (ignore title label-key value-key
                   width height foreground background text-style multiple-sets-p))
  (multiple-value-bind (framem owner)
      (get-frame-manager-and-owner frame owner)
    (apply #'do-choose-from-menu framem owner items
           :value (or value default-item)
           (%remove-plist-keys options
                               '(:frame :owner :default-item :value)))))

(defgeneric do-choose-from-menu
    (framem owner items
     &key title value label-key value-key
          width height foreground background text-style
          multiple-sets-p
     &allow-other-keys))


; ITEMS can be a sequence or a <menu>
(defun choose-from-dialog
    (items &rest options
     &key frame owner
          title value default-item label-key value-key
          (selection-mode :single) gadget-class gadget-options
          width height foreground background text-style)
  (declare (dynamic-extent options))
  (declare (ignore title label-key value-key
                   selection-mode gadget-class gadget-options
                   width height foreground background text-style))
  (multiple-value-bind (framem owner)
      (get-frame-manager-and-owner frame owner)
    (apply #'do-choose-from-dialog framem owner items
           :value (or value default-item)
           (%remove-plist-keys options
                               '(:frame :owner :default-item :value)))))

(defgeneric do-choose-from-dialog
    (framem owner items
     &key title value label-key value-key
          selection-mode gadget-class gadget-options
          width height foreground background text-style
     &allow-other-keys))


; Returns the pathname (or pathnames!) on normal exit, or #f on "cancel"
; The 'filters' argument is a bit weird; it takes the form:
;  #[#["Text files", "*.txt", "*.text"],
;    #["Dylan files", "*.dylan"],
;    ...]
; 'filter-index' is an index into the set of filters
(defun choose-file
    (&rest options
     &key frame owner title documentation exit-boxes
          (direction :input) (if-exists :ask) (if-does-not-exist :ask)
          default default-type filters default-filter (selection-mode :single))
  (declare (dynamic-extent options))
  (declare (ignore title documentation exit-boxes
                   default if-exists if-does-not-exist
                   default-type filters default-filter selection-mode))
  (check-type direction (member :input :output))
  (multiple-value-bind (framem owner)
      (get-frame-manager-and-owner frame owner)
    (apply #'do-choose-file framem owner direction
           (%remove-plist-keys options '(:frame :owner)))))

(defgeneric do-choose-file
    (framem owner direction
     &key title documentation exit-boxes
          if-exists if-does-not-exist
          default default-type filters default-filter selection-mode
     &allow-other-keys))


; Returns the pathname on normal exit, or #f on "cancel"
(defun choose-directory
    (&rest options
     &key frame owner title documentation exit-boxes default)
  (declare (dynamic-extent options))
  (declare (ignore title documentation exit-boxes default))
  (multiple-value-bind (framem owner)
      (get-frame-manager-and-owner frame owner)
    (apply #'do-choose-directory framem owner
           (%remove-plist-keys options '(:frame :owner)))))

(defgeneric do-choose-directory
    (framem owner
     &key title documentation exit-boxes default
     &allow-other-keys))


; Values are (printer, n-copies :: <integer>, print-to-file? :: <boolean>)
; when choosing a printer, or no values when doing print setup
(defun choose-printer
    (&rest options
     &key frame owner title documentation exit-boxes default setup-p)
  (declare (dynamic-extent options))
  (declare (ignore title documentation exit-boxes default setup-p))
  (multiple-value-bind (framem owner)
      (get-frame-manager-and-owner frame owner)
    (apply #'do-choose-printer framem owner
           (%remove-plist-keys options '(:frame :owner)))))

(defgeneric do-choose-printer
    (framem owner
     &key title documentation exit-boxes default setup-p
     &allow-other-keys))


(defun choose-color
    (&rest options
     &key frame owner title documentation exit-boxes default initial-color
       (allow-transparent-p t))
  "Open a modal color chooser. Return the color and T on acceptance, or NIL, NIL."
  (declare (dynamic-extent options))
  (declare (ignore title documentation exit-boxes default initial-color allow-transparent-p))
  (multiple-value-bind (framem owner)
      (get-frame-manager-and-owner frame owner)
    (apply #'do-choose-color framem owner
           (%remove-plist-keys options '(:frame :owner)))))

(defgeneric do-choose-color
    (framem owner
     &key title documentation exit-boxes default initial-color allow-transparent-p
     &allow-other-keys))


; Returns the text-style on normal exit, or #f on "cancel"
;---*** hughg, 1999/08/12: The following keywords have been added for
; controlling the Win32 backend, but may not be portable to other GUI
; toolkit backends, in which case a redesign to achieve a unified
; interface might be a good idea!
;   fixed-width-only?, show-help?, show-apply?,
;   choose-character-set?, choose-effects?
(defun choose-text-style
    (&rest options
     &key frame owner title documentation exit-boxes default
          (fixed-width-only-p nil)
          (show-help-p nil) (show-apply-p nil)
          (choose-character-set-p nil)
          (choose-effects-p nil))
  (declare (dynamic-extent options))
  (declare (ignore title documentation exit-boxes default))
  (check-type fixed-width-only-p boolean)
  (check-type show-help-p boolean)
  (check-type show-apply-p boolean)
  (check-type choose-character-set-p boolean)
  (check-type choose-effects-p boolean)
  (multiple-value-bind (framem owner)
      (get-frame-manager-and-owner frame owner)
    (apply #'do-choose-text-style framem owner
           (%remove-plist-keys options '(:frame :owner)))))

(defgeneric do-choose-text-style
    (framem owner
     &key title documentation exit-boxes default
     &allow-other-keys))

(defgeneric default-chooser-owner (port))

(defmethod default-chooser-owner ((port port))
  (find-display :port port))

(defun get-frame-manager-and-owner (frame owner)
  (check-type frame (or null frame))
  (let* ((frame (or frame
                    (and (typep owner 'sheet) (sheet-frame owner))
                    (and (typep owner 'frame) owner)
                    (current-frame)))
         (owner (or owner frame)))
    (cond (owner
           (let ((framem (and frame (frame-manager frame))))
             (values framem
                     (if (typep owner 'frame)
                         (top-level-sheet owner)
                         owner))))
          (t
           (let ((port (default-port)))
             (let ((framem (port-default-frame-manager port)))
               (values framem (default-chooser-owner port))))))))
