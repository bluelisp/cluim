;;; Module:       duim-gadgets-internals
;;; Synopsis:     DUIM gadgets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(export '(abstract-gadget gadget basic-gadget gadget-state gadget-documentation
          gadget-read-only-p gadget-default-p gadget-command execute-callback callback-for-command
          accelerator-mixin gadget-accelerator defaulted-gadget-accelerator
          mnemonic-mixin gadget-mnemonic defaulted-gadget-mnemonic
          compute-mnemonic-from-label gadget-command-mixin
          note-gadget-enabled note-gadget-disabled value-gadget value-range-gadget
          value-gadget-mixin basic-value-gadget no-value-gadget-mixin normalize-gadget-value
          gadget-value-setter do-gadget-value-setter note-gadget-value-changed
          execute-value-changed-callback do-execute-value-changed-callback
          changing-value-gadget-mixin execute-value-changing-callback
          do-execute-value-changing-callback action-gadget action-gadget-mixin
          basic-action-gadget execute-activate-callback do-execute-activate-callback
          updatable-gadget-mixin execute-update-callback do-execute-update-callback
          gadget-update-callback key-press-gadget-mixin execute-key-press-callback
          do-execute-key-press-callback gadget-key-press-callback popup-menu-gadget-mixin
          execute-popup-menu-callback do-execute-popup-menu-callback gadget-popup-menu-callback
          oriented-gadget-mixin labelled-gadget labelled-gadget-mixin range-gadget-mixin
          gadget-start-value gadget-end-value note-gadget-value-range-changed range-values
          value-gadget-state range-gadget-state slug-gadget-mixin slug-gadget-state
          note-gadget-slug-size-changed scrolling-gadget-mixin gadget-scrolling-p
          gadget-scrolling-horizontally-p gadget-scrolling-vertically-p))

;/ Generic gadget protocols

; By the time we instantiate a gadget, it will be a <sheet> as well...
(defclass abstract-gadget (abstract-sheet) ())

(defclass labelled-gadget (abstract-gadget) ())
(defclass labelled-gadget-mixin (labelled-gadget) ())

; "Primary" gadget classes should inherit from <gadget>
; "Mixin" gadget classes should inherit from <abstract-gadget>
(defclass gadget (labelled-gadget-mixin sheet)
  ((label :initarg :label :initform "" :accessor gadget-label)
   (enabled :initarg :enabled :initform t :accessor gadget-enabled-p))
  (:default-initargs :width 100 :height 28))

(deftype gadget-orientation () '(member :horizontal :vertical :none))
(deftype selection-mode () '(member :none :single :multiple))

(defclass gadget-state () ())

(defgeneric gadget-state (gadget))
(defgeneric gadget-state-setter (state gadget))
(defgeneric update-gadget (gadget))
(defgeneric activate-gadget (gadget))
(defgeneric gadget-value-setter (value gadget &key do-callback-p))


;/ Basic gadget definition

(defclass basic-gadget (gadget)
  ((id :initarg :id :initform nil :accessor gadget-id)
   (client :initarg :client :initform nil :accessor gadget-client)
   (documentation :initarg :documentation :initform nil :accessor gadget-documentation)
   (read-only :initarg :read-only-p :initform nil :reader gadget-read-only-p)
   (default :initarg :default-p :initform nil :accessor gadget-default-p)))

(defmethod gadget-state ((gadget gadget)) nil)
(defmethod gadget-state-setter ((state gadget-state) (gadget gadget)) state)
(defmethod gadget-command ((gadget gadget)) nil)
(defmethod gadget-id ((gadget gadget)) nil)
(defmethod gadget-client ((gadget gadget)) nil)
(defmethod gadget-documentation ((gadget gadget)) nil)
(defmethod update-gadget ((gadget gadget)) nil)

;/ Callbacks

(defgeneric execute-callback (client callback &rest args))
(defmethod execute-callback (client (callback function) &rest args)
  (declare (ignore client))
  (apply callback args))
(defmethod execute-callback (client (callback cons) &rest args)
  (declare (ignore client))
  (apply (car callback) (append args (cdr callback))))

;/ Command callbacks

(defgeneric callback-for-command (command))
(defmethod callback-for-command ((command function))
  (values (lambda (sheet) (funcall command (sheet-frame sheet))) command))
(defmethod callback-for-command ((command command))
  (values (lambda (sheet) (execute-command-type command :server (sheet-frame sheet) :client sheet))
          command))
(defmethod callback-for-command ((command-type class))
  (values (lambda (sheet)
            (execute-command-type command-type :server (sheet-frame sheet) :client sheet))
          command-type))
(defmethod callback-for-command ((command-type symbol))
  (values (lambda (sheet)
            (execute-command-type command-type :server (sheet-frame sheet) :client sheet))
          command-type))
(defmethod callback-for-command ((command-type cons))
  (values (lambda (sheet)
            (execute-command-type command-type :server (sheet-frame sheet) :client sheet))
          (car command-type)))

;/ Enabling and disabling of gadgets

(defgeneric note-gadget-enabled (client gadget))
(defgeneric note-gadget-disabled (client gadget))
(defmethod note-gadget-enabled (client (gadget gadget))
  (declare (ignore client))
  nil)
(defmethod note-gadget-disabled (client (gadget gadget))
  (declare (ignore client))
  nil)

;/ Value gadgets

(defclass value-gadget (gadget) ())
(defclass value-range-gadget (value-gadget) ())

(defgeneric normalize-gadget-value (gadget value))
(defmethod normalize-gadget-value ((gadget value-gadget) value) value)

(defgeneric do-gadget-value-setter (gadget normalized-value))
(defgeneric note-gadget-value-changed (gadget))
(defmethod note-gadget-value-changed ((gadget value-gadget)) nil)

(defgeneric execute-value-changed-callback (gadget client id))
(defgeneric do-execute-value-changed-callback (gadget client id))

(defclass value-gadget-mixin (value-gadget)
  ((value-changed-callback :initarg :value-changed-callback :initform nil
                           :accessor gadget-value-changed-callback)))

(defmethod gadget-value-setter (value (gadget value-gadget-mixin) &key do-callback-p)
  (let ((value (normalize-gadget-value gadget value)))
    (unless (equal value (gadget-value gadget))
      (do-gadget-value-setter gadget value)
      (when do-callback-p
        (execute-value-changed-callback gadget (gadget-client gadget) (gadget-id gadget)))
      (note-gadget-value-changed gadget))
    value))

(defmethod execute-value-changed-callback ((gadget value-gadget-mixin) client id)
  (let ((callback (gadget-value-changed-callback gadget)))
    (if callback
        (execute-callback gadget callback gadget)
        (do-execute-value-changed-callback gadget client id))))

(defmethod do-execute-value-changed-callback ((gadget value-gadget-mixin) client id)
  (declare (ignore client id))
  nil)

; By default, valued gadgets have unconstrained type
(defmethod gadget-value-type ((gadget value-gadget)) t)

(defmethod gadget-value-setter (value (gadget value-gadget) &key do-callback-p)
  (declare (ignore do-callback-p))
  (error "Setting value for ~S which is a gadget with no value: ~S" gadget value))

(defclass no-value-gadget-mixin (value-gadget) ())
(defmethod gadget-value ((gadget no-value-gadget-mixin)) nil)

(defclass basic-value-gadget (value-gadget-mixin basic-gadget)
  ((value :initarg :value :initform nil :reader gadget-value)))

(defmethod do-gadget-value-setter ((gadget basic-value-gadget) value)
  (setf (slot-value gadget 'value) value))

(defmethod (setf gadget-value) (value (gadget basic-value-gadget))
  (gadget-value-setter value gadget))

;/ Value gadget state

(defstruct value-gadget-state value)

(defmethod gadget-state ((gadget value-gadget))
  (make-value-gadget-state :value (gadget-value gadget)))
(defmethod gadget-state-setter ((state value-gadget-state) (gadget value-gadget))
  (setf (gadget-value gadget) (value-gadget-state-value state))
  state)

;/ Value-changing (formerly "dragging") gadgets

(defclass changing-value-gadget-mixin (value-gadget)
  ((value-changing-callback :initarg :value-changing-callback :initform nil
                            :accessor gadget-value-changing-callback)))

(defgeneric execute-value-changing-callback (gadget client id))
(defgeneric do-execute-value-changing-callback (gadget client id))

; The value-changing callback gets invoked when the value is in the
; process of changing, such as dragging a slider before releasing
; the mouse button or "casual" typing to a text field
(defmethod execute-value-changing-callback ((gadget changing-value-gadget-mixin) client id)
  (let ((callback (gadget-value-changing-callback gadget)))
    (if callback
        (execute-callback gadget callback gadget)
        (do-execute-value-changing-callback gadget client id))))
(defmethod do-execute-value-changing-callback ((gadget changing-value-gadget-mixin) client id)
  (declare (ignore client id))
  nil)

;/ Action gadget mixin

(defclass action-gadget (gadget) ())
(defclass action-gadget-mixin (action-gadget)
  ((activate-callback :initarg :activate-callback :initform nil
                      :reader activate-callback :accessor gadget-activate-callback)))

(defgeneric execute-activate-callback (gadget client id))
(defgeneric do-execute-activate-callback (gadget client id))

(defmethod activate-gadget ((gadget action-gadget-mixin))
  (execute-activate-callback gadget (gadget-client gadget) (gadget-id gadget)))
(defmethod execute-activate-callback ((gadget action-gadget-mixin) client id)
  (let ((callback (gadget-activate-callback gadget)))
    (if callback
        (execute-callback gadget callback gadget)
        (do-execute-activate-callback gadget client id))))
(defmethod do-execute-activate-callback ((gadget action-gadget-mixin) client id)
  (declare (ignore client id))
  nil)

(defclass basic-action-gadget (action-gadget-mixin basic-gadget) ())

;/ "Updatable" gadgets

(defclass updatable-gadget-mixin (abstract-gadget)
  ((update-callback :initarg :update-callback :initform nil :accessor gadget-update-callback)))
(defgeneric execute-update-callback (gadget client id))
(defgeneric do-execute-update-callback (gadget client id))
(defmethod execute-update-callback ((gadget updatable-gadget-mixin) client id)
  (let ((callback (gadget-update-callback gadget)))
    (if callback
        (execute-callback gadget callback gadget)
        (do-execute-update-callback gadget client id))))
(defmethod do-execute-update-callback ((gadget updatable-gadget-mixin) client id)
  (declare (ignore client id))
  nil)

;/ Key-press gadget mixins

(defclass key-press-gadget-mixin (abstract-gadget)
  ((key-press-callback :initarg :key-press-callback :initform nil
                       :accessor gadget-key-press-callback)))
(defgeneric execute-key-press-callback (gadget client id keysym &rest args))
(defgeneric do-execute-key-press-callback (gadget client id keysym &rest args))
(defmethod execute-key-press-callback ((gadget key-press-gadget-mixin) client id keysym &rest args)
  (let ((callback (gadget-key-press-callback gadget)))
    (if callback
        (apply #'execute-callback gadget callback gadget keysym args)
        (apply #'do-execute-key-press-callback gadget client id keysym args))))
(defmethod do-execute-key-press-callback ((gadget key-press-gadget-mixin) client id keysym &rest args)
  (declare (ignore client id keysym args))
  nil)

;/ Popup menu gadget mixins

(defclass popup-menu-gadget-mixin (abstract-gadget)
  ((popup-menu-callback :initarg :popup-menu-callback :initform nil
                        :accessor gadget-popup-menu-callback)))
(defgeneric execute-popup-menu-callback (gadget client id target &rest args))
(defgeneric do-execute-popup-menu-callback (gadget client id target &rest args))
(defmethod execute-popup-menu-callback ((gadget popup-menu-gadget-mixin) client id target &rest args)
  (let ((callback (gadget-popup-menu-callback gadget)))
    (if callback
        (apply #'execute-callback gadget callback gadget target args)
        (apply #'do-execute-popup-menu-callback gadget client id target args))))
(defmethod do-execute-popup-menu-callback ((gadget popup-menu-gadget-mixin) client id target &rest args)
  (declare (ignore client id target args))
  nil)

;/ Oriented gadgets

(defclass oriented-gadget-mixin (abstract-gadget) ())
(defmethod gadget-orientation ((gadget oriented-gadget-mixin)) :horizontal)

;/ Mixins for accelerators and mnemonics

(deftype accelerator () '(or character cons keyword))
(deftype mnemonic () '(or character cons keyword))

(defclass accelerator-mixin (abstract-gadget)
  ((accelerator :initarg :accelerator :initform nil :accessor gadget-accelerator)))

(defgeneric defaulted-gadget-accelerator (framem gadget))
(defmethod defaulted-gadget-accelerator
    ((framem frame-manager) (gadget accelerator-mixin))
  (declare (ignore framem))
  (gadget-accelerator gadget))

(defclass mnemonic-mixin (abstract-gadget)
  ((mnemonic :initarg :mnemonic :initform nil :accessor gadget-mnemonic)))

(defgeneric defaulted-gadget-mnemonic (framem gadget))
(defmethod defaulted-gadget-mnemonic
    ((framem frame-manager) (gadget mnemonic-mixin))
  (declare (ignore framem))
  (gadget-mnemonic gadget))

; This just gets called by the backend to compute its mnemonic
; The index is the position at which the mnemonic character is in the [new] label
(defgeneric compute-mnemonic-from-label (sheet label &key remove-ampersand-p))
(defmethod compute-mnemonic-from-label
    ((sheet sheet) label &key (remove-ampersand-p nil))
  (declare (ignore sheet))
  (if (stringp label)
      (let ((ampersand (position #\& label)))
        (if (and ampersand (< ampersand (1- (length label))))
            (values (if remove-ampersand-p
                        (concatenate 'string (subseq label 0 ampersand)
                                     (subseq label (1+ ampersand)))
                        label)
                    (char label (1+ ampersand))
                    (if remove-ampersand-p ampersand (1+ ampersand)))
            (values label nil nil)))
      (values label nil nil)))

; An explicitly supplied mnemonic wins out over "&", and
; effectively forces the "&" out of the label if there is one
(defmethod compute-mnemonic-from-label
    ((sheet mnemonic-mixin) label &key (remove-ampersand-p nil))
  (let* ((explicit-mnemonic (gadget-mnemonic sheet))
         (remove-ampersand-p (or explicit-mnemonic remove-ampersand-p)))
    (multiple-value-bind (label mnemonic index)
        (call-next-method sheet label :remove-ampersand-p remove-ampersand-p)
      (values label (or explicit-mnemonic mnemonic)
              (and (not explicit-mnemonic) index)))))

;/ Command table support

; Some things here get used in command table menus.  We need a back-pointer
; from the gadget to the command so that we can enabled/disable the gadget
; when, for example, a command gets enabled/disabled.  Note that the command
; can actually be a <class>, <command>, <function>, or <command-table>.
(defclass gadget-command-mixin (abstract-gadget)
  ((command :initarg :command :initform nil :accessor gadget-command)))

(defmethod update-gadget ((gadget updatable-gadget-mixin))
  (execute-update-callback gadget (gadget-client gadget) (gadget-id gadget)))


;/ Range gadgets

; In effect, the default is a continuous slider ranging from 0 to 1
(defparameter +default-value-range+ (list 0.0 1.0))

(defclass range-gadget-mixin (value-range-gadget)
  ((range :initarg :value-range :initform +default-value-range+ :accessor gadget-value-range)))

(defmethod gadget-value-type ((gadget range-gadget-mixin)) 'real)
(defgeneric note-gadget-value-range-changed (gadget))
(defmethod note-gadget-value-range-changed ((gadget value-range-gadget))
  (let* ((value (gadget-value gadget))
         (normalized (normalize-gadget-value gadget value)))
    (unless (equal value normalized) (setf (gadget-value gadget) normalized))))

(defmethod (setf gadget-value-range) :after (range (gadget range-gadget-mixin))
  (declare (ignore range))
  (note-gadget-value-range-changed gadget))

(defmethod gadget-start-value ((gadget range-gadget-mixin))
  (elt (gadget-value-range gadget) 0))
(defmethod gadget-end-value ((gadget range-gadget-mixin))
  (elt (gadget-value-range gadget) (1- (length (gadget-value-range gadget)))))
(defmethod gadget-value-increment ((gadget range-gadget-mixin))
  (let ((range (gadget-value-range gadget)))
    (if (<= (length range) 1) 0 (- (elt range 1) (elt range 0)))))

(defun range-values (range)
  (let* ((start (elt range 0))
         (end (elt range (1- (length range))))
         (increment (if (<= (length range) 1) 1 (- (elt range 1) start))))
    (values (abs (- start end)) start end increment)))

;/ Range gadget state

(defstruct (range-gadget-state (:include value-gadget-state)) range)
(defmethod gadget-state ((gadget range-gadget-mixin))
  (make-range-gadget-state :value (gadget-value gadget) :range (gadget-value-range gadget)))
(defmethod gadget-state-setter ((state range-gadget-state) (gadget range-gadget-mixin))
  (setf (gadget-value-range gadget) (range-gadget-state-range state))
  (call-next-method))

;/ Slug gadget mixin

(defclass slug-gadget-mixin (range-gadget-mixin)
  ((slug-size :initarg :slug-size :initform 1 :accessor gadget-slug-size)))

(defgeneric note-gadget-slug-size-changed (gadget))
(defmethod note-gadget-slug-size-changed ((gadget slug-gadget-mixin)) nil)
(defmethod (setf gadget-slug-size) :after (size (gadget slug-gadget-mixin))
  (declare (ignore size))
  (note-gadget-slug-size-changed gadget))

; The end value of a slug gadget is the end of the range - the slug size + 1
(defmethod gadget-end-value ((gadget slug-gadget-mixin))
  (+ (- (call-next-method) (gadget-slug-size gadget)) 1))

(defstruct (slug-gadget-state (:include range-gadget-state)) slug-size)
(defmethod gadget-state ((gadget slug-gadget-mixin))
  (make-slug-gadget-state :value (gadget-value gadget) :range (gadget-value-range gadget)
                          :slug-size (gadget-slug-size gadget)))
(defmethod gadget-state-setter ((state slug-gadget-state) (gadget slug-gadget-mixin))
  (setf (gadget-slug-size gadget) (slug-gadget-state-slug-size state))
  (call-next-method))

;/ Scrollable gadgets

(defclass scrolling-gadget-mixin (abstract-gadget)
  ((scroll-bars :initarg :scroll-bars :initform :both :accessor gadget-scroll-bars)))

(defmethod gadget-scrolling-p ((gadget scrolling-gadget-mixin))
  (let ((bars (gadget-scroll-bars gadget)))
    (values (member bars '(t :horizontal :both :dynamic))
            (member bars '(t :vertical :both :dynamic)))))
(defmethod gadget-scrolling-horizontally-p ((gadget scrolling-gadget-mixin))
  (nth-value 0 (gadget-scrolling-p gadget)))
(defmethod gadget-scrolling-vertically-p ((gadget scrolling-gadget-mixin))
  (nth-value 1 (gadget-scrolling-p gadget)))
