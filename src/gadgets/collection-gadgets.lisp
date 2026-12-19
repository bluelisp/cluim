;;; Module:       duim-gadgets-internals
;;; Synopsis:     DUIM gadgets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(export '(collection-gadget basic-choice-gadget list-box make-list-box
          option-box combo-box spin-box gadget-box tool-bar tool-bar-pane
          status-bar status-bar-pane status-bar-label-pane status-bar-progress-bar
          button-box make-button-box push-box radio-box check-box
          gadget-items gadget-items-setter gadget-selection gadget-selection-setter
          gadget-value-setter gadget-label-key gadget-value-key gadget-test gadget-lines
          gadget-item-selected-p gadget-item-label gadget-item-value
          gadget-keep-selection-visible-p gadget-value-type update-gadget
          gadget-state gadget-state-setter))

;/ Useful constants

;---*** These should really be computed by the backend
(defconstant +progress-bar-best-width+ 120)
(defconstant +status-bar-label-min-width+ 150)

;/ Collection gadgets

(defclass collection-gadget (portable-gadget) ())

(defgeneric gadget-items (gadget))
(defgeneric gadget-items-setter (items gadget))
(defgeneric gadget-selection-setter (selection gadget &key do-callback-p))
(defgeneric note-gadget-items-changed (gadget))
(defgeneric note-gadget-selection-changed (gadget))

; Mix-in for gadgets that operate upon collections (e.g. button-boxes)
(defclass collection-gadget-mixin (collection-gadget)
  ((items :initarg :items :initform #() :reader gadget-items :accessor %collection-items)
   (label-key :initarg :label-key :initform #'collection-gadget-default-label-key
              :accessor gadget-label-key)
   (value-key :initarg :value-key :initform #'collection-gadget-default-value-key
              :reader gadget-value-key)
   (test :initarg :test :initform #'eql :reader gadget-test)))

(defmethod initialize-instance :after ((gadget collection-gadget-mixin) &key name-key)
  ;---*** Hack to remove when name-key has really gone
  (when name-key (setf (gadget-label-key gadget) name-key))
  (setf (%collection-items gadget) (map 'vector #'identity (gadget-items gadget))))

(defmethod gadget-items-setter (items (gadget collection-gadget-mixin))
  (let ((new-items (map 'vector #'identity items)))
    (unless (and (= (length new-items) (length (gadget-items gadget)))
                 (every #'eql new-items (gadget-items gadget)))
      (setf (%collection-items gadget) new-items)
      (note-gadget-items-changed gadget)))
  items)

(defmethod note-gadget-items-changed ((gadget collection-gadget)) (repaint gadget))

(defmethod gadget-item-value ((gadget collection-gadget-mixin) item)
  (funcall (gadget-value-key gadget) item))

(defmethod gadget-item-label ((gadget collection-gadget-mixin) item)
  (funcall (gadget-label-key gadget) item))

(defmethod collection-gadget-item-label ((gadget collection-gadget-mixin) item)
  (let* ((label (gadget-item-label gadget item))
         (ampersand (progn (check-type label string) (position #\& label))))
    (if (and ampersand (< ampersand (1- (length label))))
        (concatenate 'string (subseq label 0 ampersand) (subseq label (1+ ampersand)))
        label)))

(defmacro with-preserved-selection ((gadget) &body body)
  (let ((control (gensym)) (value (gensym)) (selected-p (gensym)))
    `(let* ((,control ,gadget) (,value (gadget-value ,control))
            (,selected-p (plusp (length (gadget-selection ,control)))))
       ; Clear the selection, since it may no longer be valid
       (setf (gadget-selection ,control) #())
       (unwind-protect (progn ,@body)
         (when ,selected-p (setf (gadget-value ,control) ,value))))))

(defmethod update-gadget ((gadget collection-gadget-mixin))
  (if (typep gadget 'gadget-selection-mixin)
      (with-preserved-selection (gadget) (note-gadget-items-changed gadget))
      (note-gadget-items-changed gadget)))

;--- Can we do anything better than this?
(defmethod gadget-value-type ((gadget collection-gadget-mixin))
  (if (eq (gadget-selection-mode gadget) :multiple) 'sequence t))

; Mix-in to allow a selection of zero or more items
; Note: This must come before <collection-gadget-mixin> in any CPL,
; as it overrides some of the behavior.
(defclass gadget-selection-mixin (collection-gadget)
  ((selection :initform #() :reader gadget-selection :accessor %collection-selection)
   (selection-anchor :initform 0 :accessor selection-anchor)
   (keep-selection-visible :initarg :keep-selection-visible-p :initform t
                           :reader gadget-keep-selection-visible-p)))

(defun initialize-collection-selection (gadget selection value value-p)
  (gadget-selection-setter
   (cond (value-p (gadget-selection-for-value gadget value))
         ((and (not (eq selection :all)) (zerop (length selection))
               (eq (gadget-selection-mode gadget) :single)
               (plusp (length (gadget-items gadget)))) #(0))
         (t selection)) gadget))

(defmethod initialize-instance :around ((gadget gadget-selection-mixin) &rest initargs
                                        &key (selection #()) (value nil value-p))
  (apply #'call-next-method gadget initargs)
  (initialize-collection-selection gadget selection value value-p)
  gadget)

(defmethod gadget-selection-setter (selection (gadget gadget-selection-mixin) &key do-callback-p)
  (let* ((limit (length (gadget-items gadget)))
         (indices (map 'vector (lambda (index)
                                (assert (and (integerp index) (<= 0 index) (< index limit))
                                        () "Invalid key ~S in selection for ~S (~D items)"
                                        index gadget limit)
                                index)
                       selection)))
    (unless (equalp indices (gadget-selection gadget))
      (setf (%collection-selection gadget) indices)
      (when do-callback-p (notify-gadget-value-changed gadget))
      (note-gadget-value-changed gadget)
      (note-gadget-selection-changed gadget))
    selection))

(defmethod gadget-selection-setter ((selection (eql :all)) (gadget gadget-selection-mixin)
                                    &key do-callback-p)
  (assert (eq (gadget-selection-mode gadget) :multiple) ()
          "Cannot select all items in non-multiple selection gadget ~S" gadget)
  (gadget-selection-setter (coerce (loop for index below (length (gadget-items gadget))
                                        collect index) 'vector)
                           gadget :do-callback-p do-callback-p))

(defmethod gadget-items-setter :around (items (gadget gadget-selection-mixin))
  (declare (ignore items))
  (with-preserved-selection (gadget) (call-next-method)))

(defun (setf gadget-items) (items gadget) (gadget-items-setter items gadget))
(defun (setf gadget-selection) (selection gadget &key do-callback-p)
  (gadget-selection-setter selection gadget :do-callback-p do-callback-p))

(defmethod note-gadget-selection-changed ((gadget gadget-selection-mixin)) (repaint gadget))

(defmethod gadget-value ((gadget gadget-selection-mixin))
  (let ((items (gadget-items gadget)) (selection (gadget-selection gadget)))
    (flet ((value-at (index) (gadget-item-value gadget (aref items index))))
      (ecase (gadget-selection-mode gadget)
        (:single (when (plusp (length selection)) (value-at (aref selection 0))))
        (:multiple (map 'vector #'value-at selection))
        (:none nil)))))

(defmethod gadget-value-index ((gadget gadget-selection-mixin) value)
  (position value (gadget-items gadget)
            :test (lambda (value item) (funcall (gadget-test gadget) item value))
            :key (lambda (item) (gadget-item-value gadget item))))

(defmethod gadget-selection-for-value ((gadget gadget-selection-mixin) value)
  (ecase (gadget-selection-mode gadget)
    (:single (let ((index (gadget-value-index gadget value))) (if index (vector index) #())))
    (:multiple
     (check-type value sequence)
     (coerce (remove nil (map 'list (lambda (value) (gadget-value-index gadget value)) value))
             'vector))
    (:none #())))

(defmethod gadget-value-setter (value (gadget gadget-selection-mixin) &key do-callback-p)
  (gadget-selection-setter (gadget-selection-for-value gadget value) gadget
                           :do-callback-p do-callback-p)
  value)

(defmethod (setf gadget-value) (value (gadget gadget-selection-mixin))
  (gadget-value-setter value gadget))

; Returns #t if the item is selected in the collection gadget
(defmethod gadget-item-selected-p ((gadget collection-gadget-mixin) item)
  (let ((value (gadget-item-value gadget item)) (test (gadget-test gadget)))
    (ecase (gadget-selection-mode gadget)
      (:single (and (plusp (length (gadget-selection gadget)))
                    (funcall test value (gadget-value gadget))))
      (:multiple (not (null (find-if (lambda (candidate) (funcall test value candidate))
                                     (gadget-value gadget)))))
      (:none nil))))

;/ Collection gadget state

(defstruct collection-gadget-state items value selection-p)

(defun snapshot-collection-gadget (gadget)
  (make-collection-gadget-state :items (copy-seq (gadget-items gadget))
                                :value (gadget-value gadget)
                                :selection-p (plusp (length (gadget-selection gadget)))))

(defmethod gadget-state ((gadget collection-gadget))
  (snapshot-collection-gadget gadget))

(defmethod gadget-state-setter ((state collection-gadget-state) (gadget collection-gadget))
  (setf (gadget-items gadget) (collection-gadget-state-items state)
        (gadget-selection gadget) #())
  (when (collection-gadget-state-selection-p state)
    (setf (gadget-value gadget) (collection-gadget-state-value state)))
  state)

(defun (setf gadget-state) (state gadget) (gadget-state-setter state gadget))

; The base class for hairy controls like list and tree controls, etc
(defclass basic-choice-gadget
    (gadget-selection-mixin collection-gadget-mixin scrolling-gadget-mixin drawing-pane)
  ((selection-mode :initarg :selection-mode :initform :single :reader gadget-selection-mode)
   (lines :initarg :lines :initform nil :reader gadget-lines))
  (:default-initargs :width 200 :height nil))

(defmethod initialize-instance :after ((gadget basic-choice-gadget) &key)
  (unless (member (gadget-selection-mode gadget) '(:single :multiple :none))
    (error 'type-error :datum (gadget-selection-mode gadget)
           :expected-type '(member :single :multiple :none))))

(defmethod initialize-instance :around ((gadget basic-choice-gadget) &rest initargs
                                        &key lines height)
  (when lines (check-type lines (integer 1)))
  (apply #'call-next-method gadget :height (or height (if lines (+ 2 (* 20 lines)) 124))
         initargs)
  gadget)

;/ List boxes

; This is both an action gadget and a value gadget. Changing the
; selection invokes the value-changed-callback, and double clicking
; invokes the activate-callback.
; When 'read-only?: #t', this is like a Windows list box.
; When 'read-only?: #f', this is like a Windows combo box, if one existed.
(defclass list-box (basic-choice-gadget)
  ((read-only :initarg :read-only-p :initform t)))

(defun make-list-box (&rest initargs) (apply #'make-instance 'list-box initargs))

;/ Option boxes

; An option box is like a list box, except that it only displays a single
; selection, and you pull it down to make a different selection.
; When 'read-only?: #t', this is like a Windows drop-down list box.
; When 'read-only?: #f', this is like a Windows drop-down combo box.
(defclass option-box
    (; No <action-gadget-mixin> because you can't double click!
     basic-choice-gadget portable-gadget)
  () (:default-initargs :height 26 :read-only-p t))

(defmethod gadget-selection-mode ((pane option-box)) :single)


;/ Combo boxes

; As it turns out, in real life we don't actually model 'read-only?: #f'
; list and option boxes as combo boxes, because we need all the text gadget
; protocols as well.  So we have <combo-box>, too...
; Same deal as <text-field>...
(defclass combo-box (text-field basic-choice-gadget) ()
  (:default-initargs :height 26))

(defmethod gadget-state ((gadget combo-box))
  (snapshot-collection-gadget gadget))

(defmethod gadget-selection-mode ((pane combo-box)) :single)

(defmethod (setf gadget-text) (text (gadget combo-box))
  (declare (ignore text))
  (prog1 (call-next-method)
    (note-gadget-text-changed gadget)))

(defmethod note-gadget-text-changed ((gadget combo-box))
  (repaint gadget))

; Back-ends where 'gadget-text' and 'gadget-text-buffer' use different
; representations should specialize this method
(defmethod do-gadget-value-setter ((gadget combo-box) value)
  (call-next-method gadget value))

(defmethod gadget-value-setter (value (gadget combo-box) &key do-callback-p)
  (let ((value (normalize-gadget-value gadget value)))
    (unless (equal value (gadget-value gadget))
      (do-gadget-value-setter gadget value)
      (when do-callback-p
        (execute-value-changed-callback gadget (gadget-client gadget) (gadget-id gadget)))
      (note-gadget-value-changed gadget))
    value))

(defmethod gadget-selection ((gadget combo-box))
  (multiple-value-bind (value invalid) (ignore-errors (gadget-value gadget))
    (if invalid #() (gadget-selection-for-value gadget value))))

(defmethod gadget-selection-setter :around (selection (gadget combo-box) &key do-callback-p)
  (let ((old (gadget-selection gadget)))
    (call-next-method selection gadget :do-callback-p nil)
    (when (plusp (length selection))
      (let ((item (elt (gadget-items gadget) (elt selection 0))))
        (setf (gadget-value gadget) (gadget-item-value gadget item))))
    (when (and do-callback-p (not (equalp old (gadget-selection gadget))))
      (notify-gadget-value-changed gadget))
    selection))

(defun prompt-for-gadget-choice (box)
  (let ((frame (sheet-frame box)))
    (when (and frame (frame-manager frame) (gadget-enabled-p box)
               (plusp (length (gadget-items box))))
      (let ((items (gadget-items box)))
        (multiple-value-bind (index selected-p)
            (choose-from-menu (loop for index below (length items) collect index)
                              :frame frame :owner box
                              :label-key (lambda (index) (gadget-item-label box (aref items index))))
          (when selected-p (gadget-selection-setter (vector index) box :do-callback-p t))))
      t)))

(defmethod handle-event ((box option-box) (event button-press-event))
  (when (gadget-left-click-p event)
    (focus-gadget box)
    (prompt-for-gadget-choice box)))

(defmethod handle-event ((box option-box) (event key-press-event))
  (when (member (event-key-name event) '(:space :return :down))
    (prompt-for-gadget-choice box)))

(defmethod handle-event ((box combo-box) (event button-press-event))
  (if (and (gadget-left-click-p event) (>= (event-x event) (- (nth-value 0 (sheet-size box)) 18)))
      (progn (focus-gadget box) (prompt-for-gadget-choice box))
      (call-next-method)))

(defmethod handle-event ((box combo-box) (event key-press-event))
  (if (and (eq (event-key-name event) :down)
           (logtest +alt-key+ (event-modifier-state event)))
      (prompt-for-gadget-choice box)
      (call-next-method)))

(defun draw-choice-arrow (box medium)
  (multiple-value-bind (width height) (sheet-size box)
    (when (and (> width 18) (> height 8))
      (let ((y (floor height 2)) (ink (gadget-ink box)))
        (draw-rectangle medium (- width 18) 1 (1- width) (1- height)
                        :filled t :color #xf0f3f7)
        (draw-polygon medium
                      (vector (- width 14) (- y 2) (- width 4) (- y 2) (- width 9) (+ y 3))
                      :closed t :filled t :color ink)))))

(defmethod paint-sheet ((box option-box) (medium medium) region)
  (declare (ignore region))
  (multiple-value-bind (width height) (paint-gadget-face box medium)
    (when (and (> width 18) (> height 4) (plusp (length (gadget-selection box))))
      (let ((item (aref (gadget-items box) (aref (gadget-selection box) 0))))
        (with-drawing-options (medium :clipping-region (make-bounding-box 1 1 (- width 18) height))
          (draw-text medium (gadget-item-label box item) 6 (+ (floor height 2) 4)
                     :color (gadget-ink box))))))
  (draw-choice-arrow box medium))

(defmethod paint-sheet :after ((box combo-box) (medium medium) region)
  (declare (ignore region))
  (draw-choice-arrow box medium))


;/ Spin boxes

; You can get "integer spin boxes" by specifying 'items: range(...)',
; or <option-pane>-like spin boxes by specifying a set of items
(defclass spin-box (gadget-selection-mixin collection-gadget-mixin basic-gadget) ())

(defmethod gadget-selection-mode ((pane spin-box)) :single)

(defmethod gadget-label ((pane spin-box))
  (let ((selection (gadget-selection pane)))
    (cond ((zerop (length selection)) "")
          (t
           (let ((item (aref (gadget-items pane) (aref selection 0))))
             (funcall (gadget-label-key pane) item))))))


;/ Gadget Boxes

; A gadget box is a value gadget whose value is given by a selection
; of zero of more buttons contained with the box.  For example, radio
; and check boxes.
(defclass gadget-box
    (oriented-gadget-mixin gadget-command-mixin collection-gadget-mixin updatable-gadget-mixin)
  ())


;/ Tool bars

(defclass gadget-bar-mixin (updatable-gadget-mixin) ())

(defclass tool-bar (no-value-gadget-mixin gadget-bar-mixin basic-gadget) ())

(defclass tool-bar-pane (tool-bar single-child-wrapping-pane) ())

(defmethod class-for-make-pane
    ((framem frame-manager) (class (eql 'tool-bar)) &rest options &key &allow-other-keys)
  (declare (ignore framem options))
  (values 'tool-bar-pane nil))


;/ Status bars

(defclass status-bar
    (value-gadget-mixin range-gadget-mixin gadget-bar-mixin basic-gadget)
  ((label-pane :initarg :label-pane :initform nil :accessor status-bar-label-pane)
   (progress-bar :initarg :progress-bar :initform nil :accessor status-bar-progress-bar)))

(defmethod initialize-instance :after
    ((pane status-bar) &key frame-manager label value value-range progress-bar-p)
  (when (zerop (length (sheet-children pane)))
    (with-frame-manager (frame-manager)
      (flet ((make-bar-pane (class &rest options)
               (if frame-manager
                   (apply #'make-pane class :frame-manager frame-manager options)
                   (apply #'make-instance (if (eq class 'label) 'label-pane class) options))))
        (let ((label-pane (make-bar-pane 'label :label (or label "")
                                         :min-width +status-bar-label-min-width+ :max-width +fill+)))
          (setf (status-bar-label-pane pane) label-pane)
          (let ((children
                  (cond ((or progress-bar-p value value-range)
                         (let* ((best-width +progress-bar-best-width+)
                                (value-range (or value-range (list 0 100)))
                                (progress-bar
                                  (make-bar-pane 'progress-bar
                                                 :value-range value-range
                                                 :value (or value (elt value-range 0))
                                                 :withdrawn-p (not value)
                                                 :min-width best-width :max-width best-width)))
                           (setf (status-bar-progress-bar pane) progress-bar)
                           (vector label-pane progress-bar)))
                        (t (vector label-pane)))))
            (setf (sheet-children pane) children))))))
  (setf (gadget-label pane) label))

; The idea is that a status bar can hold at least a label pane
; and a progress control...
; The label of a status bar is the label of the label pane in the
; status bar, if it has one.  Setting the label updates the label pane.
(defmethod gadget-label ((status-bar status-bar))
  (let ((label-pane (status-bar-label-pane status-bar)))
    (and label-pane (gadget-label label-pane))))

(defmethod (setf gadget-label) ((message string) (status-bar status-bar))
  (let ((label-pane (status-bar-label-pane status-bar)))
    (and label-pane (setf (gadget-label label-pane) message)))
  message)

; The value of a status bar returns the value of the progress
; control in the status bar, if it has one.  Setting the value
; updates the progress control.
(defmethod gadget-value ((status-bar status-bar))
  (let ((progress-bar (status-bar-progress-bar status-bar)))
    (and progress-bar
         (not (sheet-withdrawn-p progress-bar))
         (gadget-value progress-bar))))

; Allow #f meaning don't display the progress bar if possible
(defmethod normalize-gadget-value ((status-bar status-bar) value)
  (check-type value (or null real))
  (let ((progress-bar (status-bar-progress-bar status-bar)))
    (cond (progress-bar
           (and value (normalize-gadget-value progress-bar value)))
          (t (call-next-method)))))

(defmethod do-gadget-value-setter ((status-bar status-bar) value)
  (let ((progress-bar (status-bar-progress-bar status-bar)))
    (when progress-bar
      (cond (value
             (setf (sheet-withdrawn-p progress-bar) nil)
             (setf (gadget-value progress-bar) value))
            (t
             (setf (sheet-withdrawn-p progress-bar) t)))
      (when (sheet-mapped-p status-bar)
        (relayout-children status-bar)
        (setf (sheet-mapped-p progress-bar) (not (null value)))))))

(defmethod (setf gadget-value) (value (status-bar status-bar))
  (gadget-value-setter value status-bar))

(defmethod (setf gadget-value-range) (range (status-bar status-bar))
  (call-next-method)
  (let ((progress-bar (status-bar-progress-bar status-bar)))
    (when progress-bar
      (setf (gadget-value-range progress-bar) range)))
  range)


;/ Status bar pane

(defclass status-bar-pane (status-bar row-layout) ()
  (:default-initargs :x-spacing 4 :y-alignment :center))

(defmethod class-for-make-pane
    ((framem frame-manager) (class (eql 'status-bar)) &rest options &key &allow-other-keys)
  (declare (ignore framem options))
  (values 'status-bar-pane nil))


;/ Button box [exclusive-choice] .. [inclusive-choice]

(defclass button-box (gadget-box basic-gadget) ())

(defun button-box-selection-mode-class (selection-mode)
  (ecase selection-mode
    (:none 'push-box)
    (:single 'radio-box)
    (:multiple 'check-box)))

(defun make-button-box (&rest initargs &key (selection-mode :none) &allow-other-keys)
  (let ((options (copy-list initargs)))
    (remf options :selection-mode)
    (apply #'make-instance (button-box-selection-mode-class selection-mode) options)))


;/ Push box

; CL: BUTTON-BOX already supplies the action and basic-value mixins.
(defclass push-box (button-box) ())

(defmethod gadget-selection-mode ((box push-box)) :none)


;/ Radio boxes

; Radio box [exclusive-choice] .. [inclusive-choice]
(defclass radio-box (gadget-selection-mixin button-box) ())

(defmethod gadget-selection-mode ((box radio-box)) :single)


;/ Check-box

(defclass check-box (gadget-selection-mixin button-box) ())

(defmethod gadget-selection-mode ((box check-box)) :multiple)


;/ Some useful default methods

(defmethod collection-gadget-default-label-key (object) (princ-to-string object))
(defmethod collection-gadget-default-label-key ((string string)) string)
(defmethod collection-gadget-default-label-key ((n integer)) (write-to-string n :base 10 :radix nil))
(defmethod collection-gadget-default-value-key (object) object)

;/ Event handling

(defconstant +collection-row-height+ 20)
(defgeneric collection-header-height (gadget))
(defmethod collection-header-height ((gadget basic-choice-gadget)) 0)

(defmethod activate-gadget ((gadget basic-choice-gadget))
  (when (gadget-enabled-p gadget)
    (execute-activate-callback gadget (gadget-client gadget) (gadget-id gadget))))

(defun collection-click-index (gadget index event)
  (let ((old (gadget-selection gadget))
        (state (event-modifier-state event)))
    (ecase (gadget-selection-mode gadget)
      (:none nil)
      (:single (gadget-selection-setter (vector index) gadget :do-callback-p t))
      (:multiple
       (unless (typep event 'double-click-event)
         (cond ((logtest +shift-key+ state)
                (let ((start (min (selection-anchor gadget) index))
                      (end (max (selection-anchor gadget) index)))
                  (gadget-selection-setter
                   (coerce (loop for i from start to end collect i) 'vector)
                   gadget :do-callback-p t)))
               ((logtest +control-key+ state)
                (gadget-selection-setter
                 (if (find index old) (remove index old) (concatenate 'vector old (vector index)))
                 gadget :do-callback-p t))
               (t (gadget-selection-setter (vector index) gadget :do-callback-p t))))))
    (unless (logtest +shift-key+ state) (setf (selection-anchor gadget) index))
    (when (typep event 'double-click-event) (activate-gadget gadget))
    t))

(defgeneric collection-click (gadget x y event))
(defmethod collection-click ((gadget basic-choice-gadget) x y event)
  (declare (ignore x))
  (let ((index (floor (- y (collection-header-height gadget)) +collection-row-height+)))
    (when (< -1 index (length (gadget-items gadget)))
      (collection-click-index gadget index event))))

(defmethod handle-event ((gadget basic-choice-gadget) (event button-press-event))
  (when (gadget-enabled-p gadget)
    (cond ((eql (button-mask (event-button event)) +left-button+)
           (focus-gadget gadget)
           (collection-click gadget (event-x event) (event-y event) event))
          ((eql (button-mask (event-button event)) +right-button+)
           (execute-popup-menu-callback gadget (gadget-client gadget) (gadget-id gadget) gadget
                                        :x (event-x event) :y (event-y event))
           t))))

(defmethod handle-event ((gadget basic-choice-gadget) (event key-press-event))
  (when (and (gadget-enabled-p gadget)
             (zerop (logand (event-modifier-state event)
                            (logior +control-key+ +alt-key+ +super-key+))))
    (let ((key (event-key-name event))
          (count (length (gadget-items gadget))))
      (cond ((member key '(:return :kp-enter))
             (activate-gadget gadget) t)
            ((and (plusp count) (not (eq (gadget-selection-mode gadget) :none))
                  (member key '(:left :right :up :down :home :end)))
             (let* ((selection (gadget-selection gadget))
                    (current (if (plusp (length selection))
                                 (aref selection (1- (length selection)))
                                 (selection-anchor gadget)))
                    (next (case key
                            (:home 0) (:end (1- count))
                            ((:left :up) (max 0 (1- current)))
                            ((:right :down) (min (1- count) (1+ current))))))
               (when (and (eq (gadget-selection-mode gadget) :multiple)
                          (logtest +shift-key+ (event-modifier-state event)))
                 (let ((start (min (selection-anchor gadget) next))
                       (end (max (selection-anchor gadget) next)))
                   (gadget-selection-setter
                    (coerce (loop for i from start to end collect i) 'vector)
                    gadget :do-callback-p t)))
               (unless (logtest +shift-key+ (event-modifier-state event))
                 (setf (selection-anchor gadget) next))
               (unless (and (eq (gadget-selection-mode gadget) :multiple)
                            (logtest +shift-key+ (event-modifier-state event)))
                 (gadget-selection-setter (vector next) gadget :do-callback-p t))
               t))
            ((eq key :space)
             (when (plusp count)
               (collection-click-index gadget (selection-anchor gadget) event)
               t))))))

(defgeneric paint-collection-row (gadget medium item index y selected-p))
(defmethod paint-collection-row ((gadget basic-choice-gadget) medium item index y selected-p)
  (declare (ignore index))
  (draw-text medium (collection-gadget-item-label gadget item) 6 (+ y 15)
             :color (if selected-p #xffffff #x222222)))

(defmethod paint-sheet ((gadget basic-choice-gadget) (medium medium) region)
  (declare (ignore region))
  (multiple-value-bind (width height) (sheet-size gadget)
    (draw-rectangle medium 0 0 width height :filled t :color #xffffff)
    (loop with selection = (gadget-selection gadget)
          for item across (gadget-items gadget) for index from 0
          for y from (collection-header-height gadget) by +collection-row-height+
          while (< y height)
          for selected-p = (and (not (eq (gadget-selection-mode gadget) :none))
                                (find index selection))
          do (when selected-p
               (draw-rectangle medium 1 y (1- width) (min (+ y +collection-row-height+) height)
                               :filled t :color #x3265a0))
             (paint-collection-row gadget medium item index y selected-p))
    (when (and (> width 1) (> height 1))
      (draw-rectangle medium 0 0 (1- width) (1- height) :filled nil :color #x888888))))
