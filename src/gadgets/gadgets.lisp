;;; Module:       duim-gadgets-internals
;;; Synopsis:     DUIM gadgets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim)

(export '(gadget-enabled-p multi-line-label-p button make-button radio-button check-button
          gadget-selection-mode gadget-value gadget-client gadget-command button-gadget-value
          gadget-activate-callback gadget-value-changed-callback handle-button-gadget-click
          portable-gadget gadget-id gadget-value-changing-callback notify-gadget-value-changed))

(defmethod (setf gadget-label) :after (value (gadget gadget))
  (declare (ignore value))
  (repaint gadget))

(defmethod (setf gadget-enabled-p) :after (value (gadget gadget))
  (when (typep gadget 'basic-gadget)
    (if value
        (note-gadget-enabled (gadget-client gadget) gadget)
        (note-gadget-disabled (gadget-client gadget) gadget)))
  (repaint gadget))

(defun gadget-effectively-enabled-p (gadget)
  (loop for node = gadget then (sheet-parent node) while node
        always (or (not (typep node 'gadget)) (gadget-enabled-p node))))

;/ Labels

; Abstract label
(defclass label (gadget)
  ((multi-line :initarg :multi-line :initform nil :reader multi-line-label-p)))

; A <label> is always enabled
(defmethod gadget-enabled-p
    ((label label))
  t)

(defmethod (setf gadget-enabled-p)
    (enabled-p (label label))
  enabled-p)

(export '(labelling labeling label-pane gadget-label-size draw-gadget-label))

(defgeneric gadget-label-size (gadget &key do-newlines do-tabs))

(defgeneric measure-gadget-text (port gadget text &key do-newlines do-tabs))
(defmethod measure-gadget-text (port gadget text &key do-newlines do-tabs)
  (declare (ignore port gadget text do-newlines do-tabs))
  (values nil nil))

(defun gadget-text-size (gadget text &key do-newlines do-tabs)
  (let* ((medium (sheet-medium gadget))
         (frame (sheet-frame gadget)))
    (multiple-value-bind (width height)
        (if medium
            (text-size medium text :do-newlines do-newlines :do-tabs do-tabs)
            (measure-gadget-text (and frame (frame-port frame)) gadget text
                                 :do-newlines do-newlines :do-tabs do-tabs))
      (if width (values width height) (values (* 8 (length text)) 14)))))
(defmethod gadget-label-size ((gadget labelled-gadget-mixin) &key do-newlines do-tabs)
  (let ((label (or (gadget-label gadget) "")))
    (cond ((typep label 'image) (values (image-width label) (image-height label)))
          (t
           (let ((medium (sheet-medium gadget)))
             (if medium
                 (multiple-value-bind (width height last-x last-y baseline)
                     (text-size medium (princ-to-string label) :do-newlines do-newlines :do-tabs do-tabs)
                   (declare (ignore last-x last-y baseline))
                   (values (+ 2 (ceiling width)) (+ 2 (ceiling height))))
                 (values (+ 2 (* 8 (length (princ-to-string label)))) 16)))))))

(defgeneric draw-gadget-label (gadget medium x y &key align-x align-y state do-tabs brush underline))
(defmethod draw-gadget-label ((gadget labelled-gadget-mixin) (medium medium) x y
                              &key (align-x :left) (align-y :top) state (do-tabs t) brush underline)
  (declare (ignore state))
  (let ((label (gadget-label gadget)))
    (cond ((null label) nil)
          ((typep label 'image) (draw-image medium label x y))
          (t
           (draw-text medium (princ-to-string label) x y
                      :align-x align-x :align-y align-y :do-tabs do-tabs
                      :color (or brush (default-foreground gadget) +default-foreground+))
           (when underline
             (multiple-value-bind (width height) (text-size medium (princ-to-string label) :do-tabs do-tabs)
               (draw-line medium x (+ y height) (+ x width) (+ y height)
                          :color (or brush (default-foreground gadget) +default-foreground+))))))))

(defmacro labelling ((label &rest options) &body contents)
  `(make-instance 'row-layout :x-spacing 2 :y-alignment :center
                  :children (list (make-instance 'label :label ,label) (progn ,@contents))
                  ,@options))

; Everyone always spells this "wrong", so be forgiving
(defmacro labeling ((label &rest options) &body contents)
  `(labelling (,label ,@options) ,@contents))

; Default label implementation
(defclass label-pane (label simple-pane) ())

(defmethod class-for-make-pane
    ((framem frame-manager) (class (eql 'label)) &rest options &key &allow-other-keys)
  (declare (ignore options))
  (values 'label-pane nil))

(defmethod do-compose-space ((pane label-pane) &key width height)
  (declare (ignore width height))
  (multiple-value-bind (width height) (gadget-label-size pane)
    (make-space-requirement :width width :height height)))

(defmethod handle-repaint ((sheet label-pane) (medium medium) (region region))
  (declare (ignore region))
  (draw-gadget-label sheet medium 0 0))


;/ Buttons

(export '(make-gadget-theme gadget-theme gadget-theme-metric gadget-theme-color
          gadget-appearance button-content-alignment resolve-gadget-icon))

(defparameter *gadget-theme-metrics*
  '(:padding-x 8 :padding-y 4 :min-width 28 :min-height 28 :icon-spacing 4
    :corner-radius 4 :separator-width 1 :focus-width 2))
(defparameter *gadget-theme-colors*
  '(:surface #xf0f3f7 :foreground #x18212e :border #x808b99
    :hover-surface #xe5ecf6 :pressed-surface #xdce7fb :selected-surface #xd4e3fb
    :selected-indicator #x245bb4 :disabled-foreground #x75808f
    :disabled-surface #xebedf0 :focus #x245bb4 :separator #x808b99
    :scroll-bar-thumb #x909caa :scroll-bar-active-thumb #x7194c6
    :scroll-bar-disabled-thumb #xc4ccd6))

(defstruct (gadget-theme (:constructor %make-gadget-theme) (:conc-name %theme-))
  (parent nil :read-only t)
  (metrics nil :read-only t)
  (colors nil :read-only t))

(defvar *default-gadget-theme* (%make-gadget-theme))

(defun make-gadget-theme (&key parent metrics colors)
  "Create an immutable theme with copied metric and color property lists."
  (check-type parent (or null gadget-theme))
  (loop for node = parent then (%theme-parent node) while node
        with seen = (make-hash-table :test #'eq)
        do (when (gethash node seen) (error "Cyclic gadget theme parent chain."))
           (setf (gethash node seen) t))
  (flet ((validate (values defaults valid-p)
           (loop for (key value) on values by #'cddr
                 unless (and (getf defaults key) (funcall valid-p value))
                   do (error "Invalid gadget theme entry ~S ~S." key value))))
    (validate metrics *gadget-theme-metrics* (lambda (x) (and (realp x) (>= x 0))))
    (validate colors *gadget-theme-colors*
              (lambda (x) (typep x '(or ink (unsigned-byte 24))))))
  (%make-gadget-theme :parent parent :metrics (copy-list metrics) :colors (copy-list colors)))

(defun gadget-theme-metric (theme key)
  "Read a logical dimension from THEME, its parent, or the built-in defaults."
  (or (loop for node = theme then (%theme-parent node) while node
            thereis (getf (%theme-metrics node) key))
      (getf *gadget-theme-metrics* key)))

(defun gadget-theme-color (theme key)
  "Read an ink from THEME, its parent, or the built-in defaults."
  (or (loop for node = theme then (%theme-parent node) while node
            thereis (getf (%theme-colors node) key))
      (getf *gadget-theme-colors* key)))

(defgeneric gadget-theme (object)
  (:documentation "Return the effective theme. Set to NIL to inherit."))
(defgeneric (setf gadget-theme) (theme object))

(defmethod gadget-theme ((sheet sheet))
  (or (loop for node = sheet then (sheet-parent node) while node
            thereis (slot-value node 'gadget-theme))
      (let ((frame (sheet-frame sheet))) (and frame (gadget-theme frame)))
      *default-gadget-theme*))

(defmethod gadget-theme ((frame frame)) *default-gadget-theme*)
(defmethod (setf gadget-theme) (theme (sheet sheet))
  (check-type theme (or null gadget-theme))
  (setf (slot-value sheet 'gadget-theme) theme)
  (invalidate-space-requirements sheet)
  theme)

(defgeneric resolve-gadget-icon (icon logical-size scale state)
  (:documentation "Resolve an icon designator to an image suitable for SCALE and STATE.
An optional true second value says the image already represents the disabled state."))
(defmethod resolve-gadget-icon ((icon image) logical-size scale state)
  (declare (ignore logical-size scale state))
  icon)
(defmethod resolve-gadget-icon ((icon null) logical-size scale state)
  (declare (ignore logical-size scale state))
  nil)

(defclass portable-gadget
    (basic-value-gadget changing-value-gadget-mixin action-gadget-mixin
     updatable-gadget-mixin key-press-gadget-mixin popup-menu-gadget-mixin)
  ()
  (:default-initargs :width 100 :height 28))

(defclass button
    (accelerator-mixin mnemonic-mixin gadget-command-mixin portable-gadget)
  ((double-click-p :initform nil)
   (appearance :initarg :appearance :initform :default :accessor gadget-appearance)
   (content-alignment :initarg :content-alignment :initform nil :accessor %button-content-alignment)
   (explicit-width :initform nil)
   (explicit-height :initform nil)
   (icon :initarg :icon :initform nil :accessor button-icon)
   (icon-spacing :initarg :icon-spacing :initform nil :accessor %button-icon-spacing)
   (hover-p :initform nil))
  (:default-initargs :width nil :height nil))

(export '(button-icon button-icon-spacing))

(defmethod initialize-instance :after ((button button) &key width height)
  (check-type (gadget-appearance button) (member :default :compact))
  (check-type (%button-content-alignment button) (member nil :left :center :right))
  (check-type (%button-icon-spacing button) (or null (real 0)))
  (setf (slot-value button 'explicit-width) width
        (slot-value button 'explicit-height) height))

(defun button-content-alignment (button)
  (or (%button-content-alignment button)
      (if (eq :compact (gadget-appearance button)) :center :left)))

(defun (setf button-content-alignment) (value button)
  (check-type value (member :left :center :right))
  (setf (%button-content-alignment button) value)
  (repaint button)
  value)

(defun button-icon-spacing (button)
  (or (%button-icon-spacing button)
      (gadget-theme-metric (gadget-theme button) :icon-spacing)))

(defun (setf button-icon-spacing) (value button)
  (check-type value (or null (real 0)))
  (setf (%button-icon-spacing button) value)
  (invalidate-space-requirements button)
  value)

(defmethod (setf gadget-appearance) :before (value (button button))
  (check-type value (member :default :compact)))

(defmethod (setf gadget-appearance) :after (value (button button))
  (declare (ignore value))
  (invalidate-space-requirements button))

(defmethod (setf button-icon) :after (value (button button))
  (declare (ignore value))
  (invalidate-space-requirements button))

(defmethod (setf gadget-label) :after (value (button button))
  (declare (ignore value))
  (invalidate-space-requirements button))

(defun button-icon-scale (transform)
  (multiple-value-bind (xx xy) (transform-distance transform 1 0)
    (multiple-value-bind (yx yy) (transform-distance transform 0 1)
      (max (sqrt (+ (* xx xx) (* xy xy))) (sqrt (+ (* yx yx) (* yy yy)))))))

(defun button-image (button &optional (state :normal)
                                     (scale (button-icon-scale (sheet-device-transform button))))
  (resolve-gadget-icon (button-icon button) nil scale state))

(defgeneric button-segment-position (button))
(defmethod button-segment-position ((button button)) nil)

(defun button-indicator-p (button)
  (and (not (typep button 'push-button)) (not (button-segment-position button))))

(defmethod gadget-label-size ((button button) &key do-newlines do-tabs)
  (let* ((label (gadget-label button))
         (has-label (and label (not (equal label ""))))
         (icon (button-image button)))
    (multiple-value-bind (width height)
        (cond ((not has-label) (values 0 0))
              ((typep label 'image) (values (image-width label) (image-height label)))
              (t (multiple-value-bind (w h)
                     (gadget-text-size button (princ-to-string label)
                                       :do-newlines do-newlines :do-tabs do-tabs)
                   (values (+ 2 (ceiling w)) (+ 2 (ceiling h))))))
      (if icon
          (values (+ (image-width icon) width (if has-label (button-icon-spacing button) 0))
                  (max (image-height icon) height))
          (values width height)))))

(defmethod compose-space ((button button))
  (let* ((theme (gadget-theme button))
         (compact (eq (gadget-appearance button) :compact))
         (focus (if compact (gadget-theme-metric theme :focus-width) 0))
         (indicator (if (button-indicator-p button) 18 0)))
    (multiple-value-bind (width height) (gadget-label-size button)
      (values (or (slot-value button 'explicit-width)
                  (ceiling (max (if compact (gadget-theme-metric theme :min-width) 100)
                                (+ width indicator (* 2 (+ 1 focus (gadget-theme-metric theme :padding-x)))))))
              (or (slot-value button 'explicit-height)
                  (ceiling (max (if compact (gadget-theme-metric theme :min-height) 28)
                                (+ height (* 2 (+ 1 focus (gadget-theme-metric theme :padding-y)))))))))))

(defmethod do-compose-space ((button button) &key width height)
  (declare (ignore width height))
  (let ((requirement (call-next-method)))
    (if (eq :compact (gadget-appearance button))
        (multiple-value-bind (w min-w max-w h min-h max-h)
            (space-requirement-components button requirement)
          (let ((theme (gadget-theme button)))
            (make-space-requirement
             :width w :height h :max-width max-w :max-height max-h
             :min-width (if (slot-value button 'min-width) min-w
                            (min w (ceiling (gadget-theme-metric theme :min-width))))
             :min-height (if (slot-value button 'min-height) min-h
                             (min h (ceiling (gadget-theme-metric theme :min-height)))))))
        requirement)))

(defmethod (setf gadget-value) :after (value (gadget button))
  (declare (ignore value))
  (repaint gadget))

(defgeneric gadget-selection-mode (gadget))
(defgeneric handle-button-gadget-click (gadget &key double-click-p))

;; Like push-button activation, value changes are delivered synchronously.
(defun distribute-value-changed-callback (gadget value)
  (gadget-value-setter value gadget :do-callback-p t))

(defun notify-gadget-value-changed (gadget)
  (execute-value-changed-callback gadget (gadget-client gadget) (gadget-id gadget)))

(defmethod handle-button-gadget-click
    ((gadget button) &key (double-click-p nil))
  (unless (and (gadget-effectively-enabled-p gadget) (not (gadget-read-only-p gadget)))
    (return-from handle-button-gadget-click nil))
  (ecase (gadget-selection-mode gadget)
    (:none
      (activate-gadget gadget))
    (:single
      ; You can only turn single-selection buttons on by clicking
      ; on them; they go off when you click on some other button
      (unless (gadget-value gadget)
        (distribute-value-changed-callback gadget t)
        (when double-click-p
          (activate-gadget gadget))))
    (:multiple
      (funcall ;---*** 'gadget-value' won't be up to date if we distribute
      ;---*** two of these before handling any of them
      #'distribute-value-changed-callback gadget (not (gadget-value gadget)))
      (when double-click-p
        (activate-gadget gadget))))
  t)

(defun button-selection-mode-class
    (selection-mode)
  (ecase selection-mode
    (:none 'push-button)
    (:single 'radio-button)
    (:multiple 'check-button)))

(defun make-button
    (&rest initargs &key (selection-mode :none) &allow-other-keys)
  (let ((options (copy-list initargs)))
    (remf options :selection-mode)
    (apply #'make-instance (button-selection-mode-class selection-mode) options)))

; Inside of things like menus, we want to be able to get the value of
; a button.  When the button is inside some kind of a button box, its
; value is the value of the client box.
(defgeneric button-gadget-value (button))
(defmethod button-gadget-value ((button button))
  (ecase (gadget-selection-mode button)
    (:none
      (gadget-value button))
    ((:single :multiple)
      (let ((client (gadget-client button)))
        (when client
          (gadget-value client))))))


;/ Push buttons

(defclass push-button (button) ())

(defmethod initialize-instance :after
    ((button push-button) &key)
  (when (and (gadget-command button) (not (gadget-activate-callback button)))
    (let ((command (gadget-command button)))
      (multiple-value-bind (callback) (callback-for-command command)
        (setf (gadget-activate-callback button) callback)))))

(defmethod gadget-selection-mode
    ((button push-button))
  :none)

(defmethod activate-gadget ((gadget portable-gadget))
  (when (gadget-enabled-p gadget)
    (execute-activate-callback gadget (gadget-client gadget) (gadget-id gadget))))


;/ Radio buttons and check buttons

; A button in a "one-of" panel
(defclass radio-button (button) ())

(defmethod gadget-selection-mode
    ((button radio-button))
  :single)


; A button in a "some-of" panel
(defclass check-button (button) ())

(defmethod gadget-selection-mode
    ((button check-button))
  :multiple)


(export '(slider range-gadget gadget-orientation gadget-value-range gadget-value-increment
          slider-show-value-p))

;;; Range and changing-value gadget protocol.

(defclass range-gadget (range-gadget-mixin oriented-gadget-mixin portable-gadget)
  ((increment :initarg :increment :initform 0.001 :reader gadget-value-increment)
   (orientation :initarg :orientation :initform :horizontal :reader gadget-orientation)
   (drag-start :initform nil)
   (drag-offset :initform 0))
  (:default-initargs :width 180))

(defgeneric range-max-start (gadget))
(defgeneric range-thumb-size (gadget length))
(defgeneric range-track-click (gadget axis start size travel))
(defgeneric range-page-amount (gadget))
(defgeneric gadget-line-scroll-amount (gadget))
(defgeneric gadget-page-scroll-amount (gadget))

(defmethod gadget-line-scroll-amount ((gadget range-gadget))
  (gadget-value-increment gadget))
(defmethod gadget-page-scroll-amount ((gadget range-gadget))
  (range-page-amount gadget))

(defun clamp-gadget-range (number low high)
  (min high (max low number)))

(defun checked-value-range (range)
  (unless (and (= (length range) 2) (every #'realp range) (<= (elt range 0) (elt range 1)))
    (error "Expected two ordered real range endpoints, got ~S" range))
  (coerce range 'list))

(defun range-min (gadget) (first (gadget-value-range gadget)))
(defun range-max (gadget) (second (gadget-value-range gadget)))
(defmethod range-max-start ((gadget range-gadget)) (range-max gadget))

(defmethod initialize-instance :after ((gadget range-gadget) &key (value nil value-p))
  (check-type (gadget-orientation gadget) (member :horizontal :vertical))
  (check-type (gadget-value-increment gadget) (real (0)))
  (setf (slot-value gadget 'range) (checked-value-range (gadget-value-range gadget)))
  (setf (gadget-value gadget) (if value-p value (range-min gadget))))

(defun normalize-range-value (gadget value)
  (check-type value real)
  (let ((min (range-min gadget)) (max (range-max-start gadget))
        (step (gadget-value-increment gadget)))
    (cond ((<= value min) min)
          ((>= value max) max)
          (t (clamp-gadget-range (+ min (* step (round (- value min) step))) min max)))))

(defmethod (setf gadget-value) (value (gadget range-gadget))
  (let ((value (normalize-range-value gadget value))
        (old (and (slot-boundp gadget 'value) (slot-value gadget 'value))))
    (unless (and (realp old) (= value old))
      (setf (slot-value gadget 'value) value)
      (repaint gadget))
    value))

(defmethod (setf gadget-orientation) (orientation (gadget range-gadget))
  (check-type orientation (member :horizontal :vertical))
  (setf (slot-value gadget 'orientation) orientation)
  (repaint gadget)
  orientation)

(defmethod (setf gadget-value-increment) (increment (gadget range-gadget))
  (check-type increment (real (0)))
  (setf (slot-value gadget 'increment) increment
        (slot-value gadget 'value) (normalize-range-value gadget (gadget-value gadget)))
  (repaint gadget)
  increment)

(defmethod (setf gadget-value-range) (range (gadget range-gadget))
  (setf (slot-value gadget 'range) (checked-value-range range)
        (slot-value gadget 'value) (normalize-range-value gadget (gadget-value gadget)))
  (repaint gadget)
  range)

;;; Sliders deliver changing callbacks during a drag and commit on release.

(export '(slider-value-formatter cancel-gadget-interaction slider-tick-marks slider-decimal-places slider-min-label slider-max-label
          progress-bar separator separator-pane draw-separator page basic-page))

(defclass slider (range-gadget)
  ((transaction-active-p :initform nil :accessor slider-transaction-active-p)
   (appearance :initarg :appearance :initform :default :accessor gadget-appearance)
   (value-formatter :initarg :value-formatter :initform nil :accessor slider-value-formatter)
   (show-value-p :initarg :show-value-p :initform t :reader slider-show-value-p)
   (tick-marks :initarg :tick-marks :initform nil :reader slider-tick-marks)
   (decimal-places :initarg :decimal-places :initform nil :reader slider-decimal-places)
   (min-label :initarg :min-label :initform nil :reader slider-min-label)
   (max-label :initarg :max-label :initform nil :reader slider-max-label)))

(defmethod initialize-instance :after ((slider slider) &key (decimal-places nil decimal-places-p))
  (declare (ignore decimal-places))
  (check-type (gadget-appearance slider) (member :default :compact))
  (check-type (slider-value-formatter slider) (or null function))
  (unless decimal-places-p
    (let ((range (- (range-max slider) (range-min slider))))
      (setf (slot-value slider 'decimal-places)
            (cond ((<= range 1) 2) ((<= range 10) 1) (t 0))))))

(defmethod range-thumb-size ((gadget slider) length) (min 16 length))
(defmethod range-track-click ((gadget slider) axis start size travel)
  (declare (ignore start))
  (set-range-position gadget (- axis (floor size 2)) travel nil))

(defgeneric cancel-gadget-interaction (gadget)
  (:documentation "Cancel an active interaction, returning true when one was canceled."))
(defmethod cancel-gadget-interaction (gadget)
  (declare (ignore gadget))
  nil)

(defun finish-slider-transaction (slider)
  (setf (slider-transaction-active-p slider) nil)
  (release-pointer slider))

(defmethod cancel-gadget-interaction ((slider slider))
  (when (slider-transaction-active-p slider)
    (let ((start (slot-value slider 'drag-start))
          (preview (gadget-value slider)))
      (finish-slider-transaction slider)
      (unless (= start preview)
        (setf (gadget-value slider) start)
        (notify-gadget-value-changing slider)))
    t))

(defmethod (setf gadget-value) :around (value (slider slider))
  (declare (ignore value))
  ;; External refresh discards capture and installs the requested value
  ;; silently, without first publishing a restoration preview.
  (when (slider-transaction-active-p slider)
    (finish-slider-transaction slider))
  (call-next-method))

(defmethod (setf gadget-value-formatter) :before (formatter (slider slider))
  (check-type formatter (or null function)))

(defmethod (setf gadget-value-formatter) :after (formatter (slider slider))
  (declare (ignore formatter))
  (invalidate-space-requirements slider))

(defmethod (setf gadget-appearance) :before (appearance (slider slider))
  (check-type appearance (member :default :compact)))

(defmethod (setf gadget-appearance) :after (appearance (slider slider))
  (declare (ignore appearance))
  (invalidate-space-requirements slider))

(defmethod (setf gadget-value-range) :before (range (slider slider))
  (declare (ignore range))
  (cancel-gadget-interaction slider))

(defmethod (setf gadget-value-increment) :before (increment (slider slider))
  (declare (ignore increment))
  (cancel-gadget-interaction slider))

;/ Progress controls

(defclass progress-bar (range-gadget) ()
  (:default-initargs :value-range '(0 100) :increment 1 :accepts-focus-p nil :tab-stop-p nil))

;/ Separator panes

(defclass separator (oriented-gadget-mixin no-value-gadget-mixin)
  ((orientation :initarg :orientation :initform :horizontal :reader gadget-orientation))
  (:default-initargs :accepts-focus-p nil :tab-stop-p nil))

(defclass separator-pane (separator drawing-pane) ())

(defmethod class-for-make-pane
    ((framem frame-manager) (class (eql 'separator)) &rest options &key &allow-other-keys)
  (declare (ignore options))
  (values 'separator-pane nil))

(defmethod do-compose-space ((pane separator-pane) &key width height)
  (if (eq (gadget-orientation pane) :horizontal)
      (make-space-requirement :min-width 1 :width (or width 1) :max-width +fill+ :height 2)
      (make-space-requirement :width 2 :min-height 1 :height (or height 1) :max-height +fill+)))

(defgeneric draw-separator (sheet medium orientation left top right bottom &key type))
(defmethod draw-separator ((sheet sheet) (medium medium) orientation left top right bottom &key type)
  (declare (ignore type))
  (with-drawing-options (medium :brush (or (default-foreground sheet) +default-foreground+))
    (if (eq orientation :horizontal)
        (draw-rectangle medium left top right (+ top 1) :filled t)
        (draw-rectangle medium left top (+ left 1) bottom :filled t))))

(defmethod handle-repaint ((pane separator-pane) (medium medium) (region region))
  (declare (ignore region))
  (multiple-value-bind (left top right bottom) (box-edges pane)
    (draw-separator pane medium (gadget-orientation pane) left top right bottom)))

;/ Pages

(defclass page (gadget) ())
(defclass basic-page (page)
  ((initial-focus :initarg :input-focus :initform nil :reader page-initial-focus)))
