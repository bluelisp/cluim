;;; Module:       duim-frames-internals
;;; Synopsis:     DUIM frames
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(export '(simple-frame concrete-simple-frame make-frame define-frame
          frame-title frame-icon frame-width frame-height frame-layout frame-port
          frame-command-table frame-input-focus frame-mode frame-can-exit-p
          start-frame exit-frame run-frame close-frame frame-running-p relayout-frame
          port-start-frame execute-frame-top-level note-frame-top-level-finished
          frame-state frame-mapped-p frame-enabled-p frame-iconified-p frame-maximized-p
          frame-fixed-width-p frame-fixed-height-p frame-resizable-p
          frame-alt-key-is-meta-p frame-allow-control-alt-p frame-save-under-p
          frame-minimize-box-p frame-maximize-box-p frame-always-on-top-p
          frame-centered-p frame-keyboard-interrupt-p frame-controlling-frame
          frame-palette frame-accelerators frame-position set-frame-position
          constrained-frame-position frame-size set-frame-size frame-cursor-override
          with-background-cursor do-with-background-cursor
          note-background-operation-started note-background-operation-finished
          frame-owner frame-owned-frames frame-owned-menus frame-manager
          frame-menu-bar frame-tool-bar frame-status-bar frame-status-message
          frame-default-button frame-properties frame-document frame-event-queue
          frame-command-queue frame-pointer-documentation frame-thread
          frame-top-level-sheet-class frame-top-level-sheet-size frame-wrapper
          frame-top-level generate-panes attach-frame detach-frame destroy-frame
          map-frame unmap-frame find-frame raise-frame lower-frame frame-occluded-p
          iconify-frame deiconify-frame maximize-frame unmaximize-frame
          update-frame-layout update-frame-wrapper update-frame-settings
          note-frame-state-changed note-frame-mapped note-frame-unmapped
          note-frame-iconified note-frame-deiconified note-frame-maximized
          note-frame-unmaximized note-frame-enabled note-frame-disabled
          note-frame-title-changed note-frame-icon-changed note-accelerators-changed
          note-command-table-changed handle-id-activation install-frame-mnemonics
          do-dispatch-event queue-event make-event-queue frame-needs-event-queue-p
          in-frame-thread-p call-in-frame apply-in-frame queue-call-in-frame
          queue-apply-in-frame display-pointer-documentation
          do-display-pointer-documentation pointer-documentation-sheet
          frame-exit-status frame-exit-values frame-exit-success-p do-exit-frame))

;/ Frames

(deftype frame-state () '(member :detached :unmapped :mapped :destroyed))
(deftype frame-mode () '(member :modeless :modal :system-modal))

;; Frame protocol. The portable port hooks replace PORT-START-FRAME.
(defgeneric frame-layout (frame))
(defgeneric (setf frame-layout) (layout frame))
(defgeneric layout-frame (frame &key width height))
(defgeneric frame-owner (frame))
(defgeneric frame-owned-frames (frame))
(defgeneric frame-owned-menus (frame))
(defgeneric frame-menu-bar (frame))
(defgeneric (setf frame-menu-bar) (menu-bar frame))
(defgeneric frame-tool-bar (frame))
(defgeneric (setf frame-tool-bar) (tool-bar frame))
(defgeneric frame-status-bar (frame))
(defgeneric (setf frame-status-bar) (status-bar frame))
(defgeneric frame-status-message (frame))
(defgeneric (setf frame-status-message) (status-message frame))
;  getter frame-input-focus                // defined in DUIM-sheets
;    (frame :: <abstract-frame>) => (sheet :: false-or(<abstract-sheet>));
;  setter frame-input-focus-setter        // defined in DUIM-sheets
;    (sheet :: false-or(<abstract-sheet>), frame :: <abstract-frame>)
; => (sheet :: false-or(<abstract-sheet>));
(defgeneric frame-command-table (frame))
(defgeneric (setf frame-command-table) (command-table frame))
(defgeneric note-command-table-changed (framem frame))
(defgeneric handle-id-activation (frame id))
(defgeneric frame-top-level-sheet-class (frame &key &allow-other-keys))
(defgeneric frame-wrapper (framem frame sheet))
(defgeneric frame-resource-id (frame))
(defgeneric start-frame (frame &key port))
(defgeneric port-start-frame (port frame))
(defgeneric run-frame (port frame))
(defgeneric close-frame (port frame))
(defgeneric frame-running-p (port frame)
  (:documentation "True while the port retains a live window after RUN-FRAME returns."))
(defmethod frame-running-p ((port port) frame)
  (declare (ignore frame))
  nil)
(defgeneric make-event-queue (framem frame))
(defgeneric frame-needs-event-queue-p (framem frame &key mode))
(defgeneric frame-can-exit-p (frame))
(defgeneric frame-top-level (frame))
; Enabling and disabling a whole frame (for modal dialog parents)
(defgeneric frame-enabled-p (frame))
(defgeneric (setf frame-enabled-p) (enabled-p frame))
(defgeneric note-frame-enabled (framem frame))
(defgeneric note-frame-disabled (framem frame))
; Iconifying, etc
(defgeneric frame-iconified-p (frame))
(defgeneric (setf frame-iconified-p) (iconified-p frame))
(defgeneric frame-maximized-p (frame))
(defgeneric (setf frame-maximized-p) (maximized-p frame))
(defgeneric raise-frame (frame &key activate-p))
(defgeneric lower-frame (frame))
; For exit buttons, etc
(defgeneric frame-default-button (frame))
(defgeneric (setf frame-default-button) (default-button frame))
(defgeneric frame-accelerators (frame))
(defgeneric (setf frame-accelerators) (accelerators frame))
(defgeneric note-accelerators-changed (framem frame))
; User frame classes can use this to watch transition in 'frame-state',
; 'frame-iconified?', and 'frame-maximized?'
(defgeneric note-frame-state-changed (frame old-state new-state))
; User frame classes can add methods to these, provided the methods
; start with a call to 'next-method'
(defgeneric note-frame-mapped (framem frame))
(defgeneric note-frame-unmapped (framem frame))
(defgeneric note-frame-iconified (framem frame))
(defgeneric note-frame-deiconified (framem frame))
(defgeneric note-frame-maximized (framem frame))
(defgeneric note-frame-unmaximized (framem frame))
; These communicate to the back-end to do some layout work
(defgeneric update-frame-layout (framem frame))
(defgeneric update-frame-wrapper (framem frame))
(defgeneric note-frame-title-changed (framem frame))
(defgeneric note-frame-icon-changed (framem frame))
; The most basic support for documents
(defgeneric frame-document (frame))
(defgeneric (setf frame-document) (document frame))
; Is this frame covered by any other window?
(defgeneric frame-occluded-p (frame))
(defgeneric do-frame-occluded-p (framem frame))
(defgeneric exit-frame (frame-or-sheet &key destroy-p))
(defgeneric relayout-frame (frame &key width height))


;/ Decoding the frame flags

; Bits 0..2 are the frames's state
(defconstant %frame_state_mask #o07)
(defconstant %frame_detached #o00)
(defconstant %frame_unmapped #o01)
(defconstant %frame_mapped #o02)
(defconstant %frame_destroyed #o03)

(defparameter $frame-states (vector :detached :unmapped :mapped :destroyed))

; Bits 3..5 are the frames's mode
(defconstant %frame_mode_shift 3)
(defconstant %frame_mode_mask #o70)
(defconstant %frame_modeless #o00)
(defconstant %frame_modal #o10)
(defconstant %frame_system_modal #o20)

(defparameter $frame-modes (vector :modeless :modal :system-modal :unknown))

; Bit 6 is the enabled flag
(defconstant %frame_enabled #o100)

; Bits 7 and 8 are the iconified and maximized flags
(defconstant %frame_iconified #o200)
(defconstant %frame_maximized #o400)

; Bits 9 and 10 are the fixed width/height flags
(defconstant %frame_fixed_width #o1000)
(defconstant %frame_fixed_height #o2000)

; Bit 11 is the save-under flag
(defconstant %frame_save_under #o4000)

; Bits 12 and 13 are alt=meta and allow-control-meta flags
(defconstant %frame_alt_is_meta #o10000)
(defconstant %frame_allow_control_alt #o20000)

; Bit 14 is the "always on top" flag
(defconstant %frame_on_top #o40000)

; Bits 15 and 16 are the minimize/maximize box flags
(defconstant %frame_minimize_box #o100000)
(defconstant %frame_maximize_box #o200000)

; Bit 17 is the "center over parent" flag
(defconstant %frame_centered #o400000)

; Bit 18 is the "handle keyboard interrupt" flag
(defconstant %keyboard_interrupt #o1000000)

(defconstant $initial-frame-flags
    (logior %frame_detached %frame_modeless %frame_enabled
            %frame_minimize_box %frame_maximize_box %keyboard_interrupt))

(defconstant +uncomputed+ '+uncomputed+)


(defclass basic-frame (frame)
  ((title :initarg :title :initform nil :reader frame-title)
   (gadget-theme :initarg :gadget-theme :initform nil)
   (icon :initarg :icon :initform nil :reader frame-icon)
   (manager :initform nil :accessor frame-manager)
   (owner :initarg :owner :initform nil :accessor frame-owner)
   (flags :initform $initial-frame-flags :accessor frame-flags)
   (owned-frames :initform (make-array 0 :adjustable t :fill-pointer 0)
                 :reader frame-owned-frames)
   (owned-menus :initform (make-array 0 :adjustable t :fill-pointer 0)
                :reader frame-owned-menus)
   (top-level-sheet :initarg :top-level-sheet :initform nil :accessor %top-level-sheet)
   (default-button :initarg :default-button :initform nil :reader frame-default-button)
   (geometry :initform (vector nil nil nil nil)                ; x, y, width, height
             :initarg :geometry :reader frame-geometry)
   (properties :initform (make-array 0 :adjustable t :fill-pointer 0)
               :reader frame-properties)
   (thread :initarg :thread :initform nil :accessor frame-thread)
   (event-queue :initarg :event-queue :initform nil :accessor frame-event-queue)
   (event-handler :initarg :event-handler :initform nil :accessor event-handler)
   (input-focus :initarg :input-focus :initform nil :reader %input-focus)
   (cursor-override :initarg :cursor-override :initform nil :reader frame-cursor-override)
   (background-operations :initform 0 :accessor frame-background-operations)
   (style-descriptor :initarg :style-descriptor :initform nil :accessor %style-descriptor)
   (palette :initarg :palette :initform nil :accessor %palette)
   (exit-function :initform nil :accessor %exit-function)
   (accelerators :initform nil :accessor %accelerators)
   ; Documents
   (document :initarg :document :initform nil :accessor frame-document)
   ; Resources
   ; Use 'keyword resource-id: = $mumble-frame-id' to initialize this
   (resource-id :initarg :resource-id :initform nil :reader frame-resource-id)
   ; For handing to top level sheet in case this is an embedded frame...
   (container :initarg :container :initform nil :accessor %container)
   (container-region :initarg :container-region :initform nil :accessor %container-region)
   ;; The portable backend tracks live size and port without a frame manager.
   (width :initarg :width :initform nil :reader frame-width)
   (height :initarg :height :initform nil :reader frame-height)
   (pointer-capture :initform nil :accessor pointer-capture)
   (exit-status :initform nil :accessor frame-exit-status)
   (exit-values :initform nil :accessor frame-exit-values)
   (exit-success-p :initform nil :accessor frame-exit-success-p)
   (exit-destroy-p :initform t :accessor %exit-destroy-p)
   (port :initform nil :reader frame-port)))

; Users can make an instance of this class, but it's better to subclass it
(defclass simple-frame (basic-frame)
  ((command-queue :initarg :command-queue :initform (make-instance 'event-queue)
                  :accessor frame-command-queue)
   (pointer-documentation :initarg :pointer-documentation :initform nil
                          :accessor frame-pointer-documentation)
   (command-table :initform nil :initarg :command-table :accessor %command-table)
   (disabled-commands :initform (make-hash-table :test #'eq) :reader frame-disabled-commands)
   ; The next four slots have accessors defined for them by 'define frame'
   ; for every user-defined subclass of <simple-frame>
   (layout :initarg :layout :initform nil :accessor %layout)
   (layout-body :initform nil :accessor frame-layout-body)
   (decorations :initform nil :accessor frame-decoration-layout)
   (command-menu-bar :initform nil :accessor frame-generated-menu-bar)
   (command-tool-bar :initform nil :accessor frame-generated-tool-bar)
   (menu-bar :initarg :menu-bar :initform nil :accessor %menu-bar)
   (tool-bar :initarg :tool-bar :initform nil :accessor %tool-bar)
   (status-bar :initarg :status-bar :initform nil :accessor %status-bar)))

(defclass concrete-simple-frame (simple-frame) ())

;--- 'sideways' because <frame> is defined in DUIM-Sheets
(defmethod make-instance ((class (eql (find-class 'frame))) &rest initargs)
  (apply #'make-instance 'concrete-simple-frame initargs))

(defmethod make-instance ((class (eql (find-class 'simple-frame))) &rest initargs)
  (apply #'make-instance 'concrete-simple-frame initargs))

(defun make-frame (&rest initargs)
  (apply #'make-instance 'simple-frame initargs))

(defmethod port ((frame basic-frame))
  (or (frame-port frame) (and (frame-manager frame) (port (frame-manager frame)))))

(defmethod display ((frame basic-frame))
  (let ((framem (frame-manager frame)))
    (and framem (display framem))))

(defmethod top-level-sheet ((frame basic-frame))
  (%top-level-sheet frame))

(defmethod top-level-sheet ((frame simple-frame))
  (or (%top-level-sheet frame) (frame-layout frame)))

(defmethod event-handler :around ((frame basic-frame))
  (or (call-next-method) frame))

(defgeneric frame-state (frame))
(defgeneric (setf frame-state) (state frame))
(defmethod frame-state ((frame basic-frame))
  (aref $frame-states (logand (frame-flags frame) %frame_state_mask)))

(defmethod (setf frame-state) (state (frame basic-frame))
  (let ((old-state (frame-state frame)))
    (unless (eq state old-state)
      (let ((new-state (ecase state
                         (:detached %frame_detached) (:unmapped %frame_unmapped)
                         (:mapped %frame_mapped) (:destroyed %frame_destroyed))))
        (setf (frame-flags frame)
              (logior (logandc2 (frame-flags frame) %frame_state_mask) new-state)))
      (note-frame-state-changed frame old-state state)))
  state)

(defmethod note-frame-state-changed ((frame basic-frame) old-state new-state)
  (declare (ignore old-state new-state))
  (values))

(defgeneric frame-mode (frame))
(defgeneric (setf frame-mode) (mode frame))
(defmethod frame-mode ((frame basic-frame))
  (aref $frame-modes
        (ash (logand (frame-flags frame) %frame_mode_mask) (- %frame_mode_shift))))

(defmethod (setf frame-mode) (mode (frame basic-frame))
  (let ((new-mode (ecase mode
                    (:modeless %frame_modeless) (:modal %frame_modal)
                    (:system-modal %frame_system_modal))))
    (setf (frame-flags frame)
          (logior (logandc2 (frame-flags frame) %frame_mode_mask) new-mode)))
  mode)

(defmethod frame-enabled-p ((frame basic-frame))
  (logtest %frame_enabled (frame-flags frame)))

(defmethod (setf frame-enabled-p) (enabled-p (frame basic-frame))
  (unless (eq (not (null (frame-enabled-p frame))) (not (null enabled-p)))
    (setf (frame-flags frame)
          (logior (logandc2 (frame-flags frame) %frame_enabled)
                  (if enabled-p %frame_enabled 0)))
    (if enabled-p
        (note-frame-enabled (frame-manager frame) frame)
        (note-frame-disabled (frame-manager frame) frame)))
  enabled-p)

(defmethod note-frame-enabled (framem (frame frame))
  (declare (ignore framem frame))
  (values))
(defmethod note-frame-disabled (framem (frame frame))
  (declare (ignore framem frame))
  (values))

(defmethod frame-iconified-p ((frame basic-frame))
  (logtest %frame_iconified (frame-flags frame)))
(defmethod (setf frame-iconified-p) (iconified-p (frame basic-frame))
  (unless (eq (not (null (frame-iconified-p frame))) (not (null iconified-p)))
    (setf (frame-flags frame)
          (logior (logandc2 (frame-flags frame) %frame_iconified)
                  (if iconified-p %frame_iconified 0)))
    (if iconified-p
        (progn (note-frame-state-changed frame :deiconified :iconified)
               (note-frame-iconified (frame-manager frame) frame))
        (progn (note-frame-state-changed frame :iconified :deiconified)
               (note-frame-deiconified (frame-manager frame) frame))))
  iconified-p)
(defmethod note-frame-iconified (framem (frame frame))
  (declare (ignore framem frame)) (values))
(defmethod note-frame-deiconified (framem (frame frame))
  (declare (ignore framem frame)) (values))

(defmethod frame-maximized-p ((frame basic-frame))
  (logtest %frame_maximized (frame-flags frame)))
(defmethod (setf frame-maximized-p) (maximized-p (frame basic-frame))
  (unless (eq (not (null (frame-maximized-p frame))) (not (null maximized-p)))
    (setf (frame-flags frame)
          (logior (logandc2 (frame-flags frame) %frame_maximized)
                  (if maximized-p %frame_maximized 0)))
    (if maximized-p
        (progn (note-frame-state-changed frame :unmaximized :maximized)
               (note-frame-maximized (frame-manager frame) frame))
        (progn (note-frame-state-changed frame :maximized :unmaximized)
               (note-frame-unmaximized (frame-manager frame) frame))))
  maximized-p)
(defmethod note-frame-maximized (framem (frame frame))
  (declare (ignore framem frame)) (values))
(defmethod note-frame-unmaximized (framem (frame frame))
  (declare (ignore framem frame)) (values))

(defmethod frame-fixed-width-p ((frame basic-frame))
  (logtest %frame_fixed_width (frame-flags frame)))
(defmethod frame-fixed-height-p ((frame basic-frame))
  (logtest %frame_fixed_height (frame-flags frame)))
(defun frame-resizable-p (frame)
  (or (not (frame-fixed-width-p frame)) (not (frame-fixed-height-p frame))))

(defmethod frame-alt-key-is-meta-p ((frame basic-frame))
  (logtest %frame_alt_is_meta (frame-flags frame)))
(defmethod (setf frame-alt-key-is-meta-p) (alt-is-meta-p (frame basic-frame))
  (setf (frame-flags frame)
        (logior (logandc2 (frame-flags frame) %frame_alt_is_meta)
                (if alt-is-meta-p %frame_alt_is_meta 0)))
  alt-is-meta-p)

(defmethod frame-allow-control-alt-p ((frame basic-frame))
  (logtest %frame_allow_control_alt (frame-flags frame)))
(defmethod (setf frame-allow-control-alt-p) (allow-p (frame basic-frame))
  (setf (frame-flags frame)
        (logior (logandc2 (frame-flags frame) %frame_allow_control_alt)
                (if allow-p %frame_allow_control_alt 0)))
  allow-p)

(defmethod frame-save-under-p ((frame basic-frame))
  (logtest %frame_save_under (frame-flags frame)))
(defmethod frame-minimize-box-p ((frame basic-frame))
  (logtest %frame_minimize_box (frame-flags frame)))
(defmethod frame-maximize-box-p ((frame basic-frame))
  (logtest %frame_maximize_box (frame-flags frame)))
(defmethod frame-always-on-top-p ((frame basic-frame))
  (logtest %frame_on_top (frame-flags frame)))
(defmethod frame-centered-p ((frame basic-frame))
  (logtest %frame_centered (frame-flags frame)))
(defmethod frame-keyboard-interrupt-p ((frame basic-frame))
  (logtest %keyboard_interrupt (frame-flags frame)))

; Go up the 'frame-owner' path until we find a frame with a thread
(defmethod frame-controlling-frame ((frame basic-frame))
  (loop for current = frame then (frame-owner current)
        while current
        when (frame-thread current) return current
        finally (return nil)))

(defmethod find-color (name (frame basic-frame) &key (error-p t))
  (find-color name (frame-palette frame) :error-p error-p))

(defgeneric frame-palette (frame))
(defgeneric (setf frame-palette) (palette frame))
(defmethod frame-palette ((frame basic-frame))
  (let ((framem (frame-manager frame)))
    (or (%palette frame)
        (if framem
            (frame-manager-palette framem)
            (and (port frame) (port-default-palette (port frame)))))))
(defmethod (setf frame-palette) (palette (frame basic-frame))
  (setf (%palette frame) palette))

(defmethod default-foreground ((frame basic-frame))
  (let ((descriptor (%style-descriptor frame)))
    (and descriptor (default-foreground descriptor))))
(defmethod gadget-theme ((frame basic-frame))
  (or (slot-value frame 'gadget-theme) *default-gadget-theme*))

(defmethod (setf gadget-theme) (theme (frame basic-frame))
  (check-type theme (or null gadget-theme))
  (setf (slot-value frame 'gadget-theme) theme)
  (when (top-level-sheet frame)
    (invalidate-space-requirements (top-level-sheet frame)))
  theme)

(defmethod default-background ((frame basic-frame))
  (let ((descriptor (%style-descriptor frame)))
    (and descriptor (default-background descriptor))))
(defmethod default-text-style ((frame basic-frame))
  (let ((descriptor (%style-descriptor frame)))
    (and descriptor (default-text-style descriptor))))

(defmethod (setf default-foreground) (ink (frame basic-frame))
  (let ((descriptor (or (%style-descriptor frame)
                        (setf (%style-descriptor frame) (make-style-descriptor)))))
    (setf (default-foreground descriptor) ink))
  ink)
(defmethod (setf default-background) (ink (frame basic-frame))
  (let ((descriptor (or (%style-descriptor frame)
                        (setf (%style-descriptor frame) (make-style-descriptor)))))
    (setf (default-background descriptor) ink))
  ink)
(defmethod (setf default-text-style) (style (frame basic-frame))
  (let ((descriptor (or (%style-descriptor frame)
                        (setf (%style-descriptor frame) (make-style-descriptor)))))
    (setf (default-text-style descriptor) style))
  style)


;/ Accelerators

; The idea here is to allow the accelerators to be set explicitly,
; or computed from the all the gadgets in the frame
(defmethod frame-accelerators ((frame basic-frame))
  (or (%accelerators frame)
      (let ((top-sheet (top-level-sheet frame))
            (framem (frame-manager frame)))
        (if top-sheet
            (let ((accelerators nil))
              (do-sheet-tree
               (lambda (sheet)
                 (when (typep sheet 'accelerator-mixin)
                   (let ((accelerator (defaulted-gadget-accelerator framem sheet)))
                     (when accelerator
                       (push (vector sheet accelerator) accelerators)))))
               top-sheet)
              (setf (%accelerators frame) (coerce (nreverse accelerators) 'vector)))
            #()))))

(defmethod (setf frame-accelerators) (accelerators (frame basic-frame))
  (note-accelerators-changed (frame-manager frame) frame)
  (setf (%accelerators frame) accelerators))
(defmethod note-accelerators-changed (framem (frame basic-frame))
  (declare (ignore framem frame))
  (values))


;/ Frame geometry

; If the frame has not been layed out yet, return the default geometry,
; otherwise return the live value from the top level sheet
(defgeneric frame-position (frame))
(defmethod frame-position ((frame basic-frame))
  (let ((top-sheet (top-level-sheet frame))
        (container-region (%container-region frame)))
    (cond (container-region (box-position container-region))
          ((and top-sheet (sheet-layed-out-p top-sheet)) (sheet-position top-sheet))
          (t (let ((geometry (frame-geometry frame)))
               (values (aref geometry 0) (aref geometry 1)))))))

; Always update the geometry hint.  If the frame has a top level sheet,
; update it as well.
(defgeneric set-frame-position (frame x y &key constrain-p))
(defmethod set-frame-position ((frame basic-frame) x y &key (constrain-p t))
  (multiple-value-bind (x y)
      (if constrain-p (constrained-frame-position frame x y) (values x y))
    (let ((top-sheet (top-level-sheet frame))
          (geometry (frame-geometry frame)))
      (setf (aref geometry 0) x (aref geometry 1) y)
      (when (and top-sheet (sheet-layed-out-p top-sheet))
        (set-sheet-position top-sheet x y))))
  (values))

(defgeneric constrained-frame-position (frame x y))
(defmethod constrained-frame-position ((frame frame) x y)
  (let ((display (display frame)))
    (if display
        (multiple-value-bind (width height) (frame-size frame)
          (multiple-value-bind (dright dbottom) (box-size display)
            (let* ((width (or width +default-sheet-size+))
                   (height (or height +default-sheet-size+))
                   (left x) (top y)
                   (right (+ left width)) (bottom (+ top height)))
              (when (> right dright) (setf left (- dright width)))
              (when (> bottom dbottom) (setf top (- dbottom height)))
              (values (max 0 left) (max 0 top)))))
        (values x y))))

(defgeneric frame-size (frame))
(defmethod frame-size ((frame basic-frame))
  (let ((container-region (%container-region frame)))
    (cond (container-region (box-size container-region))
          ((and (%top-level-sheet frame)
                (sheet-layed-out-p (%top-level-sheet frame)))
           (sheet-size (%top-level-sheet frame)))
          (t (let ((geometry (frame-geometry frame)))
               (values (aref geometry 2) (aref geometry 3)))))))

(defgeneric set-frame-size (frame width height))
(defmethod set-frame-size ((frame basic-frame) width height)
  (let ((top-sheet (top-level-sheet frame))
        (geometry (frame-geometry frame)))
    (setf (aref geometry 2) width (aref geometry 3) height)
    (setf (slot-value frame 'width) width (slot-value frame 'height) height)
    (when (and top-sheet (sheet-layed-out-p top-sheet))
      (set-sheet-size top-sheet width height)))
  (values))

(defmethod handle-event :after ((sheet top-level-sheet) (event window-configuration-event))
  (declare (ignore event))
  (let ((frame (sheet-frame sheet)))
    (when (and frame (sheet-direct-mirror sheet))
      (multiple-value-call #'set-frame-size frame (sheet-size sheet)))))


;/ Input focus

(defmethod (setf pointer-capture) :around (new (frame basic-frame))
  (let ((old (pointer-capture frame)))
    (prog1 (call-next-method)
      (when (and old (not (eq old new)))
        (cancel-gadget-interaction old)))))

(defmethod frame-input-focus ((frame basic-frame)) (%input-focus frame))

(defmethod (setf frame-input-focus) (new (frame basic-frame))
  (check-target frame new)
  (let ((old (%input-focus frame)))
    (unless (eq new old)
      (let ((port (port frame)))
        (setf (slot-value frame 'input-focus) new)
        (unless (and port (eq *setting-port-input-focus* port))
          (if (and port (eq (port-input-focus port) old))
              ;; The port sends the focus events when it owns this transition.
              (setf (port-input-focus port) new)
              (progn
                (when old (deliver-frame-focus-event old 'input-focus-out-event))
                (when (and new (eq new (frame-input-focus frame)))
                  (deliver-frame-focus-event new 'input-focus-in-event)))))
        (when (and port (frame-mapped-p frame))
          (distribute-event port (make-instance 'frame-input-focus-changed-event
                                                :frame frame :old-focus old :new-focus new))))))
  (when (and new (not *pointer-focus-change-p*) (eq new (frame-input-focus frame)))
    (ensure-sheet-visible new))
  new)


;/ Pointer cursors

; FRAME-CURSOR-OVERRIDE's implementation is shared with sheets/pointer.lisp,
; which also updates the native pointer and avoids duplicate CLOS methods.

(defmacro with-background-cursor ((frame &optional (cursor :starting)) &body body)
  `(do-with-background-cursor ,frame ,cursor (lambda () ,@body)))

(defgeneric do-with-background-cursor (object cursor continuation))
(defmethod do-with-background-cursor ((sheet sheet) cursor continuation)
  (let ((frame (sheet-frame sheet)))
    (if frame
        (do-with-background-cursor frame cursor continuation)
        (funcall continuation))))                ; sheet is not grafted

(defmethod do-with-background-cursor ((frame frame) cursor continuation)
  (unwind-protect
       (progn
         (call-in-frame frame #'note-background-operation-started frame :cursor cursor)
         (funcall continuation))
    (call-in-frame frame #'note-background-operation-finished frame)))

(defgeneric note-background-operation-started (frame &key cursor))
(defmethod note-background-operation-started ((frame frame) &key (cursor :starting))
  (incf (frame-background-operations frame))
  (setf (frame-cursor-override frame) cursor)
  (values))
(defgeneric note-background-operation-finished (frame))
(defmethod note-background-operation-finished ((frame frame))
  (when (zerop (decf (frame-background-operations frame)))
    (setf (frame-cursor-override frame) nil))
  (values))


;/ Command table handling

(defmethod frame-command-table ((frame simple-frame)) (%command-table frame))
(defvar *frames-with-command-bars* nil)

(defmethod (setf frame-command-table) (command-table (frame simple-frame))
  ;---*** How does this interact with command loops?
  ;---*** What if there was an explicit <menu> given as the menu bar?
  (setf (%command-table frame) command-table)
  (let ((framem (frame-manager frame)))
    (when framem (note-command-table-changed framem frame)))
  command-table)

(defmethod note-command-table-changed (framem (frame simple-frame))
  (unless (eq (frame-state frame) :detached)
    (refresh-frame-command-bars framem frame)
    (update-frame-wrapper framem frame))
  (values))

(defun refresh-frame-command-bars (framem frame)
  (let ((old-menu (frame-generated-menu-bar frame))
        (old-tool (frame-generated-tool-bar frame)))
    (when (eq old-menu (frame-menu-bar frame))
      (setf (%menu-bar frame) (make-command-menu-bar framem frame)
            (frame-generated-menu-bar frame) (%menu-bar frame)))
    (when (eq old-tool (frame-tool-bar frame))
      (setf (%tool-bar frame) (make-command-tool-bar framem frame)
            (frame-generated-tool-bar frame) (%tool-bar frame)))
    (values)))

(defmethod handle-id-activation ((frame frame) id)
  (let ((command-table (frame-command-table frame)))
    (when command-table
      (block handled
        (do-command-table-menu-items
         (lambda (decorator owner)
           (declare (ignore owner))
           (when (equal (decorator-resource-id decorator) id)
             (let ((object (decorator-object decorator)))
               (case (decorator-kind decorator)
                 ((function command)
                  (distribute-command-event frame object)
                  (return-from handled t))))))
         command-table :do-inherited t))
      nil)))


;/ Menu bar handling

; Back-ends specialize this to install sensible mnemonics for
; the particular platform (e.g. 'x' for 'Exit' in MS Windows)
(defgeneric install-frame-mnemonics (frame))

(defmethod frame-menu-bar ((frame simple-frame)) (%menu-bar frame))
(defmethod (setf frame-menu-bar) (menu-bar (frame simple-frame))
  (unless (eq menu-bar (frame-menu-bar frame))
    (setf (%menu-bar frame) menu-bar)
    (let ((framem (frame-manager frame)))
      (when framem (update-frame-wrapper framem frame))))
  menu-bar)

(defmethod frame-tool-bar ((frame simple-frame)) (%tool-bar frame))
(defmethod (setf frame-tool-bar) (tool-bar (frame simple-frame))
  (unless (eq tool-bar (frame-tool-bar frame))
    (setf (%tool-bar frame) tool-bar)
    (let ((framem (frame-manager frame)))
      (when framem (update-frame-wrapper framem frame))))
  tool-bar)

(defmethod frame-status-bar ((frame simple-frame)) (%status-bar frame))
(defmethod (setf frame-status-bar) (status-bar (frame simple-frame))
  (unless (eq status-bar (frame-status-bar frame))
    (setf (%status-bar frame) status-bar)
    (let ((framem (frame-manager frame)))
      (when framem (update-frame-wrapper framem frame))))
  status-bar)

; A little more support for OLE, which has a simplistic notion of status bars
(defmethod frame-status-message ((frame simple-frame))
  (let ((status-bar (frame-status-bar frame)))
    (when status-bar (gadget-label status-bar))))
(defmethod (setf frame-status-message) (message (frame simple-frame))
  (let ((status-bar (frame-status-bar frame)))
    (when status-bar (setf (gadget-label status-bar) message)))
  message)


;/ Popup menu handling

; MENU itself records ownership once; these methods intentionally do not add a
; second entry when a backend calls NOTE-MENU-ATTACHED during realization.


;/ Frame initialization

(defmethod initialize-instance :after
    ((frame basic-frame) &key frame-manager (parent nil parent-p)
          (state :detached) (mode :modeless) (enabled-p t)
          (iconified-p nil) (maximized-p nil)
          (fixed-width-p nil) (fixed-height-p nil) (resizable-p t)
          (always-on-top-p nil) (alt-key-is-meta-p nil)
          (allow-control-alt-p nil allow-control-alt-p-p)
          x y width height (disabled-commands #())
          foreground background text-style (dialog-for nil dialog-for-p)
          (save-under-p nil) (minimize-box-p t) (maximize-box-p t)
          (center-p nil) (keyboard-interrupt-p t) port)
  ; Initialize the event handler very early
  (unless (slot-value frame 'event-handler) (setf (event-handler frame) frame))
  (let ((state (ecase state
                 (:detached %frame_detached) (:unmapped %frame_unmapped)
                 (:mapped %frame_mapped) (:destroyed %frame_destroyed)))
        (mode (ecase mode
                (:modeless %frame_modeless) (:modal %frame_modal)
                (:system-modal %frame_system_modal)))
        (fixed-width-p (if resizable-p fixed-width-p t))
        (fixed-height-p (if resizable-p fixed-height-p t))
        (allow-control-alt-p (if allow-control-alt-p-p
                                 allow-control-alt-p alt-key-is-meta-p)))
    (setf (frame-flags frame)
          (logior state mode
                  (if enabled-p %frame_enabled 0)
                  (if iconified-p %frame_iconified 0)
                  (if maximized-p %frame_maximized 0)
                  (if fixed-width-p %frame_fixed_width 0)
                  (if fixed-height-p %frame_fixed_height 0)
                  (if always-on-top-p %frame_on_top 0)
                  (if alt-key-is-meta-p %frame_alt_is_meta 0)
                  (if allow-control-alt-p %frame_allow_control_alt 0)
                  (if save-under-p %frame_save_under 0)
                  (if minimize-box-p %frame_minimize_box 0)
                  (if maximize-box-p %frame_maximize_box 0)
                  (if center-p %frame_centered 0)
                  (if keyboard-interrupt-p %keyboard_interrupt 0))))
  (when (or foreground background text-style)
    (setf (%style-descriptor frame)
          (make-style-descriptor :foreground foreground :background background
                                 :text-style text-style)))
  ; Save various other frame properties
  (when dialog-for-p
    (let ((properties (frame-properties frame)))
      (vector-push-extend :dialog-for properties)
      (vector-push-extend dialog-for properties)))
  ; Save the requested geometry
  (let ((geometry (frame-geometry frame)))
    (setf (aref geometry 0) x (aref geometry 1) y
          (aref geometry 2) width (aref geometry 3) height))
  (when port (setf (slot-value frame 'port) port))
  ; Initially disable some commands
  (when (typep frame 'simple-frame)
    (let ((table (frame-disabled-commands frame)))
      (map nil (lambda (command) (setf (gethash command table) t)) disabled-commands)))
  ; The frame doesn't get attached and mapped until 'start-frame',
  ; but we still want to figure out where to attach the frame for later
  (let* ((parent (if parent-p parent frame-manager))
         (framem (typecase parent
                   (null (or frame-manager (and port (find-frame-manager :port port))))
                   (frame-manager parent)
                   (frame (frame-manager parent))
                   (port (find-frame-manager :port parent))
                   (display (find-frame-manager :port (port parent)))
                   (sheet (let ((owner (sheet-frame parent)))
                            (and owner (frame-manager owner))))
                   (otherwise frame-manager))))
    (setf (frame-manager frame) framem)
    ; Now initialize the event queue
    ;; Direct frames use synchronous dispatch.
    (unless (or (frame-event-queue frame) (not framem))
      (let ((owner (frame-owner frame)))
        (setf (frame-event-queue frame)
              (if (and owner (not (frame-needs-event-queue-p framem frame)))
                  (frame-event-queue owner)
                  (make-event-queue framem frame)))))))

(defmethod initialize-instance :after ((frame simple-frame) &key)
  (let ((layout (%layout frame)))
    (when (typep layout 'sheet) (%adopt-frame-sheet-tree frame layout nil)))
  (multiple-value-bind (width height) (frame-size frame)
    (setf (slot-value frame 'width) (or width +default-sheet-size+)
          (slot-value frame 'height) (or height +default-sheet-size+)))
  (when (typep (%layout frame) 'sheet)
    (multiple-value-bind (width height) (compose-space (%layout frame))
      (let ((geometry (frame-geometry frame)))
        (setf (slot-value frame 'width) (or (aref geometry 2) (max 1 width))
              (slot-value frame 'height) (or (aref geometry 3) (max 1 height))))))
  (when (frame-default-button frame)
    (setf (gadget-default-p (frame-default-button frame)) t)))

; Will return either <top-level-sheet> or <top-level-stream>
(defmethod frame-top-level-sheet-class ((frame basic-frame) &key)
  'top-level-sheet)


;/ Creating frames

; Create a frame of the specified type if one does not already exist,
; and then run it, possibly in its own thread.  If one already exists,
; just select it.
(defun find-frame (frame-class &rest initargs
                   &key (create-p t) (activate-p t) (own-thread-p t)
                        port frame-manager (test #'identity) (z-order :top-down)
                   &allow-other-keys)
  (let ((frame (unless (eq create-p :force)
                 (do-frames (lambda (candidate)
                              (when (and (typep candidate frame-class)
                                         (funcall test candidate))
                                (return-from find-frame candidate)))
                            ; Restrict the search if these are supplied
                          :port port :frame-manager frame-manager :z-order z-order))))
    (when (and create-p (not frame))
      (let ((args (%remove-plist-keys initargs
                                      '(:create-p :activate-p :own-thread-p
                                        :test :z-order))))
        (setf frame (apply #'make-instance frame-class args))))
    (when (and frame activate-p)
      (cond ((frame-thread frame) (raise-frame frame :activate-p t))
            (own-thread-p
             #+sb-thread (sb-thread:make-thread
                          (lambda () (start-frame frame))
                          :name (or (frame-title frame) "Unnamed frame"))
             #+ccl (ccl:process-run-function
                    (or (frame-title frame) "Unnamed frame") #'start-frame frame)
             #-(or sb-thread ccl) (start-frame frame))
            (t (start-frame frame))))
    frame))


;/ Attaching and detaching frames

(defun %adopt-frame-sheet-tree (frame root root-parent)
  (when root
    (check-type root sheet)
    (let ((visited (make-hash-table :test #'eq)))
      (labels ((visit (sheet parent)
                 (when (nth-value 1 (gethash sheet visited))
                   (error "Sheet ~S occurs more than once in ~S." sheet frame))
                 (when (and (sheet-frame sheet) (not (eq frame (sheet-frame sheet))))
                   (error "Sheet ~S belongs to another frame." sheet))
                 (setf (gethash sheet visited) t
                       (slot-value sheet 'frame) frame)
                 (when (and parent (not (sheet-parent sheet)))
                   (setf (slot-value sheet 'parent) parent))
                 (map nil (lambda (child) (visit child sheet)) (sheet-children sheet))))
        (visit root root-parent))))
  root)

; Attach the frame to a frame manager
(defgeneric attach-frame (framem frame))
(defvar *updating-frame-wrapper* nil)

(defun frame-wrapper-children (frame)
  (remove nil (list (frame-menu-bar frame) (frame-tool-bar frame)
                    (frame-layout-body frame) (frame-status-bar frame))))

(defun frame-wrapped-layout (frame layout)
  (if (typep frame 'simple-frame)
      (progn
        (setf (frame-layout-body frame) layout)
        (let ((children (frame-wrapper-children frame)))
          (when children
            (if (or (frame-menu-bar frame) (frame-tool-bar frame) (frame-status-bar frame))
                (setf (frame-decoration-layout frame)
                      (make-instance 'column-layout :children children))
                layout))))
      layout))

(defmethod attach-frame ((framem frame-manager) (frame basic-frame))
  (assert (not (eq (frame-state frame) :destroyed)) ()
          "You cannot attach frame ~S because it has been destroyed" frame)
  (assert (eq (frame-state frame) :detached) ()
          "There is already a frame manager for ~S" frame)
  (setf (frame-manager frame) framem)
  (let ((*current-frame* frame)
        (*wrapping-frame* frame))
    (let ((panes (generate-panes framem frame)))
      ; If there's a command table, install it now
      (let ((command-table (frame-command-table frame)))
        (when command-table
          (let ((menu-bar (frame-menu-bar frame)))
            (when (and menu-bar (not (eq menu-bar (frame-generated-menu-bar frame)))
                       (not (sheet-resource-id menu-bar)))
              (error "You can't supply both a menu bar and a command table for ~S" frame)))
          (refresh-frame-command-bars framem frame)))
      ; Note that we always generate a frame wrapper, even when there are no
      ; panes in the layout.  This means, for example, that we can get a frame
      ; that has only a menu-bar.
      ;--- Do we really want to do this?  Of course, 'frame-wrapper' is free
      ;--- to return #f if it really wants a frame with no UI component...
      (let ((layout (frame-wrapped-layout frame (frame-wrapper framem frame panes))))
        (when layout
          (%adopt-frame-sheet-tree frame layout nil)
          (setf (%top-level-sheet frame)
                (attach-frame-layout (port framem) framem frame layout))))))
  (setf (frame-state frame) :unmapped)
  (let ((owner (frame-owner frame)))
    (when (and owner (not (find frame (frame-owned-frames owner))))
      (vector-push-extend frame (frame-owned-frames owner))))
  (unless (find frame (frame-manager-frames framem))
    (vector-push-extend frame (frame-manager-frames framem)))
  (when (typep frame 'simple-frame)
    (pushnew frame *frames-with-command-bars*))
  ; This uses 'handle-event' rather than 'distribute-event' because
  ; the user needs to see this before the event loop starts, since by
  ; that time everything has already happened (mapping etc).
  (handle-event (event-handler frame) (make-instance 'frame-created-event :frame frame))
  frame)

(defgeneric attach-frame-layout (port framem frame layout))

(defmethod attach-frame-layout ((port port) framem frame layout)
  ;---*** How do we specify a different display than the default
  ;---*** one for the port?
  (let ((display (find-display :port port)))
    (when display
      (attach-sheet display layout
                    :sheet-class (frame-top-level-sheet-class frame)
                    :fixed-width-p (frame-fixed-width-p frame)
                    :fixed-height-p (frame-fixed-height-p frame)
                    :frame-manager framem :frame frame
                    :event-queue (frame-event-queue frame)
                    :container (%container frame)
                    :container-region (%container-region frame)
                    :foreground (default-foreground frame)
                    :background (default-background frame)
                    :text-style (default-text-style frame)
                    :resource-id (frame-resource-id frame)))))

; Detach the frame from its frame manager
(defgeneric detach-frame (framem frame))
(defmethod detach-frame ((framem frame-manager) (frame basic-frame))
  (unless (eq (frame-state frame) :destroyed)
    (assert (eq (frame-manager frame) framem) ()
            "The frame ~S does not belong to this frame manager" frame)
    (setf *frames-with-command-bars* (remove frame *frames-with-command-bars*))
    (when (eq (frame-state frame) :mapped) (setf (frame-mapped-p frame) nil))
    ; Detach the frame's top-level sheet from the display
    (let ((top-sheet (%top-level-sheet frame)))
      (when top-sheet
        ; Update the frame's geometry
        (let ((geometry (frame-geometry frame)))
          (multiple-value-bind (x y) (sheet-position top-sheet)
            (multiple-value-bind (width height) (sheet-size top-sheet)
              (setf (aref geometry 0) x (aref geometry 1) y
                    (aref geometry 2) width (aref geometry 3) height))))
        (let ((display (display top-sheet)))
          (when display (detach-sheet display top-sheet)))
        (when (typep frame 'simple-frame)
          (let ((*updating-frame-wrapper* t)
                (decorations (frame-decoration-layout frame)))
            (setf (sheet-child top-sheet) nil)
            (when decorations (setf (sheet-children decorations) nil))
            (setf (frame-decoration-layout frame) nil
                  (frame-layout-body frame) nil))))
      (setf (%top-level-sheet frame) nil)
      ; If there are any menus still attached, detach them, too
      (let ((owned-menus (frame-owned-menus frame)))
        (map nil (lambda (menu)
                   ;--- Can we make 'detach-sheet' remove the owned menu?
                   (let ((display (display menu)))
                     (when display (detach-sheet display menu))))
                 (copy-seq owned-menus))
        (setf (fill-pointer owned-menus) 0))
      ; Now detach the frame from the frame manager
      (setf (frame-state frame) :detached)
      (let ((owner (frame-owner frame)))
        (when owner
          (let ((frames (frame-owned-frames owner)))
            (let ((index (position frame frames)))
              (when index
                (replace frames frames :start1 index :start2 (1+ index))
                (vector-pop frames))))))
      (let ((frames (frame-manager-frames framem)))
        (let ((index (position frame frames)))
          (when index
            (replace frames frames :start1 index :start2 (1+ index))
            (vector-pop frames))))))
  frame)

; The default wrapper does nothing -- it just returns the user-generated
; "top level" sheet...
(defmethod frame-wrapper (framem (frame frame) sheet)
  (declare (ignore framem frame))
  sheet)


;/ Frame-defining macrology

;; CL syntax retains the original sections in their source order:
;; (:pane (READER FRAME) BODY...), (:resource (READER FRAME) CLASS ID),
;; (:layout (FRAME) BODY...), (:menu-bar (FRAME) BODY...),
;; (:tool-bar (FRAME) BODY...), (:status-bar (FRAME) BODY...),
;; (:command-table (FRAME) BODY...), (:input-focus (FRAME) BODY...), and
;; (:pages (FRAME) BODY...). Other list forms are CLOS slots; class options
;; such as :DEFAULT-INITARGS and :DOCUMENTATION are passed to DEFCLASS.

(defun %define-frame-section (section)
  (and (consp section) (keywordp (first section)) (first section)))

(defmacro define-frame (name superclasses &body sections)
  (let ((class-slots nil) (class-options nil) (methods nil))
    (dolist (section sections)
      (case (%define-frame-section section)
        (:pane
         (destructuring-bind ((reader frame) &body body) (rest section)
           (let ((field (intern (concatenate 'string (symbol-name reader) "-PANE")
                                (symbol-package reader))))
             (push `(,field :initform +uncomputed+) class-slots)
             (push `(defmethod ,reader ((,frame ,name))
                      (let ((value (if (slot-boundp ,frame ',field)
                                       (slot-value ,frame ',field)
                                       +uncomputed+)))
                        (if (eq value +uncomputed+)
                            (setf (slot-value ,frame ',field)
                                  (call-with-optional-frame-manager
                                   (when (slot-boundp ,frame 'manager) (frame-manager ,frame))
                                   (lambda () ,@body)))
                            value)))
                   methods))))
        (:resource
         ;---*** How do we now get this pane into a pinboard layout?
         (destructuring-bind ((reader frame) class resource-id) (rest section)
           (let ((field (intern (concatenate 'string (symbol-name reader) "-PANE")
                                (symbol-package reader))))
             (push `(,field :initform +uncomputed+) class-slots)
             (push `(defmethod ,reader ((,frame ,name))
                      (let ((value (if (slot-boundp ,frame ',field)
                                       (slot-value ,frame ',field)
                                       +uncomputed+)))
                        (if (eq value +uncomputed+)
                            (setf (slot-value ,frame ',field)
                                  (call-with-optional-frame-manager
                                   (frame-manager ,frame)
                                   (lambda () (make-instance ',class :resource-id ,resource-id))))
                            value)))
                   methods))))
        ; The next seven feel like the 'exception' clause in 'block', in that
        ; they take an argument (the frame) and a body, but no 'end'
        ((:layout :menu-bar :tool-bar :status-bar :command-table :input-focus :pages)
         (destructuring-bind ((frame) &body body) (rest section)
           (let* ((kind (first section))
                  (reader (case kind
                            (:layout 'frame-layout) (:menu-bar 'frame-menu-bar)
                            (:tool-bar 'frame-tool-bar) (:status-bar 'frame-status-bar)
                            (:command-table 'frame-command-table)
                            (:input-focus 'frame-input-focus) (:pages 'dialog-pages)))
                  (field (case kind
                           (:layout 'layout)                  ; uses %layout slot
                           (:menu-bar 'menu-bar)              ; uses %menu-bar slot
                           (:tool-bar 'tool-bar)              ; uses %tool-bar slot
                           (:status-bar 'status-bar)          ; uses %status-bar slot
                           (:command-table 'command-table)    ; uses %command-table slot
                           (:input-focus 'input-focus)        ; uses %input-focus slot
                           (:pages 'pages))))                 ; uses %pages slot
             (push `(,field :initform +uncomputed+) class-slots)
             (push `(defmethod ,reader ((,frame ,name))
                      (let ((value (if (slot-boundp ,frame ',field)
                                       (slot-value ,frame ',field)
                                       +uncomputed+)))
                        (if (eq value +uncomputed+)
                            (setf (slot-value ,frame ',field)
                                  ,(if (eq kind :input-focus)
                                       `(progn ,@body)
                                       `(call-with-optional-frame-manager
                                         (when (slot-boundp ,frame 'manager) (frame-manager ,frame))
                                   (lambda () ,@body))))
                            value)))
                   methods))))
        ((:default-initargs :documentation :metaclass)
         (push section class-options))
        ; Catch 'slot', 'keyword', and so forth
        (otherwise
         (if (and (consp section) (keywordp (first section)))
             (error "Unknown DEFINE-FRAME section ~S" section)
             (push section class-slots)))))
    `(progn
       (defclass ,name ,(or superclasses '(simple-frame)) ,(nreverse class-slots)
         ,@(nreverse class-options))
       ,@(nreverse methods)
       ',name)))

(defgeneric generate-panes (framem frame))
; Note that this assumes that 'current-frame()' will return the right thing...
(defmethod generate-panes ((framem frame-manager) (frame simple-frame))
  (declare (ignore framem))
  (frame-layout frame))


;/ Frame titles and icons

(defmethod (setf frame-title) (title (frame basic-frame))
  (check-type title (or null string))
  (setf (slot-value frame 'title) title)
  (let ((framem (frame-manager frame)))
    (when framem (note-frame-title-changed framem frame)))
  title)
(defmethod note-frame-title-changed (framem (frame frame))
  (declare (ignore framem frame))
  (values))

(defmethod (setf frame-icon) (icon (frame basic-frame))
  (setf (slot-value frame 'icon) icon)
  (let ((framem (frame-manager frame)))
    (when framem (note-frame-icon-changed framem frame)))
  icon)
(defmethod note-frame-icon-changed (framem (frame frame))
  (declare (ignore framem frame))
  (values))


;/ Layout

(defmethod layout-frame ((frame basic-frame) &key width height)
  (let ((*current-frame* frame))
    (let ((top-sheet (top-level-sheet frame)))
      (when top-sheet
        (multiple-value-bind (new-width new-height)
            (frame-top-level-sheet-size (frame-manager frame) frame width height)
          (when (or (and width (not (eql new-width width)))
                    (and height (not (eql new-height height))))
            (warn "Frame ~S rejected size ~DX~D, using ~DX~D instead"
                  frame width height new-width new-height))
          ; Setting the top level sheets edges will call 'allocate-space'.
          ;--- Don't bother with this if the size didn't change?
          ;--- Really 'set-sheet-size' should handle this kludge
          (let ((mirror (sheet-direct-mirror top-sheet)))
            (if mirror
                (multiple-value-bind (x y right bottom)
                    (mirror-edges (port frame) top-sheet mirror)
                  (declare (ignore right bottom))
                  ; Do this instead of just 'set-sheet-size' to ensure that the
                  ; frame does not get moved by a window manager to (0,0)
                  (set-sheet-edges top-sheet x y (+ x new-width) (+ y new-height)))
                (set-sheet-size top-sheet new-width new-height)))))))
  (values))

(defmethod frame-layout ((frame simple-frame)) (%layout frame))
(defmethod (setf frame-layout) (layout (frame simple-frame))
  (let ((old-layout (frame-layout frame)))
    (unless (eq layout old-layout)
      (let ((*old-layout* old-layout))
        (setf (%layout frame) layout)
        (when old-layout (setf (sheet-mapped-p old-layout) nil))
        (%adopt-frame-sheet-tree frame layout nil)
        (let ((framem (frame-manager frame)))
          (when framem (update-frame-layout framem frame))))))
  layout)

(defgeneric frame-top-level-sheet-size (framem frame width height))
(defmethod frame-top-level-sheet-size
    (framem (frame basic-frame) width height)
  (declare (ignore framem))
  (let ((top-sheet (top-level-sheet frame))
        (resizable (frame-resizable-p frame)))
    (when top-sheet
      (invalidate-space-requirements top-sheet)
      ; Don't let the frame get bigger than the whole screen
      (let ((display (display frame)))
        (when display
          (multiple-value-bind (gwidth gheight) (box-size display)
            (when width (setf width (min width gwidth)))
            (when height (setf height (min height gheight))))))
      (when (or (not width) (not height) resizable)
        (let ((space-req (pane-space-requirement top-sheet :width width :height height)))
          (multiple-value-bind (w w- w+ h h- h+)
              (space-requirement-components top-sheet space-req)
            (declare (ignore w- w+ h- h+))
            (when (or (not width) resizable) (setf width w))
            (when (or (not height) resizable) (setf height h))))))
    (values (or width (frame-width frame)) (or height (frame-height frame)))))

(defmethod update-frame-layout (framem (frame simple-frame))
  (when (%top-level-sheet frame)
    (setf (frame-layout-body frame) (frame-wrapper framem frame (frame-layout frame)))
    (update-frame-wrapper framem frame))
  (values))
(defmethod update-frame-wrapper (framem (frame simple-frame))
  (declare (ignore framem))
  (let ((root (%top-level-sheet frame)))
    (when root
      (let ((*updating-frame-wrapper* t)
            (*wrapping-frame* frame)
            (children (frame-wrapper-children frame)))
        (cond ((frame-decoration-layout frame)
               (setf (sheet-children (frame-decoration-layout frame)) children))
              ((or (frame-menu-bar frame) (frame-tool-bar frame) (frame-status-bar frame))
               (setf (sheet-child root) nil)
               (setf (frame-decoration-layout frame)
                     (make-instance 'column-layout :children children)
                     (sheet-child root) (frame-decoration-layout frame)))
              (t (setf (sheet-child root) (frame-layout-body frame))))
        (when (frame-mapped-p frame)
          (setf (sheet-mapped-p root :do-repaint nil) t)))
      (relayout-frame frame)))
  (values))

(defmethod relayout-frame ((frame basic-frame)
                           &key (width (or (frame-width frame) +default-sheet-size+))
                                (height (or (frame-height frame) +default-sheet-size+)))
  (check-type width (integer 1 *))
  (check-type height (integer 1 *))
  (let ((layout (top-level-sheet frame)))
    (when layout (allocate-space layout 0 0 width height))
    (when (frame-input-focus frame)
      (ensure-sheet-visible (frame-input-focus frame)))
    (set-frame-size frame width height)
    (when layout (repaint layout)))
  frame)


;/ Default button handling

(defmethod (setf frame-default-button) (new-button (frame basic-frame))
  (let ((old-button (frame-default-button frame)))
    (setf (slot-value frame 'default-button) new-button)
    (when old-button (setf (gadget-default-p old-button) nil))
    (when new-button (setf (gadget-default-p new-button) t)))
  new-button)


;/ Mapping and unmapping

(defgeneric frame-mapped-p (frame))
(defgeneric (setf frame-mapped-p) (mapped-p frame))
(defmethod frame-mapped-p ((frame basic-frame)) (eq (frame-state frame) :mapped))
(defmethod (setf frame-mapped-p) (mapped-p (frame basic-frame))
  (if mapped-p (map-frame frame) (unmap-frame frame))
  mapped-p)

(defgeneric map-frame (frame))
(defmethod map-frame ((frame basic-frame))
  (assert (not (eq (frame-state frame) :destroyed)) ()
          "You cannot map frame ~S because it has been destroyed" frame)
  (ecase (frame-state frame)
    (:mapped nil)
    (:detached
     (attach-frame (or (frame-manager frame)
                       (error "No frame manager for ~S" frame)) frame)
     (let ((top-sheet (top-level-sheet frame)))
       (when top-sheet
         (let* ((geometry (frame-geometry frame))
                (x (aref geometry 0)) (y (aref geometry 1))
                (width (aref geometry 2)) (height (aref geometry 3)))
           (layout-frame frame :width width :height height)
           ; This uses 'handle-event' rather than 'distribute-event' because
           ; the user needs to see this before the event loop starts
           (handle-event (event-handler frame)
                         (make-instance 'frame-layed-out-event :frame frame))
           ; Position the frame on the screen
           (cond ((frame-centered-p frame)
                  (multiple-value-bind (width height) (frame-size frame)
                    (multiple-value-bind (screen-width screen-height) (sheet-size (display frame))
                      (set-frame-position frame
                                          (max (floor (- screen-width width) 2) 0)
                                          (max (floor (- screen-height height) 2) 0)))))
                 ((and x y) (set-frame-position frame x y))))))
     (map-frame frame))
    (:unmapped
     (setf (frame-state frame) :mapped)
     (note-frame-mapped (frame-manager frame) frame)))
  (values))

(defmethod note-frame-mapped (framem (frame basic-frame))
  (update-frame-settings framem frame)
  (let ((top-sheet (%top-level-sheet frame)))
    ;--- Perhaps we want to resize the top level sheet if there is one
    (when top-sheet (setf (sheet-mapped-p top-sheet) t)))
  (let ((port (port frame)))
    (when port (distribute-event port (make-instance 'frame-mapped-event :frame frame))))
  (values))

(defgeneric unmap-frame (frame))
(defmethod unmap-frame ((frame basic-frame))
  (unless (eq (frame-state frame) :destroyed)
    (case (frame-state frame)
      ((:detached :unmapped) nil)        ; Nothing to do
      (:mapped
       (setf (frame-state frame) :unmapped)
       (note-frame-unmapped (frame-manager frame) frame)
       ; 'force-display' to ensure that the frame disappears immediately
       (force-display frame)
       (let ((port (port frame)))
         (when port
           ; Distribute an exit event from the top level sheet so that none
           ; of the frame's sheets appear in the port's trace stack
           (let ((top-sheet (%top-level-sheet frame)))
             (when top-sheet
               (distribute-event port (make-instance 'pointer-exit-event
                                                     :sheet top-sheet :x -1 :y -1
                                                     :modifier-state (port-modifier-state port)
                                                     :pointer (port-pointer port)))))
           (distribute-event port (make-instance 'frame-unmapped-event :frame frame)))))))
  (values))

(defmethod note-frame-unmapped (framem (frame basic-frame))
  (declare (ignore framem))
  (let ((top-sheet (%top-level-sheet frame)))
    (when top-sheet                        ; might be a pane-less frame
      (setf (sheet-mapped-p top-sheet) nil)))
  (values))

; This is "sideways" because it is a forward reference from DUIM-Sheets.
(defmethod destroy-frame ((frame frame))
  (unless (eq (frame-state frame) :destroyed)
    (when (frame-mapped-p frame) (setf (frame-mapped-p frame) nil))
    ; NB: copy the sequence because it will get changed from under us
    (map nil (lambda (owned-frame)
               ;--- Maybe use 'exit-frame'?
               (destroy-frame owned-frame))
         (copy-seq (frame-owned-frames frame)))
    (let ((top-sheet (%top-level-sheet frame)))
      (when (frame-manager frame)                ; just in case
        (detach-frame (frame-manager frame) frame))
      (when top-sheet (destroy-sheet top-sheet)))
    ; Note that we use 'handle-event' instead of 'distribute-event',
    ; because the event loop and event queue may well already be gone
    (handle-event (event-handler frame) (make-instance 'frame-destroyed-event :frame frame))
    (setf (frame-state frame) :destroyed))
  (values))

(defmethod raise-frame ((frame frame) &key (activate-p t))
  (let ((top-sheet (top-level-sheet frame)))
    (assert (and top-sheet (sheet-mapped-p top-sheet)) ()
            "Attempted to raise ~S, which isn't mapped" frame)
    (raise-sheet top-sheet :activate activate-p)))
(defmethod lower-frame ((frame frame))
  (let ((top-sheet (top-level-sheet frame)))
    (assert (and top-sheet (sheet-mapped-p top-sheet)) ()
            "Attempted to lower ~S, which isn't mapped" frame)
    (lower-sheet top-sheet)))

(defmethod frame-occluded-p ((frame frame))
  (let ((framem (frame-manager frame)))
    ; If it's not attached to a frame manager, just pretend it's occluded
    (or (not framem) (do-frame-occluded-p framem frame))))
(defmethod do-frame-occluded-p (framem (frame frame))
  (declare (ignore framem frame))
  nil)
(defmethod update-frame-settings (framem (frame frame))
  (declare (ignore framem frame))
  (values))

; For compatibility...
(defun iconify-frame (frame) (setf (frame-iconified-p frame) t))
(defun deiconify-frame (frame) (setf (frame-iconified-p frame) nil))
(defun maximize-frame (frame) (setf (frame-maximized-p frame) t))
(defun unmaximize-frame (frame) (setf (frame-maximized-p frame) nil))

(defmethod beep ((frame basic-frame))
  (let ((port (port frame))) (and port (beep port))))
(defmethod force-display ((frame basic-frame))
  (let ((port (port frame))) (and port (force-display port))))
(defmethod synchronize-display ((frame basic-frame))
  (let ((port (port frame))) (and port (synchronize-display port))))


;/ Frame event distribution and queueing

(defmethod do-dispatch-event ((frame basic-frame) (event event))
  (queue-event frame event))

(defmethod queue-event ((frame basic-frame) (event event))
  ; Push the new event onto the tail of the event queue,
  ; or handle the event directly if there is no queue
  (let ((queue (frame-event-queue frame)))
    (if queue
        (event-queue-push-last queue event)
        (handle-event (event-handler frame) event))))

; Returns #t if this frame needs its very own event queue
(defmethod frame-needs-event-queue-p ((framem frame-manager) (frame frame) &key mode)
  (ecase (or mode (frame-mode frame))
    (:modeless
     ; Modeless frames get their own event queue only when they have no owner
     (not (and (frame-owner frame)
               (eq (port-event-processor-type (port framem)) :n))))
    ((:modal :system-modal)
     ; Modal frames always get their own event queue
     t)))

(defmethod make-event-queue ((framem frame-manager) (frame frame))
  (declare (ignore framem frame))
  (make-instance 'event-queue))


;/ Thread handling

; Users can use these functions to make a function call in the frame's
; thread. If calling from a different thread, it queues a function event
; onto the frame's event loop.
(defmethod distribute-function-event ((frame basic-frame) function)
  (let ((port (port frame)))
    (if port
        (progn
          (distribute-event port (make-instance 'function-event :frame frame :function function))
          (let ((top (top-level-sheet frame)))
            (when top (generate-trigger-event port top))))
        (funcall function))))

(defun %current-thread ()
  #+sb-thread sb-thread:*current-thread*
  #+ccl ccl:*current-process*
  #-(or sb-thread ccl) nil)

(defun in-frame-thread-p (frame) (eq (%current-thread) (frame-thread frame)))
(defun queue-call-in-frame (frame function &rest args)
  (distribute-function-event frame (lambda () (apply function args)))
  (values))
(defun queue-apply-in-frame (frame function arg &rest more-args)
  (distribute-function-event frame (lambda () (apply #'apply function arg more-args)))
  (values))
(defun call-in-frame (frame function &rest args)
  (if (in-frame-thread-p frame)
      (apply function args)
      (distribute-function-event frame (lambda () (apply function args)))))
(defun apply-in-frame (frame function arg &rest more-args)
  (if (in-frame-thread-p frame)
      (apply #'apply function arg more-args)
      (distribute-function-event frame (lambda () (apply #'apply function arg more-args)))))


;/ Starting frames

; Realizes and displays the frame's UI, then starts the frame's event loop.
; Note that when 'start-frame' is called on modeless, owned frames, it
; will return immediately with a single value of #f
(defmethod start-frame ((frame simple-frame)
                        &key (port (or (frame-port frame) *port*
                                       (and *default-port-class*
                                            (make-instance *default-port-class*)))))
  (when (eq (frame-state frame) :destroyed)
    (error "You cannot start frame ~S because it has been destroyed" frame))
  (unless port (error "No DUIM port specified. Load CLUIM or supply a port."))
  (check-type port port)
  (when (and (frame-port frame) (frame-running-p port frame))
    (error "Frame ~S is already running." frame))
  (let ((*port* port))
    (setf (slot-value frame 'port) port)
    (unless (frame-manager frame)
      (setf (frame-manager frame) (find-frame-manager :port port)))
    (unwind-protect (run-frame port frame)
      (unless (frame-running-p port frame)
        (setf (slot-value frame 'port) nil
              (pointer-capture frame) nil
              (slot-value frame 'input-focus) nil)))))

(defmethod frame-running-p ((port basic-port) (frame basic-frame))
  (and (eq port (frame-port frame)) (frame-mapped-p frame)))

(defmethod run-frame ((port port) (frame simple-frame))
  (port-start-frame port frame))

(defmethod port-start-frame ((port port) (frame simple-frame))
  (let ((framem (frame-manager frame))
        (*current-frame* frame))
    (unless (frame-event-queue frame)
      (setf (frame-event-queue frame) (make-event-queue framem frame)))
    ; Map the frame now if it's not already mapped
    (unless (frame-mapped-p frame) (setf (frame-mapped-p frame) t))
    ; If we are starting an "owned" frame, we need to be careful with
    ; multiple threads -- in an "in thread" event processor, we mustn't
    ; start a new event loop since we already have one.
    (if (frame-needs-event-queue-p framem frame :mode (frame-mode frame))
        (unwind-protect (execute-frame-top-level frame)
          (note-frame-top-level-finished frame))
        ; Modeless, owned frame sharing a thread and event queue!
        ; Just return #f
        nil)))

(defgeneric execute-frame-top-level (frame))
(defmethod execute-frame-top-level ((frame simple-frame))
  (duim-debug-message "Starting up frame ~S" frame)
  (when (frame-thread frame)
    (cerror "Bludgeon ahead, assuming the risk"
            "The thread ~S is already running the top-level function for frame ~S"
            (frame-thread frame) frame))
  (setf (frame-thread frame) (%current-thread))
  (let ((tag (gensym "FRAME-EXIT")))
    (catch tag
      ; Set up the exit function for use by the exit event handler
      (setf (%exit-function frame)
            (lambda (status values success-p)
              (setf (frame-exit-status frame) status
                    (frame-exit-values frame) values
                    (frame-exit-success-p frame) success-p)
              (throw tag (values-list (cons status values)))))
      (duim-debug-message "Starting top level loop for frame ~S" frame)
      ; This will return when a <frame-exited-event> comes in
      (frame-top-level frame))))

;--- Frames really need to have a first-class "command loop" object
;---  - It implements 'read-command', 'do-execute-command', and 'redisplay'
;---  - It has notification protocols to install/deinstall menu bars, etc.
(defmethod frame-top-level ((frame simple-frame))
  ; The "read-eval-print" loop for event-driven applications...
  (let ((top-sheet (%top-level-sheet frame)))
    (loop
      ; Get an event and then handle it.  Note that the user
      ; program is responsible for managing its own redisplay.
      (let* ((event (if top-sheet
                        (read-event top-sheet)
                        (event-queue-pop
                         (or (frame-event-queue frame)
                             (error "Frame ~S has no event queue" frame)))))
             (client (event-client event)))
        (unless (typep event 'pointer-motion-event)
          (duim-debug-message "  Handling event ~S for ~S" event client))
        ; Note that if a <frame-exited-event> comes in, the
        ; event handler for it will exit this loop by calling the
        ; frame.%exit-function thunk
        (handle-event (event-handler client) event)))))

(defgeneric note-frame-top-level-finished (frame))
(defmethod note-frame-top-level-finished ((frame simple-frame))
  (event-queue-clear (frame-command-queue frame))
  (when (%top-level-sheet frame)                ; some hackers do this themselves
    (let ((queue (sheet-event-queue (%top-level-sheet frame))))
      (when queue (event-queue-clear queue))))
  (when (frame-event-queue frame) (event-queue-clear (frame-event-queue frame)))
  (setf (frame-thread frame) nil (%exit-function frame) nil)
  (values))


;/ Stopping frames

(defmethod close-frame ((port port) (frame frame))
  (distribute-event port (make-instance 'frame-exit-event
                                        :frame frame :destroy-frame-p (%exit-destroy-p frame)))
  (let ((top-sheet (top-level-sheet frame)))
    (when top-sheet (generate-trigger-event port top-sheet)))
  (values))

(defmethod exit-frame ((frame frame) &key (destroy-p t))
  (let ((port (or (frame-port frame)
                  (and (frame-mapped-p frame) (port frame)))))
    (when (and port (frame-can-exit-p frame))
      (setf (frame-exit-success-p frame) nil
            (%exit-destroy-p frame) destroy-p)
      ;; CLOSE-FRAME is the native backend hook. Its portable default queues a
      ;; FRAME-EXIT-EVENT; backends that destroy directly use the slots below.
      (setf (slot-value frame 'exit-status) nil)
      (close-frame port frame)))
  (values))

(defmethod exit-frame ((sheet sheet) &key (destroy-p t))
  (let ((frame (sheet-frame sheet)))
    (when frame (exit-frame frame :destroy-p destroy-p))))

; Intended to be specialized by users
(defmethod frame-can-exit-p ((frame frame)) t)

(defmethod handle-event ((frame frame) (event frame-exit-event))
  (when (frame-can-exit-p frame)
    (do-exit-frame (frame-manager frame) frame
                   :destroy-p (event-destroy-frame-p event)
                   :success-p (frame-exit-success-p frame)))
  t)

(defgeneric do-exit-frame
    (framem frame &key status-code destroy-p exit-values success-p))
(defmethod do-exit-frame
    (framem (frame frame) &key status-code (destroy-p t) exit-values (success-p nil))
  (declare (ignore framem))
  ; First get rid of the windows
  (if destroy-p
      ; 'destroy-frame' will arrange to handle a <frame-destroyed-event>...
      (destroy-frame frame)
      (setf (frame-mapped-p frame) nil))
  ; Now we can claim that the frame has exited
  ; Note that we use 'handle-event' instead of 'distribute-event',
  ; because the event loop and event queue may well already be gone
  (handle-event (event-handler frame)
                (make-instance 'frame-exited-event
                               :frame frame :status-code status-code
                               :exit-values exit-values :success-p success-p))
  (values))

(defmethod handle-event ((frame frame) (event frame-exited-event))
  (let ((exit-function (%exit-function frame)))
    (when exit-function
      (setf (%exit-function frame) nil)
      (duim-debug-message "Shutting down event loop for frame ~S" frame)
      (funcall exit-function (event-status-code event)
               (event-exit-values event) (event-success-p event))))
  t)


;/ Portable frame input

(defmethod dispatch-event ((frame simple-frame) (event frame-event))
  (if (frame-event-queue frame)
      (queue-event frame event)
      (handle-event frame event)))

(defmethod dispatch-event ((frame simple-frame) (event event))
  (if (frame-event-queue frame)
      (queue-event frame event)
      (let ((target (or (event-sheet event) (frame-layout frame))))
        (when target
          (check-target frame target)
          (setf (event-sheet event) target)
          (bubble-frame-event frame target event)))))

(defmethod dispatch-event ((frame simple-frame) (event keyboard-event))
  (unless (event-sheet event)
    (let ((focus (frame-input-focus frame)))
      (when (displayed-focus-sheet-p focus) (setf (event-sheet event) focus))))
  (call-next-method))

(defmethod dispatch-event ((frame simple-frame) (event pointer-event))
  (let ((target (or (pointer-capture frame) (event-sheet event)
                    (and (frame-layout frame)
                         (sheet-at-position (frame-layout frame)
                                            (event-x event) (event-y event))))))
    (when target
      (check-target frame target)
      (setf (event-sheet event) target)
      (setf (values (slot-value event 'x) (slot-value event 'y))
            (window-to-sheet target (event-x event) (event-y event)))))
  (call-next-method))

(defmethod handle-event ((frame simple-frame) (event key-press-event))
  (let* ((state (event-modifier-state event))
         (key (or (event-key-name event) (event-character event)))
         (table (frame-command-table frame))
         (gesture (normalize-command-gesture
                   (append (when (logtest +shift-key+ state) '(:shift))
                           (when (logtest +control-key+ state) '(:control))
                           (when (logtest +alt-key+ state) '(:alt))
                           (when (logtest +meta-key+ state) '(:meta))
                           (list key))))
         (command (and table key (find-command-by-accelerator table gesture))))
    (cond ((and command (command-enabled-p command frame))
           (execute-command-type command :server frame :invoker (event-sheet event))
           t)
          (command nil)                ; disabled accelerators are consumed once
          ((and (member key '(:tab :iso-left-tab)) (member state (list 0 +shift-key+)))
           (move-focus frame :backwards
                       (or (eq key :iso-left-tab) (logtest +shift-key+ state)))
           t)
          ((and (member key '(:return :kp-enter) :test #'eq)
                (frame-default-button frame)
                (gadget-enabled-p (frame-default-button frame)))
           (activate-gadget (frame-default-button frame))
           t))))


;/ Pointer documentation

(defgeneric display-pointer-documentation (frame sheet string))
(defmethod display-pointer-documentation ((frame frame) sheet string)
  (let ((framem (or (frame-manager frame)
                    (and (frame-port frame) (find-frame-manager :port (frame-port frame))))))
    (do-display-pointer-documentation framem frame sheet string)))

(defgeneric do-display-pointer-documentation (framem frame sheet string))
(defmethod do-display-pointer-documentation (framem (frame frame) (sheet label) string)
  (declare (ignore framem frame))
  (setf (gadget-label sheet) (or string "")))

(defmethod do-display-pointer-documentation (framem (frame frame) sheet string)
  (let ((sheet (pointer-documentation-sheet framem frame sheet)))
    (when sheet
      (with-sheet-medium (medium sheet)
        (clear-box* medium (sheet-viewport-region sheet))
        (when string
          (draw-text medium string 0 0 :align-x :left :align-y :top)))))
  (values))

; This method allows a frame to redirect the pointer documentation
(defgeneric pointer-documentation-sheet (framem frame sheet))
(defmethod pointer-documentation-sheet (framem (frame frame) sheet)
  (declare (ignore framem frame))
  sheet)

#|
///---*** This all belongs in the presentation layer

define variable *pointer-documentation-interval*
    = max(truncate($internal-time-units-per-second * 0.10), 1);

define variable *last-pointer-documentation-time* = 0;

define variable *last-pointer-documentation-modifier-state* = 0;

define method document-highlighted-presentation
    (frame :: <frame>, sheet :: false-or(<sheet>),
     presentation, input-context, window, x, y) => ()
  let framem = frame-manager(frame) | find-frame-manager();
  display-presentation-documentation
    (framem, frame, sheet, presentation, input-context, window, x, y)
end method document-highlighted-presentation;

define method display-presentation-documentation
    (framem :: <frame-manager>, frame :: <frame>, sheet :: false-or(<sheet>),
     presentation, input-context, window, x, y) => ()
  ignore(input-context, x, y);
  block (return)
    let framem = frame-manager(frame) | find-frame-manager();
    when (pointer-documentation-sheet(framem, frame, sheet))
      // The documentation should never say anything if we're not over a presentation
      unless (presentation)
        display-pointer-documentation(frame, sheet, #f)
      end;
      // Cheap test to not do this work too often
      let old-modifier-state = *last-pointer-documentation-modifier-state*;
      let modifier-state = port-modifier-state(port(window));
      let last-time = *last-pointer-documentation-time*;
      let time = get-internal-real-time();
      *last-pointer-documentation-modifier-state* := modifier-state;
      when (time < last-time + *pointer-documentation-interval*
            & modifier-state = old-modifier-state)
        return(#f)
      end;
      *last-pointer-documentation-time* := time;
      //---*** See frame-manager-display-pointer-documentation
      //---*** See frame-document-highlighted-presentation-1
      //---*** See find-applicable-translators-for-documentation
      do-display-presentation-documentation
        (framem, frame, sheet, presentation, input-context, window, x, y)
    end
  end
end method display-presentation-documentation;
|#
