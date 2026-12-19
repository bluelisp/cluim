;;; Module:    win32-duim
;;; Synopsis:  Win32 basic gadget implementation
;;; Author:    Andy Armstrong, David Gray, Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Some magic Win32 constants

;---*** All of the following should be computed
(defconstant $default-label "" (declare (dylan-type $default-label <byte-string>)))

; The thickness of the nice 3d border we use
(defconstant $gadget-border-thickness 2 (declare (dylan-type $gadget-border-thickness <integer>)))      ; in pixels

(defconstant $default-vertical-spacing 1 (declare (dylan-type $default-vertical-spacing <integer>)))

(defconstant $minimum-visible-characters 25 (declare (dylan-type $minimum-visible-characters <integer>)))
(defconstant $minimum-visible-lines 3 (declare (dylan-type $minimum-visible-lines <integer>)))

(defconstant $push-button-extra-text-width 12 (declare (dylan-type $push-button-extra-text-width <integer>)))
(defconstant $push-button-extra-text-height 4 (declare (dylan-type $push-button-extra-text-height <integer>)))
(defconstant $push-button-extra-icon-width 2 (declare (dylan-type $push-button-extra-icon-width <integer>)))
(defconstant $push-button-extra-icon-height 2 (declare (dylan-type $push-button-extra-icon-height <integer>)))
(defconstant $button-icon-width 16 (declare (dylan-type $button-icon-width <integer>)))

(defconstant $list-box-minimum-visible-lines 3 (declare (dylan-type $list-box-minimum-visible-lines <integer>)))
(defconstant $list-box-default-visible-lines 5 (declare (dylan-type $list-box-default-visible-lines <integer>)))
(defconstant $list-box-extra-height 2 (declare (dylan-type $list-box-extra-height <integer>)))

(defconstant $option-box-maximum-popup-height 200 (declare (dylan-type $option-box-maximum-popup-height <integer>)))
(defconstant $option-box-extra-height 8 (declare (dylan-type $option-box-extra-height <integer>)))

(defconstant $minimum-scroll-shaft-length 50 (declare (dylan-type $minimum-scroll-shaft-length <integer>)))

(defconstant $text-field-extra-width 0 (declare (dylan-type $text-field-extra-width <integer>)))      ; in pixels
(defconstant $text-field-extra-height 8 (declare (dylan-type $text-field-extra-height <integer>)))      ; in pixels

(defconstant $text-editor-extra-width 0 (declare (dylan-type $text-editor-extra-width <integer>)))     ; in pixels
(defconstant $text-editor-extra-height 12 (declare (dylan-type $text-editor-extra-height <integer>)))    ; in pixels


;/ The Win32 backend gadgets protocol

(define-protocol <<win32-gadgets-protocol>>
  function (make-gadget-control
    gadget :: <win32-gadget-mixin> parent :: <hwnd>
     options :: <options-type>
     &key x y width height)
 (=> handle :: <hwnd>)
  function (update-mirror-label
    gadget :: <win32-gadget-mixin> mirror :: <win32-mirror>) (=>)
  function (update-gadget-image
    gadget :: <win32-gadget-mixin> handle :: <hwnd> image :: <image>) (=>))


;/ Win32 gadgets

(defclass <win32-gadget-mixin> (<gadget> <win32-pane-mixin>) () (declare (dylan-modifiers open abstract)))

(define-domain defaulted-gadget-accelerator sealed <win32-frame-manager> , <win32-gadget-mixin>)
(define-domain defaulted-gadget-mnemonic sealed <win32-frame-manager> , <win32-gadget-mixin>)
(define-domain compute-mnemonic-from-label sealed <win32-pane-mixin> , <object>)

; We arrange to map this to DEFAULT_GUI_FONT
(defconstant $win32-default-gadget-text-style (make <text-style>
           :family :|system| :weight :|normal|
           :slant :|roman| :size :|normal|))

(defmethod port-default-text-style
    ((_port <win32-port>) (gadget <win32-gadget-mixin>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (text-style (false-or <text-style>))))
  $win32-default-gadget-text-style)

(defmethod make-sheet-mirror
    ((parent <sheet>) (gadget <win32-gadget-mixin>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror <window-mirror>)))
  (multiple-value-bind (left top right bottom) (sheet-native-edges gadget))
  (let ((parent-handle (window-handle parent))))
  (let ((handle (make-gadget-control
        gadget
         parent-handle
         (gadget-default-options gadget)
         :x left :y top :width (- right left) :height (- bottom top)))))
  (make <window-mirror>
       :sheet gadget :handle handle
       :region (make-bounding-box left top right bottom)))

(defmethod gadget-default-options
    ((gadget <gadget>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (options <options-type>)))
  (%logior $ws-child $ws-clipsiblings
          (cond ((gadget-enabled? gadget) 0) (t $ws-disabled))))

(defmethod gadget-default-options
    ((gadget <scrolling-gadget-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (options <options-type>)))
  (%logior (next-method)
          (cond ((gadget-scrolling-vertically? gadget) $ws-vscroll) (t 0))
          (cond ((gadget-scrolling-horizontally? gadget) $ws-hscroll) (t 0))))

(defmethod gadget-extended-options
    ((gadget <gadget>) &key) (declare (dylan-modifiers sealed)) (declare (dylan-results (options <options-type>)))
  0)

(defmethod gadget-extended-options
    ((gadget <bordered-gadget-mixin>) &key (default-border? t)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (options <options-type>)))
  (let ((has-border? (dylan-select border-type (gadget)
        nil => default-border?
        :|none| => nil
        otherwise => t))))
  (%logior (next-method)
          (cond (has-border? $ws-ex-clientedge) (t 0))))

(defmethod make-sheet-mirror-from-resource
    ((parent <sheet>) (gadget <win32-gadget-mixin>) (resource-id <resource-id>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror <window-mirror>)))
  (let ((_port (port gadget))))
  ; If for some reason the parent is not a dialog resource,
  ; we have to make sure that lookup can handle it
  ;--- Update Win32-Resources library
  (let ((resource (lookup-control (%mirror-resource (sheet-mirror parent)) resource-id))) (declare (dylan-type resource <window-resource>)))
  (let ((handle (getdlgitem (window-handle parent) resource-id))) (declare (dylan-type handle <hwnd>)))
  (check-result "GetDlgItem" handle)
  (multiple-value-bind (x y) (window-position resource))
  (multiple-value-bind (width height) (window-size resource))
  (multiple-value-bind (x y) (win32-dialog-units->pixels _port x y))
  (multiple-value-bind (width height) (win32-dialog-units->pixels _port width height))
  (duim-debug-message "Gadget geometry %= from resource: %d x %d at %d, %d"
                     gadget width height x y)
  (initialize-sheet-geometry gadget x y width height)
  (initialize-sheet-from-resource gadget handle)
  (multiple-value-bind (left top right bottom) (sheet-native-edges gadget))
  (make <window-mirror>
       :sheet gadget :handle handle
       :resource resource
       :region (make-bounding-box left top right bottom)))

(defmethod update-gadget-font
    ((gadget <win32-gadget-mixin>) (mirror <window-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((handle (window-handle mirror))))
  (let ((_port (port gadget))))
  (let ((text-style (get-default-text-style _port gadget))))
  (let ((font (text-style-mapping _port text-style))))
  (sendmessage handle
              $wm-setfont
              (pointer-address (%font-handle font))
              0))

(defmethod note-mirror-created
    ((gadget <win32-gadget-mixin>) (mirror <window-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (let ((documentation (gadget-documentation gadget))))
  (and documentation (register-tooltip-for-sheet gadget documentation))
  (update-gadget-font gadget mirror))

; Update the tool tip when the gadget documentation changes
(defmethod gadget-documentation-setter
    (documentation (gadget <win32-gadget-mixin>)) (declare (dylan-results (documentation (false-or <string>))))
  (unregister-tooltip-for-sheet gadget)
  (next-method)
  (and documentation (register-tooltip-for-sheet gadget documentation))
  documentation)


(defmethod defaulted-gadget-label
    ((gadget <gadget>)) (declare (dylan-modifiers sealed)) (declare (dylan-results label))
  (or (gadget-label gadget) $default-label))

(defmethod note-gadget-label-changed
    ((gadget <win32-gadget-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (let ((mirror (sheet-direct-mirror gadget))))
  (and mirror (update-mirror-label gadget mirror)))

(defmethod get-window-text
    ((handle <hwnd>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (text <string>)))
  (let ((length (sendmessage handle $wm-gettextlength 0 0))))
  (cond ((equal length 0)
    "")
  (t
    (let ((buffer-size (+ length 1))))
    (with-stack-structure buffer :: <c-string> :size buffer-size
      (let ((actual-length (getwindowtext handle buffer buffer-size))))
      (when (equal actual-length 0) (ensure-no-error "GetWindowText"))
      (as <byte-string> buffer)))))

(defmethod update-mirror-label
    ((gadget <win32-gadget-mixin>) (mirror <window-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((handle (window-handle mirror))))
  (multiple-value-bind (text image mnemonic index) (text-or-image-from-gadget-label gadget))
  (when text
    (check-result "SetWindowText" (setwindowtext handle text)))
  (when image
    (update-gadget-image gadget handle image)))

(defmethod note-gadget-enabled
    (client (gadget <win32-gadget-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore client)
  (next-method)
  (let ((handle (window-handle gadget))))
  (and handle (enablewindow handle t)))

(defmethod note-gadget-disabled
    (client (gadget <win32-gadget-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore client)
  (next-method)
  (let ((handle (window-handle gadget))))
  (and handle (enablewindow handle nil)))

(defmethod activate-win32-gadget
    ((gadget <action-gadget>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (activated? <boolean>)))
  (when (gadget-activate-callback gadget)
    (distribute-activate-callback gadget)
    t))

(defmethod activate-win32-gadget
    ((gadget <text-field>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (activated? <boolean>)))
  (handle-text-gadget-changed gadget)
  (next-method))


;/ Gadget id handling

(defmethod gadget->id
    ((gadget <gadget>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (id <integer>)))
  (let ((top-mirror (top-level-mirror gadget :error? t))))
  (block return
    (when top-mirror
      (loop for g keyed-by id in top-mirror . %resource-id-table do
        (when (eq gadget g)
          (return id))))
    (error "Failed to find id for gadget %=" gadget)))

(defmethod gadget->id-setter
    ((id <integer>) (gadget <gadget>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (id <integer>)))
  (let ((top-mirror (top-level-mirror gadget :error? t))))
  (setf (aref (%resource-id-table top-mirror) id) gadget)
  id)

(defmethod id->gadget
    ((sheet <sheet>) (id <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (gadget (false-or <gadget>))))
  (let ((top-mirror (top-level-mirror sheet))))
  (and top-mirror (element (%resource-id-table top-mirror) id :default nil)))

;---*** How do we avoid clashing with all resource ids currently
;---*** chosen by the user?  Maybe we just advertise which ids we
;---*** reserve for DUIM's use.
(defmethod ensure-gadget-id
    ((gadget <gadget>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (id <integer>)))
  (let ((resource-id (sheet-resource-id gadget))))
  (let ((id (dylan-select resource-id by instance?
        <integer> => resource-id
        otherwise => (generate-next-gadget-id gadget)))))
  (register-gadget-id gadget id))

(defmethod generate-next-gadget-id
    ((gadget <gadget>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (id <integer>)))
  (let ((top-mirror (top-level-mirror gadget :error? t))))
  (let ((id (%next-resource-id top-mirror))))
  (register-gadget-id gadget id))

(defmethod register-gadget-id
    ((gadget <gadget>) (id <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (id <integer>)))
  (let ((top-mirror (top-level-mirror gadget :error? t))))
  (setf (aref (%resource-id-table top-mirror) id) gadget)
  (setf (%next-resource-id top-mirror) (+ id 1))
  id)


;/ Exit, cancel, default button, etc.

(defmethod handle-command-for-id
    ((sheet <sheet>) (id <integer>)) (declare (dylan-results (handled? <boolean>)))
  (let ((frame (sheet-frame sheet))))
  (dylan-select id
    $idok =>
      (duim-debug-message "Handling command IDOK for %=" sheet)
      (activate-default-button frame)
    $idcancel =>
      (duim-debug-message "Handling command IDCANCEL for %=" sheet)
      (handle-cancel frame)
    otherwise =>
      (let ((gadget (id->gadget sheet id))))
      (cond (gadget
        (when (and (sheet-mapped? gadget) (gadget-enabled? gadget))
          (handle-gadget-activation gadget)))
      (t
        (handle-id-activation frame id)))))

(defmethod handle-gadget-activation
    ((gadget <gadget>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (handled? <boolean>)))
  (duim-debug-message "Ignoring activation command for gadget %=" gadget)
  nil)

; This handles IDOK commands for more than just buttons...
(defmethod activate-default-button
    ((frame <frame>)) (declare (dylan-results (activated? <boolean>)))
  (let ((gadget (win32-sheet-with-focus))))
  (duim-debug-message "  Handling IDOK: focus currently %=" gadget)
  (let ((activated? (and (and (instance? gadget <action-gadget>)
                   (gadget-enabled? gadget))
                   (activate-win32-gadget gadget)))))
  ; If we didn't activate the gadget, try to activate the default button
  (unless activated?
    (let ((button (frame-default-button frame))))
    ; Don't activate an upmapped or disabled default button...
    (when (and (and button (sheet-mapped? button)) (gadget-enabled? button))
      (handle-gadget-activation button))))

(defun win32-sheet-with-focus
    () (declare (dylan-results (sheet (false-or <sheet>))))
  (let ((handle (getfocus))))
  (let ((sheet (handle-sheet handle))))
  (cond ((instance? sheet <win32-subgadget-mixin>)
    (subgadget-owner sheet))
  (t
    sheet)))


(defun handle-cancel
    ((frame <frame>)) (declare (dylan-results (handled? <boolean>)))
  (let ((gadget (win32-sheet-with-focus))))
  (duim-debug-message "  Handling IDCANCEL: focus currently %=" gadget)
  (cond ((and (instance? gadget <gadget>) (cancel-gadget gadget))
    t)
  (t
    (cancel-frame frame))))

(defmethod cancel-frame
    ((frame <frame>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (handled? <boolean>)))
  ;---*** We should handle ESCAPE as canceling popups by default,
  ;---*** for example in combo boxes.
  nil)

(defmethod cancel-gadget
    ((gadget <gadget>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (handled? <boolean>)))
  nil)


;---*** What do we do about setting the color and font of a gadget?


;/ "Subgadgets"

; This is the class of gadgets that are created by Windows as a
; child of a gadget.  For example, a combo box has a child text field
; that we need to model, but that we don't create ourselves.
(defclass <win32-subgadget-mixin> (<win32-gadget-mixin>) ((dylan-slot
  sealed constant slot subgadget-owner :: <gadget> ,
    :required-init-keyword :owner)) (declare (dylan-modifiers abstract)))

(defmethod initialize
    ((gadget <win32-subgadget-mixin>) &key handle) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (let ((mirror (make <window-mirror>
           :sheet gadget :handle handle
           :region (make-bounding-box 0 0 100 100)))))
  (note-mirror-created gadget mirror))

;--- Slight hack to allow people to find the frame etc. of this gadget
(defmethod top-level-sheet
    ((gadget <win32-subgadget-mixin>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (sheet (false-or <top-level-sheet>))))
  (top-level-sheet (subgadget-owner gadget)))

(defmethod update-gadget-font
    ((gadget <win32-subgadget-mixin>) (mirror <window-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (funcall ;--- Use the font for the owner
  update-gadget-font (subgadget-owner gadget) mirror))

(defmethod gadget-documentation
    ((gadget <win32-subgadget-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results documentation))
  (gadget-documentation (subgadget-owner gadget)))


;/ Subclassed windows gadgets

;/ This is the class of gadgets that need to see the control's events
;/ in order to grab some of them. For example, our text-field code
;/ needs to see the return key press to do the value changed callback.

(defclass <win32-subclassed-gadget-mixin> (<win32-gadget-mixin>) ((dylan-slot
  sealed slot %old-wndproc :: <wndproc>)) (declare (dylan-modifiers abstract)))

; This function gets the first crack at WM_xxx messages...
(defgeneric handle-control-message
    ((gadget <win32-subclassed-gadget-mixin>) (message <message-type>)
     (wparam <wparam-type>) (lparam <lparam-type>)) (declare (dylan-modifiers open)))
 (=> handled? :: <boolean>)

(defmethod subclassed-window-callback-function
    ((handle <hwnd>)          (; window handle
     message <message-type>) (; type of message
     wparam <wparam-type>)  (; additional information
     lparam <lparam-type>)) (declare (dylan-modifiers sealed))  (declare ; additional information
  (dylan-results (result <lresult-type>)))
  (let ((gadget (handle-sheet handle))))
  (assert (instance? gadget <win32-subclassed-gadget-mixin>)
         "Can't find sheet for subclassed mirror -- this can't happen!")
  (cond ((handle-control-message gadget message wparam lparam)
    0)
  (t
    (default-subclassed-window-callback gadget handle message wparam lparam))))

(defmethod default-subclassed-window-callback
    ((gadget <win32-subclassed-gadget-mixin>)
     (handle <hwnd>)          (; window handle
     message <message-type>) (; type of message
     wparam <wparam-type>)  (; additional information
     lparam <lparam-type>)) (declare (dylan-modifiers sealed inline))  (declare ; additional information
  (dylan-results (result <lresult-type>)))
  (callwindowproc (%old-wndproc gadget) handle message wparam lparam))

(define-callback subclassedwndproc :: <wndproc> = subclassed-window-callback-function)

(defmethod note-mirror-created
    ((gadget <win32-subclassed-gadget-mixin>) (mirror <window-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (let ((handle (window-handle mirror))))
  (let ((old-wndproc (setwindowlong handle $gwl-wndproc (pointer-address subclassedwndproc)))))
  (setf (%old-wndproc gadget) (make <wndproc> :address old-wndproc)))


;/ Layout gadget mixins

; This is the class of gadgets that also behave as a layout of any
; children that they have.  In order to make tabbing between gadgets
; work, we make all of the mirrors as siblings parented into the main
; window, by specifying 'mirror-accepts-children?: #f'.
(defclass <win32-layout-gadget-mixin> (<win32-gadget-mixin>) ())

(defmethod initialize
    ((gadget <win32-layout-gadget-mixin>) &key) (declare (dylan-results))
  (next-method)
  (setf (sheet-mirror-accepts-children? gadget) nil))


;/ Labels

(defclass <win32-label>
    (<win32-gadget-mixin>
     <label>
     <leaf-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <win32-frame-manager>) (class (eql <label>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <win32-label> nil))

(define-domain make sealed singleton (<win32-label>))
(define-domain initialize sealed <win32-label>)

(defmethod make-gadget-control
    ((gadget <win32-label>) (parent <hwnd>) (options <options-type>)
     &key x y width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handle <hwnd>)))
  (cond ((and (multi-line-label? gadget) (instance? (gadget-label gadget) <string>))
    (let ((handle (createwindowex (gadget-extended-options gadget)
                       "EDIT"
                       (convert-to-windows-newlines (gadget-label gadget))
                       (funcall ; Neither a group nor a tabstop be...
                       %logior options $es-multiline $es-readonly)
                       x y width height
                       parent
                       $null-hmenu
                       (application-instance-handle)
                       $null-void))) (declare (dylan-type handle <hwnd>)))
    (check-result "CreateWindowEx (EDIT)" handle)
    handle)
  (t
    (multiple-value-bind (text image mnemonic index) (text-or-image-from-gadget-label gadget))
    (let ((image-style (dylan-select image by instance?
          <win32-bitmap> => $ss-bitmap
          <win32-icon> => $ss-icon
          otherwise => $ss-leftnowordwrap))))
    (let ((label (make-win32-mnemonic-label text mnemonic index nil))))
    (let ((handle (createwindowex (gadget-extended-options gadget)
                       "STATIC"
                       label
                       (%logior options image-style)
                       x y width height
                       parent
                       $null-hmenu
                       (application-instance-handle)
                       $null-void))) (declare (dylan-type handle <hwnd>)))
    (unless (equal label $null-string) (destroy label))
    (check-result "CreateWindowEx (STATIC)" handle)
    (when image
      (update-gadget-image gadget handle image))
    handle)))

(defmethod update-gadget-image
    ((gadget <win32-label>) (handle <hwnd>) (image <win32-bitmap>)) (declare (dylan-results))
  (funcall ;---*** Apparently if this control is in a dialog box, we should be using
  ;---*** SendDlgItemMessage instead of SendMessage.
  sendmessage handle $stm-setimage $image-bitmap
              (pointer-address (image-handle image))))

(defmethod update-gadget-image
    ((gadget <win32-label>) (handle <hwnd>) (image <win32-icon>)) (declare (dylan-results))
  (funcall ;---*** Apparently if this control is in a dialog box, we should be using
  ;---*** SendDlgItemMessage instead of SendMessage.
  sendmessage handle $stm-setimage $image-icon
              (pointer-address (image-handle image))))

(defmethod do-compose-space
    ((gadget <win32-label>) &key width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (space-req <space-requirement>)))
  (ignore width height)
  (cond ((and (multi-line-label? gadget) (instance? (gadget-label gadget) <string>))
    (multiple-value-bind (width height) (gadget-label-size gadget :do-newlines? t))
    (make <space-requirement>
         :width (+ width $text-editor-extra-width)
         :height (+ height $text-editor-extra-height)))
  (t
    (multiple-value-bind (width height) (gadget-label-size gadget))
    (make <space-requirement>
         :width width :height height))))


;/ Separators

(defclass <win32-separator>
    (<separator>
     <drawing-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <win32-frame-manager>) (class (eql <separator>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <win32-separator> nil))

(define-domain make sealed singleton (<win32-separator>))
(define-domain initialize sealed <win32-separator>)

(defmethod do-compose-space
    ((pane <win32-separator>) &key width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (space-requirement <space-requirement>)))
  (dylan-select gadget-orientation (pane)
    :|horizontal| =>
      (make <space-requirement>
           :min-width 1 :width (or width 1) :max-width $fill
           :height 2)
    :|vertical| =>
      (make <space-requirement>
           :width 2
           :min-height 1 :height (or height 1) :max-height $fill)))

(defmethod handle-repaint
    ((pane <win32-separator>) (medium <win32-medium>) (region <region>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore region)       ; not worth checking
  (multiple-value-bind (left top right bottom) (box-edges pane))
  (draw-separator pane medium (gadget-orientation pane) left top right bottom))

;--- Is there no Windows defined way to do this?
(defmethod draw-separator
    ((sheet <sheet>) (medium <win32-medium>)
     (orientation <gadget-orientation>)
     (left <integer>) (top <integer>)
     (right <integer>) (bottom <integer>) &key (type <border-type> nil)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (cond ((eq type :|raised|)
    (draw-border sheet medium type left top right bottom))
  (t
    (let ((highlight-color (native-color->color (getsyscolor $color-3dhighlight) medium))))
    (let ((shadow-color (native-color->color (getsyscolor $color-3dshadow) medium))))
    (dylan-select orientation
      :|horizontal| =>
        (let ((bottom (+ top 1))))
        (with-drawing-options medium :brush shadow-color
          (draw-line medium left top right top))
        (with-drawing-options medium :brush highlight-color
          (draw-line medium left bottom right bottom)
          (draw-line medium right top right bottom))
      :|vertical| =>
        (let ((right (+ left 1))))
        (with-drawing-options medium :brush shadow-color
          (draw-line medium left top left bottom))
        (with-drawing-options medium :brush highlight-color
          (draw-line medium right top right bottom)
          (draw-line medium left bottom right bottom))))))


;/ Text gadgets

;/ Note that some of the methods below are on written on <text-gadget>
;/ so that <win32-combo-box> gets to use them
;--- This probably means we need another class to get text field and combo boxes!

(defclass <win32-text-gadget-mixin>
    (<win32-gadget-mixin>
     <text-field>) ((dylan-slot
  sealed slot %changed? :: <boolean> = nil) (dylan-slot
  sealed constant slot %current-selection :: <simple-text-range>
    = make (<text-range> , :start -1 , :end -1))) (declare (dylan-modifiers abstract)))

(define-domain gadget-text sealed <win32-text-gadget-mixin>)
(define-domain gadget-text-setter sealed <string> , <win32-text-gadget-mixin>)
(define-domain gadget-text-buffer sealed <win32-text-gadget-mixin>)
(define-domain gadget-text-buffer-setter sealed <string> , <win32-text-gadget-mixin>)

(defmethod make-gadget-control
    ((gadget <win32-text-gadget-mixin>)
     (parent <hwnd>)
     (options <options-type>)
     &key x y width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handle <hwnd>)))
  ; 'gadget-text-buffer' gets initialized from the 'text:' init keyword,
  ; so it needs to be converted to the internal representation
  (let ((text (gadget-convert-to-windows-newlines gadget (gadget-text-buffer gadget)))))
  (setf (gadget-text-buffer gadget) text)
  (let ((handle (createwindowex (gadget-extended-options gadget)
                     "EDIT"
                     text
                     (win32-text-gadget-options gadget options)
                     x y width height
                     parent
                     $null-hmenu
                     (application-instance-handle)
                     $null-void))) (declare (dylan-type handle <hwnd>)))
  (check-result "CreateWindowEx (EDIT)" handle)
  handle)

;---*** We could add $DS-LOCALEDIT to make the text buffer ourselves
(defmethod win32-text-gadget-options
    ((gadget <win32-text-gadget-mixin>) (options <options-type>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (gadget-options <options-type>)))
  (%logior options
          (cond ((sheet-tab-stop? gadget) (%logior $ws-group $ws-tabstop)) (t 0))
          (cond ((gadget-read-only? gadget) $es-readonly) (t 0))))

(defmethod note-mirror-created
    ((gadget <win32-text-gadget-mixin>) (mirror <window-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (setf (funcall ; Set the initial text selection
  text-selection gadget) (%current-selection gadget)))

(defmethod gadget-convert-to-windows-newlines
    ((gadget <text-gadget>) (string <byte-string>))
 (declare (dylan-results (string <byte-string>)))
  string)

(defmethod gadget-convert-from-windows-newlines
    ((gadget <text-gadget>) (string <byte-string>))
 (declare (dylan-results (string <byte-string>)))
  string)

(defmethod note-gadget-text-changed
    ((gadget <win32-text-gadget-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (let ((mirror (sheet-direct-mirror gadget))))
  (and mirror (update-gadget-text gadget mirror)))

; Updates the Windows text field from the DUIM gadget
(defmethod update-gadget-text
    ((gadget <text-gadget>) (mirror <window-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  ;---*** Use our own buffer to avoid needless consing in 'get-window-text'
  (let ((handle (window-handle mirror))))
  (let ((old-text (get-window-text handle))))
  (let ((new-text (gadget-text-buffer gadget))))
  (when (not (equal old-text new-text))
    (unless (setwindowtext handle new-text)
      (let ((message (format-to-string "Failed to change gadget text for %= to '%s'"
                           gadget new-text))))
      (report-error message))))

(defmethod handle-command
    ((gadget <win32-text-gadget-mixin>) (mirror <window-mirror>)
     (id <integer>) (event <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (ignore mirror id)
  (dylan-select event
    $en-change => (handle-text-gadget-changing gadget)
    $en-killfocus => (handle-text-gadget-changed gadget)
    otherwise => (next-method)))

(defmethod handle-text-gadget-changing
    ((gadget <text-gadget>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (handled? <boolean>)))
  ;---*** Use our own buffer to avoid needless consing in 'get-window-text'
  (let ((handle (window-handle gadget))))
  (let ((text (get-window-text handle))))
  (unless (equal text (gadget-text-buffer gadget))
    (setf (%changed? gadget) t)
    (distribute-text-changing-callback gadget text))
  t)

(defmethod handle-text-gadget-changed
    ((gadget <text-gadget>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (handled? <boolean>)))
  ;---*** Use our own buffer to avoid needless consing in 'get-window-text'
  (when (%changed? gadget)
    (let ((handle (window-handle gadget))))
    (let ((text (get-window-text handle))))
    (distribute-text-changed-callback gadget text)
    (setf (%changed? gadget) nil))
  t)

(defmethod text-caret-position
    ((gadget <win32-text-gadget-mixin>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (position (false-or <integer>))))
  (let ((handle (window-handle gadget))))
  (when handle
    (let ((position (sendmessage handle $em-getsel 0 0))))
    (let ((_end (hiword position))))
    _end))

(defmethod text-caret-position-setter
    ((position (false-or <integer>)) (gadget <win32-text-gadget-mixin>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (position (false-or <integer>))))
  (let ((handle (window-handle gadget))))
  (when (and handle position)
    (funcall ;--- What if position is too large?
    sendmessage handle $em-setsel position position)
    (sendmessage handle $em-scrollcaret 0 0))
  position)

;---*** What about 'selected-text-setter'?
(defmethod selected-text
    ((gadget <win32-text-gadget-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (string (false-or <string>))))
  (let ((selection nil)))
  (let ((handle (window-handle gadget))))
  (when handle
    ;--- This should use the extended form of EM_GETSEL to handle large text fields
    (let ((position (sendmessage handle $em-getsel 0 0))))
    (let ((_start (loword position))))
    (let ((_end (hiword position))))
    (let ((_size (- _end _start))))
    (when (> _size 0)
      (let ((buffer-size (+ (sendmessage handle $wm-gettextlength 0 0) 1))))
      (with-stack-structure buffer :: <c-string> :size buffer-size
        (let ((actual-length (getwindowtext handle buffer buffer-size))))
        (when (equal actual-length 0) (ensure-no-error "GetWindowText"))
        (let ((string (make <byte-string> :size _size))) (declare (dylan-type string <byte-string>)))
        (without-bounds-checks
          (loop for i :: <integer> from _start below _end ,
               j :: <integer> from 0 do
            (setf (aref string j) (aref buffer i))))
        (setf selection string))))
  selection)

(defmethod text-selection
    ((gadget <win32-text-gadget-mixin>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (range (type-union <text-range> (one-of nil)))))
  (let ((handle (window-handle gadget))))
  (when handle
    ;--- This should use the extended form of EM_GETSEL to handle large text fields
    (let ((current (%current-selection gadget))))
    (let ((position (sendmessage handle $em-getsel 0 0))))
    (let ((_start (loword position))))
    (let ((_end (hiword position))))
    (setf (text-range-start current) _start)
    (setf (text-range-end current) _end)
    (cond ((equal _start _end) nil) (t current))))

(defmethod text-selection-setter
    ((range (type-union <text-range> (one-of t nil))) (gadget <win32-text-gadget-mixin>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (range (type-union <text-range> (one-of t nil)))))
  (let ((handle (window-handle gadget))))
  (let ((current (%current-selection gadget))))
  (multiple-value-bind (_start _end) (dylan-select range
        t =>                   (funcall ; select all
          values 0 -1)
        nil =>                   (funcall ; select none
          values -1 -1)
        otherwise =>
          (values (text-range-start range) (text-range-end range))))
  (setf (text-range-start current) _start)
  (setf (text-range-end current) _end)
  (when handle
    (sendmessage handle $em-setsel _start _end)
    (sendmessage handle $em-scrollcaret 0 0))
  range)

;---*** Still need to implement 'text-field-modified?' and setter


;/ Win32 text field implementation class

; The superclass of <win32-text-field> and <win32-password-field>.
; We use subclassing so that we can catch the 'return' key when it
; is pressed, so that we can then send an activate callback.
(defclass <win32-text-field-mixin>
    (<win32-subclassed-gadget-mixin>
     <win32-text-gadget-mixin>) () (declare (dylan-modifiers abstract)))

(defmethod do-compose-space
    ((gadget <win32-text-field-mixin>) &key width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (space-req <space-requirement>)))
  (let ((_port (port gadget))))
  (let ((text-style (get-default-text-style _port gadget))))
  ;---*** How should we really calculate the min width/height?
  (let ((min-width (+ (* $minimum-visible-characters (font-width text-style _port))
                     $text-field-extra-width))))
  (let ((max-width $fill)))
  (let ((min-height (+ (font-height text-style _port)
                     $text-field-extra-height))))
  (let ((max-height (cond ((instance? gadget <text-editor>) $fill) (t min-height)))))
  (let ((width (constrain-size (or width min-width) min-width max-width))))
  (let ((height (constrain-size (or height min-height) min-height max-height))))
  (make <space-requirement>
       :width width :min-width min-width :max-width max-width
       :height height :min-height min-height :max-height max-height))

(defmethod handle-control-message
    ((gadget <win32-text-field-mixin>) (message <message-type>)
     (wparam <wparam-type>) (lparam <lparam-type>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (maybe-handle-keyboard-interrupt gadget message wparam)
  #|
  //--- This gets done by 'handle-button-activation' via an IDOK command
  when (message = $WM-CHAR)
    // If we got a Return in a text field, generate a text-changed callback,
    // then continue processing the control message
    let char   = as(<character>, wParam);
    let keysym = standard-char->keysym(char);
    when (keysym == #"return")
      handle-text-gadget-changed(gadget)
    end
  end;
  |#
  nil)


;/ Text fields

(defclass <win32-text-field>
    (<win32-text-field-mixin>
     <text-field>
     <leaf-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <win32-frame-manager>) (class (eql <text-field>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <win32-text-field> nil))

(define-domain make sealed singleton (<win32-text-field>))
(define-domain initialize sealed <win32-text-field>)

(defmethod win32-text-gadget-options
    ((gadget <win32-text-field>) (options <options-type>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (gadget-options <options-type>)))
  (%logior $es-autohscroll (next-method)))


;/ Password fields

(defclass <win32-password-field>
    (<win32-text-field-mixin>
     <password-field>
     <leaf-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <win32-frame-manager>) (class (eql <password-field>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <win32-password-field> nil))

(define-domain make sealed singleton (<win32-password-field>))
(define-domain initialize sealed <win32-password-field>)

(defmethod win32-text-gadget-options
    ((gadget <win32-password-field>) (options <options-type>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (gadget-options <options-type>)))
  (%logior $es-password $es-autohscroll (next-method)))


;/ Text editors

(defclass <win32-text-editor>
    (<win32-text-gadget-mixin>
     <text-editor>
     <leaf-pane>) ((dylan-slot
  sealed slot %text :: false-or (<byte-string>) = nil)) (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <win32-frame-manager>) (class (eql <text-editor>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <win32-text-editor> nil))

(define-domain make sealed singleton (<win32-text-editor>))
(define-domain initialize sealed <win32-text-editor>)

(defmethod win32-text-gadget-options
    ((gadget <win32-text-editor>) (options <options-type>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (gadget-options <options-type>)))
  (%logior $es-multiline $es-wantreturn (next-method)))

(defmethod gadget-text
    ((gadget <win32-text-editor>)) (declare (dylan-results (text <string>)))
  (or (%text gadget)
  (progn
      (let ((text (gadget-convert-from-windows-newlines gadget (gadget-text-buffer gadget)))))
      (setf (%text gadget) text)
      text)))

(defmethod gadget-text-setter
    ((text <string>) (gadget <win32-text-editor>) &key (do-callback? nil))
 (declare (dylan-results (text <string>)))
  (setf (gadget-text-buffer gadget) (gadget-convert-to-windows-newlines gadget text))
  (when do-callback?
    (execute-value-changed-callback gadget (gadget-client gadget) (gadget-id gadget)))
  (note-gadget-text-changed gadget)
  (note-gadget-value-changed gadget)
  text)

(defmethod gadget-text-buffer-setter
    ((text <string>) (gadget <win32-text-editor>))
 (declare (dylan-results (text <string>)))
  (setf (%text gadget) nil)
  (next-method))

(defmethod gadget-convert-to-windows-newlines
    ((gadget <win32-text-editor>) (string <byte-string>))
 (declare (dylan-results (string <byte-string>)))
  (convert-to-windows-newlines string))

(defmethod gadget-convert-from-windows-newlines
    ((gadget <win32-text-editor>) (string <byte-string>))
 (declare (dylan-results (string <byte-string>)))
  (convert-from-windows-newlines string))

(defmethod do-compose-space
    ((gadget <win32-text-editor>) &key width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (space-req <space-requirement>)))
  (let ((_port (port gadget))))
  (let ((text-style (get-default-text-style _port gadget))))
  (let ((nlines (gadget-lines gadget))))
  (let ((ncols (gadget-columns gadget))))
  (let ((line-height (font-height text-style _port))))
  (let ((char-width (font-width text-style _port))))
  (let ((vsp $default-vertical-spacing)))
  (let ((hscroll-height (cond ((gadget-scrolling-horizontally? gadget) (getsystemmetrics $sm-cyhscroll))
      (t 0)))))
  (let ((vscroll-width (cond ((gadget-scrolling-vertically? gadget) (getsystemmetrics $sm-cxvscroll))
      (t 0)))))
  (when (and nlines (not height))
    (setf height (+ (+ (+ (* nlines line-height) (* (- nlines 1) vsp)) hscroll-height)
                (* $gadget-border-thickness 5))))
  (when (and ncols (not width))
    (setf width (+ (+ (* ncols char-width) vscroll-width)
                (* $gadget-border-thickness 4))))
  ;---*** How should we really calculate the min width/height?
  (let ((min-width (+ (+ (* $minimum-visible-characters (font-width text-style _port))
                     $text-editor-extra-width) vscroll-width))))
  (let ((max-width $fill)))
  (let ((min-height (+ (+ (+ (* $minimum-visible-lines line-height) (* (- $minimum-visible-lines 1) vsp))
                     $text-editor-extra-height) hscroll-height))))
  (let ((max-height $fill)))
  (let ((width (constrain-size (or width min-width) min-width max-width))))
  (let ((height (constrain-size (or height min-height) min-height max-height))))
  (make <space-requirement>
       :width width :min-width min-width :max-width max-width
       :height height :min-height min-height :max-height max-height))


;/ Buttons

(defclass <win32-button-mixin>
    (<win32-subclassed-gadget-mixin>
     <value-gadget>) ((dylan-slot
  sealed slot sheet-ignore-focus-change? :: <boolean> = nil)) (declare (dylan-modifiers abstract)))

; See WIG pg.388 for the description of this rule
(defmethod button-box-spacing
    ((framem <win32-frame-manager>) (box <button-box>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (spacing <integer>)))
  (dylan-select gadget-orientation (box)
    :|horizontal| => (win32-dialog-x-pixels framem 3)
    :|vertical| => (win32-dialog-y-pixels framem 3)))

(defmethod text-or-image-from-gadget-label
    ((gadget <gadget>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (text (false-or <string>)) (image (false-or <image>))
     (mnemonic (false-or <mnemonic>)) (index (false-or <integer>))))
  (let ((label (defaulted-gadget-label gadget))))
  (multiple-value-bind (label mnemonic index) (compute-mnemonic-from-label gadget label))
  (let ((mnemonic (and mnemonic (as-uppercase (gesture-character mnemonic))))))
  (dylan-select label by instance?
    <string> =>
      (values label nil mnemonic index)
    <win32-bitmap> , <win32-icon> =>
      (values (cond (mnemonic (as <string> (vector mnemonic))) (t ""))
             label mnemonic index)
    <image> =>
      (funcall ;---*** Decode the image and return an <HBITMAP>
      values "<image>" nil mnemonic index)))

(defconstant $mnemonic-escape #\&)

; Create a new label given a string label and a mnemonic
; Clients are responsible for destroying the C string when done
;--- This only works on <byte-string> since <C-string> is effectively a byte string...
(defmethod make-win32-mnemonic-label
    ((label <byte-string>) (mnemonic (false-or <mnemonic>))
     (index (false-or <integer>)) (new-index (false-or <integer>))
     &key (postfix <byte-string> "")) (declare (dylan-modifiers sealed))
 (declare (dylan-results (new-label <c-string>)))
  (let ((new-index (dylan-case
        new-index => new-index
        index => nil
        mnemonic => (position label (gesture-character mnemonic))
        otherwise => nil))) (declare (dylan-type new-index (false-or <integer>))))
  (dylan-case
    new-index =>
      (let ((label-size (size label))))
      (let ((postfix-size (size postfix))))
      (let ((new-label (make <c-string> :size (+ (+ 1 label-size) postfix-size)))))
      (without-bounds-checks
        (loop for i :: <integer> from 0 below new-index do
          (setf (aref new-label i) (aref label i)))
        (setf (aref new-label new-index) $mnemonic-escape)
        (let ((j (+ new-index 1))) (declare (dylan-type j <integer>)))
        (loop for i :: <integer> from new-index below label-size do
          (setf (aref new-label j) (aref label i))
          (setf j (+ j 1)))
        (loop for i :: <integer> from 0 below postfix-size do
          (setf (aref new-label j) (aref postfix i))
          (setf j (+ j 1))))
      new-label
    postfix =>
      (as <c-string> (concatenate-as <byte-string> label postfix))
    otherwise =>
      (as <c-string> label)))

(defmethod make-gadget-control
    ((gadget <win32-button-mixin>) (parent <hwnd>)
     (options <options-type>)
     &key x y width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handle <hwnd>)))
  (let ((selection-mode (gadget-selection-mode gadget))))
  (let ((button-style (dylan-select selection-mode
        :|none| =>
          (dylan-case
            (gadget-default? gadget) => $bs-defpushbutton
            otherwise => $bs-pushbutton)
        :|single| =>
          (%logior $bs-radiobutton
                  (cond ((push-button-like? gadget) $bs-pushlike) (t 0)))
        :|multiple| =>
          (%logior $bs-checkbox
                  (cond ((push-button-like? gadget) $bs-pushlike) (t 0)))))))
  (let ((group-style (dylan-case
        (or (not (sheet-tab-stop? gadget)) (button-in-tool-bar? gadget)) =>
          0
        (button-first-in-group? gadget) =>
          (%logior $ws-group $ws-tabstop)
        (not (eq selection-mode :|single|)) =>
          $ws-tabstop
        otherwise =>
          0))))
  (multiple-value-bind (text image mnemonic index) (text-or-image-from-gadget-label gadget))
  (let ((image-style (dylan-select image by instance?
        <win32-bitmap> => $bs-bitmap
        <win32-icon> => $bs-icon
        otherwise => 0))))
  ; If this button is the child of a tool bar, make sure that
  ; it won't hang on to the input focus
  (when (button-in-tool-bar? gadget)
    (setf (sheet-accepts-focus? gadget) nil))
  ; Generate an id for buttons with accelerators, but note that
  ; we don't bind it because we don't actually need it.
  ;--- Will 'defaulted-gadget-accelerator' be too expensive?
  (when (defaulted-gadget-accelerator (frame-manager gadget) gadget)
    (ensure-gadget-id gadget))
  (let ((label (make-win32-mnemonic-label text mnemonic index nil))))
  (let ((handle (createwindowex (gadget-extended-options gadget)
                     "BUTTON"
                     label
                     (%logior options
                             button-style group-style image-style)
                     x y width height
                     parent
                     $null-hmenu
                     (application-instance-handle)
                     $null-void))) (declare (dylan-type handle <hwnd>)))
  (unless (equal label $null-string) (destroy label))
  (check-result "CreateWindowEx (BUTTON)" handle)
  (when image
    (update-gadget-image gadget handle image))
  handle)

(defmethod update-gadget-image
    ((gadget <win32-button-mixin>) (handle <hwnd>) (image <win32-bitmap>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (funcall ;---*** Apparently if this control is in a dialog box, we should be using
  ;---*** SendDlgItemMessage instead of SendMessage.
  sendmessage handle $bm-setimage $image-bitmap
              (pointer-address (image-handle image))))

(defmethod update-gadget-image
    ((gadget <win32-button-mixin>) (handle <hwnd>) (image <win32-icon>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (funcall ;---*** Apparently if this control is in a dialog box, we should be using
  ;---*** SendDlgItemMessage instead of SendMessage.
  sendmessage handle $bm-setimage $image-icon
              (pointer-address (image-handle image))))

(defmethod update-button-selection
    ((gadget <win32-button-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((handle (window-handle gadget))))
  (when handle
    (let ((selected? (gadget-value gadget))))
    (sendmessage handle $bm-setcheck
                (cond (selected? $true) (t $false))
                0)))

(defmethod note-mirror-created
    ((gadget <win32-button-mixin>) (mirror <window-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  ; If this is the last in a group of buttons, lower all of the buttons
  ; in order so that Windows sees them all as a single tab group.
  ; Then lower all of their non-device parents below the whole group
  ; so that the buttons all appear on top of their parents.
  (let ((box (button-gadget-box gadget))))
  (duim-debug-message "Button box for %=: %=" gadget box)
  (when (instance? box <button-box>)
    (let ((buttons (gadget-box-buttons box))))
    (when (eq gadget (last buttons))
      (let ((_port (port gadget))))
      (loop for button :: <win32-button-mixin> in buttons do
        (let ((mirror (sheet-direct-mirror button))))
        (lower-mirror _port button mirror))
      (loop for button :: <win32-button-mixin> in buttons do
        (lower-non-device-parents _port button))))
  (update-button-selection gadget))

(defmethod note-gadget-value-changed
    ((gadget <win32-button-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (update-button-selection gadget))

(defmethod handle-command
    ((gadget <win32-button-mixin>) (mirror <window-mirror>)
     (id <integer>) (event <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (ignore mirror id)
  (dylan-select event
    $bn-clicked => (handle-gadget-activation gadget)    ; double-click?: #f
    $bn-dblclk => (handle-button-gadget-click gadget :double-click? t)
    otherwise => (next-method)))

(defmethod handle-control-message
    ((pane <win32-button-mixin>) (message <message-type>)
     (wparam <wparam-type>) (lparam <lparam-type>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (maybe-handle-keyboard-interrupt pane message wparam)
  ; This rigamarole is so that the code for automatically switching
  ; the focus out of toolbar buttons doesn't occur while the button
  ; is processing. Without this code, the focus is removed more often
  ; than not before the button up, in which case Windows thinks that
  ; the button up was received outside the button, so the operation
  ; is cancelled.
  (dylan-select message
    $wm-lbuttondown , $wm-lbuttondblclk =>
      (unless (sheet-accepts-focus? pane)
        (setf (sheet-ignore-focus-change? pane) t))
      nil
    $wm-lbuttonup =>
      (setf (sheet-ignore-focus-change? pane) nil)
      nil
    otherwise =>
      nil))

(defmethod handle-gadget-activation
    ((gadget <win32-button-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (handled? <boolean>)))
  (handle-button-gadget-click gadget :double-click? nil))

(defmethod initialize-sheet-from-resource
    ((gadget <win32-button-mixin>) (handle <hwnd>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (setf (gadget-label gadget) (get-window-text handle))
  (unless (instance? gadget <push-button>)
    (let ((check (sendmessage handle $bm-getcheck 0 0))))
    (let ((selected? (equal check $bst-checked))))
    (setf (gadget-value gadget) selected?)))


;/ Push buttons

(defclass <win32-push-button>
    (<win32-button-mixin>
     <push-button>
     <leaf-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <win32-frame-manager>) (class (eql <push-button>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <win32-push-button> nil))

(define-domain make sealed singleton (<win32-push-button>))
(define-domain initialize sealed <win32-push-button>)

(defmethod do-compose-space
    ((gadget <win32-push-button>) &key width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (space-req <space-requirement>)))
  (compose-space-for-push-button gadget :width width :height height))

(defmethod compose-space-for-push-button
    ((gadget <win32-button-mixin>) &key width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (space-req <space-requirement>)))
  (multiple-value-bind (width height) (gadget-label-size gadget))
  (multiple-value-bind (extra-width extra-height) (dylan-select gadget-label (gadget) by instance?
        <image> =>
          (values $push-button-extra-icon-width $push-button-extra-icon-height)
        otherwise =>
          (values $push-button-extra-text-width $push-button-extra-text-height)))
  (let ((border*2 (* $gadget-border-thickness 2))))
  (make <space-requirement>
       :width (+ (+ width border*2) extra-width)
       :height (+ (+ height border*2) extra-height)))

(defmethod gadget-default?-setter
    ((default? <boolean>) (gadget <win32-push-button>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (default? <boolean>)))
  (next-method)
  (let ((mirror (sheet-direct-mirror gadget))))
  (when mirror
    (let ((handle (window-handle mirror))))
    (sendmessage handle $bm-setstyle
                (cond (default? $bs-defpushbutton) (t $bs-pushbutton))
                $true))
  default?)


;/ Radio buttons

(defclass <win32-radio-button>
    (<win32-button-mixin>
     <radio-button>
     <leaf-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <win32-frame-manager>) (class (eql <radio-button>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <win32-radio-button> nil))

(define-domain make sealed singleton (<win32-radio-button>))
(define-domain initialize sealed <win32-radio-button>)

(defmethod do-compose-space
    ((gadget <win32-radio-button>) &key width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (space-req <space-requirement>)))
  (cond ((push-button-like? gadget)
    (compose-space-for-push-button gadget :width width :height height))
  (t
    (multiple-value-bind (width height) (gadget-label-size gadget))
    (let ((border*2 (* $gadget-border-thickness 2))))
    (make <space-requirement>
         :width (+ (+ width border*2) $button-icon-width)
         :height height))))


;/ Check buttons

(defclass <win32-check-button>
    (<win32-button-mixin>
     <check-button>
     <leaf-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <win32-frame-manager>) (class (eql <check-button>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <win32-check-button> nil))

(define-domain make sealed singleton (<win32-check-button>))
(define-domain initialize sealed <win32-check-button>)

(defmethod do-compose-space
    ((gadget <win32-check-button>) &key width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (space-req <space-requirement>)))
  (cond ((push-button-like? gadget)
    (compose-space-for-push-button gadget :width width :height height))
  (t
    (multiple-value-bind (width height) (gadget-label-size gadget))
    (let ((border*2 (* $gadget-border-thickness 2))))
    (make <space-requirement>
         :width (+ (+ width border*2) $button-icon-width)
         :height height))))


;/ Group boxes

; Can you believe that these are a class of button in Windows? :-)
(defclass <win32-group-box>
    (<win32-layout-gadget-mixin>
     <group-box>
     <basic-sheet>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <win32-frame-manager>) (class (eql <group-box>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <win32-group-box> nil))

(define-domain make sealed singleton (<win32-group-box>))
(define-domain initialize sealed <win32-group-box>)

(defmethod make-gadget-control
    ((gadget <win32-group-box>) (parent <hwnd>) (options <options-type>)
     &key x y width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handle <hwnd>)))
  (multiple-value-bind (text image mnemonic index) (text-or-image-from-gadget-label gadget))
  (ignore image)
  (let ((label (make-win32-mnemonic-label text mnemonic index nil))))
  (let ((handle (createwindowex (gadget-extended-options gadget :default-border? nil)
                     "BUTTON"
                     label
                     (%logior options $bs-groupbox)
                     x y width height
                     parent
                     $null-hmenu
                     (application-instance-handle)
                     $null-void))) (declare (dylan-type handle <hwnd>)))
  (unless (equal label $null-string) (destroy label))
  (check-result "CreateWindowEx (group box)" handle)
  handle)

(defmethod note-mirror-created
    ((gadget <win32-group-box>) (mirror <window-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (funcall ; Make sure that group-boxes are always last in the Z-order
  lower-mirror (port gadget) gadget mirror))

(defun group-box-border
    ((gadget <group-box>)) (declare (dylan-results (border <integer>)))
  (let ((framem (frame-manager gadget))))
  (+ (win32-dialog-x-pixels framem 4) $gadget-border-thickness))

(defmethod group-box-extra-size
    ((gadget <group-box>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (extra-width <integer>) (extra-height <integer>)
     (min-width <integer>)))
  (multiple-value-bind (width height) (gadget-label-size gadget))
  (let ((border*2 (* (group-box-border gadget) 2))))
  (values border*2 (+ border*2 height) (+ (+ width border*2) 14)))

(defmethod group-box-child-offset
    ((gadget <group-box>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (x <integer>) (y <integer>)))
  (let ((border (group-box-border gadget))))
  (multiple-value-bind (width height) (gadget-label-size gadget))
  (ignore width)
  (values border (- (+ border height) $gadget-border-thickness)))

(defmethod do-compose-space
    ((gadget <win32-group-box>) &key width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (space-req <space-requirement>)))
  (multiple-value-bind (extra-width extra-height min-width) (group-box-extra-size gadget))
  (let ((child (sheet-child gadget))))
  (cond (child
    (let ((space-req (compose-space child
                      :width (and width (- width extra-width))
                      :height (and height (- height extra-height))))))
    (multiple-value-bind (w w- w+ h h- h+) (space-requirement-components child space-req))
    (make <space-requirement>
         :width (max (+ w extra-width) min-width)
         :min-width (max (+ w- extra-width) min-width)
         :max-width (max (+ w+ extra-width) min-width)
         :height (+ h extra-height)
         :min-height (+ h- extra-height)
         :max-height (+ h+ extra-height)))
  (t
    (make <space-requirement>
         :width min-width :min-width min-width :max-width $fill
         :height extra-height :min-height extra-height :max-height $fill))))

(defmethod do-allocate-space
    ((gadget <win32-group-box>) (width <integer>) (height <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((child (sheet-child gadget))))
  (multiple-value-bind (left top) (group-box-child-offset gadget))
  (multiple-value-bind (extra-width extra-height) (group-box-extra-size gadget))
  (let ((right (- (+ left width) extra-width))))
  (let ((bottom (- (+ top height) extra-height))))
  (when child
    (set-sheet-edges child left top right bottom)))


;/ Scroll bars

(defclass <win32-scroll-bar>
    (<win32-gadget-mixin>
     <scroll-bar>
     <leaf-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <win32-frame-manager>) (class (eql <scroll-bar>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <win32-scroll-bar> nil))

(define-domain make sealed singleton (<win32-scroll-bar>))
(define-domain initialize sealed <win32-scroll-bar>)

(define-domain gadget-value sealed <win32-scroll-bar>)
(define-domain gadget-value-range sealed <win32-scroll-bar>)
(define-domain gadget-slug-size sealed <win32-scroll-bar>)
(define-domain scroll-to-position sealed <win32-scroll-bar> , <object>)
(define-domain scroll-up-page sealed <win32-scroll-bar>)
(define-domain scroll-down-page sealed <win32-scroll-bar>)
(define-domain scroll-up-line sealed <win32-scroll-bar>)
(define-domain scroll-down-line sealed <win32-scroll-bar>)

(defmethod make-gadget-control
    ((gadget <win32-scroll-bar>) (parent <hwnd>) (options <options-type>)
     &key x y width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handle <hwnd>)))
  (let ((handle (createwindowex (gadget-extended-options gadget)
                     "SCROLLBAR"
                     ""
                     (%logior options
                             (dylan-select gadget-orientation (gadget)
                               :|horizontal| => $sbs-horz
                               :|vertical| => $sbs-vert))
                     x y width height
                     parent
                     $null-hmenu
                     (application-instance-handle)
                     $null-void))) (declare (dylan-type handle <hwnd>)))
  (check-result "CreateWindowEx (SCROLLBAR)" handle)
  handle)

(defmethod note-mirror-created
    ((gadget <win32-scroll-bar>) (mirror <window-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (update-scroll-bar-mirror gadget))

(defmethod do-compose-space
    ((gadget <win32-scroll-bar>) &key width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (space-requirement <space-requirement>)))
  (dylan-select gadget-orientation (gadget)
    :|horizontal| =>
      (let ((arrow-width (getsystemmetrics $sm-cxhscroll))))
      (let ((min-width (+ (* arrow-width 2) $minimum-scroll-shaft-length))))
      (let ((min-height (getsystemmetrics $sm-cyhscroll))))
      (let ((width (constrain-size (or width min-width) min-width $fill))))
      (make <space-requirement>
           :width width :height min-height
           :min-width min-width :min-height min-height
           :max-width $fill :max-height min-height)
    :|vertical| =>
      (let ((arrow-height (getsystemmetrics $sm-cyvscroll))))
      (let ((min-width (getsystemmetrics $sm-cxvscroll))))
      (let ((min-height (+ (* arrow-height 2) $minimum-scroll-shaft-length))))
      (let ((height (constrain-size (or height min-height) min-height $fill))))
      (make <space-requirement>
           :width min-width :height height
           :min-width min-width :min-height min-height
           :max-width min-width :max-height $fill)))


(defmethod note-gadget-slug-size-changed
    ((gadget <win32-scroll-bar>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (update-scroll-bar-mirror gadget))

(defmethod note-gadget-value-changed
    ((gadget <win32-scroll-bar>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (update-scroll-bar-mirror gadget))

(defmethod note-gadget-value-range-changed
    ((gadget <win32-scroll-bar>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (update-scroll-bar-mirror gadget))

(defmethod note-scroll-bar-changed
    ((gadget <win32-scroll-bar>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (update-scroll-bar-mirror gadget))

(defmethod update-scroll-bar-mirror
    ((gadget <win32-scroll-bar>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((handle (window-handle gadget))) (declare (dylan-type handle (false-or <hwnd>))))
  (when handle
    (multiple-value-bind (pos size min max) (scroll-bar-adjusted-contents gadget))
    (with-stack-structure scroll-info :: <lpcscrollinfo>
      (setf (cbsize-value scroll-info) (safe-size-of <scrollinfo>))
      (setf (fmask-value scroll-info) $sif-all)
      (setf (nmin-value scroll-info) min)
      (setf (nmax-value scroll-info) max)
      (setf (npage-value scroll-info) size)
      (setf (npos-value scroll-info) pos)
      (setscrollinfo handle $sb-ctl scroll-info t))))

(defmethod scroll-bar-adjusted-contents
    ((gadget <win32-scroll-bar>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (position <integer>) (slug-size <integer>)
     (min <integer>) (max <integer>)))
  (let ((value (gadget-value gadget))))
  (let ((scroll-range (gadget-value-range gadget))))
  (let ((first-value (aref scroll-range 0))))
  (let ((range-increment (cond ((<= (size scroll-range) 1) 1) (t (- (aref scroll-range 1) first-value))))))
  (let ((slug-pos (floor/ (- value first-value) range-increment))))
  (let ((slug-size (floor/ (gadget-slug-size gadget) range-increment))))
  (let ((min 0)))
  (let ((max (size scroll-range))))
  (when (and (equal slug-pos 0) (equal slug-size (- max min)))
    (setf ; If the slug is supposed to be 100% full, ensure that it really happens
    ;--- We could just lose the scroll bar altogether in this case!
    slug-size (+ slug-size 1)))
  (values slug-pos slug-size min max))


(defmethod handle-scrolling
    ((gadget <win32-scroll-bar>)
     (scroll-code <integer>) (position <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (block return
    ; Windows uses different name for horizontal and vertical scrolling,
    ; but luckily the left/top and right/bottom names have the same values,
    ; so this code works for both.
    (let ((value-range (gadget-value-range gadget))))
    (dylan-select scroll-code
      $sb-thumbtrack =>
        ;--- Was: 'distribute-value-changing-callback(gadget, value-range[position])'
        (multiple-value-bind (min-pos max-pos) (values 0 (- (size value-range) 1)))
        (when (and (>= position min-pos) (<= position max-pos))
          (scroll-to-position gadget (aref value-range position)))
      $sb-thumbposition =>
        (multiple-value-bind (min-pos max-pos) (values 0 (- (size value-range) 1)))
        (when (and (>= position min-pos) (<= position max-pos))
          (scroll-to-position gadget (aref value-range position)))
      $sb-pageup =>                     (funcall ; and $SB-PAGELEFT
        scroll-up-page gadget)
      $sb-pagedown =>                   (funcall ; and $SB-PAGERIGHT
        scroll-down-page gadget)
      $sb-lineup =>                     (funcall ; and $SB-LINELEFT
        scroll-up-line gadget)
      $sb-linedown =>                   (funcall ; and $SB-LINERIGHT
        scroll-down-line gadget)
      $sb-bottom =>                     (funcall ; and $SB-RIGHT
        scroll-to-position gadget :|bottom|)
      $sb-top =>                        (funcall ; and $SB-LEFT
        scroll-to-position gadget :|top|)
      $sb-endscroll =>
        (funcall ;--- We don't seem to need this one... should we worry about that?
        return nil)
      otherwise =>
        (return nil))
    t))


;/ General collection gadget handling

(defclass <win32-collection-gadget-mixin>
    (<collection-gadget> <win32-gadget-mixin>) ())

(define-domain gadget-selection-mode sealed <win32-collection-gadget-mixin>)
(define-domain gadget-items sealed <win32-collection-gadget-mixin>)
(define-domain gadget-items-setter sealed <sequence> , <win32-collection-gadget-mixin>)
(define-domain gadget-selection sealed <win32-collection-gadget-mixin>)
(define-domain gadget-selection-setter sealed <sequence> , <win32-collection-gadget-mixin>)

(defmethod update-gadget-items
    ((gadget <win32-collection-gadget-mixin>)
     (reset-message <integer>)
     (add-message <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((handle (window-handle gadget))))
  (when handle
    (sendmessage handle reset-message 0 0)
    (loop for item in gadget-items (gadget) do
      (let ((label (collection-gadget-item-label gadget item))))
      (with-c-string (equal c-string label)
        (sendmessage handle add-message 0 (pointer-address c-string))))))

(defmethod set-single-selection-gadget-selection
    ((gadget <win32-collection-gadget-mixin>) (message <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((handle (window-handle gadget))))
  (when handle
    (let ((selection (gadget-selection gadget))))
    (sendmessage handle message
                (cond ((empty? selection) -1) (t (aref selection 0)))
                0)))


;/ List boxes

(defclass <win32-list-box>
    (<win32-collection-gadget-mixin>
     <list-box>
     <leaf-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <win32-frame-manager>) (class (eql <list-box>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <win32-list-box> nil))

(define-domain make sealed singleton (<win32-list-box>))
(define-domain initialize sealed <win32-list-box>)

(defmethod make-gadget-control
    ((gadget <win32-list-box>) (parent <hwnd>) (options <options-type>)
     &key x y width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handle <hwnd>)))
  (let ((selection-mode (gadget-selection-mode gadget))))
  (let ((handle (createwindowex (gadget-extended-options gadget)
                     "LISTBOX"
                     ""
                     (%logior options
                             (cond ((sheet-tab-stop? gadget) (%logior $ws-group $ws-tabstop)) (t 0))
                             $lbs-disablenoscroll $lbs-notify
                             (dylan-select selection-mode
                               :|none| => 0 ;--- Is this right?
                               :|single| => 0
                               :|multiple| => $lbs-extendedsel))
                     x y width height
                     parent
                     $null-hmenu
                     (application-instance-handle)
                     $null-void))) (declare (dylan-type handle <hwnd>)))
  (check-result "CreateWindowEx (LISTBOX)" handle)
  handle)

(defmethod gadget-default-options
    ((gadget <win32-list-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (options <options-type>)))
  (funcall ;--- Horizontal scroll bars just don't seem to work in list boxes
  %logand (next-method) (%lognot $ws-hscroll)))

(defmethod do-compose-space
    ((pane <win32-list-box>) &key width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (space-req <space-requirement>)))
  (compose-space-for-list-box pane
                             :width width :height height
                             :default-lines $list-box-default-visible-lines
                             :minimum-lines $list-box-minimum-visible-lines
                             :extra-height $list-box-extra-height))

;--- Are the heuristics here reasonable?
(defmethod compose-space-for-list-box
    ((pane <win32-gadget-mixin>)
     &key width height
          (extra-height $list-box-extra-height)
          (default-lines $list-box-default-visible-lines)
          (minimum-lines $list-box-minimum-visible-lines)
          (extra-lines 0)
          (icon-height 0)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (space-req <space-requirement>)))
  (let ((_port (port pane))))
  (let ((text-style (get-default-text-style _port pane))))
  (let ((line-height (max (font-height text-style _port) icon-height))))
  (let ((char-width (font-width text-style _port))))
  (let ((vsp $default-vertical-spacing)))
  (let ((nlines (gadget-lines pane))))
  (let ((thickness*2 (* $gadget-border-thickness 2))))
  (let ((min-width (+ (* $minimum-visible-characters char-width) thickness*2))))
  (let ((max-width $fill)))
  (local (local-method lines->height ((nlines <integer>)) (declare (dylan-results (height <integer>)))
          (+ (+ (+ (* nlines line-height) (* (- nlines 1) vsp)) thickness*2) extra-height)))
  ;---*** This all needs to take into account the size of the scrollbars
  (dylan-select gadget-scroll-bars (pane)
    nil , :|none| , :|horizontal| =>
      ; If there are no vertical scroll bars, make the gadget just tall
      ; enough to hold all the items
      (let ((nlines (or nlines (size (gadget-items pane))))))
      (let ((best-width min-width)))      ;--- compute this from the labels
      (let ((best-height (lines->height (+ nlines extra-lines)))))
      (let ((min-height best-height)))
      (let ((max-height $fill)))
      (let ((width (constrain-size (or width best-width) min-width max-width))))
      (let ((height (constrain-size (or height best-height) min-height max-height))))
      (make <space-requirement>
           :width width :height height
           :min-width min-width :min-height min-height
           :max-width max-width :max-height max-height)
    otherwise =>
      ; If there is a vertical scroll bar, use the requested height
      (let ((nlines (or nlines default-lines))))
      (let ((min-lines minimum-lines)))
      (let ((min-height (lines->height min-lines))))
      (let ((max-height $fill)))
      (let ((best-width min-width)))      ;--- compute this from the labels
      (let ((best-height (lines->height (+ nlines extra-lines)))))
      (let ((width (constrain-size (or width best-width) min-width max-width))))
      (let ((height (constrain-size (or height best-height) min-height max-height))))
      (make <space-requirement>
           :width width :height height
           :min-width min-width :min-height min-height
           :max-width max-width :max-height max-height)))

(defmethod note-mirror-created
    ((gadget <win32-list-box>) (mirror <window-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (note-gadget-items-changed gadget)
  (update-gadget-selection gadget))

(defmethod note-gadget-items-changed
    ((gadget <win32-list-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (update-gadget-items gadget $lb-resetcontent $lb-addstring)
  ;--- The following now gets done in the front-end
  #| update-gadget-selection(gadget) |#
)

(defmethod update-gadget-selection
    ((gadget <win32-list-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (dylan-select gadget-selection-mode (gadget)
    :|none| =>
      nil
    :|single| =>
      (set-single-selection-gadget-selection gadget $lb-setcursel)
    :|multiple| =>
      ; Get the indices of the items currently selected in the <list-box>.
      (let ((handle (window-handle gadget))))
      (when handle
        (let ((n-items (size (gadget-items gadget)))) (declare (dylan-type n-items <integer>)))
        (with-stack-structure selections :: <c-unsigned-int*> :element-count n-items
          (let ((n-selected (sendmessage handle $lb-getselitems
                          n-items
                          (pointer-address selections)))) (declare (dylan-type n-selected <integer>)))
          (let ((old-selection (make <simple-vector> :size n-selected))) (declare (dylan-type old-selection <simple-object-vector>)))
          (loop for i :: <integer> from 0 below n-selected do
            (setf (aref old-selection i) (pointer-value selections :index i)))
          ; At this point, n-selected and old-selection reflect the current state
          ; of the Windows gadget.  Now what we want to do is update the Windows
          ; gadget to reflect the state of 'gadget-selection', but avoid flickering
          (let ((new-selection (gadget-selection gadget))))
          (loop for i :: <integer> from 0 below n-items do
            (let ((old-state (member? i old-selection))))
            (let ((new-state (member? i new-selection))))
            (when (not (eq old-state new-state))
              (sendmessage handle $lb-setsel (cond (new-state 1) (t 0)) i)))))))

(defmethod note-gadget-value-changed
    ((gadget <win32-list-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (update-gadget-selection gadget))

(defmethod handle-selection-changed
    ((gadget <win32-list-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (handled? <boolean>)))
  (let ((handle (window-handle gadget))))
  (dylan-select gadget-selection-mode (gadget)
    :|none| =>
      nil
    :|single| =>
      (let ((selection (sendmessage handle $lb-getcursel 0 0))))
      (distribute-selection-changed-callback
        gadget
         (cond ((equal selection $lb-err) (vector)) (t (vector selection))))
    :|multiple| =>
      (let ((n-items (size (gadget-items gadget)))) (declare (dylan-type n-items <integer>)))
      (with-stack-structure selections :: <c-unsigned-int*> :element-count n-items
        (let ((n-selected (sendmessage handle $lb-getselitems
                        n-items
                        (pointer-address selections)))) (declare (dylan-type n-selected <integer>)))
        (let ((selection (make <simple-vector> :size n-selected))) (declare (dylan-type selection <simple-object-vector>)))
        (loop for i :: <integer> from 0 below n-selected do
          (setf (aref selection i) (pointer-value selections :index i)))
        (distribute-selection-changed-callback gadget selection)))
  t)

(defmethod handle-command
    ((gadget <win32-list-box>) (mirror <window-mirror>)
     (id <integer>) (event <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (ignore mirror id)
  (dylan-select event
    $lbn-selchange , $lbn-selcancel =>
      (handle-selection-changed gadget)
    $lbn-dblclk =>
      (activate-win32-gadget gadget)
      t
    otherwise =>
      (next-method)))


;/ Option boxes

(defclass <win32-option-box>
    (<win32-collection-gadget-mixin>
     <option-box>
     <leaf-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <win32-frame-manager>) (class (eql <option-box>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <win32-option-box> nil))

(define-domain make sealed singleton (<win32-option-box>))
(define-domain initialize sealed <win32-option-box>)

(defmethod make-gadget-control
    ((gadget <win32-option-box>) (parent <hwnd>) (options <options-type>)
     &key x y width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handle <hwnd>)))
  (let ((handle (createwindowex (gadget-extended-options gadget)
                     "COMBOBOX"
                     ""
                     (%logior options
                             (cond ((sheet-tab-stop? gadget) (%logior $ws-group $ws-tabstop)) (t 0))
                             $cbs-dropdownlist)
                     x y width height
                     parent
                     $null-hmenu
                     (application-instance-handle)
                     $null-void))) (declare (dylan-type handle <hwnd>)))
  (check-result "CreateWindowEx (OPTIONBOX)" handle)
  handle)

(defmethod do-compose-space
    ((gadget <win32-option-box>) &key width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (space-req <space-requirement>)))
  (ignore height)
  (let ((_port (port gadget))))
  (let ((text-style (get-default-text-style _port gadget))))
  (let ((min-width (* $minimum-visible-characters (font-width text-style _port)))))
  (let ((width (constrain-size (or width min-width) min-width $fill))))
  ;---*** How should we really calculate the constant below?
  (let ((height (+ (font-height text-style _port) $option-box-extra-height))))
  (make <space-requirement>
       :width (max width min-width) :min-width min-width :max-width $fill
       :height height))

; Windows option boxes take their size to mean their visible size plus
; the size of their pull-down.  Hence we make the DUIM size always be
; the size of the visible size, but make sure we set the size that
; Windows expects when we set the mirror's size.
(defmethod set-mirror-edges
    ((_port <win32-port>) (gadget <win32-option-box>) (mirror <window-mirror>)
     (left <integer>) (top <integer>)
     (right <integer>) (bottom <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((height (win32-option-box-height gadget))))
  (next-method _port gadget mirror
              left top right (+ top height)))

(defmethod win32-option-box-height
    ((gadget <win32-option-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (height <integer>)))
  (let ((_port (port gadget))))
  (let ((text-style (get-default-text-style _port gadget))))
  (let ((n-items (size (gadget-items gadget)))) (declare (dylan-type n-items <integer>)))
  (let ((line-height (font-height text-style _port))))
  (let ((vsp $default-vertical-spacing)))
  (let ((nlines (max n-items 1))))
  (+ (+ (+ ;---*** How can we compute this for real?
  line-height $option-box-extra-height) 4)
    (min $option-box-maximum-popup-height
          (+ (* nlines line-height) (* (- nlines 1) vsp)))))

(defmethod note-gadget-items-changed
    ((gadget <win32-option-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (let ((mirror (sheet-direct-mirror gadget))))
  (when mirror
    (update-gadget-items gadget $cb-resetcontent $cb-addstring)
    ;--- The following now gets done in the front-end
    #| update-gadget-selection(gadget); |#
    // Call 'set-mirror-edges' to make sure that the drop-down menu
    // is the correct size.
    (let ((_port (port gadget))))
    (multiple-value-bind (left top right bottom) (mirror-edges _port gadget mirror))
    (set-mirror-edges _port gadget mirror left top right bottom)))

(defmethod update-gadget-selection
    ((gadget <win32-option-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (set-single-selection-gadget-selection gadget $cb-setcursel))

(defmethod note-gadget-value-changed
    ((gadget <win32-option-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (update-gadget-selection gadget))

(defmethod note-mirror-created
    ((gadget <win32-option-box>) (mirror <window-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (note-gadget-items-changed gadget)
  (update-gadget-selection gadget))

(defmethod handle-selection-changed
    ((gadget <win32-option-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (handled? <boolean>)))
  (let ((handle (window-handle gadget))))
  (let ((selection (sendmessage handle $cb-getcursel 0 0))))
  (unless (equal selection $cb-err)
    (distribute-selection-changed-callback gadget (vector selection))
    t))

(defmethod handle-command
    ((gadget <win32-option-box>) (mirror <window-mirror>)
     (id <integer>) (event <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (ignore mirror id)
  (dylan-select event
    $cbn-selendok =>
      (handle-selection-changed gadget)
    otherwise =>
      (next-method)))

(defmethod cancel-gadget
    ((gadget <win32-option-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (handled? <boolean>)))
  (let ((handle (window-handle gadget))))
  (when (and handle (equal (sendmessage handle $cb-getdroppedstate 0 0) $true))
    (sendmessage handle $cb-showdropdown $false 0)
    t))


;/ Combo boxes

(defclass <win32-combo-box>
    (<win32-collection-gadget-mixin>
     <combo-box>
     <leaf-pane>) ((dylan-slot
  sealed slot %changed? :: <boolean> = nil) (dylan-slot
  sealed slot %text-field :: false-or (<win32-text-field>) = nil)) (declare (dylan-modifiers sealed)))

;--- If <win32-combo-box> was a <text-field>, we would not need this
(defmethod activate-win32-gadget
    ((gadget <combo-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (activated? <boolean>)))
  (handle-text-gadget-changed gadget)
  (next-method))

(define-domain make sealed singleton (<win32-combo-box>))
(define-domain initialize sealed <win32-combo-box>)

(defclass <win32-combo-box-text-field>
    (<win32-subgadget-mixin>
     <win32-text-field>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <win32-frame-manager>) (class (eql <combo-box>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <win32-combo-box> nil))

(define-domain make sealed singleton (<win32-combo-box-text-field>))
(define-domain initialize sealed <win32-combo-box-text-field>)

(defmethod make-gadget-control
    ((gadget <win32-combo-box>) (parent <hwnd>) (options <options-type>)
     &key x y width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handle <hwnd>)))
  (let ((handle (createwindowex (gadget-extended-options gadget)
                     "COMBOBOX"
                     ""
                     (%logior options
                             (cond ((sheet-tab-stop? gadget) (%logior $ws-group $ws-tabstop)) (t 0))
                             $cbs-dropdown $cbs-autohscroll)
                     x y width height
                     parent
                     $null-hmenu
                     (application-instance-handle)
                     $null-void))) (declare (dylan-type handle <hwnd>)))
  (check-result "CreateWindowEx (COMBOBOX)" handle)
  (subclass-combo-box-text-field gadget handle)
  handle)

; This is a bizarre hack to subclass the text field which is
; a child of the combo box.
(defun subclass-combo-box-text-field
    ((gadget <win32-combo-box>) (handle <hwnd>)) (declare (dylan-results))
  (let ((edit-control (getwindow handle $gw-child))))
  (check-result "Finding the combo box's edit control" edit-control)
  ; This is odd, but making this gadget actually does all the work
  ; to mirror and attach everything correctly.
  (let ((text-field (make <win32-combo-box-text-field>
                        :owner gadget :handle edit-control))))
  (setf (%text-field gadget) text-field))

(defmethod do-compose-space
    ((gadget <win32-combo-box>) &key width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (space-req <space-requirement>)))
  (ignore height)
  (let ((_port (port gadget))))
  (let ((text-style (get-default-text-style _port gadget))))
  (let ((min-width (* $minimum-visible-characters (font-width text-style _port)))))
  (let ((width (constrain-size (or width min-width) min-width $fill))))
  ;---*** How should we really calculate the constant below?
  (let ((height (+ (font-height text-style _port) $option-box-extra-height))))
  (make <space-requirement>
       :width (max width min-width) :min-width min-width :max-width $fill
       :height height))

; Windows combo boxes take their size to mean their visible size plus
; the size of their pull-down. Hence we make the DUIM size always be
; the size of the visible size, but make sure we set the size that
; Windows expects when we set the mirror's size.
(defmethod set-mirror-edges
    ((_port <win32-port>) (gadget <win32-combo-box>) (mirror <window-mirror>)
     (left <integer>) (top <integer>)
     (right <integer>) (bottom <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((height (win32-combo-box-height gadget))))
  (next-method _port gadget mirror
              left top right (+ top height)))

(defmethod win32-combo-box-height
    ((gadget <win32-combo-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (height <integer>)))
  (let ((_port (port gadget))))
  (let ((text-style (get-default-text-style _port gadget))))
  (let ((n-items (size (gadget-items gadget)))) (declare (dylan-type n-items <integer>)))
  (let ((line-height (font-height text-style _port))))
  (let ((vsp $default-vertical-spacing)))
  (let ((nlines (max n-items 1))))
  (+ (+ (+ ;---*** How can we compute this for real?
  line-height $option-box-extra-height) 4)
    (min $option-box-maximum-popup-height
          (+ (* nlines line-height) (* (- nlines 1) vsp)))))

(defmethod note-gadget-items-changed
    ((gadget <win32-combo-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (let ((mirror (sheet-direct-mirror gadget))))
  (when mirror
    (update-gadget-items gadget $cb-resetcontent $cb-addstring)
    (update-gadget-text gadget mirror)
    ; Call 'set-mirror-edges' to make sure that the drop-down menu
    ; is the correct size.
    (let ((_port (port gadget))))
    (multiple-value-bind (left top right bottom) (mirror-edges _port gadget mirror))
    (set-mirror-edges _port gadget mirror left top right bottom)))

(defmethod note-gadget-text-changed
    ((gadget <win32-combo-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (let ((mirror (sheet-direct-mirror gadget))))
  (and mirror (update-gadget-text gadget mirror)))

(defmethod note-gadget-value-changed
    ((gadget <win32-combo-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (let ((mirror (sheet-direct-mirror gadget))))
  (and mirror (update-gadget-text gadget mirror)))

(defmethod note-mirror-created
    ((gadget <win32-combo-box>) (mirror <window-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (note-gadget-items-changed gadget))

(defmethod handle-selection-changed
    ((gadget <win32-combo-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (handled? <boolean>)))
  (let ((handle (window-handle gadget))))
  (let ((selection (sendmessage handle $cb-getcursel 0 0))))
  (unless (equal selection $cb-err)
    (let ((item (aref (gadget-items gadget) selection))))
    (let ((text (collection-gadget-item-label gadget item))))
    (distribute-text-changed-callback gadget text)
    t))

(defmethod handle-command
    ((gadget <win32-combo-box>) (mirror <window-mirror>)
     (id <integer>) (event <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (ignore mirror id)
  (dylan-select event
    $cbn-editchange => (handle-text-gadget-changing gadget)
    $cbn-selendok => (handle-selection-changed gadget)
;---*** This doesn't seem to work, and also messes up
;---*** the SELENDOK so I've taken it out for now.
;  $EN-KILLFOCUS   => handle-text-gadget-changed(gadget);
    otherwise => (next-method)))

;--- This is a hack to wrestle the magic keys from the combo-box so
;--- that we can correctly handle hitting return, escape or tab.
(defmethod handle-control-message
    ((text-field <win32-combo-box-text-field>) (message <message-type>)
     (wparam <wparam-type>) (lparam <lparam-type>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (maybe-handle-keyboard-interrupt text-field message wparam)
  (let ((gadget (subgadget-owner text-field))))
  (duim-debug-message "Handling message #x%x for subclassed %="
                     message gadget)
  (when (or (or (equal message $wm-keyup) (equal message $wm-char)) (equal message $wm-keydown))
    (let ((key-name (virtual-key->keysym wparam))))
    (duim-debug-message "Handling key-name %= for subclassed %="
                       key-name gadget)
    (dylan-select key-name
      :|return| , :|escape| =>
        (when (equal message $wm-keydown)
          (handle-command-for-id gadget $idok))
        t
      :|tab| =>
        (funcall ;---*** We need to handle Tab and shift-Tab somehow, since
        ;---*** combo boxes won't do it for us.
        duim-debug-message "Dropping Tab on the floor for %=!" gadget)
        t
      otherwise =>
        nil)))

(defmethod cancel-gadget
    ((gadget <win32-combo-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (handled? <boolean>)))
  (let ((handle (window-handle gadget))))
  (when (and handle (equal (sendmessage handle $cb-getdroppedstate 0 0) $true))
    (sendmessage handle $cb-showdropdown $false 0)
    t))


(defmethod gadget-text-buffer
    ((gadget <win32-combo-box-text-field>))
 (declare (dylan-results (text <string>)))
  (gadget-text-buffer (subgadget-owner gadget)))

(defmethod gadget-text-buffer-setter
    ((text <string>) (gadget <win32-combo-box-text-field>))
 (declare (dylan-results (text <string>)))
  (gadget-text-buffer-setter text (subgadget-owner gadget)))

(defmethod text-caret-position
    ((gadget <win32-combo-box>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (position (false-or <integer>))))
  (text-caret-position (%text-field gadget)))

(defmethod text-caret-position-setter
    ((position (false-or <integer>)) (gadget <win32-combo-box>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (position (false-or <integer>))))
  (text-caret-position-setter position (%text-field gadget)))

;---*** What about 'selected-text-setter'?
(defmethod selected-text
    ((gadget <win32-combo-box>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (string (false-or <string>))))
  (selected-text (%text-field gadget)))

(defmethod text-selection
    ((gadget <win32-combo-box>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (range (type-union <text-range> (one-of nil)))))
  (text-selection (%text-field gadget)))

(defmethod text-selection-setter
    ((range (type-union <text-range> (one-of t nil))) (gadget <win32-combo-box>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (range (type-union <text-range> (one-of t nil)))))
  (text-selection-setter range (%text-field gadget)))


;/ Viewports

(defclass <win32-viewport>
    (<viewport>
     <win32-pane-mixin>
     <permanent-medium-mixin>
     <mirrored-sheet-mixin>
     <single-child-composite-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <win32-frame-manager>) (class (eql <viewport>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <win32-viewport> nil))

(define-domain make sealed singleton (<win32-viewport>))
(define-domain initialize sealed <win32-viewport>)

#|---*** Omit this method, since it causes very odd behavior
define sealed method repaint-mirror
    (viewport :: <win32-viewport>, mirror :: <window-mirror>) => ()
  let sheet = sheet-child(viewport);
  when (sheet & ~sheet-direct-mirror(sheet))
    next-method()
  end
end method repaint-mirror;
|#

//---*** Kludge to stop double redisplay events for mirrored children
//---*** of viewports. Should really address the problem in viewports...
(defmethod handle-event
    ((viewport <win32-viewport>) (event <window-repaint-event>)) (declare (dylan-modifiers sideways)) (declare (dylan-results))
  (let ((child (sheet-child viewport))))
  (when (and child (not (sheet-direct-mirror child)))
    (handle-event (event-handler child) event)))

; Things are weird for our mirrored viewports!
; We only want to erase the background of a viewport when nothing
; else will do it for us, and we also want to erase in the background
; color of the child.  We erase a viewport when:
;  - the viewport doesn't have a child yet, or
;  - the child of the viewport is not mirrored (and won't get repaint events), or
;  - the viewport is not completely filled with the child
(defmethod erase-background
    ((viewport <win32-viewport>) (mirror <window-mirror>) (hdc <hdc>)) (declare (dylan-results))
  (let ((sheet (sheet-child viewport))))
  (cond ((not sheet)
    (next-method))               ; no kid, just erase the viewport
  (t
    (let ((sheet-mirror (sheet-direct-mirror sheet))))
    (when (or (not sheet-mirror)         ; unmirrored kid, erase the viewport
          (progn               ; any of the viewport visible? if so, erase it
              (multiple-value-bind (vl vt vr vb) (box-edges (sheet-region viewport)))
              (multiple-value-bind (sl st sr sb) (sheet-edges sheet))
              (not (ltrb-contains-ltrb? sl st sr sb
                                   vl vt vr vb))))
      (let ((brush (cond (sheet-mirror
                    (funcall ; Erase in the color of the child
                    mirror-background-brush sheet sheet-mirror))
                  (t
                    (funcall ;--- Well, we should be using the sheet's background anyway
                    ;--- but 'mirror-background-brush' is gonna hose us...
                    mirror-background-brush viewport mirror))))))
      (multiple-value-bind (width height) (sheet-size viewport))
      (let ((pen $null-hpen)) (declare (dylan-type pen <hpen>)))
      (funcall ;---*** Do we need to restore the DC afterwards?
      check-result "SelectObject (null pen)" (selectobject hdc pen))
      (check-result "SelectObject (brush)" (selectobject hdc brush))
      (funcall ;--- '+ 1' because Windows doesn't draw the lower-right of rectangles
      rectangle hdc 0 0 (+ width 1) (+ height 1))))))


;/ Borders

(defclass <win32-border>
    (<standard-repainting-mixin>
     <border>
     <basic-sheet>) ((dylan-slot
  sealed slot %pen :: false-or (<standard-pen>) = nil) (dylan-slot
  sealed slot %brush :: false-or (type-union (<standard-brush> , <ink>)) = nil)) (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <win32-frame-manager>) (class (eql <border>)) &key label)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (let ((border-class (cond (label <win32-group-box>) (t <win32-border>)))))
  (values border-class nil))

(define-domain make sealed singleton (<win32-border>))
(define-domain initialize sealed <win32-border>)

(defmethod port-default-text-style
    ((_port <win32-port>) (gadget <win32-border>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (text-style (false-or <text-style>))))
  $win32-default-gadget-text-style)

(defmethod do-compose-space
    ((pane <win32-border>) &key width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (space-req <space-requirement>)))
  (let ((thickness*2 (* $gadget-border-thickness 2))))
  (space-requirement+ pane
                     (next-method pane
                                 :width (and width (- width thickness*2))
                                 :height (and height (- height thickness*2)))
                     :width thickness*2 :height thickness*2))

(defmethod do-allocate-space
    ((pane <win32-border>) (width <integer>) (height <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((child (sheet-child pane))))
  (let ((thickness $gadget-border-thickness)))
  (when child
    (set-sheet-edges child
                    thickness thickness
                    (- width thickness) (- height thickness))))

(defmethod handle-repaint
    ((pane <win32-border>) (medium <win32-medium>) (region <region>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore region)       ; not worth checking
  (multiple-value-bind (left top right bottom) (box-edges pane))
  (draw-border pane medium (border-type pane) left top right bottom))

(defmethod draw-border
    ((pane <sheet>) (medium <win32-medium>)
     (type <border-type>)
     (left <integer>) (top <integer>)
     (right <integer>) (bottom <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((hdc (get-dc medium))) (declare (dylan-type hdc <hdc>)))
  (let ((transform (medium-device-transform medium))))
  (with-device-coordinates transform left top right bottom
    (with-stack-structure rect :: <lprect>
      (setf (left-value rect) left)
      (setf (top-value rect) top)
      (setf (right-value rect) right)
      (setf (bottom-value rect) bottom)
      (multiple-value-bind (edges flags) (dylan-select type
            :|flat| , :|none| =>
              (values 0 (%logior $bf-flat $bf-rect))
            nil , :|sunken| , :|input| , :|output| =>
              (values $edge-sunken $bf-rect)
            :|raised| =>
              (values $edge-raised $bf-rect)
            :|ridge| =>
              (values $edge-bump $bf-rect)
            :|groove| =>
              (values $edge-etched $bf-rect)))
      (check-result "DrawEdge" (drawedge hdc rect edges flags)))))
