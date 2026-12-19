;;; Module:    win32-duim
;;; Synopsis:  Win32 top level window handling
;;; Author:    David Gray, Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Some magic Win32 constants

(defconstant $first-gadget-id 1000 (declare (dylan-type $first-gadget-id <integer>)))

;---*** This should really be computed
(defconstant $top-level-y-spacing 3)               ; in pixels

;---*** These should be defined in Win32-User
(defconstant $accel-fvirtkey #x01 (declare (dylan-type $accel-fvirtkey <integer>)))
; define constant $ACCEL-FNOINVERT :: <integer> = #x02;
(defconstant $accel-fshift #x04 (declare (dylan-type $accel-fshift <integer>)))
(defconstant $accel-fcontrol #x08 (declare (dylan-type $accel-fcontrol <integer>)))
(defconstant $accel-falt #x10 (declare (dylan-type $accel-falt <integer>)))


;/ Frame protocols

(define-protocol <<win32-frame-protocol>>
  function (note-win32-frame-destroyed frame :: <abstract-frame>) (=>))


;/ Top level mirrors

(defclass <top-level-mirror> (<window-mirror>) ((dylan-slot
  ; State for allocating resource ids and mapping ids<->gadgets
  sealed slot %next-resource-id = $first-gadget-id) (dylan-slot
  sealed slot %resource-id-table :: <object-table> = make (<table>)) (dylan-slot
  ; Accelerator table for the frame
  sealed slot %accelerator-table :: false-or (<haccel>) = nil) (dylan-slot
  ; A shared ToolTip for all of the sheets in the frame
  sealed slot %tool-tip = nil ,
    :init-keyword :tool-tip) (dylan-slot
  sealed slot %dialog-mirrors :: <stretchy-object-vector> = make (<stretchy-vector>))) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<top-level-mirror>))
(define-domain initialize sealed <top-level-mirror>)

(defmethod top-level-mirror
    ((sheet <sheet>) &key (error? nil)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror (false-or <top-level-mirror>))))
  (let ((sheet (top-level-sheet sheet))))
  (let ((mirror (and sheet (sheet-direct-mirror sheet)))))
  (or mirror
    (and error? (error "Failed to find top-level mirror for %=" sheet))))

(defmethod top-level-mirror
    ((frame <frame>) &key (error? nil)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror (false-or <top-level-mirror>))))
  (let ((sheet (top-level-sheet frame))))
  (let ((mirror (and sheet (sheet-direct-mirror sheet)))))
  (or mirror
    (and error? (error "Failed to find top-level mirror for %=" sheet))))


;/ Dialog handling

(defmethod mirror-registered-dialogs
    ((mirror <top-level-mirror>)) (declare (dylan-results (dialogs <sequence>)))
  (%dialog-mirrors mirror))

(defmethod register-dialog-mirror
    ((frame <simple-frame>) (dialog-mirror <dialog-mirror>)) (declare (dylan-results))
  (let ((top-sheet (top-level-sheet frame))))
  (when top-sheet
    (let ((top-mirror (sheet-direct-mirror top-sheet))))
    (add! (%dialog-mirrors top-mirror) dialog-mirror)))

(defmethod unregister-dialog-mirror
    ((frame <simple-frame>) (dialog-mirror <dialog-mirror>)) (declare (dylan-results))
  (let ((top-sheet (top-level-sheet frame))))
  (when top-sheet
    (let ((top-mirror (sheet-direct-mirror top-sheet))))
    (remove! (%dialog-mirrors top-mirror) dialog-mirror)))


;/ Top level sheets

(defclass <win32-top-level-sheet-mixin>
    (<standard-repainting-mixin>
     <permanent-medium-mixin>
     <win32-pane-mixin>) ((dylan-slot
  slot %needs-activation? :: <boolean> = nil)) (declare (dylan-modifiers abstract)))

(defclass <win32-top-level-sheet>
    (<win32-top-level-sheet-mixin>
     <top-level-sheet>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<win32-top-level-sheet>))
(define-domain initialize sealed <win32-top-level-sheet>)

(defmethod initialize
    ((sheet <win32-top-level-sheet>) &key) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (setf (sheet-accepts-focus? sheet) nil))

(defmethod class-for-make-pane
    ((framem <win32-frame-manager>) (class (eql <top-level-sheet>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <win32-top-level-sheet> nil))

(define-domain make sealed singleton (<win32-top-level-sheet>))
(define-domain initialize sealed <win32-top-level-sheet>)


; Like a top-level sheet, but for embedded apps such as OLE parts
(defclass <win32-embedded-top-level-sheet>
    (<win32-top-level-sheet-mixin>
     <embedded-top-level-sheet>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <win32-frame-manager>) (class (eql <embedded-top-level-sheet>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <win32-embedded-top-level-sheet> nil))

(define-domain make sealed singleton (<win32-embedded-top-level-sheet>))
(define-domain initialize sealed <win32-embedded-top-level-sheet>)


(defmethod do-make-mirror
    ((_port <win32-port>) (sheet <win32-top-level-sheet-mixin>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (mirror <win32-mirror>)))
  (ignore _port)
  (let ((frame (sheet-frame sheet))))
  (let ((resource-id (frame-resource-id frame))))
  (multiple-value-bind (handle resource mirror-class mirror-initargs) (make-top-level-window frame sheet resource-id))
  (multiple-value-bind (left top right bottom) (get-window-edges handle))
  (let ((mirror (apply make
            mirror-class
            :sheet sheet
            :handle handle
            :resource resource
            :region (make-bounding-box left top right bottom)
            mirror-initargs))))
  (let ((container (sheet-parent-window sheet))))
  (cond ((eq container nil)
    (funcall ; Create a shared ToolTip so that the entire application can use it
    make-frame-tooltip frame mirror)
    (funcall ; Update the icon for the frame
    update-mirror-icon mirror (frame-icon frame))))
  (when (frame-keyboard-interrupt? frame)
    (register-keyboard-interrupt-handler _port sheet))
  mirror)

; Returns the handle of a container, or #f
(defmethod sheet-parent-window
    ((sheet <top-level-sheet>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (window (false-or <hwnd/hmenu>))))
  (let ((container (sheet-container sheet))))
  (when container
    (dylan-select container by instance?
      <frame> =>
        (let ((top-sheet (top-level-sheet container))))
        (and top-sheet (window-handle top-sheet))
      <sheet> =>
        (window-handle container)
      <mirror> =>
        (window-handle container)
      otherwise =>      ; presumably an <HWND>...
        container)))

; Returns the handle of the (nearest) parent window, or #f
(defmethod sheet-parent-window
    ((sheet <sheet>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (window (false-or <hwnd/hmenu>))))
  (let ((mirror (sheet-mirror sheet))))
  (and mirror (window-handle mirror)))

(defmethod frame-window-styles
    ((frame <basic-frame>))
 (declare (dylan-results (style <unsigned-int>) (extended-style <unsigned-int>)))
  (let ((style (%logior $ws-overlappedwindow
              (cond ((frame-iconified? frame) $ws-iconic) (t 0))
              (cond ((frame-maximized? frame) $ws-maximize) (t 0))))))
  (let ((extended-style (%logior $ws-ex-controlparent
              (cond ((frame-always-on-top? frame) $ws-ex-topmost) (t 0))))))
  (values style extended-style))

(defmethod make-top-level-window
    ((frame <basic-frame>) (sheet <win32-top-level-sheet>)
     (resource-id <resource-id>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handle <hwnd>) (resource <window-resource>)
     (mirror-class <class>) mirror-initargs))
  (let ((_port (port sheet))))
  (let ((resource (lookup-resource $rt-dialog resource-id))) (declare (dylan-type resource <top-window-resource>)))
  ;---*** Need to do some error handling here
  (let ((handle (createdialog (application-instance-handle)
                   (encode-resource resource-id)
                   $null-hwnd
                   null-proc))) (declare (dylan-type handle <hwnd>)))
  (check-result "CreateDialog (top-level)" handle)
  ; Set the default font
  (let ((font-name (as <byte-string> (dialog-font-name resource)))))
  (let ((font-size (dialog-font-size resource))))
  (let ((text-style (make-text-style-from-name-and-size _port font-name font-size))))
  (when text-style
    (setf (default-text-style frame) text-style))
  ; Set up the geometry
  (multiple-value-bind (x y) (window-position resource))
  (multiple-value-bind (width height) (window-size resource))
  (multiple-value-bind (x y) (win32-dialog-units->pixels _port x y))
  (multiple-value-bind (width height) (win32-dialog-units->pixels _port width height))
  (duim-debug-message "Frame geometry %= from resource: %d x %d at %d, %d"
                     frame width height x y)
  (set-frame-position frame x y)
  (set-frame-size frame width height)
  (initialize-sheet-geometry sheet x y width height)
  (values handle resource <top-level-mirror> (vector)))

(defmethod make-top-level-window
    ((frame <basic-frame>) (sheet <win32-top-level-sheet>)
     (resource-id (eql nil))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handle <hwnd>) (resource (singleton nil))
     (mirror-class <class>) mirror-initargs))
  (multiple-value-bind (left top right bottom) (sheet-native-edges sheet))
  (let ((title (or (frame-title frame) "DUIM Window"))))
  (let ((x (aref (frame-geometry frame) 0))))
  (let ((y (aref (frame-geometry frame) 1))))
  (let ((width (aref (frame-geometry frame) 2))))
  (let ((height (aref (frame-geometry frame) 3))))
  (multiple-value-bind (style extended-style) (frame-window-styles frame))
  ;--- Call compute-default-foreground/background/text-style to
  ;--- figure out what characteristics the mirror should have
  (let ((handle (createwindowex
        extended-style
         $window-class-name            ; See RegisterClass call
         title                         ; Text for window title bar
         style                         (or ; Style for a normal top-level window
         x $cw-usedefault)            (or ; x position
         y $cw-usedefault)            (or ; y position
         width (- right left))          (or ; width
         height (- bottom top))         ; height
         $null-hwnd                    ; No parent
         $null-hmenu                   (funcall ; Use the window class menu
         application-instance-handle)
         $null-void))) (declare (dylan-type handle <hwnd>)))                   (funcall ; No data in our WM_CREATE
  check-result "CreateWindow (top-level)" handle)
  (values handle nil <top-level-mirror> (vector)))

(defmethod make-top-level-window
    ((frame <basic-frame>)    (;--- should be <basic-embedded-frame>,
     sheet <win32-embedded-top-level-sheet>)
     (resource-id <resource-id>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handle <hwnd>) (resource (singleton nil))
     (mirror-class <class>) mirror-initargs))
  (ignore resource-id)
  (make-top-level-embedded-window frame sheet))

(defmethod make-top-level-window
    ((frame <basic-frame>)    (;--- should be <basic-embedded-frame>,
     sheet <win32-embedded-top-level-sheet>)
     (resource-id (eql nil))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handle <hwnd>) (resource (singleton nil))
     (mirror-class <class>) mirror-initargs))
  (make-top-level-embedded-window frame sheet))

(defmethod make-top-level-embedded-window
    ((frame <basic-frame>) (; <basic-embedded-frame>,
     sheet <win32-embedded-top-level-sheet>))
  ; Like 'make-top-level-window', except:
  ; (1) Don't call 'frame-window-styles(frame)', just assume:
  ;       style = $WS-CHILD + $WS-TABSTOP, no border or title bar
  ;     & extended-style = $WS-EX-PARENTNOTIFY
  ;     & hence just use $null-string rather than frame-title for title.
  ; (2) Don't use 'frame-geometry(frame)[3,4]' for width/height, act as if
  ;     both returned #f.
  ; (3) Use 'sheet-parent-window' for parent if present, instead of $NULL-HWND.
  (multiple-value-bind (left top right bottom) (sheet-native-edges sheet))
  (let ((x (aref (frame-geometry frame) 0))))
  (let ((y (aref (frame-geometry frame) 1))))
  ;--- Call compute-default-foreground/background/text-style to
  ;--- figure out what characteristics the mirror should have
  (let ((handle (createwindowex
        $ws-ex-noparentnotify
         $window-class-name            ; See RegisterClass call
         $null-string                  (funcall ; no title
         %logior $ws-child $ws-tabstop) (or ; no border or title bar
         x $cw-usedefault)            (or ; x position
         y $cw-usedefault)            (- ; y position
         right left)                  (- ; width
         bottom top)                  (or (funcall ; height
         sheet-parent-window sheet) $null-hwnd) ; parent, if known yet
         $null-hmenu                   (funcall ; no menu
         application-instance-handle)
         $null-void))) (declare (dylan-type handle <hwnd>)))                   (funcall ; No data in our WM_CREATE
  check-result "CreateWindow (embedded top-level)" handle)
  (values handle nil <top-level-mirror> (vector)))


(defparameter *first-show-window?* t (declare (dylan-modifiers locked)) (declare (dylan-type *first-show-window?* <boolean>)))

(defmethod map-mirror
    ((_port <win32-port>)
     (sheet <win32-top-level-sheet-mixin>) (mirror <top-level-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (local (local-method show-window ((handle <hwnd>)) (declare (dylan-results (was-visible? <boolean>)))
          ;--- This should maybe be done with 'conditional-update'
          (cond (*first-show-window?*
            (setf *first-show-window?* nil)
            (showwindow handle (application-show-window)))
          (t
            (showwindow handle $sw-show)))))
  (let ((frame (sheet-frame sheet))))
  (let ((handle (window-handle mirror))) (declare (dylan-type handle <hwnd>)))
  (show-window handle)
  (unless (frame-input-focus frame)
    (let ((layout (frame-layout frame))))
    (let ((focus (and layout (find-child-for-focus layout)))))
    (when focus
      (duim-debug-message "'map-mirror' setting frame focus to %=" focus)
      (setf (frame-input-focus frame) focus)))
  (updatewindow handle)  ; Sends WM_PAINT message and returns status
)

(defmethod raise-mirror
    ((_port <win32-port>)
     (sheet <win32-top-level-sheet-mixin>) (mirror <top-level-mirror>)
     &key (activate? t)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((handle (window-handle mirror))) (declare (dylan-type handle <hwnd>)))
  (cond (activate?
    (unless (equal handle (getforegroundwindow))
      (duim-debug-message "Raising top level window %=" sheet)
      (check-result "SetForegroundWindow" (setforegroundwindow handle))))
  (t
    (check-result "SetWindowPos ($HWND-TOP)"
                 (setwindowpos handle $hwnd-top 0 0 0 0
                              (%logior $swp-nomove $swp-nosize $swp-noactivate))))))

(defmethod set-mirror-edges
    ((_port <win32-port>)
     (sheet <win32-top-level-sheet-mixin>) (mirror <top-level-mirror>)
     (left <integer>) (top <integer>)
     (right <integer>) (bottom <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((handle (window-handle mirror))) (declare (dylan-type handle <hwnd>)))
  (let ((frame (sheet-frame sheet))))
  (multiple-value-bind (old-left old-top old-right old-bottom) (box-edges (%region mirror)))
  (let ((old-width (- old-right old-left))))
  (let ((old-height (- old-bottom old-top))))
  (let ((width (- right left))))
  (let ((height (- bottom top))))
  (setf (%region mirror) (set-box-edges (%region mirror) left top right bottom))
  (duim-debug-message "Setting top level geometry for %= to %d, %d, %d x %d"
                     sheet left top width height)
  (duim-debug-message "  [old geometry was %d, %d, %d x %d]"
                     old-left old-top old-width old-height)
  (let ((same-position? (and (equal left old-left) (equal right old-right)))))
  (let ((same-size? (and (equal width old-width) (equal height old-height)))))
  (let ((flags (%logior $swp-noactivate $swp-nozorder
                      (cond (same-position? $swp-nomove) (t 0))
                      (cond (same-size? $swp-nosize) (t 0))))))
  (check-result "SetWindowPos"
               (setwindowpos handle $null-hwnd
                            left top width height flags)))

(defmethod destroy-mirror
    ((_port <win32-port>)
     (sheet <win32-top-level-sheet-mixin>) (mirror <top-level-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (destroy-accelerator-table sheet)
  (destroy-tooltip mirror)
  (next-method))

(defmethod note-win32-frame-destroyed
    ((frame <simple-frame>)) (declare (dylan-results))
  ;--- This test needs to be stronger!  We shouldn't post a quit message
  ;--- for any frame that gets started from within a thread, if that thread
  ;--- can ever be used to start another frame
  (unless (frame-owner frame)
    (duim-debug-message "Quitting frame %=" frame)
    (postquitmessage 0)))

(defmethod note-win32-frame-destroyed
    ((frame <container-frame>)) (declare (dylan-results))
  (when (container-uses-own-thread? frame)
    (duim-debug-message "Quitting container frame %=" frame)
    (postquitmessage 0)))


;/ Top level layout

(defclass <top-level-layout> (<layout-pane>) ((dylan-slot
  sealed slot top-level-client-layout ,
    :init-keyword :client-layout)))

(defmethod do-compose-space
    ((layout <top-level-layout>) &key width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (space-req <space-requirement>)))
  (let ((frame (sheet-frame layout))))
  (let ((menu-width (frame-menu-bar-size frame))))
  (let ((client-layout (top-level-client-layout layout))))
  (multiple-value-bind (extra-width extra-height) (window-frame-extra-size frame))
  (cond (client-layout
    (let ((client-width (and width (- width extra-width)))))
    (let ((client-height (and height (- height extra-height)))))
    (let ((child-space (compose-space client-layout
                      :width client-width :height client-height))))
    (multiple-value-bind (w w- w+ h h- h+) (space-requirement-components client-layout child-space))
    (let ((best-width (+ (max w menu-width) extra-width))))
    (let ((min-width (+ (max w- menu-width) extra-width))))
    (let ((max-width (+ (max w+ menu-width) extra-width))))
    (let ((best-height (+ h extra-height))))
    (let ((min-height (+ h- extra-height))))
    (let ((max-height (+ h+ extra-height))))
    (make <space-requirement>
         :width best-width :min-width min-width :max-width max-width
         :height best-height :min-height min-height :max-height max-height))
  (t
    (let ((min-width extra-width)))
    (let ((min-height extra-height)))
    (let ((best-width (max (or width 0) min-width))))
    (let ((best-height (max (or height 0) min-height))))
    (make <space-requirement>
         :width best-width :min-width min-width :max-width $fill
         :height best-height :min-height min-height :max-height $fill))))

(defmethod do-allocate-space
    ((layout <top-level-layout>) (width <integer>) (height <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((frame (sheet-frame layout))))
  (multiple-value-bind (extra-width extra-height) (window-frame-extra-size frame))
  (let ((client-layout (top-level-client-layout layout))))
  (set-sheet-edges client-layout
                  0 0
                  (- width extra-width) (- height extra-height)))

(defmethod frame-menu-bar-size
    ((frame <basic-frame>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (width <integer>) (height <integer>)))
  (let ((menu-bar (frame-menu-bar frame))))
  ; Menu bars aren't part of the DUIM sheet hierarchy in Windows,
  ; so we have to call 'compose-space' ourselves to measure it
  (cond (menu-bar
    (let ((space-req (compose-space menu-bar))))
    (multiple-value-bind (w w- w+ h h- h+) (space-requirement-components menu-bar space-req))
    (ignore w- w+ h- h+)
    (values w h))
  (t
    (values 0 0))))

(defmethod frame-client-area-offset
    ((frame <basic-frame>))
 (declare (dylan-results (x <integer>) (y <integer>)))
  (multiple-value-bind (x y) (values 100 100))
  (multiple-value-bind (width height) (frame-size frame))
  (let ((width (or width $default-sheet-size))))
  (let ((height (or height $default-sheet-size))))
  (frame-non-client-geometry frame x y (+ x width) (+ y height)))

(defmethod window-frame-extra-size
    ((frame <basic-frame>))
 (declare (dylan-results (width <integer>) (height <integer>)))
  (multiple-value-bind (x y) (values 100 100))
  (multiple-value-bind (width height) (frame-size frame))
  (let ((width (or width $default-sheet-size))))
  (let ((height (or height $default-sheet-size))))
  (multiple-value-bind (left top right bottom) (client->frame-edges frame x y (+ x width) (+ y height)))
  (values (- (- right left) width) (- (- bottom top) height)))

(defmethod frame-non-client-geometry
    ((frame <basic-frame>)
     (left <integer>) (top <integer>)
     (right <integer>) (bottom <integer>))
 (declare (dylan-results (x <integer>) (y <integer>) (width <integer>) (height <integer>)))
  (multiple-value-bind (width height) (values (- right left) (- bottom top)))
  (multiple-value-bind (l t r b) (client->frame-edges frame left top right bottom))
  (multiple-value-bind (w h) (values (- r l) (- b t)))
  (let ((x-offset (- left l))))
  (let ((y-offset (- top t))))
  (let ((extra-width (- width w))))
  (let ((extra-height (- height h))))
  (values x-offset y-offset extra-width extra-height))

(defmethod client->frame-edges
    ((frame <basic-frame>)
     (left <integer>) (top <integer>)
     (right <integer>) (bottom <integer>))
 (declare (dylan-results (l <integer>) (t <integer>) (r <integer>) (b <integer>)))
  (with-stack-structure rect :: <lprect>
    (setf (left-value rect) left)
    (setf (top-value rect) top)
    (setf (right-value rect) right)
    (setf (bottom-value rect) bottom)
    (let ((menu-bar? (and (frame-menu-bar frame) t))))
    (multiple-value-bind (style extended-style) (frame-window-styles frame))
    (check-result "AdjustWindowRectEx"
                 (adjustwindowrectex rect style menu-bar? extended-style))
    (let ((frame-left (left-value rect))))
    (let ((frame-top (top-value rect))))
    (let ((frame-right (right-value rect))))
    (let ((frame-bottom (bottom-value rect))))
    (duim-debug-message
      "Adjusted [%=,%=,%=,%=] => [%=,%=,%=,%=]: diff [%=,%=,%=,%=]"
       left top right bottom
       frame-left frame-top frame-right frame-bottom
       (- frame-left left) (- frame-top top)
       (- frame-right right) (- frame-bottom bottom))
    (values frame-left frame-top frame-right frame-bottom)))


;/ Frame wrapper

(defmethod frame-wrapper
    ((framem <win32-frame-manager>) (frame <simple-frame>)
     (layout (false-or <sheet>)))
 (declare (dylan-results (wrapper (false-or <sheet>))))
  (let ((menu-bar (frame-menu-bar frame))))
  (let ((client-layout (make-client-layout framem frame layout))))
  (make <top-level-layout>
       :client-layout client-layout
       :children (make-children menu-bar client-layout)))

(defmethod update-frame-wrapper
    ((framem <win32-frame-manager>) (frame <simple-frame>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((top-sheet (top-level-sheet frame))))
  (when top-sheet
    (let ((top-layout (sheet-child top-sheet))) (declare (dylan-type top-layout (false-or <top-level-layout>))))
    (cond (top-layout
      (let ((menu-bar (frame-menu-bar frame))))
      (let ((children (sheet-children top-layout))))
      (let ((client-layout (and (not (empty? children)) (aref children (- (size children) 1))))))
      (let ((client-layout (cond (client-layout
            (update-client-layout framem frame client-layout))
          (t
            (make-client-layout framem frame (frame-layout frame)))))))
      (let ((new-children (make-children menu-bar client-layout))))
      (unless (equal new-children (sheet-children top-layout))
        (setf (sheet-children top-layout) new-children)
        (cond ((sheet-mapped? top-layout)
          (cond (client-layout
            (setf (sheet-mapped? client-layout) t)
            (relayout-parent client-layout)))))))
    (t
      (let ((wrapper (frame-wrapper framem frame (frame-layout frame)))))
      (setf (sheet-child top-sheet) wrapper)
      (relayout-parent wrapper)
      (cond ((sheet-mapped? top-sheet)
        (setf (sheet-mapped? wrapper :clear? t :repaint? t) t)))))))

(defmethod make-client-layout
    ((framem <win32-frame-manager>) (frame <simple-frame>)
     (layout (false-or <sheet>))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (client-layout <sheet>)))
  (let ((tool-bar (frame-tool-bar frame))))
  (let ((status-bar (frame-status-bar frame))))
  (with-frame-manager framem
    (let ((indented-children (make-children (and tool-bar (tool-bar-decoration tool-bar)) layout))))
    (let ((indented-children-layout (unless (empty? indented-children)
          (with-spacing :spacing (win32-dialog-x-pixels framem 1)
            (make <column-layout>
                 :children indented-children
                 :y-spacing $top-level-y-spacing))))))
    (make <column-layout>
         :children (make-children indented-children-layout status-bar)
         :y-spacing $top-level-y-spacing)))

(defmethod update-client-layout
    ((framem <win32-frame-manager>) (frame <simple-frame>)
     (client-layout <column-layout>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((tool-bar (frame-tool-bar frame))))
  (let ((layout (frame-layout frame))))
  (let ((status-bar (frame-status-bar frame))))
  (with-frame-manager framem
    (let ((old-children (sheet-children client-layout))))
    (let ((old-first-child (and (not (empty? old-children)) (aref old-children 0)))))
    (let ((old-layout (and (instance? old-first-child <spacing>) old-first-child))))
    (let ((indented-children (make-children (and tool-bar (tool-bar-decoration tool-bar)) layout))))
    (let ((new-layout (cond ((not (empty? indented-children))
          (cond (old-layout
            (let ((column-layout (sheet-child old-layout))))
            (update-sheet-children column-layout indented-children))
          (t
            (with-spacing :spacing (win32-dialog-x-pixels framem 1)
              (make <column-layout>
                   :children indented-children
                   :y-spacing $top-level-y-spacing)))))))))
    (let ((new-children (make-children new-layout status-bar))))
    (update-sheet-children client-layout new-children)))

(defun make-children
    (&rest maybe-children)
 (declare (dylan-results (children <sequence>)))
  (let ((children (make <stretchy-vector>))) (declare (dylan-type children <stretchy-object-vector>)))
  (loop for child in maybe-children do
    (and child (add! children child)))
  children)

(defun update-sheet-children
    ((sheet <sheet>) (children <sequence>)) (declare (dylan-results))
  (unless (equal children (sheet-children sheet))
    (setf (sheet-children sheet) children)
    (cond ((sheet-mapped? sheet)
      (relayout-parent sheet)
      (loop for child in sheet-children (sheet) do
        (setf (sheet-mapped? child) t))))))

(defmethod update-frame-layout
    ((framem <win32-frame-manager>) (frame <simple-frame>)) (declare (dylan-results))
  (update-frame-wrapper framem frame))


;/ Focus handling

; We have yet to find any way in Windows to be informed as children take
; and lose the focus, so we just poll the focus on a timer.

(defconstant $use-focus-timer t (declare (dylan-type $use-focus-timer <boolean>)))
(defconstant $focus-timer-id 100 (declare (dylan-type $focus-timer-id <integer>)))
(defconstant $focus-updates-per-second 20 (declare (dylan-type $focus-updates-per-second <integer>)))

(defmethod note-sheet-activated
    ((sheet <win32-top-level-sheet-mixin>)) (declare (dylan-results))
  (let ((frame (sheet-frame sheet))))
  (let ((focus (and frame (frame-input-focus frame)))))
  (let ((_port (and frame (port frame)))))
  (when _port
    (setf (port-input-focus _port) focus)
    (and $use-focus-timer (install-focus-timer sheet))
    (distribute-event _port (make <frame-focus-in-event> :frame frame))))

(defmethod note-sheet-deactivated
    ((sheet <win32-top-level-sheet-mixin>)) (declare (dylan-results))
  (let ((frame (sheet-frame sheet))))
  (let ((_port (and frame (port frame)))))
  (and $use-focus-timer (uninstall-focus-timer sheet))
  (when _port
    (distribute-event _port (make <frame-focus-out-event> :frame frame))))

(defmethod install-focus-timer
    ((sheet <top-level-sheet>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((handle (window-handle sheet))))
  (let ((timeout (floor/ 1000 $focus-updates-per-second))))
  (cond ((zero? (settimer handle $focus-timer-id timeout timer-proc))
    (report-error "SetTimer"))))

(defmethod uninstall-focus-timer
    ((sheet <top-level-sheet>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((handle (window-handle sheet))))
  (check-result "KillTimer" (killtimer handle $focus-timer-id)))

(defmethod handle-timer
    ((handle <hwnd>) message event time) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  nil)

(defmethod handle-timer
    ((handle <hwnd>) message (event (eql $focus-timer-id)) time) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((top-sheet (handle-sheet handle))) (declare (dylan-type top-sheet <top-level-sheet>)))
  (maybe-update-focus (port top-sheet)))

(define-callback timer-proc :: <timerproc> = handle-timer)


;/ Geometry updating

(defmethod handle-move
    ((sheet <top-level-sheet>) (mirror <top-level-mirror>)
     (x <integer>) (y <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (multiple-value-bind (old-x old-y) (sheet-position sheet))
  (unless (and (equal x old-x) (equal y old-y))
    (let ((frame (sheet-frame sheet))))
    (multiple-value-bind (x-offset y-offset) (frame-client-area-offset frame))
    (let ((x (- x x-offset))) (declare (dylan-type x <integer>)))
    (let ((y (- y y-offset))) (declare (dylan-type y <integer>)))
    (duim-debug-message "Sheet %= moved to %=, %= (from %=, %=)"
                       sheet x y old-x old-y)
    (set-sheet-position sheet x y))
  t)

(defmethod handle-resize
    ((sheet <top-level-sheet>) (mirror <top-level-mirror>)
     (client-width <integer>) (client-height <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (let ((frame (sheet-frame sheet))))
  (multiple-value-bind (left top right bottom) (client->frame-edges frame 0 0 client-width client-height))
  (multiple-value-bind (width height) (values (- right left) (- bottom top)))
  (multiple-value-bind (left top) (box-position (%region mirror)))
  (let ((region (make-bounding-box left top (+ left width) (+ top height)))))
  ;--- This hack is to avoid doing anything on the first WM_SIZE
  ;--- which comes in before the children are attached.  Can we
  ;--- actually do something with the event?
  (cond ((sheet-mapped? sheet)
    (multiple-value-bind (old-width old-height) (box-size (sheet-region sheet)))
    (duim-debug-message "Resizing %= to %dx%d -- was %dx%d"
                       sheet width height old-width old-height)
    (distribute-event (port sheet)
                     (make <window-configuration-event>
                          :sheet sheet
                          :region region)))
  (t
    (duim-debug-message "Ignoring WM_SIZE event for %= to size %dx%d"
                       sheet width height)))
  t)


;/ Accelerator handling

(defun make-keyboard-gesture
    ((keysym <symbol>) &rest modifiers)
 (declare (dylan-results (gesture <keyboard-gesture>)))
  (make <keyboard-gesture> :keysym keysym :modifiers modifiers))

(defun gesture-modifiers
    ((gesture <keyboard-gesture>))
 (declare (dylan-results (shift? <boolean>) (control? <boolean>) (alt? <boolean>)))
  (let ((modifier-state (gesture-modifier-state gesture))))
  (values (not (zero? (logand modifier-state $shift-key)))
         (not (zero? (logand modifier-state $control-key)))
         (not (zero? (logand modifier-state $alt-key)))))

(define-table $accelerator-table :: (equal <object-table>
  (dylan-brace (=> ; This is the set defined by WIG, Appendix B, Table B.2, page 438
      :|Copy| (make-keyboard-gesture :|c| :|control|))
      (=> :|Cut| (make-keyboard-gesture :|x| :|control|))
      (=> :|Help| (make-keyboard-gesture :|f1|))
      (=> :|Open| (make-keyboard-gesture :|o| :|control|))
      (=> :|Open...| (make-keyboard-gesture :|o| :|control|))
      (=> :|Paste| (make-keyboard-gesture :|v| :|control|))
      (=> :|Print| (make-keyboard-gesture :|p| :|control|))
      (=> :|Print...| (make-keyboard-gesture :|p| :|control|))
      (=> :|Save| (make-keyboard-gesture :|s| :|control|))
      (=> :|Undo| (make-keyboard-gesture :|z| :|control|))

      (=> ; The same set with the mnemonics already in (a bit of a hack!)
      :|&Copy| (make-keyboard-gesture :|c| :|control|))
      (=> :|Cu&t| (make-keyboard-gesture :|x| :|control|))
      (=> :|&Help| (make-keyboard-gesture :|f1|))
      (=> :|&Open| (make-keyboard-gesture :|o| :|control|))
      (=> :|&Open...| (make-keyboard-gesture :|o| :|control|))
      (=> :|&Paste| (make-keyboard-gesture :|v| :|control|))
      (=> :|&Print| (make-keyboard-gesture :|p| :|control|))
      (=> :|&Print...| (make-keyboard-gesture :|p| :|control|))
      (=> :|&Save| (make-keyboard-gesture :|s| :|control|))
      (=> :|&Undo| (make-keyboard-gesture :|z| :|control|))

      (=> ; Some extras that seemed to be missing
      :|Delete| (make-keyboard-gesture :|delete|))
      (=> :|Find| (make-keyboard-gesture :|f| :|control|))
      (=> :|Find...| (make-keyboard-gesture :|f| :|control|))
      (=> :|New| (make-keyboard-gesture :|n| :|control|))
      (=> :|New...| (make-keyboard-gesture :|n| :|control|))
      (=> :|Redo| (make-keyboard-gesture :|y| :|control|))
      (=> :|Select All| (make-keyboard-gesture :|a| :|control|))

      (=> ; The same set with the mnemonics already in (a bit of a hack!)
      :|&Delete| (make-keyboard-gesture :|delete|))
      (=> :|&Find| (make-keyboard-gesture :|f| :|control|))
      (=> :|&Find...| (make-keyboard-gesture :|f| :|control|))
      (=> :|&New| (make-keyboard-gesture :|n| :|control|))
      (=> :|&New...| (make-keyboard-gesture :|n| :|control|))
      (=> :|&Redo| (make-keyboard-gesture :|y| :|control|))
      (=> :|&Select All| (make-keyboard-gesture :|a| :|control|))))

(defmethod defaulted-gadget-accelerator
    ((framem <win32-frame-manager>) (gadget <accelerator-mixin>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (accelerator (false-or <accelerator>))))
  (let ((accelerator (gadget-accelerator gadget))))
  (cond ((unsupplied? accelerator)
    (let ((label (gadget-label gadget))))
    (let ((key (and (instance? label <string>) (as <symbol> label)))))
    (element $accelerator-table key :default nil))
  (t
    accelerator)))


(defmethod gadget-label-postfix
    ((gadget <win32-gadget-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (label <string>)))
  "")

(defmethod gadget-label-postfix
    ((gadget <accelerator-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (label <string>)))
  (let ((framem (frame-manager gadget))))
  (let ((gesture (defaulted-gadget-accelerator framem gadget))))
  (cond (gesture
    (let ((keysym (gesture-keysym gesture))))
    (multiple-value-bind (shift? control? alt?) (gesture-modifiers gesture))
    (concatenate-as <string>
                   "	"
                   (cond (control? "Ctrl+") (t ""))
                   (cond (alt? "Alt+") (t ""))
                   (cond (shift? "Shift+") (t ""))
                   (keysym->key-name keysym)))
  (t
    "")))

; Map keysyms to their labels on a typical keyboard
(define-table $keysym->key-name :: (equal <object-table>
  (dylan-brace (=> :|return| "Enter")
      (=> :|newline| "Shift+Enter")
      (=> :|linefeed| "Line Feed")
      (=> :|up| "Up Arrow")
      (=> :|down| "Down Arrow")
      (=> :|left| "Left Arrow")
      (=> :|right| "Right Arrow")
      (=> :|prior| "Page Up")
      (=> :|next| "Page Down")
      (=> :|lwin| "Left Windows")
      (=> :|rwin| "Right Windows")
      (=> :|numpad0| "Num 0")
      (=> :|numpad1| "Num 1")
      (=> :|numpad2| "Num 2")
      (=> :|numpad3| "Num 3")
      (=> :|numpad4| "Num 4")
      (=> :|numpad5| "Num 5")
      (=> :|numpad6| "Num 6")
      (=> :|numpad7| "Num 7")
      (=> :|numpad8| "Num 8")
      (=> :|numpad9| "Num 9")
      (=> :|num-lock| "Num Lock")
      (=> :|caps-lock| "Caps Lock")))

(defun keysym->key-name
    (keysym) (declare (dylan-results (name <string>)))
  (or (element $keysym->key-name keysym :default nil)
  (string-capitalize (as <string> (or keysym "")))))


(defmethod accelerator-table
    ((sheet <top-level-sheet>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (accelerators (false-or <haccel>))))
  (let ((mirror (sheet-direct-mirror sheet))))
  ; Ensure that we don't build the accelerator table too early (i.e.,
  ; before all of the resource ids have been created).  This isn't as bad
  ; as it seems, since users won't have been able to use an accelerator
  ; before the top-level sheet is mapped anyway...
  (when (sheet-mapped? sheet)
    (or (%accelerator-table mirror)
    (setf (%accelerator-table mirror) (make-accelerator-table sheet)))))

; Useful trampoline...
(defmethod accelerator-table
    ((sheet <sheet>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (accelerators (false-or <haccel>))))
  (let ((top-sheet (top-level-sheet sheet))))
  (and top-sheet (accelerator-table top-sheet)))

(defmethod make-accelerator-table
    ((sheet <top-level-sheet>)) (declare (dylan-results (accelerators <haccel>)))
  (local (local-method fill-accelerator-entry
            ((gadget <accelerator-mixin>) (accelerator <accelerator>)
             (entry <lpaccel>)) (declare (dylan-results))
          (let ((keysym (gesture-keysym accelerator))))
          (let ((modifiers (gesture-modifier-state accelerator))))
          (let ((char (gesture-character accelerator))))
          (multiple-value-bind ((vkey <integer>) (fvirt <integer>)) (cond ((and (and char
                  (zero? (logand modifiers (logior $control-key $meta-key))))
                  (character->virtual-key char))
                (values (character->virtual-key char) 0))
              (t
                (let ((vkey (keysym->virtual-key keysym))))
                (cond (vkey
                  (values vkey
                         (logior $accel-fvirtkey
                                (cond ((zero? (logand modifiers $shift-key)) 0) (t $accel-fshift))
                                (cond ((zero? (logand modifiers $control-key)) 0) (t $accel-fcontrol))
                                (cond ((zero? (logand modifiers $alt-key)) 0) (t $accel-falt)))))
                (t
                  (error "Can't decode the gesture with keysym %=, modifiers #o%o"
                        keysym modifiers))))))
          (let ((cmd (or (sheet-resource-id gadget) (gadget->id gadget)))) (declare (dylan-type cmd <integer>)))
          (setf (fvirt-value entry) fvirt)
          (setf (key-value entry) vkey)
          (setf (cmd-value entry) cmd)))
  (let ((accelerators (frame-accelerators (sheet-frame sheet)))))
  (let ((n (size accelerators))) (declare (dylan-type n <integer>)))
  (cond ((> n 0)
    (with-stack-structure entries :: <lpaccel> :element-count n
      (loop for i :: <integer> from 0 below n do
        (let ((entry (aref accelerators i))))
        (let ((gadget (aref entry 0))))
        (let ((accel (aref entry 1))))
        (let ((entry (pointer-value-address entries :index i))))
        (fill-accelerator-entry gadget accel entry))
      (check-result "CreateAcceleratorTable" (createacceleratortable entries n))))
  (t
    $null-haccel)))

(defmethod destroy-accelerator-table
    ((sheet <top-level-sheet>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((accelerator-table (accelerator-table sheet))))
  (when (and accelerator-table (not (null-handle? accelerator-table)))
    (destroyacceleratortable accelerator-table))
  (let ((mirror (sheet-direct-mirror sheet))))
  (setf (%accelerator-table mirror) nil))

(defmethod note-accelerators-changed
    ((framem <win32-frame-manager>) (frame <basic-frame>)) (declare (dylan-results))
  ; Force the accelerators to be recomputed
  (let ((top-sheet (top-level-sheet frame))))
  (when top-sheet
    (destroy-accelerator-table top-sheet)))


;/ Tooltip handling

(defmethod make-frame-tooltip
    ((frame <simple-frame>) (mirror <top-level-mirror>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (tooltip <hwnd>)))
  (let ((handle (window-handle mirror))))
  (initialize-common-controls (port frame))
  (let ((tooltip (createwindowex
        0
         $tooltips-class
         $null-string
         (%logior $tts-noprefix $tts-alwaystip)
         $cw-usedefault                ; x position
         $cw-usedefault                ; y position
         $cw-usedefault                ; width
         $cw-usedefault                ; height
         handle                        ; top-level sheet is the parent
         $null-hmenu                   (funcall ; no menu
         application-instance-handle)
         $null-void))))                   (funcall ; No data in our WM_CREATE
  check-result "CreateWindow (TOOLTIP)" tooltip)
  (setf (%tool-tip mirror) tooltip))

(defmethod destroy-tooltip
    ((mirror <top-level-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((tooltip (%tool-tip mirror))))
  (when tooltip
    (unless (null-handle? tooltip)
      (destroywindow tooltip)    ; error-checking probably won't buy anything...
    )))

;--- We could support tooltips for unmirrored sheets by using $LPSTR-TEXTCALLBACK
;--- and handling the $TTN-NEEDTEXT notification messages
(defmethod register-tooltip-for-sheet
    ((sheet <mirrored-sheet-mixin>) (documentation <string>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((top-mirror (top-level-mirror sheet))))
  (let ((tooltip (and top-mirror (%tool-tip top-mirror)))))
  (let ((handle (window-handle sheet))))
  (when tooltip
    ; Register a tool tip for this gadget
    (with-c-string (equal c-string documentation)
      (with-stack-structure ti :: <lptoolinfoa>
        (setf (cbsize-value ti) (safe-size-of <toolinfoa>))
        (setf (uflags-value ti) (%logior $ttf-idishwnd $ttf-subclass))
        (setf (hwnd-value ti) handle)
        (setf (uid-value ti) (pointer-address handle))
        (setf (lpsztext-value ti) c-string)
        (sendmessage tooltip $ttm-addtool 0 (pointer-address ti))))))

(defmethod unregister-tooltip-for-sheet
    ((sheet <mirrored-sheet-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((top-mirror (top-level-mirror sheet))))
  (let ((tooltip (and top-mirror (%tool-tip top-mirror)))))
  (let ((handle (window-handle sheet))))
  (when tooltip
    (with-stack-structure ti :: <lptoolinfoa>
      (setf (cbsize-value ti) (safe-size-of <toolinfoa>))
      (setf (uflags-value ti) (%logior $ttf-idishwnd $ttf-subclass))
      (setf (hwnd-value ti) handle)
      (setf (uid-value ti) (pointer-address handle))
      (sendmessage tooltip $ttm-deltool 0 (pointer-address ti)))))


;/ Keyboard interrupt (i.e., hot key) handling

(defmethod register-keyboard-interrupt-handler
    ((_port <win32-port>) (sheet <win32-top-level-sheet-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((id (gethash (%hot-keys _port) sheet))))
  (unless id
    (with-port-locked _port
      (let ((handle (window-handle sheet))))
      (when handle
        ; Compute a hot key id that isn't currently in use
        (let ((id (block return
                   (loop for id :: <integer> from 0 do
                     (unless (member? id (%hot-keys _port))
                       (return id)))))))
        (setf (gethash (%hot-keys _port) sheet) id)
        ; By fiat, the "break" key on Windows is Crtl+Cancel (== Ctrl+Pause)
        ;---*** Too bad this registers a system-wide key!
        ; RegisterHotKey(handle, id, $MOD-CONTROL, $VK-CANCEL)
      ))))

(defmethod unregister-keyboard-interrupt-handler
    ((_port <win32-port>) (sheet <win32-top-level-sheet-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((id (gethash (%hot-keys _port) sheet))))
  (when id
    (with-port-locked _port
      (let ((handle (window-handle sheet))))
      (when handle
        ;---*** Fix this when we actually call 'RegisterHotKey'
        ; UnregisterHotKey(handle, id)
      ))))))
