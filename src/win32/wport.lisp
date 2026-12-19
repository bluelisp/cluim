;;; Module:    win32-duim
;;; Synopsis:  Win32 port implementation
;;; Author:    David Gray, Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Some magic Win32 constants

(defconstant $caret-width 1 (declare (dylan-type $caret-width <integer>)))


;/ Win32 ports

(defclass <win32-port> (<basic-port>) ((dylan-slot
  sealed slot port-metrics :: <win32-metrics>) (dylan-slot
  sealed slot %memory-hdc :: <hdc> = $null-hdc) (dylan-slot
  sealed slot %common-controls-initialized? = nil) (dylan-slot
  sealed slot %os-name = :|Windows-NT|) (dylan-slot ; #"Windows-NT", #"Windows-95", or #"Windows-98"
  sealed slot %use-3d? = t) (dylan-slot            ; #t when we're using the Win-95 look and feel
  sealed slot %display = nil) (dylan-slot            ; the Windows display device
  sealed slot %altgr-key? = t) (dylan-slot         ; #t iff there's an AltGr key on this keyboard
  sealed slot %alt-key-state = nil) (dylan-slot      ; for keyboard event handling
  sealed slot %wm-char-state = 0) (dylan-slot       ; for keyboard event handling
  sealed slot %extended-key-state = nil) (dylan-slot ; for keyboard event handling
  ; The currently recorded focus
  sealed slot %focus :: false-or (<hwnd>) = nil) (dylan-slot
  ; Cache to ensure WM_SETCURSOR handling is fast
  sealed slot %last-cursor = nil) (dylan-slot
  sealed slot %last-hcursor = nil) (dylan-slot
  ; Cache for image cursors
  sealed slot %cursor-cache :: <object-table> = make (<table>)) (dylan-slot
  ; Keep track of the sheet that owns the Windows caret
  sealed slot %caret-sheet :: false-or (<sheet>) = nil) (dylan-slot
  ; Maps each frame to the hot key identifier
  sealed constant slot %hot-keys :: <object-table> = make (<table>)) (dylan-slot
  keyword :focus-policy = :|click-to-select|)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<win32-port>))
(define-domain initialize sealed <win32-port>)

(defmethod initialize
    ((_port <win32-port>) &key) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (let ((hdc (check-result "CreateCompatibleDC" (createcompatibledc $null-hdc)))) (declare (dylan-type hdc <hdc>)))
  (setf (%memory-hdc _port) hdc)
  (with-stack-structure info :: <lposversioninfo>
    (setf (dwosversioninfosize-value info) (safe-size-of <osversioninfo>))
    (check-result "GetVersionEx" (getversionex info))
    (multiple-value-bind (os-name os-version) (dylan-select info . dwplatformid-value
          $ver-platform-win32s =>
            (values :|Windows-95| 3)
          $ver-platform-win32-windows =>
            (values (cond ((equal (dwminorversion-value info) 0) :|Windows-95|) (t :|Windows-98|))
                   (dwmajorversion-value info))
          $ver-platform-win32-nt =>
            (values :|Windows-NT| (dwmajorversion-value info))))
    (setf (%os-name _port) os-name)
    (setf (%use-3d? _port) (or (or (eq os-name :|Windows-NT|)
                       (eq os-name :|Windows-98|))
                       (and (eq os-name :|Windows-95|) (> os-version 3)))))
  (register-window-classes _port)
  (load-default-resources)
  (setf (port-metrics _port) (make-win32-metrics))
  (initialize-stock-objects _port)
  (install-default-palette _port)
  (initialize-graphics _port)
  (funcall ;--- We should correctly initialize the state of 'port.%altgr-key?',
  ;--- but until then we'll leave it set to #t...
  initialize-keysym-translations _port)
  (read-key-translations _port))

(register-port-class :|win32| <win32-port> :default? t)

(defmethod class-for-make-port
    ((type (eql :|win32|)) &rest initargs &key) (declare (dylan-modifiers sideways))
 (declare (dylan-results (class <class>) (initargs (false-or <sequence>))))
  (values <win32-port> (concatenate initargs (list :event-processor-type :|n|))))

(defmethod port-type
    ((_port <win32-port>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (type <symbol>)))
  :|win32|)

(defmethod port-name
    ((_port <win32-port>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (name (false-or <string>))))
  nil)

(defmethod destroy-port
    ((_port <win32-port>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (deletedc (%memory-hdc _port))
  (loop for hcursor keyed-by cursor in _port . %cursor-cache do
    (when (stencil? cursor)
      ; If we created it with CreateCursor, destroy it now
      ;---*** DestroyCursor not imported yet!
      ; DestroyCursor(hCursor)
    )))


(defun shutdown-win32-duim ()
  (let ((ports (make <stretchy-vector>))) (declare (dylan-type ports <stretchy-object-vector>)))
  (do-ports (lambda (_port)
             (when (instance? _port <win32-port>)
               (add! ports _port))))
  (do destroy-port ports)
  (unregister-window-classes))


;/ Port metrics

(defmethod port-metrics
    (client) (declare (dylan-results (metrics <win32-metrics>)))
  (let ((_port (port client))))
  (cond (_port
    (port-metrics _port))
  (t
    (error "Port metrics called for unattached %=" client))))


;/ Useful port metrics trampolines

(defmethod win32-dialog-x-units
    (client) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (x-units <integer>)))
  (win32-dialog-x-units (port-metrics client)))

(defmethod win32-dialog-y-units
    (client) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (y-units <integer>)))
  (win32-dialog-y-units (port-metrics client)))

(defmethod win32-dialog-x-pixels
    (client (x <integer>)) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (units <integer>)))
  (floor/ (* x (win32-dialog-x-units (port-metrics client))) 4))

(defmethod win32-dialog-y-pixels
    (client (y <integer>)) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (units <integer>)))
  (floor/ (* y (win32-dialog-y-units (port-metrics client))) 8))

(defmethod win32-dialog-units->pixels
    (client (x <integer>) (y <integer>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (x <integer>) (y <integer>)))
  (let ((metrics (port-metrics client))))
  (values (floor/ (* x (win32-dialog-x-units metrics)) 4)
         (floor/ (* y (win32-dialog-y-units metrics)) 8)))

(defmethod win32-mouse-buttons
    (client) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (units <integer>)))
  (win32-mouse-buttons (port-metrics client)))

(defmethod win32-pixels-per-inch
    (client) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (units <integer>)))
  (win32-pixels-per-inch (port-metrics client)))


;/ Beeping, etc

(defmethod beep
    ((_port <win32-port>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (messagebeep $mb-ok))


;/ Pointer position hacking

(defmethod do-pointer-position
    ((_port <win32-port>) (pointer <pointer>) (sheet <sheet>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (x <integer>) (y <integer>)))
  (multiple-value-bind (dx dy) (sheet-screen-position _port sheet))
  (with-stack-structure point :: <lppoint>
    (getcursorpos point)
    (values (- (x-value point) dx) (- (y-value point) dy))))

(defmethod do-pointer-position
    ((_port <win32-port>) (pointer <pointer>) (sheet <display>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (x <integer>) (y <integer>)))
  (with-stack-structure point :: <lppoint>
    (getcursorpos point)
    (values (x-value point) (y-value point))))

(defmethod do-set-pointer-position
    ((_port <win32-port>) (pointer <pointer>) (sheet <sheet>)
     (x <integer>) (y <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (multiple-value-bind (dx dy) (sheet-screen-position _port sheet))
  (setcursorpos (+ x dx) (+ y dy)))

(defmethod do-set-pointer-position
    ((_port <win32-port>) (pointer <pointer>) (sheet <display>)
     (x <integer>) (y <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setcursorpos x y))


; Returns the position of the mouse within the current window
(defmethod pointer-position-within-window
    ((window <hwnd>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (x <integer>) (y <integer>)))
  (with-stack-structure point :: <lppoint>
    (getcursorpos point)
    (screentoclient window point)
    (values (x-value point) (y-value point))))


;/ Pointer cursor hacking

(define-table $cursor-table :: (equal <object-table>
  (dylan-brace (=> :|default| $idc-arrow)
      (=> :|busy| $idc-wait)
      (=> :|vertical-scroll| $idc-sizens)
      (=> :|horizontal-scroll| $idc-sizewe)
      (=> :|scroll-up| $idc-arrow)
      (=> :|scroll-down| $idc-arrow)
      (=> :|scroll-left| $idc-arrow)
      (=> :|scroll-right| $idc-arrow)
      (=> :|upper-left| $idc-sizenwse)
      (=> :|upper-right| $idc-sizenesw)
      (=> :|lower-left| $idc-sizenesw)
      (=> :|lower-right| $idc-sizenwse)
      (=> :|vertical-thumb| $idc-sizens)
      (=> :|horizontal-thumb| $idc-sizewe)
      (=> :|button| $idc-arrow)
      (=> :|prompt| $idc-arrow)
      (=> :|move| $idc-cross)
      (=> :|position| $idc-cross)
      (=> :|i-beam| $idc-ibeam)
      (=> :|cross| $idc-cross)
      (=> :|starting| $idc-appstarting)
      (=> :|hand| $idc-sizens)       #|---*** $IDC-HAND |# ))

(defmethod do-set-pointer-cursor
    ((_port <win32-port>) (pointer <pointer>) (cursor <cursor>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((hcursor (realize-cursor _port cursor))) (declare (dylan-type hcursor <hcursor>)))
  (setcursor hcursor)
  (refresh-cursor _port cursor))

(defmethod do-set-sheet-cursor
    ((_port <win32-port>) (sheet <sheet>) (cursor <cursor>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  ;--- What does the "sheet cursor" actually mean in Windows?
  (let ((hcursor (realize-cursor _port cursor))) (declare (dylan-type hcursor <hcursor>)))
  (setcursor hcursor)
  (refresh-cursor _port cursor))

(defmethod refresh-cursor
    ((_port <win32-port>) (cursor <cursor>)) (declare (dylan-results))
  (funcall ;--- How should we really do this? The Windows doc is very unclear,
  ;--- it just says that the cursor won't be redrawn until the mouse
  ;--- is moved or a 'system command' is called.
  showcursor nil)
  (showcursor t))


(defmethod grab-pointer
    ((_port <win32-port>) (pointer <pointer>) (sheet <sheet>))
 (declare (dylan-results (success? <boolean>)))
  (let ((mirror (sheet-mirror sheet))))
  (let ((handle (and mirror (window-handle mirror)))))
  (when handle
    (let ((top-sheet (top-level-sheet sheet))))
    (let ((top-mirror (and top-sheet (sheet-direct-mirror top-sheet)))))
    (let ((top-handle (and top-mirror (window-handle top-mirror)))))
    (when (equal top-handle (getforegroundwindow))
      (setcapture handle)
      t)))

(defmethod ungrab-pointer
    ((_port <win32-port>) (pointer <pointer>))
 (declare (dylan-results (success? <boolean>)))
  (releasecapture)
  t)


(defmethod realize-cursor
    ((_port <win32-port>) (cursor <symbol>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (hcursor <hcursor>)))
  (realize-cursor _port (or (gethash $cursor-table cursor) $idc-arrow)))

(defmethod realize-cursor
    ((_port <win32-port>) (cursor <lpcstr>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (hcursor <hcursor>)))
  (or (gethash (%cursor-cache _port) cursor)
  (progn
      (let ((hcursor (loadcursor $null-hinstance cursor))))
      (when (null-handle? hcursor)
        (setf hcursor (loadcursor $null-hinstance $idc-arrow)))
      (setf (gethash (%cursor-cache _port) cursor) hcursor)
      hcursor)))

(defmethod realize-cursor
    ((_port <win32-port>) (cursor <stencil>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (hcursor <hcursor>)))
  (or (gethash (%cursor-cache _port) cursor)
  (progn
      ;---*** Decode the stencil
      ;---*** Call CreateCursor
      (let ((hcursor (loadcursor $null-hinstance $idc-arrow))))
      ;--- gethash(_port.%cursor-cache, cursor) := hCursor;
      hcursor)))

(defmethod realize-cursor
    ((_port <win32-port>) (cursor <image>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (hcursor <hcursor>)))
  (error "Windows doesn't support full color cursors"))


;/ Focus and carets

(defconstant $null-bitmap (null-pointer <hbitmap>))

(defclass <win32-caret> (<basic-caret>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<win32-caret>))
(define-domain initialize sealed <win32-caret>)

(defmethod make-caret
    ((_port <win32-port>) (sheet <sheet>) &key x y width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (caret <win32-caret>)))
  (make <win32-caret>
       :port _port :sheet sheet
       :x (or x 0) :y (or y 0)
       ;--- This should really compute the width/height as described in CreateCaret
       :width (or width $caret-width)
       :height (or height (+ (sheet-line-height sheet) (sheet-line-spacing sheet)))))

(defmethod do-set-caret-position
    ((caret <win32-caret>) (x <integer>) (y <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((sheet (caret-sheet caret))))
  (let ((_port (and sheet (port sheet)))))
  (when (and _port (eq sheet (%caret-sheet _port)))
    (let ((transform (sheet-device-transform (caret-sheet caret)))))
    (with-device-coordinates transform x y
      (setcaretpos x y))))

; This is a no-op until the next time CreateCaret gets called
(defmethod do-set-caret-size
    ((caret <win32-caret>) (width <integer>) (height <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  nil)

(defmethod do-show-caret
    ((caret <win32-caret>) &key tooltip?) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((sheet (caret-sheet caret))))
  (let ((handle (and sheet (sheet-parent-window sheet)))))
  (when handle
    (showcaret handle))
  (when tooltip?
    ; Make sure the ToolTip is visible
    (let ((top-mirror (and sheet (top-level-mirror sheet)))))
    (let ((tooltip (and top-mirror (%tool-tip top-mirror)))))
    (when tooltip
      (sendmessage tooltip $ttm-activate $true 0))))

(defmethod do-hide-caret
    ((caret <win32-caret>) &key tooltip?) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((sheet (caret-sheet caret))))
  (let ((handle (and sheet (sheet-parent-window sheet)))))
  (when handle
    (hidecaret handle))
  (when tooltip?
    ; Hide the ToolTip, too.  We do this because people tend to wrap
    ; 'with-caret-hidden' around drawing code, and drawing with the tool tip
    ; visible may screw things up
    (let ((top-mirror (and sheet (top-level-mirror sheet)))))
    (let ((tooltip (and top-mirror (%tool-tip top-mirror)))))
    (when tooltip
      (sendmessage tooltip $ttm-activate $false 0))))


;/ Focus handling

(defmethod note-focus-in
    ((_port <win32-port>) (sheet <sheet>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (let ((mirror (sheet-mirror sheet))))
  (setf (%focus _port) (and mirror (window-handle mirror)))
  (let ((frame (sheet-frame sheet))))
  (and frame (call-in-frame frame (lambda () (set-focus sheet)))))

(defmethod note-focus-out
    ((_port <win32-port>) (sheet <sheet>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (setf (%focus _port) nil)
  (let ((frame (sheet-frame sheet))))
  (cond ((and frame (not (frame-input-focus frame)))
    (call-in-frame frame (lambda () (remove-focus))))))

(defmethod set-focus
    ((sheet <sheet>)) (declare (dylan-results (set? <boolean>)))
  (let ((parent (sheet-device-parent sheet :error? nil))))
  (and parent (set-focus parent)))

(defmethod set-focus
    ((sheet <mirrored-sheet-mixin>)) (declare (dylan-results (set? <boolean>)))
  (let ((sheet (cond ((sheet-accepts-focus? sheet)
        sheet)
      (t
        (find-child-for-focus sheet))))) (declare (dylan-type sheet (false-or <mirrored-sheet-mixin>))))
  (let ((handle (and sheet (window-handle sheet)))))
  (dylan-case
    (not handle) =>
      (warn "Ignored attempt to set focus to unattached sheet %=" sheet)
      nil
    (equal (getfocus) handle) =>              (funcall ; avoid recursion
      duim-debug-message "'set-focus' avoiding recursion")
      nil
    otherwise =>
      (duim-debug-message "'set-focus' setting focus to %=" sheet)
      (funcall ; Don't check the result, because SetFocus doesn't properly clear
      ; the error code.
      ; check-result("SetFocus", SetFocus(handle));
      setfocus handle)
      t))

(defmethod remove-focus
    () (declare (dylan-results))
  (duim-debug-message "'remove-focus' removing the focus")
  (funcall ; We don't check the return result, because if we remove the focus
  ; when there is no current input focus, it will look like an error
  setfocus $null-hwnd))

; Finds the first mirrored child that can accept the input focus
;---*** The whole way we do this is really horrid
(defmethod find-child-for-focus
    ((sheet <sheet>))
 (declare (dylan-results (child (false-or <mirrored-sheet-mixin>))))
  (let ((child (block return
        (local (local-method find-child ((sheet <sheet>))
                (loop for child :: <sheet> in sheet-children (sheet) do
                  (unless (instance? child <menu>)
                    (find-child child)
                    (let ((mirror (sheet-direct-mirror child))))
                    (when (and (and (instance? mirror <window-mirror>)
                          (sheet-mapped? child))
                          (sheet-accepts-focus? child))
                      (return child))))))
        (find-child sheet)
        nil))))
  ; If the child is a radio button within a radio box, put the focus
  ; on the selected radio button
  (when (instance? child <radio-button>)
    (let ((box (button-gadget-box child))))
    (when (instance? box <radio-box>)
      (let ((selection (gadget-selection box))))
      (let ((index (and (not (empty? selection)) (aref selection 0)))))
      (let ((button (and index (aref (gadget-box-buttons box) index)))))
      (and button (setf child button))))
  child)

; If the focus is set to the top level sheet, try to revert the focus
; to the frame's input focus. If there isn't one, then just use the
; ordinary guessing algorithm.
(defmethod find-child-for-focus
    ((sheet <top-level-sheet>))
 (declare (dylan-results (child (false-or <mirrored-sheet-mixin>))))
  (let ((frame (sheet-frame sheet))))
  (let ((focus (and frame (frame-input-focus frame)))))
  (cond ((instance? focus <mirrored-sheet-mixin>)
    focus)
  (t
    (next-method))))

(defmethod maybe-update-focus
    ((_port <win32-port>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((focus (getfocus))))
  (let ((old-focus (%focus _port))))
  (let ((sheet (handle-sheet focus))))
  (cond (sheet
    (cond ((sheet-ignore-focus-change? sheet)
      (duim-debug-message "Ignoring focus change for %=" sheet)))
    (unless (or (sheet-ignore-focus-change? sheet)
              (equal focus old-focus))
      (let ((new (cond ((sheet-accepts-focus? sheet)
            sheet)
          (t
            (duim-debug-message "Focus set to non-accepting sheet: %=" sheet)
            (find-child-for-focus sheet))))))
      (dylan-case
        new =>
          (duim-debug-message "Focus now set to %=" new)
          (setf (%focus _port) focus)
          (unless (eq new sheet)
            (let ((handle (window-handle new))))
            (and handle (setfocus handle)))
          (setf (port-input-focus _port) new)
        old-focus =>
          (duim-debug-message "Reverting focus from %= back to %="
                             sheet
                             (or (handle-sheet old-focus) old-focus))
          (setfocus old-focus)
        otherwise =>
          nil)))
  (t
    (setf (%focus _port) focus)
    (setf (port-input-focus _port) nil))))

(defmethod sheet-ignore-focus-change?
    ((sheet <sheet>)) (declare (dylan-results (ignore? <boolean>)))
  nil))
