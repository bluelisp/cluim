;;; Module:    win32-duim
;;; Synopsis:  Win32 event processing implementation
;;; Author:    David Gray, Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Win32 events

; The Win32 backend event protocol
(define-protocol <<win32-event-protocol>>
  function (handle-message
    sheet :: <abstract-sheet> message :: <message-type>
     wparam :: <wparam-type> lparam :: <lparam-type>)
 (=> handled? :: <boolean>)
  function (handle-scrolling
    sheet :: <abstract-sheet>
     scroll-code :: <integer> position :: <integer>)
 (=> handled? :: <boolean>)
  function (handle-command
    sheet :: <abstract-sheet> mirror :: <win32-mirror>
     id :: <integer> event :: <integer>)
 (=> handled? :: <boolean>)
  function (handle-notify
    sheet :: <abstract-sheet> mirror :: <win32-mirror>
     wparam :: <wparam-type> lparam :: <lparam-type>
     id :: <integer> event :: <integer>)
 (=> handled? :: <boolean>)
  function (handle-command-for-id
    sheet :: <abstract-sheet> id :: <integer>)
 (=> handled? :: <boolean>)
  function (handle-button
    sheet :: <abstract-sheet>
     button :: <integer> event-class :: <class>
     wparam :: <wparam-type> lparam :: <lparam-type>)
 (=> status :: <lresult-type>))


(defmethod generate-trigger-event
    ((port <win32-port>) (sheet <sheet>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((mirror (sheet-mirror sheet))))
  (when mirror
    (let ((handle (window-handle mirror))))
    (funcall ; Use PostMessage instead of SendMessage so that we return
    ; immmediately, rather than waiting for another thread's
    ; event processing to complete
    postmessage handle $wm-null 0 0)))


; One <LPMSG> object per thread in order to cut down on consing
(defparameter *lpmsg* nil (declare (dylan-modifiers thread)) (declare (dylan-type *lpmsg* (false-or <lpmsg>))))

(defmethod process-next-event
    ((_port <win32-port>) &key timeout) (declare (dylan-modifiers sealed))
 (declare (dylan-results (timed-out? <boolean>)))
  (funcall ;--- We should do something with the timeout
  ignore timeout)
  (let ((pmsg (or *lpmsg* (setf *lpmsg* (make <lpmsg>))))) (declare (dylan-type pmsg <lpmsg>)))
  (cond ((getmessage pmsg          ; message structure
                 $null-hwnd    ; handle of window receiving the message
                 0             ; lowest message to examine
                 0)            ; highest message to examine
    (let ((handle (hwnd-value pmsg))) (declare (dylan-type handle <hwnd>)))
    (let ((sheet (handle-sheet handle))))
    (let ((haccel (or (and sheet (accelerator-table sheet)) $null-haccel))) (declare (dylan-type haccel <haccel>)))
    (cond ((equal (translateaccelerator handle haccel pmsg) $false)
      (when (or (not sheet) (not (process-dialog-message sheet pmsg)))
        (translatemessage pmsg) (funcall ; translates virtual key codes
        dispatchmessage pmsg)   ; dispatches message to window
      ))
    (t
      (duim-debug-message "Translated accelerator event for sheet %=: #x%x"
                         sheet (message-value pmsg))))))
  nil)

(defmethod process-dialog-message
    ((sheet <sheet>) (pmsg <lpmsg>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (handled? <boolean>)))
  (let ((_port (port sheet))))
  (let ((focus (sheet-input-focus (or (and _port (port-input-focus _port)) sheet)))))
  (cond ((sheet-handles-keyboard? focus)
    nil)
  (t
    (let ((top-mirror (top-level-mirror sheet))))
    (block return
      (local (local-method maybe-process-dialog-message
                ((mirror <top-level-mirror>)) (declare (dylan-results))
              (when (isdialogmessage (window-handle mirror) pmsg)
                (return t))
              (do maybe-process-dialog-message
                 (mirror-registered-dialogs mirror))))
      (and top-mirror (maybe-process-dialog-message top-mirror))
      nil))))


; A null dialog procedure that just calls the default procedure
(defmethod null-callback-function
    ((handle <hwnd>)          (; window handle
     message <message-type>) (; type of message
     wparam <wparam-type>)  (; additional information
     lparam <lparam-type>)) (declare (dylan-modifiers sealed))  (declare ; additional information
  (dylan-results (result <lresult-type>)))
  (cond ((dialog-window? handle)
    (defdlgproc handle message wparam lparam))
  (t
    (defwindowproc handle message wparam lparam))))

(define-callback null-proc :: <dlgproc> = null-callback-function)


; This is the callback function that is called by Windows to
; process a Windows message for DispatchMessage.
; Note: the hWnd's mirror can be #f for messages sent while still inside
; CreateWindow before we've had a chance to create the mirror object.
;---*** Maybe we should have a second callback function for dialogs,
;---*** but unfortunately the Win32 FFI only supports one at the moment
;---*** when using 'callback-definer'.
(defmethod window-callback-function
    ((handle <hwnd>)          (; window handle
     message <message-type>) (; type of message
     wparam <wparam-type>)  (; additional information
     lparam <lparam-type>)) (declare (dylan-modifiers sealed))  (declare ; additional information
  (dylan-results (result <lresult-type>)))
  (let ((sheet (handle-sheet handle))))
  (cond ((and sheet (handle-message sheet message wparam lparam))
    0)
  (t
    (default-window-callback handle message wparam lparam))))

; Like 'next-method' for window callbacks...
(defmethod default-window-callback
    ((handle <hwnd>)          (; window handle
     message <message-type>) (; type of message
     wparam <wparam-type>)  (; additional information
     lparam <lparam-type>)) (declare (dylan-modifiers sealed inline))  (declare ; additional information
  (dylan-results (result <lresult-type>)))
  (cond ((dialog-window? handle)
    (defdlgproc handle message wparam lparam))
  (t
    (defwindowproc handle message wparam lparam))))

(define-callback wndproc :: <wndproc> = window-callback-function)

(defmethod handle-message
    ((sheet <sheet>) (message <message-type>)
     (wparam <wparam-type>) (lparam <lparam-type>))
 (declare (dylan-results (handled? <boolean>)))
  (let ((_port (port sheet))))
  (let ((mirror (sheet-direct-mirror sheet))))
  (let ((handle (and mirror (window-handle mirror)))))
  (let ((handled? (block return
        (dylan-select message
          $wm-command =>
            ;--- We might need this so that clicking on a menu button
            ;--- reverts the status bar back to its ordinary state
            (let ((frame (sheet-frame sheet))))
            (when frame
              (setf (frame-status-bar-simple? frame) nil))
            (handle-wm-command sheet wparam lparam)
          $wm-notify =>
            (handle-wm-notify sheet wparam lparam)
          $wm-initmenupopup =>
            ;--- This needs to get handled immediately.  Does it matter
            ;--- that this then isn't running in the user process?
            (let ((menu-handle (as <hmenu> wparam))))
            (let ((menu (handle-sheet menu-handle))))
            (cond (menu
              (handle-menu-update menu))
            (t
              (warn "Ignoring WM_INITMENUPOPUP for unknown menu handle")))
          $wm-menuselect =>
            ;--- This needs to get handled immediately.  Does it matter
            ;--- that this then isn't running in the user process?
            (let ((frame (sheet-frame sheet))))
            (when frame
              (let ((menu-handle (as <hmenu> lparam))))
              (let ((id (loword wparam))))
              (let ((fuflags (hiword wparam))))
              (let ((menu-closed? (and (equal fuflags #xFFFF) (null-pointer? menu-handle)))))
              (let ((button (when (zero? (logand fuflags $mf-popup))
                    (id->gadget sheet id)))))
              (let ((documentation (unless menu-closed?
                    (or (and button (gadget-documentation button)) "")))))
              (update-frame-documentation frame documentation))
            nil
          $wm-erasebkgnd =>
            (cond (mirror
              (let ((hdc (as <hdc> wparam))))
              (erase-background sheet mirror hdc))
            (t
              (warn "Ignoring WM_ERASEBKGND for unknown window handle")))
            t
          $wm-paint =>
            ; Note that Windows takes care of hiding and showing the caret for us...
            (cond (mirror
              (repaint-mirror sheet mirror))
            (t
              (warn "Ignoring WM_PAINT for unknown window handle")))
            t
          $wm-mousemove =>
            (let ((pointer (port-pointer _port))))
            (let ((button-state (key-flags->button-state wparam))) (declare (dylan-type button-state <unsigned-int>)))
            (setf (pointer-button-state pointer) button-state)
            (multiple-value-bind (x y) (lparam-to-xy lparam))
            (cond ((zero? button-state)
              (distribute-event _port
                               (make <pointer-motion-event>
                                    :sheet sheet
                                    :pointer (port-pointer _port)
                                    :x x :y y)))
            (t
              (distribute-event _port
                               (make <pointer-drag-event>
                                    :sheet sheet
                                    :pointer (port-pointer _port)
                                    :button button-state
                                    :x x :y y))))
            t
          $wm-keydown =>
            (handle-key-down sheet wparam lparam)
          $wm-keyup =>
            (handle-key-up sheet wparam lparam)
          $wm-char =>
            (handle-char sheet wparam lparam)
          $wm-syskeydown =>
            (handle-syskey-down sheet wparam lparam)
          $wm-syskeyup =>
            (handle-syskey-up sheet wparam lparam)
          $wm-syschar =>
            (handle-syschar sheet wparam lparam)
          $wm-hotkey =>
            (let ((frame (sheet-frame sheet))))
            (when (and frame (frame-keyboard-interrupt? frame))
              (signal (make <keyboard-interrupt>)))
            t
          $wm-lbuttondown =>
            (handle-button sheet $left-button <button-press-event>
                          wparam lparam)
          $wm-mbuttondown =>
            (handle-button sheet $middle-button <button-press-event>
                          wparam lparam)
          $wm-rbuttondown =>
            (handle-button sheet $right-button <button-press-event>
                          wparam lparam)
          $wm-lbuttonup =>
            (handle-button sheet $left-button <button-release-event>
                          wparam lparam)
          $wm-mbuttonup =>
            (handle-button sheet $middle-button <button-release-event>
                          wparam lparam)
          $wm-rbuttonup =>
            (handle-button sheet $right-button <button-release-event>
                          wparam lparam)
          $wm-lbuttondblclk =>
            (handle-button sheet $left-button <double-click-event>
                          wparam lparam)
          $wm-mbuttondblclk =>
            (handle-button sheet $middle-button <double-click-event>
                          wparam lparam)
          $wm-rbuttondblclk =>
            (handle-button sheet $right-button <double-click-event>
                          wparam lparam)
          $wm-hscroll , $wm-vscroll =>
            (handle-wm-scroll sheet wparam lparam)
          $wm-mousewheel =>
            (handle-wm-mousewheel sheet wparam lparam)
          $wm-size =>
            (let ((frame (and (instance? sheet <top-level-sheet>) (sheet-frame sheet)))))
            (when frame
              (let ((width (loword lparam))))
              (let ((height (hiword lparam))))
              (dylan-select wparam
                $size-restored , $size-maximized =>
                  (cond (mirror
                    (when (not (frame-iconified? frame))
                      (funcall ; When we've got a maximized frame that was iconified,
                      ; and we're now deiconifying, don't do re-layout
                      handle-resize sheet mirror width height))
                    (when (frame-mapped? frame)         (setf (funcall ; i.e., mapped or iconified
                      frame-maximized? frame) (eq wparam $size-maximized))
                      (setf (frame-iconified? frame) nil))
                    t)
                  (t
                    (warn "Ignoring SIZE_RESTORED or SIZE_MAXIMIZED for unknown window handle")))
                $size-minimized =>
                  (cond (mirror
                    (when (frame-mapped? frame)         (setf (funcall ; i.e., mapped
                      frame-iconified? frame) t))
                    t)
                  (t
                    (warn "Ignoring SIZE_MINIMIZED for unknown window handle")))
                otherwise =>
                  nil))
          $wm-move =>
            (let ((frame (and (instance? sheet <top-level-sheet>) (sheet-frame sheet)))))
            ; We only handle these messages for mapped frames, since
            ; we only care about the user moving the whole frame
            (when (and frame (frame-mapped? frame))
              (multiple-value-bind (x y) (lparam-to-xy lparam))
              (handle-move sheet mirror x y))
          $wm-getminmaxinfo =>
            ; Return the min/max size of a window
            (when (instance? sheet <top-level-sheet>)
              (let ((size-info (make <lpminmaxinfo> :address lparam))))
              (let ((max-pos (ptmaxposition-value size-info))))
              (let ((max-size (ptmaxsize-value size-info))))
              (let ((min-track-size (ptmintracksize-value size-info))))
              (let ((max-track-size (ptmaxtracksize-value size-info))))
              (let ((space-req (compose-space sheet))))
              (multiple-value-bind (width min-width max-width height min-height max-height) (space-requirement-components sheet space-req))
              (ignore width height)
              (when (>= min-width $fill) (setf min-width 1))
              (when (>= min-height $fill) (setf min-height 1))
(setf (x-value #| Workaround: since we don't support multiple displays, limiting
   the size of windows to the size of the primary display is annoying.
   Windows can't be made bigger than the primary display on the secondary
   display, which might be larger.   --andreas 20070223
              let (display-width, display-height) = display-size(display(sheet));
              when (max-width  >= $fill) max-width  := display-width  end;
              when (max-height >= $fill) max-height := display-height end;
              min!(min-width,  display-width);
              min!(min-height, display-height);
              min!(max-width,  display-width);
              min!(max-height, display-height);
|#
              // Don't set the x and y position, since Windows should have
              // passed in reasonable values for those
              max-size) max-width)
              (setf (y-value max-size) max-height)
              (setf (x-value min-track-size) min-width)
              (setf (y-value min-track-size) min-height)
              (setf (x-value max-track-size) max-width)
              (setf (y-value max-track-size) max-height)
              t)
          $wm-setcursor =>
            (let ((pointer (port-pointer _port))))
            (let ((cursor (pointer-cursor pointer))))
            (unless (eq cursor :|default|)       ; Windows does this case for us...
              (let ((hcursor (progn
                    (cond ((eq cursor (%last-cursor _port))
                      (%last-hcursor _port))
                    (t
                      (let ((hcursor (realize-cursor _port cursor))) (declare (dylan-type hcursor <hcursor>)))
                      (setf (%last-cursor _port) cursor)
                      (setf (%last-hcursor _port) hcursor)
                      hcursor))))) (declare (dylan-type hcursor <hcursor>)))
              (setcursor hcursor))
          $wm-setfocus =>
            (funcall ; Note that we never set 'frame-input-focus' -- that only gets
            ; done by user-level code
            duim-debug-message "Got a WM_SETFOCUS for %= (accept it?: %=)"
                               sheet
                               (sheet-accepts-focus? sheet))
            (cond ((and (instance? sheet <top-level-sheet>) (%needs-activation? sheet))
              (setf (%needs-activation? sheet) nil)
              (note-sheet-activated sheet))
            (t
              (let ((frame (sheet-frame sheet))))
              (when frame
                ; Install the caret into the window with the focus
                (let ((caret (sheet-caret sheet))))
                (when (and (caret? caret) (caret-visible? caret))
                  (multiple-value-bind (width height) (caret-size caret))
                  (check-result "CreateCaret"
                               (createcaret handle $null-bitmap width height))
                  (setf (%caret-sheet _port) sheet)
                  (multiple-value-bind (x y) (caret-position caret))
                  (do-set-caret-position caret x y)
                  (do-show-caret caret)))))
            t
          $wm-killfocus =>
            (funcall ; Remove the caret from the window that's losing the focus
            duim-debug-message "Got a WM_KILLFOCUS for %=" sheet)
            (let ((caret (sheet-caret sheet))))
            (when (and (caret? caret) (caret-visible? caret))
              (do-hide-caret caret)
              (funcall ; Don't error check, since we sometimes call this when
              ; there is no Windows caret around
              destroycaret)
              (setf (%caret-sheet _port) nil))
            t
          $wm-activate =>
            ; Always reset the modifier and buttons states so that they
            ; aren't "sticky" across frames
            (let ((pointer (port-pointer _port))))
            (setf (port-modifier-state _port) 0)
            (setf (pointer-button-state pointer) 0)
            (setf (%alt-key-state _port) nil)
            (setf (%wm-char-state _port) 0)
            (setf (%extended-key-state _port) nil)
            ; Notify the frame that its focus has been gained or lost
            (let ((frame (and (instance? sheet <top-level-sheet>) (sheet-frame sheet)))))
            (when frame
              (let ((factive (loword wparam))))
              (dylan-select factive
                $wa-inactive =>
                  (duim-debug-message "Got a WM_ACTIVATE to deactivate %=" frame)
                  (setf (pointer-grabbed? pointer) nil)
                  (note-sheet-deactivated sheet)
                otherwise =>
                  (duim-debug-message "Got a WM_ACTIVATE to activate %=" frame)
                  (setf (%needs-activation? ; We would like to call 'note-sheet-activated' here,
                  ; but the problem is that Windows is going to try to
                  ; manage the focus a bit for us, so we'll end up getting
                  ; a WM_KILLFOCUS message on the window we just set the
                  ; focus for!  Instead, note that we need to set the focus
                  ; the first time we see WM_SETFOCUS on the top-level sheet.
                  sheet) t)))
            nil                         ; Windows still has work to do...
          $wm-enable =>
            ; If enabling/disabling a frame, update the frame's state
            (let ((frame (and (instance? sheet <top-level-sheet>) (sheet-frame sheet)))))
            (when frame
              (let ((enabled? (not (zero? wparam)))))
              (setf (frame-enabled? frame) enabled?))
            nil
          $wm-close =>
            (funcall ; If the user asked to close via the window manager, just call
            ; 'exit-frame' on the frame.  'exit-frame' will take care of
            ; exiting the frame in an orderly way, destroying its sheets.
            ;---*** What if there's more than one "top level" sheet, e.g., MDI?
            duim-debug-message "WM_CLOSE event received for %=" sheet)
            (let ((frame (and (instance? sheet <top-level-sheet>) (sheet-frame sheet)))))
            (when frame
              (duim-debug-message "Exiting frame %=" frame)
              (exit-frame frame :destroy? t))
            t
          $wm-destroy =>
            (funcall ; If the 'top-level' frame has been destroyed (i.e. one with no owner)
            ; then we should quit the application.
            duim-debug-message "Handling WM_DESTROY for %=" sheet)
            (let ((frame (and (instance? sheet <top-level-sheet>) (sheet-frame sheet)))))
            (when frame
              (funcall ; At this point, 'sheet' is the frame's top-level sheet
              unregister-keyboard-interrupt-handler _port sheet)
              (note-win32-frame-destroyed frame)
              (note-mirror-destroyed sheet mirror))
            t
          otherwise =>
            nil)
      (dylan-cleanup
        (when mirror
          (funcall ; If a DC was allocated during the processing of an event, release
          ; it before returning to the operating system.  This also has the
          ; effect of invalidating the drawing state cache.
          release-dc mirror)))))))
  (and handled? t))

(defmethod handle-wm-command
    ((sheet <sheet>) (wparam <wparam-type>) (lparam <lparam-type>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (let ((handle (as <hwnd> lparam))) (declare (dylan-type handle <hwnd>)))
  (let ((wmid (loword wparam))) (declare (dylan-type wmid <integer>)))
  (let ((wmevent (hiword wparam))) (declare (dylan-type wmevent <integer>)))
  (dylan-case
    (null-handle? handle) =>
      ; Once upon a time, the second case used 'handle-accelerator-command',
      ; but it was exactly the same as 'handle-command-for-id', so we flushed it
      (dylan-select wmevent
        0 => (handle-command-for-id sheet wmid)
        1 => (handle-command-for-id sheet wmid))
    otherwise =>
      (let ((mirror (window-mirror handle))))
      (cond (mirror
        (let ((sheet (mirror-sheet mirror))))
        (handle-command sheet mirror wmid wmevent))
      (t
        (warn "Ignored WM_COMMAND #x%x for window with no mirror" wmevent)))))

(defmethod handle-wm-notify
    ((sheet <sheet>) (wparam <wparam-type>) (lparam <lparam-type>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (ignore sheet)
  (let ((nmhdr (make <lpnmhdr> :address lparam))) (declare (dylan-type nmhdr <lpnmhdr>)))
  (let ((handle (hwndfrom-value nmhdr))))
  (let ((id (idfrom-value nmhdr))))
  ; The code field is declared as UINT, but the defined code values
  ; are all negative integers, so we need to transform the representation
  ; of code accordingly
  (let ((code-shift (- $machine-word-size (* (size-of <uint>) 8)))))
  (let ((code (as <integer>
                (%shift-right (%shift-left (code-value nmhdr) code-shift)
                             code-shift)))))
  (dylan-case
    (null-handle? handle) =>
      (warn "Unexpectedly got a null handle from WM_NOTIFY")
      nil
    otherwise =>
      (let ((mirror (window-mirror handle))))
      (cond (mirror
        (let ((sheet (mirror-sheet mirror))))
        (handle-notify sheet mirror wparam lparam id code))
      (t
        (warn "Ignored WM_NOTIFY #x%x for window with no mirror" code)))))

(defmethod handle-wm-scroll
    ((sheet <sheet>) (wparam <wparam-type>) (lparam <lparam-type>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (let ((control (as <hwnd> lparam))))
  (let ((scroll-code (loword wparam))))
  (let ((pos (hiword wparam))))
  (let ((scroll-bar (handle-sheet control))))
  (cond (scroll-bar
    (handle-scrolling scroll-bar scroll-code pos))
  (t
    (warn "Ignored WM_SCROLL event #x%x on %s for window with no mirror"
         scroll-code sheet)
    nil)))

(defmethod handle-wm-mousewheel
    ((sheet <sheet>) (wparam <wparam-type>) (lparam <lparam-type>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (warn "Ignored WM_MOUSEWHEEL event for non-scrolling window %s"
       sheet))

#| This implementation has several bugs:

   * HIWORD is supposed to return a signed value, not an unsigned value
   * It should query SPI_GETWHEELSCROLLLINES to figure out how many lines
     to scroll
   * It should use the GET_WHEEL_DELTA_PARAM macro to compute number of increments
   * It should support freely-rotating wheels
   * It should scroll three lines at once, not line per line

At the moment, we scroll three lines per event we get, and forget about the proper
computation. FIXME.

--andreas, 20060504 |#
(defmethod handle-wm-mousewheel
    ((sheet <scrolling-sheet-mixin>) (wparam <wparam-type>) (lparam <lparam-type>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (let ((scroll-bar (or (sheet-vertical-scroll-bar sheet) (sheet-horizontal-scroll-bar sheet)))))
  (cond ((sheet-vertical-scroll-bar sheet)
    (let ((distance (hiword wparam))))
    (cond ((> distance 32768)
      (scroll-down-line (sheet-vertical-scroll-bar sheet))
      (scroll-down-line (sheet-vertical-scroll-bar sheet))
      (scroll-down-line (sheet-vertical-scroll-bar sheet)))
    (t
      (scroll-up-line (sheet-vertical-scroll-bar sheet))
      (scroll-up-line (sheet-vertical-scroll-bar sheet))
      (scroll-up-line (sheet-vertical-scroll-bar sheet))))
    t)
  (t
    nil)))

(defmethod handle-command
    ((sheet <sheet>) (mirror <win32-mirror>)
     (id <integer>) (event <integer>))
 (declare (dylan-results (handled? <boolean>)))
  (ignore mirror)
  (warn "No command handler for %= with event %x, id %x"
       sheet event id)
  nil            ;---*** What to do here?
)

(defmethod handle-notify
    ((sheet <sheet>) (mirror <win32-mirror>)
     (wparam <wparam-type>) (lparam <lparam-type>)
     (id <integer>) (code <integer>))
 (declare (dylan-results (handled? <boolean>)))
  (ignore mirror wparam lparam)
  (warn "No WM_NOTIFY handler for %= with event %x, id %x"
       sheet code id)
  nil            ;---*** What to do here?
)

(defmethod handle-resize
    ((sheet <sheet>) (mirror <win32-mirror>)
     (width <integer>) (height <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (handled? <boolean>)))
  (multiple-value-bind (old-width old-height) (box-size (%region mirror)))
  (unless (and (equal width old-width) (equal height old-height))
    (duim-debug-message "%= resized to %dx%d but WM_SIZE said %dx%d"
                       sheet old-width old-height width height))
  t)

(defmethod repaint-mirror
    ((sheet <sheet>) (mirror <window-mirror>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((handle (window-handle mirror))))
  (with-stack-structure ps :: <lppaintstruct>
    (let ((old-hdc (%dc mirror))))
    (let ((hdc (beginpaint handle ps))) (declare (dylan-type hdc <hdc>)))
    (check-result "BeginPaint" hdc)
    (let ((lprect (rcpaint-value ps))) (declare (dylan-type lprect <lprect>)))
    (block
      (setf (%dc ;--- Maybe should do 'invalidate-cached-drawing-state' here?
      mirror) hdc)
      (let ((region (make-bounding-box (left-value lprect) (top-value lprect)
                            (right-value lprect) (bottom-value lprect)))))
      (duim-debug-message "Repainting %= in box (%d,%d):(%d,%d)"
                         sheet
                         (left-value lprect) (top-value lprect)
                         (right-value lprect) (bottom-value lprect))
      (funcall ; We call 'handle-event' instead of 'distribute-event' because we
      ; want the repainting to happen between BeginPaint and EndPaint
      handle-event (event-handler sheet)
                   (make <window-repaint-event>
                        :sheet sheet
                        :region region))
    (dylan-cleanup
      (endpaint handle ps)
      (unless (equal hdc old-hdc)
        (let ((medium (and (sheet-has-medium? sheet) (sheet-medium sheet)))))
        (when medium
          (setf (medium-drawing-state-cache medium) 0))
        (setf (%dc mirror) old-hdc))))))


(defmethod handle-button
    ((sheet <sheet>) (button <integer>) (event-class <class>)
     (wparam <wparam-type>) (lparam <lparam-type>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (status <lresult-type>)))
  (let ((_port (port sheet))))
  (let ((pointer (port-pointer _port))))
  (let ((modifier-state (key-flags->modifier-state wparam))) (declare (dylan-type modifier-state <unsigned-int>)))
  (let ((button-state (key-flags->button-state wparam))) (declare (dylan-type button-state <unsigned-int>)))
  (setf (port-modifier-state _port) modifier-state)
  (setf (pointer-button-state pointer) button-state)
  (multiple-value-bind (x y) (lparam-to-xy lparam))
  (distribute-event _port
                   (make event-class
                        :sheet sheet
                        :pointer pointer
                        :button button
                        :modifier-state modifier-state
                        :x x :y y))
  0)

(defun key-flags->modifier-state
    ((flags <unsigned-int>)) (declare (dylan-results (modifier-state <unsigned-int>)))
  (let ((modifier-state 0)) (declare (dylan-type modifier-state <unsigned-int>)))
  (when (not (zero? (logand flags $mk-control)))
    (setf modifier-state $control-key))
  (when (not (zero? (logand flags $mk-shift)))
    (setf modifier-state (logior modifier-state $shift-key)))
  modifier-state)

(defun key-flags->button-state
    ((flags <unsigned-int>)) (declare (dylan-results (button-state <unsigned-int>)))
  (let ((button-state 0)) (declare (dylan-type button-state <unsigned-int>)))
  (when (not (zero? (logand flags $mk-lbutton)))
    (setf button-state (logior button-state $left-button)))
  (when (not (zero? (logand flags $mk-mbutton)))
    (setf button-state (logior button-state $middle-button)))
  (when (not (zero? (logand flags $mk-rbutton)))
    (setf button-state (logior button-state $right-button)))
  button-state)
