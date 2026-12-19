;;; Module:       duim-deuce-internals
;;; Synopsis:     DUIM back-end for Deuce
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ DUIM sheets for a Deuce window

;--- Perhaps only <deuce-gadget> should be a subclass of <text-gadget>?
(defclass <deuce-pane>
    (<basic-window> <text-gadget> <drawing-pane>) ((dylan-slot
  sealed constant slot gadget-value-type :: <type> = <string> ,
    :init-keyword :value-type) (dylan-slot
  sealed slot gadget-columns :: false-or (<integer>) = nil ,
    :init-keyword :columns) (dylan-slot
  sealed slot gadget-lines :: false-or (<integer>) = nil ,
    :init-keyword :lines) (dylan-slot
  sealed slot %last-event = nil) (dylan-slot
  sealed slot %horizontal-scroll-bar = nil) (dylan-slot
  sealed slot %vertical-scroll-bar = nil) (dylan-slot
  sealed slot %caret-visible = t) (dylan-slot
  ; keyword foreground: = $black;        // leave this to 'port-default-foreground'...
  ; keyword background: = $white;        // leave this to 'port-default-background'...
  keyword :caret = t) (dylan-slot
  keyword :cursor = :|i-beam|)) (declare (dylan-modifiers open abstract)))

(defmethod gadget-id
    ((window <deuce-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results client))
  nil)

(defmethod gadget-client
    ((window <deuce-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results client))
  nil)

(defmethod gadget-documentation
    ((window <deuce-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results documentation))
  nil)


; A <simple-deuce-pane> must be contained in a Deuce frame
(defclass <simple-deuce-pane>
    (<deuce-pane>) () (declare (dylan-modifiers sealed)))

(defmethod make
    ((class (eql <deuce-pane>)) &rest initargs &key &allow-other-keys) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (pane <simple-deuce-pane>)))
  (apply make <simple-deuce-pane> initargs))

(define-domain make sealed singleton (<simple-deuce-pane>))
(define-domain initialize sealed <simple-deuce-pane>)


; A <deuce-gadget> can be contained anywhere
; Note that users of <deuce-gadget> should establish a handler for <command-error>
(defclass <deuce-gadget>
    (<editor-state-mixin> <deuce-pane>) ((dylan-slot
  sealed slot gadget-id = nil ,
    :init-keyword :id) (dylan-slot
  sealed slot gadget-client = nil ,
    :init-keyword :client) (dylan-slot
  sealed slot gadget-documentation :: false-or (<string>) = nil ,
    :init-keyword :documentation) (dylan-slot
  ; When a Deuce gadget gets the focus, we need to ignore the
  ; accelerators of the owning frame.  Ditto for Alt=Meta.
  sealed slot %accelerators = nil) (dylan-slot
  sealed slot %alt-is-meta? = nil) (dylan-slot
  ;--- Record the frame, so that we can handle focus out events even
  ;--- after the gadget has been detached.
  sealed slot %frame :: false-or (<frame>) = nil)) (declare (dylan-modifiers open abstract)))

(defparameter *gadget-buffer-count* 0 (declare (dylan-type *gadget-buffer-count* <integer>)))

(defmethod initialize
    ((window <deuce-gadget>)
     &key (value $unsupplied) (text $unsupplied) read-only?) (declare (dylan-results))
  (setf (window-frame window) window)
  (setf (frame-window window) window)
  (next-method)
  (dynamic-bind (equal *editor-frame* (window-frame window))
    (inc! *gadget-buffer-count*)
    (let ((name (format-to-string "Gadget %d" *gadget-buffer-count*))))
    (let ((buffer (make-empty-buffer <non-file-buffer>
                                   :name name
                                   :anonymous? t))))
    (setf (buffer-read-only? buffer) read-only?)
    (dynamic-bind (equal *buffer* buffer)
      (select-buffer window buffer)
      (dylan-case
        (supplied? value) =>
          (setf (gadget-value window :do-callback? nil) value)
        (supplied? text) =>
          (setf (gadget-text window :do-callback? nil) text)
        otherwise =>
          nil))))


(defclass <simple-deuce-gadget>
    (<deuce-gadget>) () (declare (dylan-modifiers sealed)))

(defmethod make
    ((class (eql <deuce-gadget>)) &rest initargs &key &allow-other-keys) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (pane <simple-deuce-gadget>)))
  (apply make <simple-deuce-gadget> initargs))

(define-domain make sealed singleton (<simple-deuce-gadget>))
(define-domain initialize sealed <simple-deuce-gadget>)


(defmethod do-compose-space
    ((pane <deuce-pane>) &key width height) (declare (dylan-modifiers sealed))
 (declare (dylan-results (space-req <space-requirement>)))
  (let ((style (or (default-text-style pane)
              (make-duim-text-style nil (window-default-font pane))))))
  (multiple-value-bind (font fw fh fa fd) (font-metrics style (port pane)))
  (ignore font fa fd)
  (let ((nlines (gadget-lines pane))))
  (let ((ncols (gadget-columns pane))))
  (when (and nlines (not height)) (setf height (* nlines fh)))
  (when (and ncols (not width)) (setf width (* ncols fw)))
  (local (local-method constrain-size
            ((size <integer>) (minimum <integer>) (maximum <integer>))
         (declare (dylan-results (size <integer>)))
          (max minimum (min maximum size))))
  (let ((min-chars 25)))
  (let ((min-lines 3)))
  (let ((extra-height 6)))
  (let ((min-width (* min-chars fw))))
  (let ((max-width $fill)))
  (let ((min-height (+ (* min-lines fh) extra-height))))
  (let ((max-height $fill)))
  (let ((width (constrain-size (or width min-width) min-width max-width))))
  (let ((height (constrain-size (or height min-height) min-height max-height))))
  (make <space-requirement>
       :width width :min-width min-width :max-width max-width
       :height height :min-height min-height :max-height max-height))

(defmethod do-destroy-sheet
    ((sheet <deuce-pane>)) (declare (dylan-results))
  (let ((frame (window-frame sheet))))        ; ~= sheet-frame for <deuce-gadget>
  (when frame
    ; If this window is going away, stop tracking it
    (let ((windows (editor-windows (frame-editor frame)))))
    (remove! windows sheet))
  (next-method))

(defmethod do-destroy-sheet
    ((sheet <deuce-gadget>)) (declare (dylan-results))
  (let ((frame (window-frame sheet))))        ; ~= sheet-frame for <deuce-gadget>
  (when frame
    ; Deuce gadgets act as Deuce frames, so we need to stop tracking
    ; the gadget-as-frame, too
    (let ((frames (editor-frames (frame-editor frame)))))
    (remove! frames sheet))
  (next-method))

(defmethod deuce/window-enabled?
    ((window <deuce-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (enabled? <boolean>)))
  (and (port window) (sheet-mapped? window)))

(defmethod deuce/window-occluded?
    ((window <deuce-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (enabled? <boolean>)))
  (let ((frame (sheet-frame window))))
  (or (not frame) (frame-occluded? frame)))

(defmethod deuce/window-size
    ((window <deuce-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (width <integer>) (height <integer>)))
  (box-size (sheet-region window)))

(defmethod deuce/window-viewport-size
    ((window <deuce-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (width <integer>) (height <integer>)))
  (box-size (sheet-viewport-region window)))


; Arrange for redisplay to happen in the correct thread
(defmethod redisplay-window-within-frame
    ((frame <editor-state-mixin>) (window <deuce-pane>)
     &key (move-point? nil) (move-viewport? t)) (declare (dylan-results))
  (when (sheet-mapped? window)
    (let ((window-frame (sheet-frame window))))
    (when window-frame
      (cond ((eq (frame-thread window-frame) (current-thread))
        (do-redisplay-window window :move-point? move-point? :move-viewport? move-viewport?))
      (t
        (call-in-frame window-frame do-redisplay-window window
                      :move-point? move-point? :move-viewport? move-viewport?))))))


; By default, display simple messages in the status bar, if there is one.
; We do this even for embedded <deuce-gadget> panes because it's better
; than throwing away the message altogether.
(defmethod deuce/display-message
    ((window <deuce-pane>) (format-string <string>) &rest format-args) (declare (dylan-results))
  (let ((frame (sheet-frame window))))
  (when frame
    (let ((status-bar (frame-status-bar frame))))
    (when status-bar
      (let ((string (apply format-to-string format-string format-args))))
      (setf (gadget-label status-bar) string))))

; Like 'display-message', but it beeps in addition to displaying the error
(defmethod deuce/display-error-message
    ((window <deuce-pane>) (format-string <string>) &rest format-args) (declare (dylan-results))
  (beep window)
  (apply deuce/display-message window format-string format-args))


; Display the buffer name in the frame title area
(defmethod deuce/display-buffer-name
    ((window <deuce-pane>) (buffer (false-or <basic-buffer>))) (declare (dylan-results))
  (let ((frame (sheet-frame window))))
  (when frame
    (let ((string (cond (buffer (buffer-name buffer)) (t "")))))
    (setf (frame-title frame) string)))

; In an embedded Deuce gadget, there's definitely no place to do this
(defmethod deuce/display-buffer-name
    ((window <deuce-gadget>) (buffer (false-or <basic-buffer>))) (declare (dylan-results))
  (ignore buffer)
  nil)


;/ Scrolling

; Note that there is an asymmetry in the behavior of horizontal and vertical
; scrolling in Deuce.  Deuce does its own vertical scrolling, and it maintains
; the vertical scroll position in lines.  Deuce simply uses DUIM to do horizontal
; scrolling, and so the horizontal scroll position is maintained in pixels.

; We manage vertical scrolling by hand, and let DUIM take care of
; horizontal scrolling
(defmethod initialize-scrolling
    ((scroller <scroller>) (window <deuce-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((viewport (sheet-viewport window))))
  (let ((hscroll (sheet-horizontal-scroll-bar viewport))))
  (let ((vscroll (sheet-vertical-scroll-bar viewport))))
  (setf (%horizontal-scroll-bar window) hscroll)
  (setf (%vertical-scroll-bar window) vscroll)
  (setf (gadget-value-changed-callback vscroll) scroll-window-vertically)
  (setf (gadget-value-changing-callback vscroll) scroll-window-vertically)
  (setf (gadget-client vscroll) window)
  ; Now make DUIM think that the scroll bar is just plain gone
  ; WTF??
  ; sheet-vertical-scroll-bar(viewport) := #f
)

(defmethod sheet-scrolls-vertically?
    ((window <deuce-pane>)) (declare (dylan-results (true? <boolean>)))
  (not (eq (%vertical-scroll-bar window) nil)))

(defmethod sheet-scrolls-horizontally?
    ((window <deuce-pane>)) (declare (dylan-results (true? <boolean>)))
  (not (eq (%horizontal-scroll-bar window) nil)))

; NB: 'total-columns' and 'visible-columns' are in pixels
(defmethod deuce/update-scroll-bar
    ((window <deuce-pane>) (which (eql :|horizontal|))
     (total-columns <integer>) (position <integer>) (visible-columns <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (multiple-value-bind (width height) (box-size (sheet-region window)))
  (multiple-value-bind (vwidth vheight) (box-size (sheet-viewport-region window)))
  (ignore vheight)
  ; Make sure the window's width never gets smaller than the viewport
  (let ((new-width (max vwidth total-columns))))
  (let ((new-height height)))
  ; Update the horizontal scroll bar by updating the Deuce window region
  (unless (equal new-width width)
    (setf (sheet-region window) (set-box-size (sheet-region window) new-width new-height))
    (let ((scroll-bar (%horizontal-scroll-bar window))))
    (when scroll-bar
      ; If no position was supplied, use the current one
      (when (< position 0)
        (multiple-value-bind (x y) (scroll-position window))
        (ignore y)
        (setf position x))
      (update-scroll-bar scroll-bar 0 total-columns position (+ position visible-columns)))))

; NB: 'total-lines' and 'visible-lines' are in lines
(defmethod deuce/update-scroll-bar
    ((window <deuce-pane>) (which (eql :|vertical|))
     (total-lines <integer>) (position <integer>) (visible-lines <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  ; Update the vertical scroll bar directly
  (let ((scroll-bar (%vertical-scroll-bar window))))
  (when scroll-bar
    (let ((contents-start 0)))
    (let ((contents-end (max (- total-lines 1) 0))))
    (let ((visible-start position)))
    (let ((visible-end (max (- (+ position visible-lines) 1) 0))))
    (update-scroll-bar scroll-bar contents-start contents-end visible-start visible-end)))

(defmethod deuce/scroll-position
    ((window <deuce-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (x <integer>) (y <integer>)))
  (scroll-position window))

(defmethod deuce/set-scroll-position
    ((window <deuce-pane>) (x (false-or <integer>)) (y (false-or <integer>))) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (multiple-value-bind (sx sy) (scroll-position window))
  (set-scroll-position window (or x sx) (or y sy)))

; This gets called only via the vertical scroll bar's value-change callback
(defmethod scroll-window-vertically
    ((scroll-bar <scroll-bar>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((window (gadget-client scroll-bar))))
  (with-editor-state-bound (equal buffer window)
    (let ((n-lines (window-n-display-lines window))) (declare (dylan-type n-lines <integer>)))
    ; DUIM scroll bars might have floating values in them.
    ; Furthermore, 'scroll-by-pixels' might go negative if
    ; the Deuce pane isn't an integral number of lines high
    (let ((frame (window-frame window))))
    (let ((move-point? (scrolling-moves-point? (editor-policy (frame-editor frame))))))
    (let ((old-line (window-line-number window))) (declare (dylan-type old-line <integer>)))
    (let ((new-line (max 0 (floor (gadget-value scroll-bar))))) (declare (dylan-type new-line <integer>)))
    (let ((n (- new-line old-line))) (declare (dylan-type n <integer>)))
    (cond ((< (abs n) n-lines)
      (funcall ; Scrolling less than one screenful, do it the fast way
      scroll-n-lines window n :move-point? move-point?))
    (t
      (let ((line (line-index->line buffer new-line
                                  :skip-test (rcurry line-invisible-in-window? window)))))
      (when line
        (when move-point?
          (move-point! (line-start line) :window window))
        (recenter-window window line :|top|)
        (setf (window-centering-fraction window) nil)
        (queue-redisplay window $display-all)
        (redisplay-window window :move-point? move-point? :move-viewport? nil))))))

(defmethod line-scroll-amount
    ((window <deuce-pane>) (orientation <gadget-orientation>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (amount <integer>)))
  (dylan-select orientation
    :|horizontal| =>
      ; Scroll horizontally by one character width (in pixels)
      (let ((font (window-default-font window))))
      (multiple-value-bind (font-width font-height) (deuce/font-metrics window font))
      (ignore font-height)
      font-width
    :|vertical| =>
      ; Scroll vertically by one line (in lines)
      1))

(defmethod page-scroll-amount
    ((window <deuce-pane>) (orientation <gadget-orientation>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (amount <integer>)))
  (dylan-select orientation
    :|horizontal| =>
      ; Scroll horizontally by one page width (in pixels)
      (multiple-value-bind (width height) (deuce/window-size window))
      (ignore height)
      width
    :|vertical| =>
      (- (funcall ; Scroll vertically by one page (in lines)
      window-n-display-lines window) 1)))


;/ Clipboard

(defmethod add-to-clipboard
    ((window <deuce-pane>) (data <string>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (with-clipboard (equal clipboard window)
    (add-clipboard-data clipboard data)))

;--- It's too bad that we have to coerce intervals to strings
(defmethod add-to-clipboard
    ((window <deuce-pane>) (data <interval>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (with-clipboard (equal clipboard window)
    (add-clipboard-data clipboard (as <string> data))))

;--- Right now we only support strings
(defmethod get-from-clipboard
    ((window <deuce-pane>) (class (subclass <string>))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (data (false-or <string>))))
  (let ((data (with-clipboard (equal clipboard window)
               (get-clipboard-data-as class clipboard)))))
  ; If there's a Return character in the clipboard data,
  ; fix newline sequences to conform to Deuce's conventions.
  (when (and data (position data #\Return))
    (let ((length (size data))) (declare (dylan-type length <integer>)))
    (let ((sv (make <stretchy-vector>))) (declare (dylan-type sv <stretchy-object-vector>)))
    (loop for i :: <integer> from 0 below length do
      (let ((ch (aref data i))) (declare (dylan-type ch <character>)))
      (cond ((equal ch #\Return)
        ; If we found a '\r' that's not followed by a '\n',
        ; convert it to a '\n'.  If it is followed by a '\n',
        ; just skip over it.
        (when (or (equal i (- length 1)) (not (equal (aref data (+ i 1)) #\Newline)))
          (add! sv #\Newline)))
      (t
        (add! sv ch))))
    (setf data (as <string> sv)))
  data)


;/ Cursors and carets

(defmethod deuce/cursor-position
    ((window <deuce-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (x <integer>) (y <integer>)))
  (let ((pointer (port-pointer (port window)))))
  (pointer-position pointer :sheet window))

(defmethod deuce/set-cursor-position
    ((window <deuce-pane>) (x <integer>) (y <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((pointer (port-pointer (port window)))))
  (set-pointer-position pointer x y :sheet window))

(defmethod deuce/do-with-busy-cursor
    ((window <deuce-pane>) (continuation <function>)) (declare (dylan-modifiers sealed)) (declare (dylan-results &rest values))
  (let ((frame (sheet-frame window))))
  (with-busy-cursor frame
    (continuation)))

(defmethod deuce/caret-position
    ((window <deuce-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (x <integer>) (y <integer>)))
  (let ((caret (sheet-caret window))))
  (cond ((caret? caret) (caret-position caret))
  (t (values 0 0))))

(defmethod deuce/set-caret-position
    ((window <deuce-pane>) (x <integer>) (y <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((caret (sheet-caret window))))
  (when (caret? caret)
    (set-caret-position caret x y)))

(defmethod deuce/caret-size
    ((window <deuce-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (width <integer>) (height <integer>)))
  (let ((caret (sheet-caret window))))
  (cond ((caret? caret) (caret-size caret))
  (t (values 0 0))))

(defmethod deuce/set-caret-size
    ((window <deuce-pane>) (width <integer>) (height <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((caret (sheet-caret window))))
  (when (caret? caret)
    (set-caret-size caret width height)))

(defmethod deuce/show-caret
    ((window <deuce-pane>) &key tooltip?) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((caret (sheet-caret window))))
  ; The caret can be #t during sheet bootstrapping, so watch out
  (when (and (caret? caret) (not (%caret-visible window)))
    (setf (%caret-visible window) t)
    (setf (caret-visible? caret :tooltip? tooltip?) t)))

(defmethod deuce/hide-caret
    ((window <deuce-pane>) &key tooltip?) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((caret (sheet-caret window))))
  ; The caret can be #t during sheet bootstrapping, so watch out
  (when (and (caret? caret) (%caret-visible window))
    (setf (%caret-visible window) nil)
    (setf (caret-visible? caret :tooltip? tooltip?) nil)))


;/ Repaint handling

(defmethod handle-repaint
    ((sheet <deuce-pane>) (medium <medium>) (region <region>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (funcall ;--- It would be more efficient to obey the region...
  ignore region)
  ; Simple enough -- just redraw the existing display lines
  (with-editor-state-bound sheet
    (let ((frame (window-frame sheet))))        ; ~= sheet-frame for <deuce-gadget>
    (let ((move-point? (scrolling-moves-point? (editor-policy (frame-editor frame))))))
    (do-redisplay-window sheet :redisplay? t :move-point? move-point? :move-viewport? nil)))

;---*** The real bugfix is in DUIM, but I need this for debugging purposes
;---*** Remove this once the DUIM fix is in place
(defmethod handle-event
    ((viewport <viewport>) (event <window-repaint-event>)) (declare (dylan-modifiers sideways)) (declare (dylan-results))
  nil)

(defmethod handle-event
    ((sheet <deuce-pane>) (event <window-configuration-event>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  ; Force the display lines for the window to be recomputed
  ; We'll get a repaint event, so no need to actually do the redisplay yet
  (with-editor-state-bound sheet
    (queue-redisplay sheet $display-all)))


;/ Deuce gadget focus handling

; Save the frame's accelerators, then turn them all off so that
; Deuce's own keyboard event handling will do all the work.
; Ditto for Alt=Meta.
(defmethod handle-event
    ((sheet <deuce-gadget>) (event <input-focus-in-event>)) (declare (dylan-results))
  (let ((frame (sheet-frame sheet))))
  (setf (%frame sheet) frame)
  (when frame
    (let ((policy (editor-policy (frame-editor (window-frame sheet))))))
    (setf (%accelerators sheet) (frame-accelerators frame))
    (setf (%alt-is-meta? sheet) (frame-alt-key-is-meta? frame))
    (setf (frame-accelerators frame) (vector))
    (setf (frame-alt-key-is-meta? frame) (alt-key-is-meta? policy))))

; Restore the frame's accelerators and Alt=Meta state
(defmethod handle-event
    ((sheet <deuce-gadget>) (event <input-focus-out-event>)) (declare (dylan-results))
  (let ((frame (or (%frame sheet) (sheet-frame sheet)))))
  (when frame
    (when (%accelerators sheet)
      (setf (frame-accelerators frame) (%accelerators sheet))
      (setf (frame-alt-key-is-meta? frame) (%alt-is-meta? sheet)))
    (setf (%accelerators sheet) nil)))
