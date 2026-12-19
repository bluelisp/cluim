;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

;/ Redisplay constants

(defconstant $display-none 0 (declare (dylan-type $display-none <integer>)))      ; no redisplay needed
(defconstant $display-region 1 (declare (dylan-type $display-region <integer>)))      ; redisplay the selected region(s)
(defconstant $display-point 2 (declare (dylan-type $display-point <integer>)))      ; the current point moved, but text is unchanged
(defconstant $display-line 3 (declare (dylan-type $display-line <integer>)))      ; a single line has changed
(defconstant $display-text 4 (declare (dylan-type $display-text <integer>)))      ; any text in the window might have changed
(defconstant $display-blt 5 (declare (dylan-type $display-blt <integer>)))      ; insert or delete line(s) using 'bitblt'
(defconstant $display-all 6 (declare (dylan-type $display-all <integer>)))      ; the whole window needs to be cleared and redrawn


(defconstant <redisplay-degree> (limited <integer> :min $display-none :max $display-all))


(defparameter $recentering-fraction 0.0)
(defparameter $display-partial-lines? nil)


(defparameter $scroll-with-bitblt? t)

(defparameter $debug-redisplay? nil)
(defparameter $debug-scrolling? nil)


; A display line models one visible line of display on the screen
(defclass <display-line> (<object>) ((dylan-slot
  ; The <line> to be displayed, or #f if there is no line
  slot display-line-line :: false-or (<basic-line>) = nil) (dylan-slot
  ; 'tick()' as of last time display line was updated on display
  slot display-line-tick :: <integer> = $minimum-integer) (dylan-slot
  ; For text lines, the first and last characters to be displayed
  ; This gets used when displaying continuation lines...
  slot display-line-start :: <integer> = 0) (dylan-slot
  slot display-line-end :: <integer> = 0) (dylan-slot
  ; Display line's width, height, and baseline
  slot display-line-width :: <integer> = 0) (dylan-slot
  slot display-line-height :: <integer> = 0) (dylan-slot
  slot display-line-baseline :: <integer> = 0) (dylan-slot
  ; Display line's top Y coordinate on the screen
  slot display-line-y :: <integer> = 0) (dylan-slot
  ; Start and end index of the marked region in the line, if any
  slot display-line-mark-start :: false-or (<integer>) = nil) (dylan-slot
  slot display-line-mark-end :: false-or (<integer>) = nil) (dylan-slot
  ; X position and width (in pixels) of marked region in the line, if any
  slot display-line-mark-x :: false-or (<integer>) = nil) (dylan-slot
  slot display-line-mark-width :: false-or (<integer>) = nil) (dylan-slot
  ; 'tick()' as of last time marking for this line was updated on display
  slot display-line-mark-tick :: <integer> = $minimum-integer)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<display-line>))
(define-domain initialize sealed <display-line>)


; Line display protocol
; Note that nodes are also in the business of driving line display, but
; they do this by tailoring their 'do-lines' methods
(define-protocol <<line-display>>
  function (display-line
    line :: <line> mode :: <major-mode> window :: <window>
     x :: <integer> y :: <integer>
     &key :start _start :end _end align-y) (=>)
  function (line-size
    line :: <line> mode :: <major-mode> window :: <window>
     &key :start _start :end _end)
 (=> width :: <integer> height :: <integer> baseline :: <integer>)
  ; Maps from an X position on the screen to its character index within the line
  function (position->index
    line :: <line> mode :: <major-mode> window :: <window> x :: <integer>)
 (=> index :: <integer>)
  ; Maps from a character index within a line to its X position on the screen
  function (index->position
    line :: <line> mode :: <major-mode> window :: <window> index :: <integer>)
 (=> x :: <integer>)
  function (line-margin
    line :: <line> mode :: <major-mode> window :: <window>)
 (=> margin :: <integer>))


;/ Redisplay queueing

; Queue up a redisplay for a window.
; The redisplay degree is updated to be the maximum required degree.
; When the redisplay degree is $display-line, the line and index arguments
; should be supplied to indicate what line has changed.
(defmethod queue-redisplay
    ((window <basic-window>) (degree <redisplay-degree>)
     &key (line (false-or <basic-line>) nil) (index (false-or <integer>) nil)
          (centering (false-or <real>) nil)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (degree <redisplay-degree>)))
  (with-window-locked window
    (when centering
      (set-centering-fraction window centering))
    (let ((window-degree (queue-redisplay-1 window degree :line line :index index))))
    (let ((frame (window-frame window))) (declare (dylan-type frame <editor-state-mixin>)))
    (let ((editor (frame-editor frame))))
    (let ((buffer (frame-buffer frame))))
    (let ((command (frame-command frame))))
    ; Redisplay other windows unless the command was purely for display
    (when (and (and (and (and (and (and (> degree $display-point)
          (not (eq command scroll-forward)))            ;--- kludgy way to do this...
          (not (eq command scroll-backward-ext)))
          (not (eq command scroll-forward)))
          (not (eq command scroll-backward-ext)))
          (not (eq command force-redisplay)))
          (not (eq command force-recenter)))
      (let ((associated-buffers (buffer-associated-buffers buffer))))
      (loop for other-frame :: <editor-state-mixin> in editor-frames (editor) do
        (when (not (eq (frame-window other-frame) window))
          (let ((other-buffer (frame-buffer other-frame))))
          (dylan-case
            (eq other-buffer buffer) =>
              (funcall ; The same buffer is shown in another window, redisplay it
              ; exactly the same way
              queue-redisplay-1 (frame-window other-frame) degree
                                :line line :index index)
              (member? other-buffer associated-buffers) =>
                (funcall ; An associated buffer is in another window; we'll have to
                ; work a bit harder to redisplay it, since we don't know
                ; exactly where the damage region is in that window
                queue-redisplay-1 (frame-window other-frame) (max degree $display-text)
                                  :line line :index index)
            otherwise =>
              nil))))
    window-degree))

(defmethod queue-redisplay-1
    ((window <basic-window>) (degree <redisplay-degree>)
     &key (line (false-or <basic-line>) nil) (index (false-or <integer>) nil)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (degree <redisplay-degree>)))
  (let ((window-degree (window-redisplay-degree window))))
  (dylan-case
    (equal degree $display-line) =>
      (dylan-case
        (equal window-degree $display-line) =>
          (cond ((eq (window-redisplay-line window) line)
            (funcall ; Same line, just fix the index
            min! (window-redisplay-index window) index))
          (t
            (cond ((window-redisplay-line window)
              (setf (funcall ; Different line, display all text
              window-redisplay-degree window) $display-text))
            (t
              (setf (funcall ; No line yet, so initialize
              window-redisplay-line window) line)
              (setf (window-redisplay-index window) index)))))
        (< window-degree $display-line) =>
          (setf (window-redisplay-degree window) $display-line)
          (setf (window-redisplay-line window) line)
          (setf (window-redisplay-index window) index))
    otherwise =>
      ; Maximize the redisplay degree
      (when (equal degree $display-blt)
        (setf (window-redisplay-line window) line)
        (setf (window-redisplay-index window) index))
      (setf (window-redisplay-degree window) (max window-degree degree)))
  (when $debug-redisplay?
    (debug-message "Updating redisplay degree from %= to %="
                  window-degree
                  (window-redisplay-degree window)))
  (window-redisplay-degree window))

; Handy function for queuing redisplay for a given region
(defun queue-region-redisplay
    ((window <basic-window>) (bp1 <basic-bp>) (bp2 <basic-bp>)
     &key (centering (false-or <real>) nil)) (declare (dylan-results))
  (with-window-locked window
    (cond ((eq (bp-line bp1) (bp-line bp2))
      (funcall ; Faster redisplay if the change is within a single line
      queue-redisplay window $display-line
                      :line (bp-line bp1) :index (min (bp-index bp1) (bp-index bp2))
                      :centering centering))
    (t
      (queue-redisplay window $display-text :centering centering)))))


; This gets used by 'select-buffer' when it selects a new buffer for a
; window, but this is also use to clients who fill in the buffer by hand
; (for example, 'gadget-text-setter')
(defmethod initialize-redisplay-for-buffer
    ((window <basic-window>) (buffer <basic-buffer>)
     &key :point _point :mark _mark :line _line goal-x) (declare (dylan-results))
  (with-window-locked window
    (let ((_point (buffer-initial-point buffer :point _point))))
    (let ((_mark (buffer-initial-mark buffer :mark _mark))))
    (let ((_line (buffer-initial-line buffer :line _line))))
    (setf (window-point window)
      (and _point (make <bp> :line (bp-line _point) :index (bp-index _point) :buffer buffer)))
    (setf (window-mark window)
      (and _mark (make <bp> :line (bp-line _mark) :index (bp-index _mark) :buffer buffer)))
    (setf (window-initial-line window) _line)
    (setf (window-goal-x-position window) (or goal-x 0))
    (setf (window-line-number window) nil)
    (setf (window-total-lines window) nil)
    (setf (window-centering-fraction window) nil)))


;/ Redisplay centering

(defconstant <recenter-type> (type-union <real> (one-of :|top| :|bottom| :|center|)))

(defmethod recenter-window
    ((window <basic-window>) (line <basic-line>) (type <recenter-type>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (with-window-locked window
    (let ((line-number nil)))
    (let ((fraction nil)))
    (dylan-case
      (eq type :|top|) => (setf line-number 0)
      (eq type :|bottom|) => (setf fraction 1.0)
      (eq type :|center|) => (setf fraction 0.5)
      (instance? type <integer>) => (setf line-number type)
      (and (<= 0.0 type) (<= type 1.0)) => (setf fraction type)
      otherwise => (error "Unrecognized recenter type %=" type))
    (let ((first-line (find-initial-display-line window line
                                  :fraction fraction
                                  :line-number line-number))))
    (when $debug-scrolling?
      (debug-message "Recenter: fraction=%= line=%=
"
                    fraction line-number)
      (debug-message "  Actual line=%=, total lines=%=
"
                    (determine-display-line-number window first-line line)
                    (total-visible-display-lines window first-line)))
    (setf (window-initial-line window) first-line)
    (setf (window-line-number window) nil)
    (setf (window-total-lines window) nil)))

; This algorithm could be improved by using the cached size information
; from the display line structure, where appropriate.
(defmethod find-initial-display-line
    ((window <basic-window>) (line <basic-line>)
     &key (line-number (false-or <integer>) nil)
          (fraction (false-or <real>) nil))
 (declare (dylan-results (line <basic-line>)))
  (let ((buffer (window-buffer window))))
  (let ((mode (buffer-major-mode buffer))))
  (multiple-value-bind (vwidth vheight) (window-viewport-size window))
  (let ((vsp (window-line-spacing window))))
  (let ((invisible? (%line-invisible-test window))) (declare (dylan-type invisible? <function>)))
  (dylan-case
    fraction =>
      (let ((space (floor (* vheight fraction)))))
      (block return
        (let ((last-visible-line line)))
        (loop while (> space 0) do
          (multiple-value-bind (line-width line-height line-baseline) (line-size line mode window))
          (ignore line-width line-baseline)
          (let ((invisible-line? (zero? line-height))))
          (unless invisible-line?
            (dec! space line-height)
            (when (<= space 0)
              (cond ((eq space 0)
                (return line))
              (t
                (return last-visible-line))))
            (dec! space vsp)
            (setf last-visible-line line))
          (let ((previous-line (line-previous-in-buffer line buffer :skip-test invisible?))))
          (cond (previous-line
            (setf line previous-line))
          (t
            (return last-visible-line))))
        last-visible-line)
    (>= line-number 0) =>
      (block return
        (loop while (> line-number 0) do
          (let ((previous-line (line-previous-in-buffer line buffer :skip-test invisible?))))
          (cond (previous-line
            (setf line previous-line))
          (t
            (return line)))
          (dec! line-number))
        line)
    otherwise =>
      (let ((last-line line)))
      (block return
        (loop while (< line-number -1) do
          (let ((next-line (line-next-in-buffer last-line buffer :skip-test invisible?))))
          (cond (next-line
            (setf last-line next-line))
          (t
            (return last-line)))
          (inc! line-number))
        last-line)
      (find-initial-display-line window last-line :fraction 1.0)))

(defmethod determine-display-line-number
    ((window <basic-window>) (first-line <basic-line>)
     (line <basic-line>))
 (declare (dylan-results (line-number <integer>)))
  (let ((buffer (window-buffer window))))
  (let ((invisible? (%line-invisible-test window))) (declare (dylan-type invisible? <function>)))
  (let ((line-number 0)) (declare (dylan-type line-number <integer>)))
  (block return
    (loop until (eq line first-line) do
      (let ((next-line (line-next-in-buffer first-line buffer :skip-test invisible?))))
      (cond (next-line
        (setf first-line next-line))
      (t
        (return line-number)))
      (inc! line-number))
    line-number))

(defmethod total-visible-display-lines
    ((window <basic-window>) (first-line <basic-line>))
 (declare (dylan-results (line-number <integer>)))
  (let ((buffer (window-buffer window))))
  (let ((mode (buffer-major-mode buffer))))
  (multiple-value-bind (vwidth vheight) (window-viewport-size window))
  (let ((vsp (window-line-spacing window))))
  (let ((invisible? (%line-invisible-test window))) (declare (dylan-type invisible? <function>)))
  (let ((total-lines 0)) (declare (dylan-type total-lines <integer>)))
  (block return
    (loop while (> vheight 0) do
      (multiple-value-bind (line-width line-height line-baseline) (line-size first-line mode window))
      (ignore line-width line-baseline)
      (let ((invisible-line? (zero? line-height))))
      (unless invisible-line?
        (setf vheight (- (- vheight line-height) vsp)))
      (let ((next-line (line-next-in-buffer first-line buffer :skip-test invisible?))))
      (cond (next-line
        (setf first-line next-line))
      (t
        (return)))
      (inc! total-lines)))
  (cond ((and (and (not $display-partial-lines?) (< vheight 0)) (> total-lines 1))
    (- total-lines 1))
  (t
    total-lines)))

; Sets the centering fraction based on the direction of the motion
; of the last command
(defmethod set-centering-fraction
    ((window <basic-window>) (centering <real>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((fraction (dylan-case
                   (< centering 0) => (+ 0.0 $recentering-fraction)
                   (equal centering 0) => 0.5
                   (> centering 0) => (- 1.0 $recentering-fraction)))))
  (setf (window-centering-fraction window) fraction))


;/ Redisplay

(defmethod redisplay-window
    ((window <basic-window>)
     &key (move-point? nil) (move-viewport? t)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (with-window-locked window
    (let ((frame (window-frame window))))
    (let ((degree (window-redisplay-degree window))))
    (dylan-case
      (> degree $display-point) =>
        ; Redisplay of changed text must be done everywhere
        ;--- Should we delay displaying in windows with associated
        ;--- buffers until they get repainted due to (re-)exposure?
        (let ((editor (frame-editor frame))))
        (loop for window :: <basic-window> in editor-windows (editor) do
          (redisplay-window-within-frame frame window
                                        :move-point? move-point? :move-viewport? move-viewport?))
      otherwise =>
        (funcall ; Just moving the point or region in this one window
        redisplay-window-within-frame frame window
                                      :move-point? move-point? :move-viewport? move-viewport?))))

(defmethod redisplay-all-windows
    (&key editor) (declare (dylan-results))
  (let ((editor (or editor (and *editor-frame* (frame-editor *editor-frame*))))))
  (when editor
    (loop for window :: <basic-window> in editor-windows (editor) do
      (queue-redisplay window $display-all)
      (redisplay-window-within-frame (window-frame window) window))))

(defmethod redisplay-section
    ((section <section>) &key editor (centering (false-or <real>) nil)) (declare (dylan-results))
  (let ((editor (or editor (and *editor-frame* (frame-editor *editor-frame*))))))
  (when editor
    (loop for window :: <window> in editor-windows (editor) do
      (let ((buffer (window-buffer window))))
      (when (and buffer (buffer-contains-section? buffer section))
        (queue-redisplay window $display-all :centering centering)
        (redisplay-window-within-frame (window-frame window) window)))))


; This generic function is so that back-ends can choose whether to redisplay
; the window within the current thread, or perhaps they may have to queue up
; an event that causes redisplay to happen in a different thread
(defgeneric redisplay-window-within-frame
    ((frame <editor-state-mixin>) (window <basic-window>)
     &key move-point? move-viewport?) (declare (dylan-modifiers open))) (=>)

; Default method just redisplays the window within this thread
(defmethod redisplay-window-within-frame
    ((frame <editor-state-mixin>) (window <basic-window>)
     &key (move-point? nil) (move-viewport? t)) (declare (dylan-results))
  (do-redisplay-window window
                      :move-point? move-point? :move-viewport? move-viewport?))


; The guts of redisplay!
(defmethod do-redisplay-window
    ((window <basic-window>)
     &key (redisplay? nil) (move-point? nil) (move-viewport? t)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (with-window-locked window
    (with-editor-state-bound (equal buffer window)
      (let ((show-caret? t)))
      (block return
        (hide-caret window :tooltip? t)
        (unless (window-enabled? window)
          (return))
        ;let (width, height) = window-size(window);
        (multiple-value-bind (vwidth vheight) (window-viewport-size window))
        (unless buffer
          (clear-area window 0 0 vwidth vheight)
          (return))
        ; If this is truly from redisplay, then DUIM will have cleared
        ; the background, but if it is a generated redisplay then it
        ; won't have been cleared, so we should do it to be safe.
        ; Ideally we should distinguish, so we don't clear it twice.
        (when redisplay?
          (clear-area window 0 0 vwidth vheight))
        (let ((degree (window-redisplay-degree window))))
        (let ((current-point (window-point window))))
        (let ((current-mark (window-mark window))))
        (let ((current-line (bp-line current-point))))
        (let ((last-size (window-last-size window))))
        (let ((new-width? (not (eq vwidth (head last-size))))))
        (let ((new-height? (not (eq vheight (tail last-size))))))
        (when $debug-redisplay?
          (debug-message "Redisplay degree: %=" (cond (redisplay? "repaint") (t degree))))
        ; If the height of the viewport changed since the last time we redisplayed,
        ; we'll need to recompute the display lines
        (when (or new-width? new-height?)
          (setf (head last-size) vwidth)
          (setf (tail last-size) vheight)
          (when new-height?
            (setf degree $display-all)))
        (when (or redisplay? (> degree $display-none))
          (unhighlight-matching-thing window)
          (block return
            (dylan-select ~ redisplay? & degree
              $display-region =>
                (cond (current-mark (display-region-marking window))
                  (t (clear-region-marking window)))
                (return)
              $display-point =>
                (cond ((find-display-line window current-line)
                  (cond (current-mark (display-region-marking window))
                    (t (clear-region-marking window)))
                  (return))
                (t
                  (ensure-line-visible window buffer current-line)
                  (setf ; It would be nice to bitblt when possible...
                  degree $display-text)
                  (when $debug-redisplay?
                    (debug-message "Ensured line visible: degree %=" degree))))
              $display-line =>
                ; We can erase and redraw a single line
                (let ((line (window-redisplay-line window))) (declare (dylan-type line <basic-line>)))
                ; First clear the old line's area if it's on the screen
                (let ((dline (find-display-line window line))))
                (cond (dline
                  (redisplay-line window line dline degree)
                  (return))
                (t
                  (setf ; This line was not on the screen, we need to redisplay harder
                  degree $display-all)))
              otherwise =>
                nil)
            (when (and (not redisplay?) (eq degree $display-blt))
              (let ((line (window-redisplay-line window))) (declare (dylan-type line <basic-line>)))
              (let ((count (window-redisplay-index window))) (declare (dylan-type count <integer>)))
              (multiple-value-bind (dline hint) (find-display-line window line))
              (cond ((or (not dline) (window-occluded? window))
                (setf ; If we can't find a dline or the window is occluded, bitblt won't work
                degree $display-text))
              (t
                (let ((n-lines (window-n-display-lines window))) (declare (dylan-type n-lines <integer>)))
                (let ((index (- hint 1))) (declare (dylan-type index <integer>)))
                (cond ((< (+ index (abs count)) n-lines)
                  ; If the number of lines we are inserting/deleting fits on
                  ; the screen, we can do the bitblt optimization
                  (dylan-case
                    (< count 0) =>
                      (delete-display-lines window line index (- count)
                                           :move-point? move-point?)
                    (> count 0) =>
                      (insert-display-lines window line index count
                                           :move-point? move-point?)
                    otherwise =>
                      nil)
                  (return))
                (t
                  (setf degree $display-text))))))
            (when (or redisplay? (>= degree $display-text))
              (redisplay-text window degree
                             :redisplay? redisplay? :move-point? move-point? :move-viewport? move-viewport?)))
          (when (or redisplay? (>= degree $display-point))
            (update-scroll-bars window buffer)
            (setf show-caret? (update-caret-position window buffer
                                                 :move-point? move-point? :move-viewport? move-viewport?)))
          (highlight-matching-thing window))
      (dylan-cleanup
        (setf (window-redisplay-degree window) $display-none)
        (setf (window-redisplay-line window) nil)
        (setf (window-redisplay-index window) nil)
        (setf (window-centering-fraction window) nil)
        (when show-caret?
          (show-caret window :tooltip? t))
        (check-invariants window))))))

(defconstant $duim-kludge-fudge 1 (declare (dylan-type $duim-kludge-fudge <integer>)))

(defun draw-marked-area
    ((window <basic-window>) (dline <display-line>)) (declare (dylan-modifiers inline)) (declare (dylan-results))
  (let ((mark-x (display-line-mark-x dline))))
  (when mark-x
    (setf (display-line-mark-tick dline) (display-line-tick dline))
    (let ((my (display-line-y dline))))
    (let ((mw (display-line-mark-width dline))))
    (let ((mh (display-line-height dline))))
    (draw-rectangle window
                   mark-x my (+ mark-x mw) (+ (+ my mh) $duim-kludge-fudge)
                   :color $region-marking-color
                   :filled? t)))

(defun clear-line-area
    ((window <basic-window>) (dline <display-line>)
     (dx <integer>) (dw <integer>)) (declare (dylan-modifiers inline)) (declare (dylan-results))
  (let ((dy (display-line-y dline))))
  (let ((dh (display-line-height dline))))
  (clear-area window dx dy (+ dx dw) (+ (+ dy dh) $duim-kludge-fudge)))

(defun draw-display-line
    ((window <basic-window>) (dline <display-line>) (mode <major-mode>)
     &key (start (false-or <integer>))) (declare (dylan-modifiers inline)) (declare (dylan-results))
  (let ((line (display-line-line dline))))
  (let ((dx (cond (start
             (- (index->position line mode window start)
               (line-margin line mode window)))                ; ????
           (t
             0)))))
  (let ((dy (display-line-y dline))))
  (display-line line mode window dx (+ dy (display-line-baseline dline))
               :start (or start (display-line-start dline))
               :end (display-line-end dline)
               :align-y :|baseline|))

(defmethod redisplay-line
    ((window <basic-window>) (line <basic-line>) (dline <display-line>)
     (degree <redisplay-degree>)) (declare (dylan-results))
  (let ((buffer (window-buffer window))))
  (let ((mode (buffer-major-mode buffer))))
  (let ((current-mark (window-mark window))))
  (let ((index (window-redisplay-index window))) (declare (dylan-type index <integer>)))
  (multiple-value-bind (width height) (window-viewport-size window))
  (ignore height)
  ; We can reduce flicker by clearing and displaying less,
  ; but we can only get away with this if we are not clearing
  ; the mark or dealing with a line with tabs in it
  (let ((marked? (or (display-line-mark-x dline)
      (position (line-contents line) #\Tab :start index :end (line-length line))))))
  (let ((dx (cond (marked? 0) (t (index->position line mode window index))))))
  (clear-line-area window dline dx (- width dx))
  (update-display-lines window)
  (cond (current-mark (update-display-line-marking window :move-point? nil))
  (t (clear-region-marking window)))
  ; Now redraw the new contents of the line
  (let ((dline (or (find-display-line window line)
    (error "Can't find a display line for line %=" line)))) (declare (dylan-type dline <display-line>)))
  (draw-marked-area window dline)
  (draw-display-line window dline mode :start (and (not marked?) index))
  (setf (display-line-tick dline) (line-modification-tick line))
  (display-region-marking window))

(defmethod redisplay-text
    ((window <basic-window>) (degree <redisplay-degree>)
     &key (redisplay? nil) (move-point? nil) (move-viewport? t)) (declare (dylan-results))
  (when $debug-redisplay?
    (debug-message "--redisplay-text"))
  (let ((buffer (window-buffer window))))
  (let ((mode (buffer-major-mode buffer))))
  (let ((current-point (window-point window))))
  (let ((current-line (bp-line current-point))))
  (multiple-value-bind (width height) (window-viewport-size window))
  ; Now redisplay the changed contents of the window
  (when (and move-viewport?
        (not (find-display-line window current-line :compulsive? t)))
    (when $debug-redisplay?
      (debug-message "  Ensuring line is visible"))
    (ensure-line-visible window buffer current-line))
  (let ((redisplay-y (update-display-lines window :refresh? (eq degree $display-all)))))
  (when redisplay?
    ; We're going to redisplay everything anyway
    (when $debug-redisplay?
      (debug-message "  redisplaying everything, so don't clear region"))
    (setf redisplay-y nil))
  (when redisplay-y
    ; If we can clear a large region, do it now
    (when $debug-redisplay?
      (debug-message "  clearing region from %= to %=" redisplay-y height))
    (clear-area window 0 redisplay-y width height))
  (update-display-line-marking window :move-point? move-point?)
  (let ((lines (window-display-lines window))) (declare (dylan-type lines <simple-object-vector>)))
  (let ((n-lines (window-n-display-lines window))) (declare (dylan-type n-lines <integer>)))
  ; Now redisplay all the lines that need it
  (without-bounds-checks
    (loop for i :: <integer> from 0 below n-lines do
      (let ((dline (aref lines i))) (declare (dylan-type dline <display-line>)))
      (let ((line (display-line-line dline))) (declare (dylan-type line <basic-line>)))
      (when (or redisplay? (< (display-line-tick dline) (line-modification-tick line)))
        (setf (display-line-tick dline) (line-modification-tick line))
        (let ((dy (display-line-y dline))))
        (when (or (and (not redisplay-y) (not redisplay?))
              (and redisplay-y (< dy redisplay-y)))
          (funcall ; If we didn't clear the whole area, we need to clear this line
          ; We might need to clear the odd line before the big area, too
          clear-line-area window dline 0 width))
        ; Display the marked region, if any
        (when (or redisplay?
                (< (display-line-mark-tick dline) (display-line-tick dline)))
          (draw-marked-area window dline))
        (funcall ; Now we can finally display the line
        draw-display-line window dline mode)))))


;/ Redisplay helper functions

(defmethod update-scroll-bars
    ((window <basic-window>) (buffer <basic-buffer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (check-invariants window)
  (let ((n-lines (window-n-display-lines window))) (declare (dylan-type n-lines <integer>)))
  ; Update the horizontal scroll bar first, because it can
  ; mess up the vertical scroll bar
  (let ((max-width (window-max-line-width window))))
  (multiple-value-bind (vwidth vheight) (window-viewport-size window))
  (ignore vheight)
  (update-scroll-bar window :|horizontal|
                    max-width -1 vwidth)
  ; Then update the vertical scroll bar
  (let ((total-lines (window-total-lines window))))
  (let ((line-number (window-line-number window))))
  (update-scroll-bar window :|vertical|
                    total-lines line-number n-lines))


(defmethod update-caret-position
    ((window <basic-window>) (buffer <basic-buffer>)
     &key (move-point? nil) (move-viewport? t)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (visible? <boolean>)))
  (let ((n-lines (window-n-display-lines window))) (declare (dylan-type n-lines <integer>)))
  (let ((bp (window-point window))))
  (let ((line (bp-line bp))))
  (let ((fraction (window-centering-fraction window))))
  (when (line-for-display-only? line)
    (when $debug-redisplay?
      (debug-message "Window-point in display-only line! fraction=%=" fraction))
    (setf bp (move-over-lines bp (cond ((and fraction (< fraction 0.5)) -1) (t 1))))
    (setf line (bp-line bp))
    (when (and (line-for-display-only? line) $debug-redisplay?)
      (debug-message "Whoops... failed to find a non-display line")))
  (multiple-value-bind (x y) (bp->position window bp))
  (dylan-case
    (and x y) =>
      (funcall ; Set the caret position
      set-caret-position window x y)
      (multiple-value-bind (sx sy) (scroll-position window))
      (multiple-value-bind (vw vh) (window-viewport-size window))
      (ignore sy vh)
      (let ((char-width (string-size window " "))))
      (let ((caret-width (caret-size window))))
      (multiple-value-bind (x- x+) (values (- x char-width) (+ x char-width)))
      ; Now bring the caret into view, either by scrolling it into
      ; position, or by moving the point (and the caret again)
      (dylan-case
        move-viewport? =>
          (dylan-case
            (< x- sx) =>
              (let ((margin (line-margin line (buffer-major-mode buffer) window))))
              (when (<= x- margin) (setf x- 0))
              (set-scroll-position window (max 0 (- x- caret-width)) nil)
            (>= x+ (+ sx vw)) =>
              (let ((dx (- x+ (+ sx vw)))))
              (set-scroll-position window (+ (+ sx dx) caret-width) nil))
        move-point? =>
          (dylan-case
            (< x- sx) =>
              (let ((margin (line-margin line (buffer-major-mode buffer) window))))
              (let ((bp (position->bp window sx y))))
              (move-point! bp :window window)
              (set-caret-position window sx y)
            (>= x+ (+ sx vw)) =>
              (let ((bp (position->bp window (+ sx vw) y))))
              (move-point! bp :window window)
              (set-caret-position window (+ sx vw) y)
            otherwise =>
              (set-caret-position window x y)))
      t
    move-point? =>
      ; Somehow the point isn't on the screen and redisplay wants us
      ; to fix this up by moving the point (not the viewport).  So we
      ; move the point to the top (or bottom) and try again.
      (let ((lines (window-display-lines window))) (declare (dylan-type lines <simple-object-vector>)))
      (let ((dline (dylan-case
            (and fraction (< fraction 0.5)) =>
              (adjust-display-line lines 0 n-lines 1)
            (and fraction (> fraction 0.5)) =>
              (adjust-display-line lines (- n-lines 1) n-lines -1)
            otherwise =>
              (adjust-display-line lines (floor/ n-lines 2) n-lines 1)))) (declare (dylan-type dline <display-line>)))
      (move-point! (display-line-line dline) :index 0 :window window)
      (update-caret-position window buffer :move-point? nil :move-viewport? move-viewport?)
    move-viewport? =>
      (funcall ; The other case of the point not being on the screen, but this
      ; time we fix it by moving the viewport, not the point.
      ensure-line-visible window buffer line)
      (update-caret-position window buffer :move-point? nil :move-viewport? nil)
    otherwise =>
      ; The point isn't on the screen, and we aren't allowed to move
      ; the point to force it to be visible. If we are in Emacs-style
      ; mode, then this is a bug.
      (when $debug-redisplay?
        (let ((frame (window-frame window))))
        (when (scrolling-moves-point? (editor-policy (frame-editor frame)))
          (debug-message "Whoops... lost the caret position")))
      nil))

; Don't let the line we're moving the caret to fall on a display-only line
(defmethod adjust-display-line
    ((lines <simple-object-vector>) (index <integer>) (n-lines <integer>)
     (delta <integer>))
 (declare (dylan-results (line <display-line>)))
  (let ((dline (aref lines index))) (declare (dylan-type dline <display-line>)))
  (block return
    (loop while (line-for-display-only? (display-line-line dline)) do
      (setf index (+ index delta))
      (when (or (< index 0) (>= index n-lines))
        (return))
      (setf dline (aref lines index))))
  dline)


;/ Maintaining the display line structure

; Returns the Y coordinate of the first line at which the display
; changed significantly (that is, everything past that point needs
; to be cleared and redrawn)
(defmethod update-display-lines
    ((window <basic-window>) &key (refresh? <boolean> nil)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (redisplay-y (false-or <integer>))))
  (let ((buffer (window-buffer window))))
  (let ((mode (buffer-major-mode buffer))))
  (multiple-value-bind (width height) (window-viewport-size window))
  (let ((vsp (window-line-spacing window))))
  (let ((border (window-border window))))
  (let ((lines (window-display-lines window))) (declare (dylan-type lines <simple-object-vector>)))
  (let ((n-slots (size lines))) (declare (dylan-type n-slots <integer>)))       ; the number of slots we have for display lines
  (let ((n-lines 0)) (declare (dylan-type n-lines <integer>)))                 ; running number of active display lines
  (let ((line-y border)) (declare (dylan-type line-y <integer>)))
  (let ((max-y (- height border))) (declare (dylan-type max-y <integer>)))
  (let ((max-width 0)) (declare (dylan-type max-width <integer>)))
  (let ((redisplay-y nil)) (declare (dylan-type redisplay-y (false-or <integer>))))
  (let ((old-n (window-n-display-lines window))) (declare (dylan-type old-n <integer>)))
  ;the next line emits sometimes "element outside of range: x",
  ;lines-array is of size x - 1, index using x. there are only
  ;three setter for window-n-display-lines, I suspect this should
  ;reflect the number of displayed lines? or the size of
  ;array window-display-lines? -- hannes, 11 July 2009
  ;how to reproduce: open deuce with dylan code, so that
  ;all code is displayed without scroll-bar (y-axis). then
  ;insert multiple lines, press tab each time (to get proper
  ;indent; used windows-mode, not emacs-mode)
  ;if no tab pressed or not complete code visible, but a scrollbar
  ;used, can't reproduce
  (let ((old-y (cond ((> old-n 0) (display-line-y (aref lines (- old-n 1)))) (t 0)))) (declare (dylan-type old-y <integer>)))
  (block return
    (without-bounds-checks
      (local (local-method measure-line ((line <basic-line>))
              (let ((dline (and (< n-lines n-slots) (aref lines n-lines)))))
              (let ((same-line? (and (and (not refresh?) dline) (eq (display-line-line dline) line)))))
              (let ((update? t)))
              (multiple-value-bind ((old-width <integer>) (old-height <integer>) (old-baseline <integer>)) (cond (same-line?
                    (values (display-line-width dline) (display-line-height dline)
                           (display-line-baseline dline)))
                  (t
                    (values 0 0 0))))
              (multiple-value-bind ((line-width <integer>) (line-height <integer>) (line-baseline <integer>)) (cond ((and same-line?
                      (>= (display-line-tick dline) (line-modification-tick line)))
                    (setf ; The old display line is valid, use it
                    update? nil)
                    (values old-width old-height old-baseline))
                  (t
                    ; Looks like we have to measure the line again
                    (multiple-value-bind (line-width line-height line-baseline) (line-size line mode window))
                    (unless (zero? line-height)
                      (inc! line-height vsp))
                    ; Get a new display line, growing the set of display lines
                    ; if we don't have enough.  We create a bunch of display lines
                    ; all at once (and don't discard them) so that we can keep
                    ; them localized in memory.
                    (unless dline
                      (let ((new-size (min max-y (floor (max (ceiling/ max-y 10) (* n-slots 1.5)))))) (declare (dylan-type new-size <integer>)))
                      (let ((new-lines (make <simple-object-vector> :size new-size))) (declare (dylan-type new-lines <simple-object-vector>)))
                      (loop for j :: <integer> from 0 below n-slots do
                        (setf (aref new-lines j) (aref lines j)))
                      (loop for j :: <integer> from n-slots below new-size do
                        (setf (aref new-lines j) (make <display-line>)))
                      (setf (window-display-lines window) new-lines)
                      (setf lines new-lines)
                      (setf n-slots new-size))
                    ; If the height of this line changed or we are forcing a refresh,
                    ; then we need to clear from here
                    (when (or refresh? (not (equal line-height old-height)))
                      (setf redisplay-y line-y))
                    (setf dline (aref lines n-lines))
                    (values line-width line-height line-baseline))))
              (let ((dline dline)) (declare (dylan-type dline <display-line>)))      ; force tighter type...
              ; Create (or update) the display line
              ; Note that the display tick gets bumped up when we display the line
              (when update?
                (setf (display-line-line dline) line)
                (setf (display-line-start dline) 0)
                (setf (display-line-end dline) (line-length line))
                (setf (display-line-width dline) line-width)
                (setf (display-line-height dline) line-height)
                (setf (display-line-baseline dline) line-baseline)
                (setf (display-line-y dline) line-y)
                (setf (display-line-mark-start dline) nil)
                (setf (display-line-mark-end dline) nil)
                (setf (display-line-mark-x dline) nil)
                (setf (display-line-mark-width dline) nil)
                (setf (display-line-mark-tick dline) $minimum-integer))
              (when redisplay-y
                (setf (funcall ; If we have to clear a region, ensure this line gets redrawn
                display-line-tick dline) $minimum-integer))
              (setf line-y (+ line-y line-height))
              (max! max-width line-width)
              ; If the new line y is _greater_ than the height of the viewport,
              ; then the line we just computed will only be partially displayed.
              ; In that case, we don't display it at all unless it would be
              ; the only line on the screen.
              (cond ((>= line-y max-y)
                (when (or $display-partial-lines? (zero? n-lines))
                  (inc! n-lines))
                (return))
              (t
                (inc! n-lines)))))
      (let ((initial-line (or (window-initial-line window)
                         (bp-line (interval-start-bp buffer))))))
      (let ((invisible? (%line-invisible-test window))) (declare (dylan-type invisible? <function>)))
      (loop for line = initial-line
             then line-next-in-buffer (line , buffer , :skip-test invisible?) ,
           :while line do
        (measure-line line))))
  (setf (window-n-display-lines window) n-lines)
  (setf (window-max-line-width window) max-width)
  (check-invariants window)
  (cond ((and (> n-lines 0) (> old-y (display-line-y (aref lines (- n-lines 1)))))
    (funcall ; The total display shrank, we'll need to clear the end
    display-line-y (aref lines (- n-lines 1))))
  (t
    (cond ((equal n-lines 0) 0) (t redisplay-y)))))

(defmethod find-display-line
    ((window <basic-window>) (line <basic-line>)
     &key (hint (false-or <integer>) nil) (compulsive? nil)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (display-line (false-or <display-line>)) (hint (false-or <integer>))))
  (let ((n-lines (window-n-display-lines window))) (declare (dylan-type n-lines <integer>)))
  (let ((cached-dline (and (not compulsive?) (window-display-line-cache window)))) (declare (dylan-type cached-dline (false-or <display-line>))))
  (cond ((and (and cached-dline
      (eq (display-line-line cached-dline) line))
      (< (window-display-line-hint window) n-lines))
    (values cached-dline (window-display-line-hint window)))
  (t
    (without-bounds-checks
      (let ((lines (window-display-lines window))) (declare (dylan-type lines <simple-object-vector>)))
      (let ((dline (and (and (and (not compulsive?) hint) (< hint n-lines)) (aref lines hint)))) (declare (dylan-type dline (false-or <display-line>))))
      (cond ((and dline (eq (display-line-line dline) line))
        (setf (window-display-line-cache window) dline)
        (setf (window-display-line-hint window) (+ hint 1))
        (values dline (+ hint 1)))
      (t
        (block return
          (loop for i :: <integer> from 0 below n-lines do
            (let ((dline (aref lines i))) (declare (dylan-type dline <display-line>)))
            (when (eq (display-line-line dline) line)
              (when compulsive?
                ; If we're being "compulsive", we need to verify that the
                ; number of lines in the displayed interval is the same as
                ; the number of lines in the buffer in the same interval.
                ; This guards against inserting lines in the buffer that
                ; would causes us to erroneously match a display line when
                ; we are about to push that display line off the screen.
                ; This arises, e.g., when the Interactor is about to
                ; display a dozen values in an output section when the
                ; point is only a few lines from the bottom.
                ;--- Yeah, "compulsive" is a kludge.  Sorry about that.
                (let ((buffer (window-buffer window))) (declare (dylan-type buffer <basic-buffer>)))
                (let ((invisible? (%line-invisible-test window))) (declare (dylan-type invisible? <function>)))
                (loop for n :: <integer> from 0 ,
                     l = display-line-line (lines [0])
                       then line-next-in-buffer (l , buffer , :skip-test invisible?) ,
                     :until ~ l | l == line do
                finally
                  (when (not (equal n i))
                    (return nil nil))))
              (setf (window-display-line-cache window) dline)
              (setf (window-display-line-hint window) (+ i 1))
              (return dline (+ i 1))))
          (values nil nil))))))))

(defmethod ensure-line-visible
    ((window <basic-window>) (buffer <basic-buffer>) (line <basic-line>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (block return
    (let ((last? (eq line (bp-line (interval-end-bp buffer))))))
    ; If it's the new last line in the buffer, it will likely be visible if
    ; there's a bit of space after the penultimate line
    ; Note that '(line == bp-line(interval-end-bp(buffer)))' suffices to
    ; test for a _new_ last line because 'ensure-line-visible' will only be
    ; called when 'line' has no corresponding display line
    (when last?
      (let ((prev (or (line-previous-in-buffer line buffer) line))))
      (multiple-value-bind (dline hint) (find-display-line window prev))
      (multiple-value-bind (vwidth vheight) (window-viewport-size window))
      (ignore hint vwidth)
      (when (and dline (< (+ (display-line-y dline) (* (display-line-height dline) 2)) vheight))
        (return)))
    (let ((fraction (or (window-centering-fraction window) :|center|))))
    (recenter-window window line fraction)))


;/ Insert line and delete line optimizations

; n > 0 means we're scrolling up   (forward)
; n < 0 means we're scrolling down (backward)
; This doesn't need 'move-viewport?' because that's what we're doing!
(defmethod scroll-n-lines
    ((window <basic-window>) (n <integer>) &key (move-point? nil)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (dy <integer>)))
  (cond ((window-enabled? window)
    (let ((line (display-line-line (aref (window-display-lines window) 0)))) (declare (dylan-type line <basic-line>)))
    (dylan-case
      (> n 0) =>
        ; Scrolling up is like deleting display lines at the top, but
        ; be sure to avoid scrolling the very last line off the screen
        (let ((n-lines (window-n-display-lines window))) (declare (dylan-type n-lines <integer>)))
        (min! n (- n-lines 1))
        (cond ((> n 0)
          (cond ((or (not $scroll-with-bitblt?) (window-occluded? window))
            (scroll-n-lines-slowly window n :move-point? move-point?))
          (t
            (delete-display-lines window line 0 n :move-point? move-point?))))
        (t
          0))
      (< n 0) =>
        ; Scrolling down is like inserting display lines at the top, but
        ; first figure out which line should be the initial display line
        (let ((n (- n))) (declare (dylan-type n <integer>)))
        (let ((min-n 0)) (declare (dylan-type min-n <integer>)))
        (let ((buffer (window-buffer window))) (declare (dylan-type buffer <basic-buffer>)))
        (let ((invisible? (%line-invisible-test window))) (declare (dylan-type invisible? <function>)))
        (loop for i :: <integer> from 0 below n ,
             prev = line-previous-in-buffer (line , buffer , :skip-test invisible?)
               then line-previous-in-buffer (prev , buffer , :skip-test invisible?) ,
             :while prev do
          (setf line prev)
          (inc! min-n))
        (min! n min-n)
        (cond ((> n 0)
          (cond ((or (not $scroll-with-bitblt?) (window-occluded? window))
            (scroll-n-lines-slowly window (- n) :move-point? move-point?))
          (t
            (insert-display-lines window line 0 n :move-point? move-point?))))
        (t
          0))
      otherwise =>
        0))
  (t
    0)))

(defmethod scroll-n-lines-slowly
    ((window <basic-window>) (n <integer>) &key (move-point? nil)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (dy <integer>)))
  (let ((dlines (window-display-lines window))) (declare (dylan-type dlines <simple-object-vector>)))
  (let ((dline (aref dlines 0))) (declare (dylan-type dline <display-line>)))
  (let ((dy 0)) (declare (dylan-type dy <integer>)))
  (when (> n 0)
    (setf dy (- (display-line-y (aref dlines n)) (display-line-y (aref dlines 0)))))
  (let ((line (display-line-line dline))) (declare (dylan-type line <basic-line>)))
  (let ((line (bp-line (move-over-lines (line-start line) n
                              :skip-test (%line-invisible-test window))))) (declare (dylan-type line <basic-line>)))
  (recenter-window window line :|top|)
  (setf (window-centering-fraction window) nil)
  (queue-redisplay window $display-all)
  (do-redisplay-window window :move-point? move-point? :move-viewport? nil)
  (cond ((< n 0)
    (let ((dlines (window-display-lines window))) (declare (dylan-type dlines <simple-object-vector>)))
    (setf dy (- (display-line-y (aref dlines (- n))) (display-line-y (aref dlines 0))))))
  dy)

(defmethod check-invariants ((window <basic-window>))
  (when $debug-redisplay?
    (multiple-value-bind (width height) (window-viewport-size window))
    (loop for n from 0 below window . window-n-display-lines do
      (cond ((> (display-line-y (aref (window-display-lines window) n)) height)
        (break))))))


; Insert and display 'n' display lines at the given index,
; using bitblt to move the existing lines down
(defmethod insert-display-lines
    ((window <basic-window>)
     (line <basic-line>) (index <integer>) (n <integer>)
     &key (move-point? nil)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (dy <integer>)))
  (funcall ;break();
  check-invariants window)
  (let ((show-caret? t)))
  (block
    (hide-caret window :tooltip? t)
    (multiple-value-bind (width height) (window-viewport-size window))
    (ignore width)
    (let ((buffer (window-buffer window))) (declare (dylan-type buffer <basic-buffer>)))
    (let ((mode (buffer-major-mode buffer))) (declare (dylan-type mode <major-mode>)))
    (let ((lines (window-display-lines window))) (declare (dylan-type lines <simple-object-vector>)))
    (let ((n-lines (window-n-display-lines window))) (declare (dylan-type n-lines <integer>)))
    (let ((n-slots (size lines))) (declare (dylan-type n-slots <integer>)))
    (let ((line-y (display-line-y (aref lines index)))) (declare (dylan-type line-y <integer>)))
    (let ((max-width 0)) (declare (dylan-type max-width <integer>)))
    (let ((box-y1 line-y)) (declare (dylan-type box-y1 <integer>)))
    ; If this line is modified, we might need to redisplay a bit more
    ; This comes up during 'insert-newline' and 'open-line', e.g.
    (let ((inc? (< (display-line-tick (aref lines index))
                 (line-modification-tick (display-line-line (aref lines index)))))))
    ; Make a hole for 'n' new display lines, growing the underlying vector
    ; if needed.  We'll update the 'window-n-display-lines' later after we
    ; sum the line heights to decide how many to show.
    (multiple-value-bind ((from-lines <simple-object-vector>)
         (to-lines <simple-object-vector>)) (cond ((> (+ n-lines n) n-slots)
          (let ((new-size (+ n-lines n))) (declare (dylan-type new-size <integer>)))
          (let ((old-lines lines)) (declare (dylan-type old-lines <simple-object-vector>)))
          (let ((new-lines (make <vector> :size new-size))) (declare (dylan-type new-lines <simple-object-vector>)))
          (without-bounds-checks
            (loop for i :: <integer> from 0 below n-slots do
              (setf (aref new-lines i) (aref old-lines i)))
            (loop for i :: <integer> from n-slots below new-size do
              (setf (aref new-lines i) (make <display-line>))))
          (setf n-slots new-size)
          (setf lines new-lines)
          (setf (window-display-lines window) new-lines)
          (values old-lines new-lines))
        (t
          (values lines lines))))
    (without-bounds-checks
      (loop for i :: <integer> from n-slots - n - 1 to index by -1 do
        (let ((from (aref from-lines i))) (declare (dylan-type from <display-line>)))
        (let ((to (aref to-lines (+ i n)))) (declare (dylan-type to <display-line>)))
        (copy-display-line-into! from to)))
    ; Fill in the new display lines
    (when inc?
      (inc! n))
    (setf n-lines index)
    (let ((invisible? (%line-invisible-test window))) (declare (dylan-type invisible? <function>)))
    (let ((vsp (window-line-spacing window))))
    (let ((next nil)))
    (let ((reached-bottom? (block return
          (local (local-method measure-line
                    ((line <basic-line>) (dline <display-line>)) (declare (dylan-results))
                  (multiple-value-bind (line-width line-height line-baseline) (line-size line mode window))
                  (unless (zero? line-height)
                    (inc! line-height vsp))
                  (setf (display-line-line dline) line)
                  (setf (display-line-tick dline) $minimum-integer)
                  (setf (display-line-start dline) 0)
                  (setf (display-line-end dline) (line-length line))
                  (setf (display-line-width dline) line-width)
                  (setf (display-line-height dline) line-height)
                  (setf (display-line-baseline dline) line-baseline)
                  (setf (display-line-y dline) line-y)
                  (setf (display-line-mark-start dline) nil)
                  (setf (display-line-mark-end dline) nil)
                  (setf (display-line-mark-x dline) nil)
                  (setf (display-line-mark-width dline) nil)
                  (setf (display-line-mark-tick dline) $minimum-integer)
                  (setf line-y (+ line-y line-height))
                  (max! max-width line-width)
                  (cond ((> line-y height)
                    (max! n-lines 1)
                    (return t))
                  (t
                    (inc! n-lines)))))
          (without-bounds-checks
            (loop for i :: <integer> from index below index + n ,
                 line = line
                   then line-next-in-buffer (line , buffer , :skip-test invisible?) ,
                 :while line do
              (measure-line line (aref lines i))
            finally
              (setf next line)))
          nil                           ; we haven't reached the bottom of the window
        ))))
    (setf (window-initial-line window) (display-line-line (aref lines 0)))
    (let ((box-y2 line-y)) (declare (dylan-type box-y2 <integer>)))
    (when (and next (not reached-bottom?))
      ; Fix the Y positions of the lines we moved down,
      ; unless they're off the bottom of the screen now
      (block return
        (without-bounds-checks
          (loop for i :: <integer> from index + n below n-slots ,
               line = next
                 then line-next-in-buffer (line , buffer , :skip-test invisible?) ,
               :while line do
            (let ((dline (aref lines i))) (declare (dylan-type dline <display-line>)))
            (setf (display-line-y dline) line-y)
            (setf line-y (+ line-y (display-line-height dline)))
            (max! max-width (display-line-width dline))
            (cond ((> line-y height)
              (max! n-lines 1)
              (return))
            (t
              (inc! n-lines)))))))
    (when (<= line-y height)
      (inc! n-lines))
    (setf (window-n-display-lines window) n-lines)
    (setf (window-max-line-width window) max-width)
    ; Bitblt the old display lines down
    (multiple-value-bind (vwidth vheight) (window-viewport-size window))
    (let ((box-y2-prime (cond (inc? (- box-y2 (display-line-height (aref lines (- (+ index n) 1))))) (t box-y2)))) (declare (dylan-type box-y2-prime <integer>)))
    (let ((height (- box-y2 box-y1))) (declare (dylan-type height <integer>)))
    (multiple-value-bind (sx sy) (scroll-position window))
    (ignore sy)
    (copy-area window
              sx box-y1 vwidth (- vheight height)
              sx box-y2-prime)
    (funcall ; Clear out the area in which the new display lines live
    clear-area window
               sx box-y1 (+ sx vwidth) box-y2)
    ; Finally draw the new display lines, taking care to ensure that
    ; we redraw any lines that need to be marked
    (let ((start-n index)))
    (let ((old-mark (and (< (+ index n) n-lines) (display-line-mark-x (aref lines (+ index n)))))))
    (update-display-line-marking window :move-point? move-point?)
    (let ((new-mark (and (< (+ index n) n-lines) (display-line-mark-x (aref lines (+ index n)))))))
    (let ((end-n (cond ((or inc? (not (equal old-mark new-mark))) (+ index n)) (t (+ (+ index n) 1))))))
    (without-bounds-checks
      (loop for i :: <integer> from start-n below end-n do
        (let ((dline (aref lines i))) (declare (dylan-type dline <display-line>)))
        (let ((line (display-line-line dline))) (declare (dylan-type line <basic-line>)))
        (setf (display-line-tick dline) (line-modification-tick line))
        (draw-marked-area window dline)
        (draw-display-line window dline mode)))
    (set-centering-fraction window 1)
    (when (%line-number window)
      (setf (window-line-number window) (- (%line-number window) n)))
    (update-scroll-bars window buffer)
    (setf show-caret? (update-caret-position window buffer
                                         :move-point? move-point? :move-viewport? nil))
    height
  (dylan-cleanup
    (setf (window-redisplay-line window) nil)
    (setf (window-redisplay-index window) nil)
    (setf (window-redisplay-degree window) $display-none)
    (when show-caret?
      (show-caret window :tooltip? t))
    (check-invariants window))))

; Delete 'n' display lines at the given index,
; using bitblt to move to existing lines up,
; displaying new lines at the bottom of the display
(defmethod delete-display-lines
    ((window <basic-window>)
     (line <basic-line>) (index <integer>) (n <integer>)
     &key (move-point? nil)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (dy <integer>)))
  (check-invariants window)
  (let ((show-caret? t)))
  (block
    (hide-caret window :tooltip? t)
    (let ((buffer (window-buffer window))) (declare (dylan-type buffer <basic-buffer>)))
    (let ((mode (buffer-major-mode buffer))) (declare (dylan-type mode <major-mode>)))
    (let ((lines (window-display-lines window))) (declare (dylan-type lines <simple-object-vector>)))
    (let ((n-lines (window-n-display-lines window))) (declare (dylan-type n-lines <integer>)))
    ; Compute the height of the top 'n' lines on the display,
    ; which is the region we will move via 'copy-area'
    (let ((line-y (display-line-y (aref lines index)))) (declare (dylan-type line-y <integer>)))
    (let ((box-y1 line-y)) (declare (dylan-type box-y1 <integer>)))
    (let ((box-y2 (+ (display-line-y (aref lines (- n 1))) (display-line-height (aref lines (- n 1)))))) (declare (dylan-type box-y2 <integer>)))
    ; Pull all of the display lines up from the bottom,
    ; adjusting their Y position as we go
    (without-bounds-checks
      (loop for i :: <integer> from index + n below n-lines do
        (let ((from (aref lines i))) (declare (dylan-type from <display-line>)))
        (let ((to (aref lines (- i n)))) (declare (dylan-type to <display-line>)))
        (copy-display-line-into! from to)
        (setf (display-line-y to) line-y)
        (setf line-y (+ line-y (display-line-height to)))))
    ; Fill in the new display lines at the bottom
    (let ((vsp (window-line-spacing window))))
    (local (local-method measure-line
              ((line <basic-line>) (dline <display-line>)) (declare (dylan-results))
            (multiple-value-bind (line-width line-height line-baseline) (line-size line mode window))
            (unless (zero? line-height)
              (inc! line-height vsp))
            (setf (display-line-line dline) line)
            (setf (display-line-tick dline) $minimum-integer)
            (setf (display-line-start dline) 0)
            (setf (display-line-end dline) (line-length line))
            (setf (display-line-width dline) line-width)
            (setf (display-line-height dline) line-height)
            (setf (display-line-baseline dline) line-baseline)
            (setf (display-line-y dline) line-y)
            (setf (display-line-mark-start dline) nil)
            (setf (display-line-mark-end dline) nil)
            (setf (display-line-mark-x dline) nil)
            (setf (display-line-mark-width dline) nil)
            (setf (display-line-mark-tick dline) $minimum-integer)
            (setf line-y (+ line-y line-height))))
    (let ((invisible? (%line-invisible-test window))) (declare (dylan-type invisible? <function>)))
    (without-bounds-checks
      (let ((line (display-line-line (aref lines (- n-lines 1))))) (declare (dylan-type line <basic-line>)))
      (loop for i :: <integer> from index + n-lines - n below n-lines ,
           line = line-next-in-buffer (line , buffer , :skip-test invisible?)
             then line-next-in-buffer (line , buffer , :skip-test invisible?) ,
           :while line do
        (measure-line line (aref lines i))
      finally
        (setf n-lines i))                           (setf (funcall ; might have run out of lines...
        window-n-display-lines window) n-lines)))
    (setf (window-initial-line window) (display-line-line (aref lines 0)))
    ; Bitblt the saved display lines up
    (multiple-value-bind (vwidth vheight) (window-viewport-size window))
    (let ((height (- box-y2 box-y1))) (declare (dylan-type height <integer>)))
    (multiple-value-bind (sx sy) (scroll-position window))
    (ignore sy)
    (copy-area window
              sx box-y2 vwidth (- vheight height)
              sx box-y1)
    (funcall ; Clear out the bottom part of the display
    clear-area window
               sx (- vheight height) (+ sx vwidth) vheight)
    ; Finally draw the new display lines, taking care to ensure that
    ; we redraw any lines that need to be marked
    (let ((old-mark (and (> (- n-lines n) 0) (display-line-mark-x (aref lines (- (- n-lines n) 1)))))))
    (update-display-line-marking window :move-point? move-point?)
    (let ((new-mark (and (> (- n-lines n) 0) (display-line-mark-x (aref lines (- (- n-lines n) 1)))))))
    (let ((start-n (cond ((not (equal old-mark new-mark)) (- (- n-lines n) 1)) (t (- n-lines n))))))
    (let ((end-n n-lines)))
    (without-bounds-checks
      (loop for i :: <integer> from max (start-n , 0) below end-n do
        (let ((dline (aref lines i))) (declare (dylan-type dline <display-line>)))
        (let ((line (display-line-line dline))) (declare (dylan-type line <basic-line>)))
        (setf (display-line-tick dline) (line-modification-tick line))
        (draw-marked-area window dline)
        (draw-display-line window dline mode)))
    (set-centering-fraction window -1)
    (when (%line-number window)
      (setf (window-line-number window) (+ (%line-number window) n)))
    (update-scroll-bars window buffer)
    (setf show-caret? (update-caret-position window buffer
                                         :move-point? move-point? :move-viewport? nil))
    height
  cleanup
    (setf (window-redisplay-line window) nil)
    (setf (window-redisplay-index window) nil)
    (setf (window-redisplay-degree window) $display-none)
    (when show-caret?
      (show-caret window :tooltip? t))
    (check-invariants window))
end (local-method delete-display-lines (dylan:semicolon)


(defmethod copy-display-line-into!
    ((from <display-line>) (to <display-line>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (to <display-line>)))
  (setf (display-line-line to) (display-line-line from))
  (setf (display-line-tick to) (display-line-tick from))
  (setf (display-line-start to) (display-line-start from))
  (setf (display-line-end to) (display-line-end from))
  (setf (display-line-width to) (display-line-width from))
  (setf (display-line-height to) (display-line-height from))
  (setf (display-line-baseline to) (display-line-baseline from))
  (setf (display-line-y to) (display-line-y from))
  (setf (display-line-mark-start to) (display-line-mark-start from))
  (setf (display-line-mark-end to) (display-line-mark-end from))
  (setf (display-line-mark-x to) (display-line-mark-x from))
  (setf (display-line-mark-width to) (display-line-mark-width from))
  (setf (display-line-mark-tick to) (display-line-mark-tick from))
  to)


;/ Region marking

(defparameter $region-marking-color (make-color 210 210 210))

; Clear the old marking, and reset each display line to be unmarked
(defmethod clear-region-marking
    ((window <basic-window>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((buffer (window-buffer window))))
  (let ((mode (buffer-major-mode buffer))))
  (let ((lines (window-display-lines window))) (declare (dylan-type lines <simple-object-vector>)))
  (let ((n-lines (window-n-display-lines window))) (declare (dylan-type n-lines <integer>)))
  (without-bounds-checks
    (loop for i :: <integer> from 0 below n-lines do
      (let ((dline (aref lines i))) (declare (dylan-type dline <display-line>)))
      (let ((x (display-line-mark-x dline))))
      (when x
        (let ((w (display-line-mark-width dline))))
        (clear-line-area window dline x w)
        (draw-display-line window dline mode)
        (setf (display-line-mark-start dline) nil)
        (setf (display-line-mark-end dline) nil)
        (setf (display-line-mark-x dline) nil)
        (setf (display-line-mark-width dline) nil)
        (setf (display-line-mark-tick dline) $minimum-integer)))))

; Redisplay everything that needs to be marked
; This assumes that all the display lines have been updated
; NB: must be called with the caret hidden
(defmethod display-region-marking
    ((window <basic-window>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (when (window-mark window)
    (update-display-line-marking window :move-point? nil)
    (let ((buffer (window-buffer window))))
    (let ((mode (buffer-major-mode buffer))))
    (let ((lines (window-display-lines window))) (declare (dylan-type lines <simple-object-vector>)))
    (let ((n-lines (window-n-display-lines window))) (declare (dylan-type n-lines <integer>)))
    (without-bounds-checks
      (loop for i :: <integer> from 0 below n-lines do
        (let ((dline (aref lines i))) (declare (dylan-type dline <display-line>)))
        (when (and (display-line-mark-x dline)
                (< (display-line-mark-tick dline) (display-line-tick dline)))
          (draw-marked-area window dline)
          (draw-display-line window dline mode))))))

; Compute the marking for each line on the display
; This assumes that all the display lines have been updated
; NB: must be called with the caret hidden
(defmethod update-display-line-marking
    ((window <basic-window>) &key (move-point? nil)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (block return
    (when (window-mark window)
      (let ((buffer (window-buffer window))) (declare (dylan-type buffer <basic-buffer>)))
      (let ((mode (buffer-major-mode buffer))))
      (let ((frame (window-frame window))))
      (let ((extend? (eq (marking-policy (editor-policy (frame-editor frame))) :|right-margin|))))
      (multiple-value-bind (width height) (window-viewport-size window))
      (ignore height)
      ; Restrict the interval to what is visible on the screen, so
      ; that we don't spend lots of time updating what is not visible
      (let ((lines (window-display-lines window))) (declare (dylan-type lines <simple-object-vector>)))
      (let ((n-lines (window-n-display-lines window))) (declare (dylan-type n-lines <integer>)))
      (multiple-value-bind (pbp mbp) (order-bps (window-point window) (window-mark window)))
      (let ((bp1 (cond ((find-display-line window (bp-line pbp))
                  pbp)
                (t
                  (let ((line (display-line-line (aref lines 0)))))
                  (line-start line))))))
      (let ((bp2 (cond ((find-display-line window (bp-line mbp))
                  mbp)
                (t
                  (let ((line (display-line-line (aref lines (- n-lines 1))))))
                  (let ((next (line-next-in-buffer line buffer
                                                 :skip-test (%line-invisible-test window)))))
                  ; Ensure that things work correctly when 'extend?' is #t
                  (cond (next (line-start next)) (t (line-end line))))))))
      ; If the marked region is entirely off the visible part of the
      ; display (as can happen when 'scrolling-moves-point?' is false),
      ; we can just stop now
      (when (and (not move-point?) (or (bp-less? mbp bp1) (bp-greater? pbp bp2)))
        (return))
      (let ((interval (make-interval bp1 bp2 :in-order? t))))
      (let ((hint nil)) (declare (dylan-type hint (false-or <integer>))))
      (local (local-method update-marking
                ((line <basic-line>) (si <integer>) (ei <integer>) last?)
              (multiple-value-bind (dline new-hint) (find-display-line window line :hint hint))
              (unless dline
                (return)                                ; we must be done
              )
              (setf hint new-hint)
              (when (and dline (not (display-line-mark-x dline)))
                (let ((dline dline)) (declare (dylan-type dline <display-line>)))    ; force tighter type...
                (unless (and (equal si (display-line-mark-start dline))
                        (equal ei (display-line-mark-end dline)))
                  (let ((margin (line-margin line mode window))))
                  (setf (display-line-mark-start dline) si)
                  (setf (display-line-mark-end dline) ei)
                  (setf (display-line-mark-tick dline) $minimum-integer)
                  (cond ((text-line? line)
                    (let ((x (line-size line mode window :end si))))
                    (let ((w (cond ((and (and extend? (not last?)) (equal ei (line-length line))) width)
                            (t (line-size line mode window :start si :end ei))))))
                    (setf (display-line-mark-x dline) x)
                    (setf (display-line-mark-width dline) (- w margin)))
                  (t
                    (let ((x 0)))
                    (let ((w width)))
                    (setf (display-line-mark-x dline) (+ x margin))
                    (setf (display-line-mark-width dline) w)))))))
      (do-lines update-marking interval))))

; Force recomputation of the visible region marking
; Note that 'move-point!' followed by 'move-mark!' does all this twice,
; which is why clients should be careful not to do this a lot!
(defmethod decache-display-line-marking
    ((window <basic-window>)
     (bp <basic-bp>) (line <basic-line>) (index <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((line1 (bp-line bp))))
  (let ((line2 line)))
  (let ((buffer (window-buffer window))))
  (let ((mode (buffer-major-mode buffer))))
  (block
    (hide-caret window :tooltip? t)
    (cond ((eq line1 line2)
      (let ((dline (find-display-line window line))))
      (when dline
        (let ((dline dline)) (declare (dylan-type dline <display-line>)))            ; force tighter type...
        (let ((x (display-line-mark-x dline))))
        ; Would like to only clear the marked region if it's getting
        ; smaller, but can't tell without knowing which is the other
        ; end of the region.
        (when x
          (let ((w (display-line-mark-width dline))))
          (clear-line-area window dline x w)
          (draw-display-line window dline mode))
        (setf (display-line-mark-start dline) nil)
        (setf (display-line-mark-end dline) nil)
        (setf (display-line-mark-x dline) nil)
        (setf (display-line-mark-width dline) nil)
        (setf (display-line-mark-tick dline) $minimum-integer)))
    (t
      (when (line-less? buffer line2 line1)
        (swap! line1 line2))
      (let ((hint nil)) (declare (dylan-type hint (false-or <integer>))))
      (block return
        (loop for line = line1 then line-next-in-buffer (line , buffer) ,
             :until ~ line do
          (multiple-value-bind (dline new-hint) (find-display-line window line :hint hint))
          (cond (dline
            (setf hint new-hint)
            (let ((dline dline)) (declare (dylan-type dline <display-line>)))                ; force tighter type...
            (let ((x (display-line-mark-x dline))))
            (when x
              (let ((w (display-line-mark-width dline))))
              (clear-line-area window dline x w)
              (draw-display-line window dline mode))
            (setf (display-line-mark-start dline) nil)
            (setf (display-line-mark-end dline) nil)
            (setf (display-line-mark-x dline) nil)
            (setf (display-line-mark-width dline) nil)
            (setf (display-line-mark-tick dline) $minimum-integer))
          (t
            (return))                                    ; no dline, we must be done
          )
          (when (eq line line2)
            (return))))))
  (dylan-cleanup
    (show-caret window :tooltip? t))))


;/ Bracket matching

(defmethod highlight-matching-thing
    ((window <basic-window>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((mode (buffer-major-mode (window-buffer window)))))
  (let ((table (list-syntax-table mode))))
  (let ((bp (window-point window))))
  (let ((node (or (bp-node bp) (bp-buffer bp)))))
  (multiple-value-bind (bp char1) (dylan-case
        (eq (character-syntax (bp-character-before bp) table) $list-close) =>
          (let ((bp (move-over-lists bp -1 :interval node :fixup? nil))))
          (let ((char (and bp (bp-character bp)))))
          (cond ((and char (eq (character-syntax char table) $list-open))
            (values bp char))
          (t
            (values nil nil)))
        (eq (character-syntax (bp-character bp) table) $list-open) =>
          (let ((bp (move-over-lists bp 1 :interval node :fixup? nil))))
          (let ((bp (and bp (decrement-bp! bp)))))
          (let ((char (and bp (bp-character bp)))))
          (cond ((and char (eq (character-syntax char table) $list-close))
            (values bp char))
          (t
            (values nil nil)))))
  (setf (window-matching-bp window) bp)
  (when bp
    (let ((line (bp-line bp))))
    (let ((index (bp-index bp))))
    (let ((dline (find-display-line window line))))
    (when dline
      (let ((char2 (cond ((>= (+ index 1) (line-length line))
            #\Space)
          (t
            (aref (line-contents line) (+ index 1)))))))
      (setf (aref (window-matching-string window) 0) char1)
      (setf (aref (window-matching-string window) 1) char2)
      (let ((x (index->position line mode window index))))
      (let ((y (display-line-y dline))))
      (let ((mark? (and (and (display-line-mark-x dline)
           (>= index (display-line-mark-start dline)))
           (< index (display-line-mark-end dline))))))
      (let ((font (window-default-font window))))
      (let ((bold (window-default-bold-font window))))
      (let ((dx (font-metrics window font))))
      (let ((dy (display-line-height dline))))
      (draw-rectangle window x y (+ x dx) (+ y dy)
                     :color (cond (mark? $region-marking-color) (t $default-background))
                     :filled? t)
      (draw-string window (window-matching-string window)
                  x (+ y (display-line-baseline dline))
                  :start 0 :end 1
                  :font bold :align-y :|baseline|))))

(defmethod unhighlight-matching-thing
    ((window <basic-window>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((bp (window-matching-bp window))))
  (setf (window-matching-bp window) nil)
  (when bp
    (let ((line (bp-line bp))))
    (let ((index (bp-index bp))))
    ; Watch out for someone having clobbered the line behind our back...
    (when (<= index (line-length line))
      (let ((dline (find-display-line window line))))
      (when dline
        (let ((char1 (bp-character bp))))
        (let ((char2 (cond ((>= (+ index 1) (line-length line))
              #\Space)
            (t
              (aref (line-contents line) (+ index 1)))))))
        (setf (aref (window-matching-string window) 0) char1)
        (setf (aref (window-matching-string window) 1) char2)
        (let ((mode (buffer-major-mode (window-buffer window)))))
        (let ((x (index->position line mode window index))))
        (let ((y (display-line-y dline))))
        (let ((mark? (and (and (display-line-mark-x dline)
             (>= index (display-line-mark-start dline)))
             (< index (display-line-mark-end dline))))))
        (let ((font (window-default-font window))))
        (let ((bold (window-default-bold-font window))))
        (let ((dx (font-metrics window bold))))
        (let ((dy (display-line-height dline))))
        (draw-rectangle window x y (+ x dx) (+ y dy)
                       :color (cond (mark? $region-marking-color) (t $default-background))
                       :filled? t)
        (draw-string window (window-matching-string window)
                    x (+ y (display-line-baseline dline))
                    :font font :align-y :|baseline|)))))


;/ BP <-> (x,y) mapping

; This assumes that 'window-display-lines' is up to date and that
; the BP is visible on the screen
(defmethod bp->position
    ((window <basic-window>) (bp <basic-bp>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (x (false-or <integer>)) (y (false-or <integer>))))
  (let ((mode (buffer-major-mode (window-buffer window)))))
  (let ((line (bp-line bp))))
  (let ((index (bp-index bp))))
  (let ((dline (find-display-line window line))))
  (cond (dline
    (values (index->position line mode window index)
           (display-line-y dline)))
  (t
    (values nil nil))))

(defmethod position->bp
    ((window <basic-window>) (x <integer>) (y <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp (false-or <basic-bp>)) (display-line (false-or <display-line>))))
  (let ((buffer (window-buffer window))))
  (when buffer
    (let ((dline nil)) (declare (dylan-type dline (false-or <display-line>))))
    ; First locate the line
    (block return
      (let ((lines (window-display-lines window))) (declare (dylan-type lines <simple-object-vector>)))
      (let ((n-lines (window-n-display-lines window))) (declare (dylan-type n-lines <integer>)))
      (let ((last-y 0)))
      (when (and (> n-lines 0) (< y (display-line-y (aref lines 0))))
        (setf dline (aref lines 0))
        (return))
      (without-bounds-checks
        (loop for i :: <integer> from 0 below n-lines do
          (setf dline (aref lines i))
          (let ((dy (display-line-y dline))))
          ; display-line-height includes inter-line spacing, so we're
          ; taking that as hits in the line right above.
          (cond ((and (<= last-y y) (< y (+ dy (display-line-height dline))))
            (return))
          (t
            (setf last-y dy))))))
    (cond (dline
      ; Now locate the index within the line
      (let ((mode (buffer-major-mode buffer))))
      (let ((line (display-line-line dline))))
      (let ((index (position->index line mode window x))))
      (values (make-bp line index) dline))
    (t
      (values nil nil)))))


;/ Redisplay-related functions

(defun point () (declare (dylan-modifiers inline)) (declare (dylan-results (bp <basic-bp>)))
  (window-point (frame-window *editor-frame*)))

(defgeneric move-point!
    ((bp-or-line (type-union <bp> <line>)) &key)) (=>)

(defmethod move-point!
    ((bp <basic-bp>) &key window) (declare (dylan-modifiers sealed inline)) (declare (dylan-results))
  (move-point! (bp-line bp) :index (bp-index bp) :window window))

; Note that neither this nor 'move-mark!' arrange for any redisplay;
; that is supposed to happen at a higher level
(defmethod move-point!
    ((line <basic-line>) &key (index <integer> 0) window) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (when (line-for-display-only? line)
    (when $debug-redisplay?
      (debug-message "Moving point to display-only line")))
  (let ((window (or window (frame-window *editor-frame*)))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (window-buffer window))))
  (when buffer
    (let ((bp (window-point window))))
    (cond ((eq bp $null-bp)
      (setf bp (make <permanent-bp> :line line :index index :buffer buffer))
      (setf (window-point window) bp))
    (t
      (when (window-mark window)
        (decache-display-line-marking window bp line index))
      (let ((section (line-section (bp-line bp)))))
      (unless (eq section (line-section line))
        (funcall ; If we moved into a new section, resectionize the one
        ; we just left
        resectionize-section section))
      (move-bp! bp line index)))))


(defun mark () (declare (dylan-modifiers inline)) (declare (dylan-results (bp (false-or <basic-bp>))))
  (window-mark (frame-window *editor-frame*)))

(defgeneric move-mark!
    ((bp-or-line (type-union <bp> <line>)) &key)) (=>)

(defmethod move-mark!
    ((bp <basic-bp>) &key window volatile?) (declare (dylan-modifiers sealed inline)) (declare (dylan-results))
  (move-mark! (bp-line bp) :index (bp-index bp) :window window :volatile? volatile?))

(defmethod move-mark!
    ((line <basic-line>) &key (index <integer> 0) window volatile?) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((window (or window (frame-window *editor-frame*)))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (window-buffer window))))
  (when buffer
    (let ((bp (window-mark window))))
    (cond (bp
      (decache-display-line-marking window bp line index)
      (move-bp! bp line index))
    (t
      (setf bp (make <permanent-bp> :line line :index index :buffer buffer))
      (setf (window-mark window) bp)
      (window-note-selection-changed window bp)))
    (setf (window-last-mark window) (window-mark window))
    (when volatile?
      (setf (window-mark-with-shift window) t))))


(defmethod clear-mark!
    (&key window (redisplay? nil)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((window (or window (frame-window *editor-frame*)))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (window-buffer window))))
  (when (and buffer (window-mark window))
    (setf (window-last-mark window) (window-mark window))
    (setf (window-mark window) nil)
    (setf (window-mark-with-shift window) nil)
    (window-note-selection-changed window nil)
    (when redisplay?
      (queue-redisplay window $display-region)
      (redisplay-window window))))


; Do this the primitive way to avoid unduly perturbing the display
(defmethod swap-point-and-mark!
    ((window <basic-window>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((point (window-point window))))
  (let ((mark (window-mark window))))
  (multiple-value-bind (pl px) (values (bp-line point) (bp-index point)))
  (multiple-value-bind (ml mx) (values (bp-line mark) (bp-index mark)))
  (move-bp! point ml mx)
  (move-bp! mark pl px))


;/ Default display methods for all kinds of lines

(defmethod position->index
    ((line <basic-line>) (mode <major-mode>) (window <basic-window>)
     (x <integer>))
 (declare (dylan-results (index <integer>)))
  0)

(defmethod index->position
    ((line <basic-line>) (mode <major-mode>) (window <basic-window>)
     (index <integer>))
 (declare (dylan-results (x <integer>)))
  (line-size line mode window :end index))

(defmethod line-margin
    ((line <basic-line>) (mode <major-mode>) (window <basic-window>))
 (declare (dylan-results (margin <integer>)))
  0)


;/ Default display methods for text lines

(defmethod display-line
    ((line <text-line>) (mode <major-mode>) (window <basic-window>)
     (x <integer>) (y <integer>)
     &key :start (_start <integer> 0) :end (_end <integer> (line-length line))
          (align-y :|top|)) (declare (dylan-results))
  (let ((contents (line-contents line))))
  (let ((changes (sort (line-style-changes line) :test (lambda (x y) (< (style-change-index x) (style-change-index y)))))))
  (let ((properties (line-contents-properties line))))
  (dylan-case
     (<= _end _start) =>  ; do nothing
    (not (empty? changes)) =>
      ; There are style changes, we have to draw the string the slow way
      ;--- For now we ignore colorizing properties, it's just too hairy
      (without-bounds-checks
        (let ((index _start)))
        (let ((default (window-default-font window))))
        (let ((font default)))
        (let ((color $default-foreground)))
        ; Measure and draw each part of the string
        (loop for change :: <style-change> in changes do
          (let ((next-index (style-change-index change))))
          (let ((next-font (or (style-change-font change) default))))
          (let ((next-color (style-change-color change))))
          (let ((_end (min _end next-index))))
          (when (and (>= index _start) (< index _end))
            (let ((width (string-size window contents
                                    :start index :end _end
                                    :font font))))
            (draw-string window contents x y
                        :start index :end _end
                        :font font :color color :align-y align-y)
            (inc! x width))
          (setf index next-index)
          (setf font next-font)
          (setf color next-color))
        ; Draw the last part of the string
        (when (and (>= index _start) (< index _end))
          (draw-string window contents x y
                      :start index :end _end
                      :font font :color color :align-y align-y)))
    ;--- This isn't really the right modularity for this...
    (not (empty? properties)) =>
      ; There's some line-coloring information
      ; The coloring information is assumed to partition the line,
      ; and be in order sorted by the start indices
      (let ((colors (get-property properties :|colors| :default (vector)))) (declare (dylan-type colors <simple-object-vector>)))
      (funcall ; First draw the string in the usual color
      draw-string window contents x y
                  :start _start :end _end :align-y align-y)
      ; Now loop over the colored substrings, drawing each in turn
      (loop for i :: <integer> from 0 below size (colors) by 3 do
        (let ((_s (aref colors (+ i 0)))) (declare (dylan-type _s <integer>)))
        (let ((_e (aref colors (+ i 1)))) (declare (dylan-type _e <integer>)))
        (let ((color (aref colors (+ i 2)))))
        (when (or (< _s _end) (> _e _start))
          (setf _s (max _s _start))
          (setf _e (min _e _end))
          (when (< _s _e)
            (let ((x (+ x (string-size window contents :start 0 :end _s)))))
            (draw-string window contents x y
                        :start _s :end _e :color color :align-y align-y))))
    otherwise =>
      (funcall ; Otherwise just draw a fixed text string
      draw-string window contents x y
                  :start _start :end _end :align-y align-y)))

(defmethod line-size
    ((line <text-line>) (mode <major-mode>) (window <basic-window>)
     &key :start (_start <integer> 0) :end (_end <integer> (line-length line)))
 (declare (dylan-results (width <integer>) (height <integer>) (baseline <integer>)))
  (let ((contents (line-contents line))))
  (let ((changes (sort (line-style-changes line) :test (lambda (x y) (< (style-change-index x) (style-change-index y)))))))
  (dylan-case
    (_end - _start) <= 0 =>
      ; Ensure that blank lines have some height
      (let ((font (window-default-font window))))
      (multiple-value-bind (width height ascent descent) (font-metrics window font))
      (ignore width descent)
      (values 0 height ascent)
    (not (empty? changes)) =>
      ; There are style changes, we have to measure the string the slow way
      (without-bounds-checks
        (multiple-value-bind (total-width max-height max-baseline) (values 0 0 0))
        (let ((index _start)))
        (let ((default (window-default-font window))))
        (let ((font default)))
        (loop for change :: <style-change> in changes do
          (let ((next-index (style-change-index change))))
          (let ((next-font (or (style-change-font change) default))))
          (let ((_end (min _end next-index))))
          (when (and (>= index _start) (< index _end))
            (multiple-value-bind (width height baseline) (string-size window contents
                            :start index :end _end
                            :font font))
            (inc! total-width width)
            (max! max-height height)
            (max! max-baseline baseline))
          (setf index next-index)
          (setf font next-font))
        (when (and (>= index _start) (< index _end))
          (multiple-value-bind (width height baseline) (string-size window contents
                          :start index :end _end
                          :font font))
          (inc! total-width width)
          (max! max-height height)
          (max! max-baseline baseline))
        (values total-width max-height max-baseline))
    otherwise =>
      (funcall ; Otherwise just measure a fixed text string
      string-size window contents
                  :start _start :end _end)))

(defmethod position->index
    ((line <text-line>) (mode <major-mode>) (window <basic-window>)
     (x <integer>))
 (declare (dylan-results (index <integer>)))
  (cond ((< x 0)
    0)
  (t
    (let ((font (window-default-font window))))
    (multiple-value-bind (width height ascent descent) (font-metrics window font))
    (ignore height ascent descent)
    ; Guess the index as though all the chars in the line have the same width
    ; (Note that for fixed text lines, tabs have variable width)
    (let ((length (line-length line))) (declare (dylan-type length <integer>)))
    (let ((index (min (floor/ x width) length))) (declare (dylan-type index <integer>)))
    (let ((margin (line-margin line mode window))) (declare (dylan-type margin <integer>)))
    (let ((x-fixed (+ (* index width) margin))) (declare (dylan-type x-fixed <integer>)))
    (cond ((equal (index->position line mode window index) x-fixed)
      (funcall ; It seems that we guessed correctly, so we're done
      min index length))
    (t
      ; There's probably a tab in the line somewhere that is making our
      ; life difficult.  Hunt backwards until we find an index that puts
      ; us at, or just past, the desired X position
      (loop while (and (> index 0)
             (> (index->position line mode window index) (+ x margin))) do
        (dec! index))
      (min index length)))))))
