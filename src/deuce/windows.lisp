;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Windows

(defconstant $default-window-border 0)
(defconstant $default-window-line-spacing 1)

(define-protocol <<window>>
  getter (window-lock
    window :: <window>) (=> lock :: <exclusive-lock>)
  getter (window-buffer
    window :: <window>) (=> buffer :: (false-or <buffer>))
  setter (window-buffer-setter
    buffer :: (false-or <buffer>) window :: <window>) (=> buffer :: (false-or <buffer>))
  getter (window-point
    window :: <window>) (=> point :: <bp>)
  setter (window-point-setter
    point :: <bp> window :: <window>) (=> point :: <bp>)
  getter (window-mark
    window :: <window>) (=> mark :: (false-or <bp>))
  setter (window-mark-setter
    mark :: (false-or <bp>) window :: <window>) (=> mark :: (false-or <bp>))
  getter (window-temporary-mark?
    window :: <window>) (=> temporary? :: (type-union <boolean> <bp>))
  setter (window-temporary-mark?-setter
    temporary? :: (type-union <boolean> <bp>) window :: <window>)
 (=> temporary? :: (type-union <boolean> <bp>))
  getter (window-hide-section-separators?
    window :: <window>) (=> hide? :: <boolean>)
  getter (line-visible-in-window?
    line :: <line> window :: <window>) (=> visible? :: <boolean>)
  ; Buffer selection
  function (select-buffer
    window :: <window> buffer :: <buffer>) (=>)
  function (select-buffer-in-appropriate-window
    window :: <window> buffer :: <buffer> &key line index) (=>)
  ; Notifications
  function (window-note-mode-entered
    window :: <window> mode :: <mode>) (=>)
  function (window-note-buffer-changed
    window :: <window> buffer :: <buffer> modified? :: <boolean>) (=>)
  function (window-note-buffer-read-only
    window :: <window> buffer :: <buffer> read-only? :: <boolean>) (=>)
  function (window-note-buffer-selected
    window :: <window> buffer :: (false-or <buffer>)) (=>)
  function (window-note-selection-changed
    window :: <window> mark :: (false-or <bp>)) (=>)
  function (window-note-search-string
    window :: <window> string :: (false-or <string>)) (=>)
  function (window-note-undo/redo
    window :: <window> undo? :: <boolean> redo? :: <boolean>) (=>)
  function (window-note-policy-changed
    window :: <window>
     new-policy :: <editor-policy> old-policy :: (false-or <editor-policy>)) (=>))


; A window is an abstract model of the intuitive notion of a window.
; A buffer gets displayed in a window.
; Deuce back-ends are expected to supply a concrete implementation class
; that is a subclass of <basic-window>.
(defclass <basic-window> (<window>) ((dylan-slot
  constant sealed slot window-lock :: <exclusive-lock> = make (<recursive-lock>)) (dylan-slot
  ; The buffer being displayed in this window
  sealed slot window-buffer :: false-or (<basic-buffer>) = nil ,
    :init-keyword :buffer) (dylan-slot
  ; 'point' and 'mark' delimit a contiguous selected region
  ; Both of these will always be permanent BPs pointing into 'window-buffer'
  sealed slot window-point :: <basic-bp> = $null-bp ,
    :init-keyword :point) (dylan-slot
  sealed slot window-mark :: false-or (<basic-bp>) = nil ,
    :init-keyword :mark) (dylan-slot
  ; keep track of when the mark was set using Shift + arrow keys
  ; and drop the mark on point movements then
  sealed slot window-mark-with-shift :: <boolean> = nil) (dylan-slot
  ; This is only set by 'with-temporary-selection'...
  sealed slot window-temporary-mark? :: type-union (<boolean> , <bp>) = nil) (dylan-slot
  sealed slot window-last-mark :: false-or (<basic-bp>) = nil) (dylan-slot
  sealed slot window-point-pdl :: <list> = #()) (dylan-slot
  ; Goal X position for 'next-line' and 'previous-line'
  sealed slot window-goal-x-position :: false-or (<integer>) = nil) (dylan-slot
  ; The set of recently selected buffers, in order
  ; Each item in the deque is a <buffer-selection>
  sealed slot window-selected-buffers :: <object-deque> = make (<deque>)) (dylan-slot
  ; A vector of the <display-line>s to display, and the number of active
  ; display lines in the vector
  sealed slot window-display-lines :: <simple-object-vector> = #[]) (dylan-slot
  sealed slot window-n-display-lines :: <integer> = 0) (dylan-slot
  ; The width of the widest visible display line
  sealed slot window-max-line-width :: <integer> = 0) (dylan-slot
  ; This tells us how much redisplay we have to do
  sealed slot window-redisplay-degree :: <integer> = $display-all) (dylan-slot
  ; The line at which to start doing redisplay computations
  sealed slot window-initial-line :: false-or (<basic-line>) = nil) (dylan-slot
  ; The size of the window when we last did redisplay
  sealed slot window-last-size :: <pair> = pair (0 , 0)) (dylan-slot
  sealed slot %line-number :: false-or (<integer>) = nil ,
    :setter window-line-number-setter) (dylan-slot
  sealed slot %total-lines :: false-or (<integer>) = nil ,
    :setter window-total-lines-setter) (dylan-slot
  ; When the redisplay degree is $display-line, these tell which line
  ; (and at what index) to begin redisplay.  When the degree is $display-blt,
  ; these tell what line after which to insert/delete new display lines.
  sealed slot window-redisplay-line :: false-or (<basic-line>) = nil) (dylan-slot
  sealed slot window-redisplay-index :: false-or (<integer>) = nil) (dylan-slot
  ; A cache for 'find-display-line'
  sealed slot window-display-line-cache :: false-or (<display-line>) = nil) (dylan-slot
  sealed slot window-display-line-hint :: false-or (<integer>) = nil) (dylan-slot
  ; How should the window be recentered?
  sealed slot window-centering-fraction :: false-or (<real>) = nil) (dylan-slot
  ; For bracket matching
  sealed slot window-matching-bp :: false-or (<basic-bp>) = nil) (dylan-slot
  sealed slot window-matching-string :: <byte-string> = make (<byte-string> , :size 2)) (dylan-slot
  ; Pointer from the window back to the owning frame
  sealed slot window-frame :: <editor-state-mixin> = $null-editor-frame ,
    :init-keyword :frame) (dylan-slot
  ; Inter-line spacing
  sealed slot window-line-spacing :: <integer> = $default-window-line-spacing ,
    :init-keyword :line-spacing) (dylan-slot
  ; A cache for the 'line-invisible-in-window?' test
  slot %line-invisible-test :: <function> = false) (dylan-slot
  ; The window's default fonts
  sealed slot window-default-font :: <font> = $default-font ,
    :init-keyword :font) (dylan-slot
  sealed slot window-default-bold-font :: <font> = $default-bold-font ,
    :init-keyword :bold-font) (dylan-slot
  sealed slot window-default-italic-font :: <font> = $default-italic-font ,
    :init-keyword :italic-font) (dylan-slot
  ; Caches for the window back-end
  sealed slot window-color = nil) (dylan-slot        ; <color> or foreground/background
  sealed slot window-font = nil)) (declare (dylan-modifiers open abstract))        ; <font>
)

(defmethod initialize
    ((window <basic-window>) &key) (declare (dylan-results))
  (next-method)
  (let ((windows (editor-windows (frame-editor (window-frame window))))))
  (add! windows window)
  (setf (%line-invisible-test window) (rcurry line-invisible-in-window? window)))

; The line number for the initial display line, for scroll bars
(defmethod window-line-number
    ((window <basic-window>)) (declare (dylan-results (line-number (false-or <integer>))))
  (or (%line-number window)
  (progn
      (let ((line (window-initial-line window))))
      (when line
        (let ((index (bp->line-index (line-start line)
                                   :skip-test (%line-invisible-test window)))))
        (setf (window-line-number window) index)
        index))))

; The total number of lines in the window's buffer, for scroll bars
(defmethod window-total-lines
    ((window <basic-window>)) (declare (dylan-results (total-lines (false-or <integer>))))
  (or (%total-lines window)
  (progn
      (let ((buffer (window-buffer window))))
      (when buffer
        (let ((total (count-lines buffer
                                :skip-test (%line-invisible-test window)
                                :cache-result? t))))
        (setf (window-total-lines window) total)
        total))))

(defmethod window-border
    ((window <basic-window>)) (declare (dylan-results (border <integer>)))
  $default-window-border)

(defmethod window-hide-section-separators?
    ((window <basic-window>)) (declare (dylan-results (hide? <boolean>)))
  (let ((buffer (window-buffer window))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((style (buffer-section-separator-style buffer))))
  (dylan-select style
    :|always| => nil
    :|never| => t
    :|requested| =>
      (let ((frame (window-frame window))))
      (let ((policy (editor-policy (frame-editor frame)))))
      (not (show-section-separators? policy))))

(defmethod line-visible-in-window?
    ((line <basic-line>) (window <basic-window>)) (declare (dylan-results (visible? <boolean>)))
  t)

(defun line-invisible-in-window?
    ((line <line>) (window <window>)) (declare (dylan-modifiers inline)) (declare (dylan-results (visible? <boolean>)))
  (not (line-visible-in-window? line window)))


;/ Default notification methods

(defmethod window-note-mode-entered
    ((window <basic-window>) (mode <major-mode>)) (declare (dylan-results))
  ; Install the command table for this major mode
  (let ((frame (window-frame window))))
  (setf (frame-command-set frame) (mode-command-set mode))
  (setf (frame-command-state frame) (standard-command-table (frame-command-set frame))))

(defmethod window-note-buffer-changed
    ((window <basic-window>) (buffer <basic-buffer>) (modified? <boolean>)) (declare (dylan-results))
  nil)

(defmethod window-note-buffer-read-only
    ((window <basic-window>) (buffer <basic-buffer>) (read-only? <boolean>)) (declare (dylan-results))
  nil)

(defmethod window-note-buffer-selected
    ((window <basic-window>) (buffer <basic-buffer>)) (declare (dylan-results))
  (display-buffer-name window buffer)
  (window-note-buffer-changed window buffer (buffer-modified? buffer))
  (window-note-buffer-read-only window buffer (buffer-read-only? buffer))
  (let ((history (buffer-undo-history buffer))))
  (when history
    (multiple-value-bind (n-undo n-redo) (undo-history-state history))
    (window-note-undo/redo window (not (equal n-undo 0)) (not (equal n-redo 0))))
  (window-note-selection-changed window (window-mark window)))

(defmethod window-note-buffer-selected
    ((window <basic-window>) (buffer (eql nil))) (declare (dylan-results))
  (display-buffer-name window nil)
  (window-note-undo/redo window nil nil)
  (window-note-selection-changed window (window-mark window)))

(defmethod window-note-selection-changed
    ((window <basic-window>) (mark (false-or <basic-bp>))) (declare (dylan-results))
  nil)

(defmethod window-note-search-string
    ((window <basic-window>) (string (false-or <string>))) (declare (dylan-results))
  nil)

(defmethod window-note-undo/redo
    ((window <basic-window>) (undo? <boolean>) (redo? <boolean>)) (declare (dylan-results))
  nil)

(defmethod window-note-policy-changed
    ((window <basic-window>)
     (new-policy <editor-policy>) (old-policy (false-or <editor-policy>))) (declare (dylan-results))
  ; Changing the policy may affect the Copy command's enabling, depending
  ; on the selection.
  (let ((mark? (and mark t))))
  (let ((copy-line? (eq (unselected-copy-policy new-policy) :|copy-line|))))
  (setf (command-enabled? window copy-region) (or mark? copy-line?))
  ; Search command enabling is affected by what command set we're using...
  (let ((editor (frame-editor (window-frame window)))))
  (window-note-search-string window (editor-search-string editor))
  ; If necessary, update the window's "title-bar".
  (when (or (not old-policy)
        (not (eq (show-path-in-title? old-policy) (show-path-in-title? new-policy))))
    (display-buffer-name window (window-buffer window)))
  ; Update the font and redisplay, if it changed.
  (when (or (or (not old-policy)
        (not (equal (default-font new-policy) (default-font old-policy))))
        (not (equal (show-section-separators? new-policy) (show-section-separators? old-policy))))
    (set-default-font window (default-font new-policy))
    (funcall ; Don't redisplay immediately in case previous methods are also going
    ; to do things requiring redisplay; leave redisplay to the caller
    queue-redisplay window $display-all)))


;/ Window back end protocol

(defconstant <goto-target-type> (one-of :|line| :|character|))

(define-protocol <<window-back-end>>
  function (window-enabled?
    window :: <window>) (=> enabled? :: <boolean>)
  function (window-occluded?
    window :: <window>) (=> occluded? :: <boolean>)
  ; The window size is the size of the Deuce pane, which can be wider
  ; than what is visible on the screen when there is scrolling.  The
  ; height of the window might be smaller than the viewport height, but
  ; because Deuce manages its own vertical scrolling, it's never taller.
  function (window-size
    window :: <window>) (=> width :: <integer> height :: <integer>)
  ; The window viewport size is the size of the visible part of the
  ; Deuce pane.  When there is no scrolling, this is the same as the
  ; window size.
  function (window-viewport-size
    window :: <window>) (=> width :: <integer> height :: <integer>)
  function (update-scroll-bar
    window :: <window> which
     total-lines :: <integer> position :: <integer> visible-lines :: <integer>) (=>)
  function (scroll-position
    window :: <window>) (=> x :: <integer> y :: <integer>)
  function (set-scroll-position
    window :: <window> x :: (false-or <integer>) y :: (false-or <integer>)) (=>)
  function (window-line-spacing
    window :: <window>) (=> spacing :: <integer>)
  ; Message display functions
  function (display-message
    window :: <window> format-string :: <string> &rest format-args) (=>)
  function (display-error-message
    window :: <window> format-string :: <string> &rest format-args) (=>)
  function (display-buffer-name
    window :: <window> buffer :: (false-or <buffer>)) (=>)
  ; Text display functions
  function (draw-string
    window :: <window>
     string :: <string> x :: <integer> y :: <integer>
     &key :start _start :end _end color font align-x align-y) (=>)
  function (string-size
    window :: <window> string :: <string>
     &key :start _start :end _end font)
 (=> width :: <integer> height :: <integer> baseline :: <integer>)
  ; Other simple graphics
  function (draw-line
    window :: <window>
     x1 :: <integer> y1 :: <integer> x2 :: <integer> y2 :: <integer>
     &key color thickness) (=>)
  function (draw-rectangle
    window :: <window>
     left :: <integer> top :: <integer> right :: <integer> bottom :: <integer>
     &key color thickness filled?) (=>)
  function (draw-image
    window :: <window>
     image x :: <integer> y :: <integer>) (=>)
  function (clear-area
    window :: <window>
     left :: <integer> top :: <integer> right :: <integer> bottom :: <integer>) (=>)
  ; BITBLT
  function (copy-area
    window :: <window>
     from-x :: <integer> from-y :: <integer> width :: <integer> height :: <integer>
     to-x :: <integer> to-y :: <integer>) (=>)
  ; Cursor and caret
  function (cursor-position
    window :: <window>) (=> x :: <integer> y :: <integer>)
  function (set-cursor-position
    window :: <window> x :: <integer> y :: <integer>) (=>)
  function (do-with-busy-cursor
    window :: <window> continuation :: <function>) (=> &rest values)
  function (caret-position
    window :: <window>) (=> x :: <integer> y :: <integer>)
  function (set-caret-position
    window :: <window> x :: <integer> y :: <integer>) (=>)
  function (caret-size
    window :: <window>) (=> width :: <integer> height :: <integer>)
  function (set-caret-size
    window :: <window> width :: <integer> height :: <integer>) (=>)
  function (show-caret
    window :: <window> &key tooltip?) (=>)
  function (hide-caret
    window :: <window> &key tooltip?) (=>)
  ; Font metrics
  function (font-metrics
    window :: <window> font :: (false-or <font>))
 (=> width :: <integer> height :: <integer> ascent :: <integer> descent :: <integer>)
  ; Simple menu choose
  function (choose-from-menu
    window :: <window> items :: <sequence>
     &key title value label-key value-key width height multiple-sets?)
 (=> value :: (false-or <object>) success? :: <boolean>)
  function (choose-from-dialog
    window :: <window> items :: <sequence>
     &key title value label-key value-key width height selection-mode)
 (=> value :: (false-or <object>) success? :: <boolean>
     width :: (false-or <integer>) height :: (false-or <integer>))
  ; Canned dialogs
  function (information-dialog
    window :: <window> format-string :: <string> &rest format-args) (=>)
  function (warning-dialog
    window :: <window> format-string :: <string> &rest format-args) (=>)
  function (yes-or-no-dialog
    window :: <window> format-string :: <string> &rest format-args)
 (=> result :: <boolean>)
  function (yes-no-or-cancel-dialog
    window :: <window> format-string :: <string> &rest format-args)
 (=> result :: (type-union <boolean> (singleton :|cancel|)))
  function (open-file-dialog
    window :: <window> &key default default-type)
 (=> pathname :: (false-or <pathname>))
  function (new-file-dialog
    window :: <window> &key default default-type)
 (=> pathname :: (false-or <pathname>))
  function (save-buffers-dialog
    window :: <window>
     &key exit-label :: (false-or <string>) reason :: (false-or <string>)
          buffers :: (false-or <sequence>) default-buffers :: (false-or <sequence>))
 (=> buffers :: (type-union <sequence> (singleton nil) (singleton :|cancel|))
     no-buffers? :: <boolean>)
  function (choose-buffer-dialog
    window :: <window> &key title buffer :: (false-or <buffer>) buffers)
 (=> buffer :: (false-or <buffer>))
  function (choose-buffers-dialog
    window :: <window> &key title buffer :: (false-or <buffer>) buffers)
 (=> buffers :: (false-or <sequence>))
  function (new-buffer-dialog
    window :: <window> &key title)
 (=> buffer-name)
  function (edit-definition-dialog
    window :: <window> name :: <string> &key title)
 (=> definition)
  function (choose-string-dialog
    window :: <window> &key default prompt title)
 (=> string)
  function (hack-matching-lines-dialog
    window :: <window>)
 (=> string operation)
  function (goto-position-dialog
    window :: <window> what :: <goto-target-type>)
 (=> number :: (false-or <integer>) what :: (false-or <goto-target-type>))
  ; The next two are modeless, and hence return no values
  function (string-search-dialog
    window :: <window>
     &key string
          reverse? :: <boolean> case-sensitive? :: <boolean> whole-word? :: <boolean>) (=>)
  function (string-replace-dialog
    window :: <window>
     &key string replace
          reverse? :: <boolean> case-sensitive? :: <boolean> whole-word? :: <boolean>) (=>)
  function (configuration-dialog
    window :: <window>) (=> policy :: (false-or <editor-policy>))
  ; Clipboard
  function (add-to-clipboard
    window :: <window> data) (=>)
  function (get-from-clipboard
    window :: <window> class) (=> data)
  ; Commands
  getter (command-enabled?
    window :: <window> command :: <function>)
 (=> enabled? :: <boolean>)
  setter (command-enabled?-setter
    enabled? :: <boolean> window :: <window> command :: <function>)
 (=> enabled? :: <boolean>)
  ; Character-stream-like functions for reading from the keyboard
  function (read-character
    window :: <window>) (=> character :: <character>)
  function (read-gesture
    window :: <window>) (=> keysym char modifiers))


(define-macro with-busy-cursor
  (dylan-brace (with-busy-cursor ? window:expression ? : body))
    => (dylan-brace (progn
           (let ((with-busy-cursor-body (lambda () ? body))))
           (do-with-busy-cursor ? window with-busy-cursor-body))))


;/ Colors

; Colors are represented as integers, and so can be compared with \=
(defconstant <color> (limited <integer> :min 0 :max 16777216))

(defun make-color
    ((r <integer>) (g <integer>) (b <integer>)) (declare (dylan-modifiers inline)) (declare (dylan-results (color <color>)))
  (logior r (ash g 8) (ash b 16)))

(defun color-red
    ((color <color>)) (declare (dylan-modifiers inline)) (declare (dylan-results (red (limited <integer> :min 0 :max 255))))
  (logand color #xFF))

(defun color-green
    ((color <color>)) (declare (dylan-modifiers inline)) (declare (dylan-results (green (limited <integer> :min 0 :max 255))))
  (logand (ash color -8) #xFF))

(defun color-blue
    ((color <color>)) (declare (dylan-modifiers inline)) (declare (dylan-results (blue (limited <integer> :min 0 :max 255))))
  (logand (ash color -16) #xFF))

(defparameter $black (make-color 0 0 0) (declare (dylan-type $black <color>)))
(defparameter $white (make-color 255 255 255) (declare (dylan-type $white <color>)))
(defparameter $red (make-color 255 0 0) (declare (dylan-type $red <color>)))
(defparameter $green (make-color 0 255 0) (declare (dylan-type $green <color>)))
(defparameter $blue (make-color 0 0 255) (declare (dylan-type $blue <color>)))
(defparameter $cyan (make-color 0 255 255) (declare (dylan-type $cyan <color>)))
(defparameter $magenta (make-color 255 0 255) (declare (dylan-type $magenta <color>)))
(defparameter $yellow (make-color 255 255 0) (declare (dylan-type $yellow <color>)))

(defconstant $default-foreground :|foreground|)
(defconstant $default-background :|background|)


;/ Fonts

(defun update-caret-from-font ((window <basic-window>)) (declare (dylan-results))
  (multiple-value-bind (fw fh fa fd) (font-metrics window (window-default-font window)))
  (ignore fh)
  (let ((width (cond ((< fw 6) 1) (t 2)))) (declare (dylan-type width <integer>)))
  (let ((height (+ fa fd))) (declare (dylan-type height <integer>)))
  (set-caret-size window width height))

; Sets the default font for the window
; Note that doing a full redisplay is required after doing this
(defgeneric set-default-font
    ((window <window>) font) (declare (dylan-modifiers open))) (=>)

(defmethod set-default-font
    ((window <basic-window>) font) (declare (dylan-results))
  (setf (funcall ; Update all of the window's fonts
  window-default-font window)
    (make-font (font-family font) (font-name font) (font-weight font)
                 (font-slant font) (font-size font)))
  (setf (window-default-bold-font window)
    (make-font (font-family font) (font-name font) :|bold|
                 (font-slant font) (font-size font)))
  (setf (window-default-italic-font window)
    (make-font (font-family font) (font-name font) (font-weight font)
                 :|italic| (font-size font)))
  (funcall ; Update the height of the caret
  update-caret-from-font window))

; Sets the default font size for the window
; Note that doing a full redisplay is required after doing this
(defgeneric set-default-font-size
    ((window <window>) font-size) (declare (dylan-modifiers open))) (=>)

(defmethod set-default-font-size
    ((window <basic-window>) font-size) (declare (dylan-results))
  (local (local-method merge-size ((font <font>) size)
          (make-font (font-family font) (font-name font) (font-weight font)
                    (font-slant font) size)))
  (setf (funcall ; Update all of the window's fonts
  window-default-font window)
    (merge-size (window-default-font window) font-size))
  (setf (window-default-bold-font window)
    (merge-size (window-default-bold-font window) font-size))
  (setf (window-default-italic-font window)
    (merge-size (window-default-italic-font window) font-size))
  (funcall ; Update the height of the caret
  update-caret-from-font window))


;/ Canned images

(defgeneric standard-images
    ((window <window>) (i <integer>)) (declare (dylan-modifiers open))) (=> image)

(defconstant $potential-breakpoint 0 (declare (dylan-type $potential-breakpoint <integer>)))
(defconstant $enabled-breakpoint 1 (declare (dylan-type $enabled-breakpoint <integer>)))
(defconstant $disabled-breakpoint 2 (declare (dylan-type $disabled-breakpoint <integer>)))
(defconstant $step-breakpoint 3 (declare (dylan-type $step-breakpoint <integer>)))
(defconstant $test-breakpoint 4 (declare (dylan-type $test-breakpoint <integer>)))
(defconstant $enabled-tracepoint 5 (declare (dylan-type $enabled-tracepoint <integer>)))
(defconstant $disabled-tracepoint 6 (declare (dylan-type $disabled-tracepoint <integer>)))
(defconstant $profile-point 7 (declare (dylan-type $profile-point <integer>)))
(defconstant $current-location 8 (declare (dylan-type $current-location <integer>)))
(defconstant $prompt-arrow 9 (declare (dylan-type $prompt-arrow <integer>)))
(defconstant $values-arrow 10 (declare (dylan-type $values-arrow <integer>)))
(defconstant $warning 11 (declare (dylan-type $warning <integer>)))
(defconstant $serious-warning 12 (declare (dylan-type $serious-warning <integer>)))


;/ Current buffer, point, mark

(defconstant $point-pdl-size 16 (declare (dylan-type $point-pdl-size <integer>)))

(defmethod push-point-pdl!
    ((window <basic-window>) (bp <basic-bp>)
     &key (display-message? t)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((line (bp-line bp))))
  (let ((index (bp-index bp))))
  (let ((buffer (bp-buffer bp))))
  (let ((bp (make <bp> :line line :index index :buffer buffer))))
  (let ((pdl (window-point-pdl window))))
  (cond ((equal (size pdl) $point-pdl-size)
    (kill-bp! (last pdl))
    (let ((last-pair (progn
                      (let ((last-pair pdl)))
                      (loop for i :: <integer> from 0 below size (pdl) - 3 do
                        (setf last-pair (tail last-pair)))
                      last-pair))))
    (push! (window-point-pdl window) bp)
    (setf (tail last-pair) (list (head (tail last-pair)))))
  (t
    (push! (window-point-pdl window) bp)))
  (when display-message?
    (display-message window "Cursor position saved")))

(defmethod pop-point-pdl!
    ((window <basic-window>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (unless (empty? (window-point-pdl window))
    (pop! (window-point-pdl window))))


;/ Window buffer selection

(defclass <buffer-selection> (<object>) ((dylan-slot
  sealed constant slot selection-buffer :: <basic-buffer> ,
    :required-init-keyword :buffer) (dylan-slot
  sealed slot selection-point :: false-or (<basic-bp>) = nil) (dylan-slot
  sealed slot selection-mark :: false-or (<basic-bp>) = nil) (dylan-slot
  sealed slot selection-initial-line :: false-or (<basic-line>) = nil) (dylan-slot
  sealed slot selection-goal-x-position :: false-or (<integer>) = nil)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<buffer-selection>))
(define-domain initialize sealed <buffer-selection>)

(defmethod select-buffer
    ((window <basic-window>) (buffer <basic-buffer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  ; Locate the new and old buffers in the buffer history
  (let ((frame (window-frame window))))
  (let ((buffers (window-selected-buffers window))))
  (let ((new-buffer buffer)))
  (let ((new-entry (find-element buffers (lambda (s) (eq (selection-buffer s) new-buffer))))))
  (let ((new-mode (buffer-major-mode new-buffer))))
  (let ((old-buffer (window-buffer window))))
  (let ((old-entry (find-element buffers (lambda (s) (eq (selection-buffer s) old-buffer))))))
  (let ((old-mode (and old-buffer (buffer-major-mode old-buffer)))))
  ; Update the buffer history
  (unless (eq buffer (window-buffer window))                ; maybe avoid some work
    (when new-entry
      (remove! buffers new-entry))
    (when old-entry
      (let ((old-entry old-entry)) (declare (dylan-type old-entry <buffer-selection>)))        (setf (funcall ; force tighter type...
      selection-point old-entry) (window-point window))
      (setf (selection-mark old-entry) (and (not (window-temporary-mark? window)) (window-mark window)))
      (setf (selection-initial-line old-entry) (window-initial-line window))
      (setf (selection-goal-x-position old-entry) (window-goal-x-position window)))
    (let ((new-entry (or new-entry (make <buffer-selection> :buffer new-buffer)))) (declare (dylan-type new-entry <buffer-selection>)))
    (initialize-redisplay-for-buffer window new-buffer
                                    :point (selection-point new-entry)
                                    :mark (selection-mark new-entry)
                                    :line (selection-initial-line new-entry)
                                    :goal-x (selection-goal-x-position new-entry))
    (set-scroll-position window 0 nil)
    (push buffers new-entry))
  (setf (funcall ; Now select the new buffer
  ; We do this regardless of whether we think it changed,
  ; just in case something funny is going on...
  frame-buffer frame) new-buffer)
  (setf (window-buffer window) new-buffer)
  (setf *buffer* new-buffer)
  (unless (eq new-mode old-mode)
    (window-note-mode-entered window new-mode))
  (window-note-buffer-selected window new-buffer))

; This gives client a chance to implement alternate strategies for
; mapping buffers to windows in which they are shown.  Note that this
; can involve the creation of another window in another thread, so
; doing something like calling 'move-point!' directly after calling
; 'select-buffer-in-appropriate-window' may not work, because the
; binding of *buffer* may apply to the wrong thread.  Beware!
(defmethod select-buffer-in-appropriate-window
    ((window <window>) (buffer <buffer>) &key line (index 0)) (declare (dylan-results))
  (select-buffer window buffer)
  (when line
    (move-point! line :index index :window window))
  (queue-redisplay window $display-all))
