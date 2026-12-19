;;; Module:       duim-deuce-internals
;;; Synopsis:     DUIM back-end for Deuce
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Event handling

(define-macro with-command-error-handling
  (dylan-brace (with-command-error-handling ? : body))
    => (dylan-brace (block
           ? body
         (dylan-exception e :: <command-error>
           (when (command-error-format-string e)
             (apply deuce/display-error-message
                   (command-error-window e)
                   (command-error-format-string e) (command-error-format-arguments e)))))))

(defmethod handle-event
    ((sheet <deuce-pane>) (event <button-press-event>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((frame (window-frame sheet))))                ; ~= sheet-frame for <deuce-gadget>
  (with-editor-state-bound (equal buffer sheet)
    (when (frame-isearch-direction frame)
      (finish-incremental-search frame))
    (let ((pointer (event-pointer event))))
    (setf (pointer-grabbed? pointer) sheet)                ; grab pointer for auto-scrolling
    (let ((x (event-x event))))
    (let ((y (event-y event))))
    (let ((button (event-button event))))
    (let ((modifiers (make-deuce-modifiers (event-modifier-state event)))))
    (multiple-value-bind (presentation bp move-point?) (presentation-at-position sheet x y
                                 :button button :modifiers modifiers
                                 :event-type :|press|))
    (deuce/display-message sheet "")                ; clear the message pane
    (local (local-method clear-mark-and-move-point ((bp <basic-bp>) degree) (declare (dylan-results))
            (let ((mode (and buffer (buffer-major-mode buffer)))))
            (setf (window-goal-x-position sheet)
              (cond (mode (index->position (bp-line bp) mode sheet (bp-index bp)))
                 (t 0)))
            (clear-mark! :window sheet)
            (move-point! bp :window sheet)
            (queue-redisplay sheet degree)
            (redisplay-window sheet)))
    (with-command-error-handling
      (dylan-case
        presentation =>
          (let ((object (presentation-object presentation))))
          (let ((type (presentation-type presentation))))
          (when (and move-point? (not (diagram-line? (bp-line bp))))
            (clear-mark-and-move-point bp $display-point))
          (handle-presentation-event sheet object type
                                    :bp bp :x x :y y
                                    :button button :modifiers modifiers
                                    :event-type :|press|)
        (and bp (gesture-matches? $move-gesture button modifiers)) =>
          ; Move the point to the selected position
          (when (not (diagram-line? (bp-line bp)))
            (clear-mark-and-move-point bp $display-point))
        (and bp (gesture-matches? $copy-gesture button modifiers)) =>
          ; Insert the atom under the mouse into the current position
          (when (not (diagram-line? (bp-line bp)))
            (multiple-value-bind (sbp ebp) (atom-under-bp bp))
            (let ((bp (window-point sheet))))
            (check-read-only bp)
            (with-change-recording buffer <paste-change-record> :start-bp bp
              (when (and (and (not (start-of-line? bp))
                    (not (whitespace-char? (bp-character-before bp))))
                    (not (equal (list-syntax (bp-character-before bp)) $list-open)))
                (insert-moving! bp #\Space))
              (insert-moving! bp (make-interval sbp ebp :in-order? t))
              (when (and (and (not (end-of-line? bp))
                    (not (whitespace-char? (bp-character bp))))
                    (not (equal (list-syntax (bp-character bp)) $list-close)))
                (insert-moving! bp #\Space)))
            (clear-mark-and-move-point bp $display-text))
        otherwise =>
          nil))
    (setf (%last-event sheet) event)))

(defmethod handle-event
    ((sheet <deuce-pane>) (event <double-click-event>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((frame (window-frame sheet))))                ; ~= sheet-frame for <deuce-gadget>
  (with-editor-state-bound (equal buffer sheet)
    (when (frame-isearch-direction frame)
      (finish-incremental-search frame))
    (let ((pointer (event-pointer event))))
    (setf (pointer-grabbed? pointer) nil)                ; lose the pointer grab
    (let ((x (event-x event))))
    (let ((y (event-y event))))
    (let ((button (event-button event))))
    (let ((modifiers (make-deuce-modifiers (event-modifier-state event)))))
    (deuce/display-message sheet "")                ; clear the message pane
    (with-command-error-handling
      (when (gesture-matches? $move-gesture button modifiers)
        ; Mark the atom under the mouse
        (multiple-value-bind (presentation bp move-point?) (presentation-at-position sheet x y
                                     :button button :modifiers modifiers
                                     :event-type :|double-click|))
        (ignore move-point?)
        (when (and (and bp (not presentation)) (not (line-for-display-only? (bp-line bp))))
          (select-atom-under-bp sheet bp)
          (let ((mode (and buffer (buffer-major-mode buffer)))))
          (let ((bp (window-point sheet))))
          (setf (window-goal-x-position sheet)
            (cond (mode (index->position (bp-line bp) mode sheet (bp-index bp)))
               (t 0)))
          (redisplay-window sheet))))
    (setf (%last-event sheet) event)))

(defmethod handle-event
    ((sheet <deuce-pane>) (event <button-release-event>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((frame (window-frame sheet))))                ; ~= sheet-frame for <deuce-gadget>
  (with-editor-state-bound (equal buffer sheet)
    (when (frame-isearch-direction frame)
      (finish-incremental-search frame))
    (let ((pointer (event-pointer event))))
    (setf (pointer-grabbed? pointer) nil)                ; lose the pointer grab
    (let ((x (event-x event))))
    (let ((y (event-y event))))
    (let ((button (event-button event))))
    (let ((modifiers (make-deuce-modifiers (event-modifier-state event)))))
    (multiple-value-bind (presentation bp move-point?) (presentation-at-position sheet x y
                                 :button button :modifiers modifiers
                                 :event-type :|release|))
    (ignore move-point?)
    (with-command-error-handling
      (cond ((and (instance? (%last-event sheet) <pointer-drag-event>)
          (gesture-matches? $move-gesture button modifiers))
        ; Finish marking the selected region.
        (when (and bp (not (line-for-display-only? (bp-line bp))))
          (let ((mode (and buffer (buffer-major-mode buffer)))))
          (setf (window-goal-x-position sheet)
            (cond (mode (index->position (bp-line bp) mode sheet (bp-index bp)))
               (t 0)))
          (move-point! bp :window sheet)
          (queue-redisplay sheet $display-point)
          (redisplay-window sheet)))
      (t
        (when presentation
          (let ((object (presentation-object presentation))))
          (let ((type (presentation-type presentation))))
          (handle-presentation-event sheet object type
                                    :bp bp :x x :y y
                                    :button button :modifiers modifiers
                                    :event-type :|release|)))))
    (setf (%last-event sheet) event)))

(defmethod handle-event
    ((sheet <deuce-pane>) (event <pointer-motion-event>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (with-editor-state-bound sheet
    (let ((x (event-x event))))
    (let ((y (event-y event))))
    (let ((cursor (or (cursor-at-position sheet x y) :|i-beam|))))
    (setf (sheet-cursor sheet) cursor)
    (setf (%last-event sheet) event)))

(defmethod handle-event
    ((sheet <deuce-pane>) (event <pointer-drag-event>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (with-editor-state-bound sheet
    (let ((x (event-x event))))
    (let ((y (event-y event))))
    (let ((cursor (or (cursor-at-position sheet x y) :|i-beam|))))
    (setf (sheet-cursor sheet) cursor)
    (let ((button (event-button event))))
    (let ((modifiers (make-deuce-modifiers (event-modifier-state event)))))
    (with-command-error-handling
      (when (gesture-matches? $move-gesture button modifiers)
        ; If the pointer went outside of the window, auto-scroll
        ;---*** How can we do this without requiring continual moving of the mouse?
        (multiple-value-bind (left top right bottom) (box-edges (sheet-viewport-region sheet)))
        (let ((dx (cond ((< x left) (- x left)) ((> x right) (- x right)) (t 0)))))
        (let ((dy (cond ((< y top) (- y top)) ((> y bottom) (- y bottom)) (t 0)))))
        (when (or (not (equal dx 0)) (not (equal dy 0)))
          (cond ((< (abs dx) (abs dy))
            (let ((n (cond ((< y top) -1) (t 1)))))
            (scroll-n-lines sheet n :move-point? t))
          (t
            (let ((n (cond ((< x left) (- (line-scroll-amount sheet :|horizontal|)))
                    (t (line-scroll-amount sheet :|horizontal|))))))
            (multiple-value-bind (sx sy) (scroll-position sheet))
            (set-scroll-position sheet (max 0 (+ sx n)) sy))))
        ; Continue marking the selected region
        (multiple-value-bind (presentation bp move-point?) (presentation-at-position sheet x y
                                     :button button :modifiers modifiers
                                     :event-type :|drag|))
        (ignore move-point?)
        (when (and (and bp (not presentation)) (not (equal bp (window-point sheet))))
          ; If no mark, set it now so that we get a region
          (unless (window-mark sheet)
            (move-mark! (window-point sheet) :window sheet :volatile? t))
          ; Move the point to extend the region.  But first, make sure
          ; point is on a real line, otherwise 'update-caret-position'
          ; will try to move it!
          (when (line-for-display-only? (bp-line bp))
            (setf bp (move-over-lines bp (cond ((< y top) 1) (t -1)))))
          (move-point! bp :window sheet)
          (queue-redisplay sheet $display-region)
          (redisplay-window sheet))))
    (setf (%last-event sheet) event)))


(defun modifier-key? (keysym) (declare (dylan-modifiers inline)) (declare (dylan-results (modifier? <boolean>)))
  (member? keysym (vector :|shift| :|control| :|meta| :|alt| :|super| :|hyper|
                    :|alt-gr| :|caps-lock| :|num-lock|)))

; Handle key press events by calling the appropriate Deuce command
(defmethod handle-event
    ((sheet <deuce-pane>) (event <key-press-event>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((frame (window-frame sheet))))                ; ~= sheet-frame for <deuce-gadget>
  (with-editor-state-bound (equal buffer sheet)
    (let ((keysym (event-key-name event))))
    (let ((char (event-character event))))
    (let ((modifiers (make-deuce-modifiers (event-modifier-state event)))))
    ; Ignore modifier keys, because they're not ever command bindings
    (when (or char (and keysym (not (modifier-key? keysym))))
      (dylan-case
        (and (and char (alpha-char? char))
        (not (zero? (logand modifiers deuce/$shift-key)))) =>
          (setf ; If the shift key is on, make sure the character is upper case
          char (as-uppercase char))
        (and char (< (as <integer> char) (as <integer> #\Space))) =>
          (setf ; If the character is below the printing ISO Latin-1 range, lose it
          char nil))
      (setf (frame-command-character frame) char)
      (setf (frame-command-modifiers frame) modifiers)
      (with-command-error-handling
        (when (or (not (frame-isearch-direction frame))
              (continue-incremental-search frame :keysym keysym))
          ; Pick up the command table from the command reader state
          (let ((comtab (frame-command-state frame))))
          ; Turn off the shift key state for ordinary characters so as
          ; not to confuse matters during gesture matching
          (let ((state (cond (char (logand modifiers (lognot deuce/$shift-key)))
                        (t modifiers)))))

          (let ((gesture (vector (or char keysym) state))))
          (let ((command (find-command comtab gesture))))
          (dylan-case
            (instance? command deuce/<command-table>) =>
              (setf (funcall ; It's a command prefix (c-X), so change the state
              frame-command-state frame) command)
              (let ((modifier (aref $modifier-key-names state))))
              (deuce/display-message sheet "%s%s-"
                                    modifier (or char (string-capitalize (as <string> keysym))))
            (and command (command-enabled? command (sheet-frame sheet))) =>
              ; We got a real command, execute it
              (when buffer
                (let ((mode (and buffer (buffer-major-mode buffer)))))
                (deuce/execute-command mode frame command)
                (setf (frame-command-character frame) nil)
                (setf (frame-command-modifiers frame) 0))
            otherwise =>
              (funcall ; No such command, reset all of the state
              deuce/display-error-message sheet "")
              (setf (frame-last-command-type frame) nil)
              (setf (frame-numeric-arg frame) 1)
              (setf (frame-numeric-arg-state frame) nil)
              (setf (frame-last-command frame) cancel-command)
              (setf (frame-command-state frame) (standard-command-table (frame-command-set frame)))))))
    (setf (%last-event sheet) event)))


;/ A little bit of streams for you...

(defmethod read-character
    ((pane <deuce-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (character <character>)))
  (let ((character nil)))
  (loop until character do
    (let ((event (read-event pane))))
    (when (instance? event <key-press-event>)
      (let ((keysym (event-key-name event))))
      (let ((char (event-character event))))
      (let ((modifiers (logand (event-modifier-state event)
                             (logior $shift-key $control-key $meta-key $super-key)))))
      (when (or char (and keysym (not (modifier-key? keysym))))
        (when (and (and char (alpha-char? char))
              (not (zero? (logand modifiers $shift-key))))
          (setf char (as-uppercase char))
          (setf modifiers (logand modifiers (lognot $shift-key))))
        (when (zero? (logand modifiers (logior $meta-key $super-key)))
          (dylan-case
            (and char (not (zero? (logand modifiers $control-key)))) =>
              (let ((code (as <integer> char))))
              (dylan-case
                (and (>= code (as <integer> #\a)) (<= code (as <integer> #\z))) =>
                  (setf char (as <byte-character> (+ (- code (as <integer> #\a)) 1)))
                (and (>= code (as <integer> #\A)) (<= code (as <integer> #\A))) =>
                  (setf char (as <byte-character> (+ (- code (as <integer> #\A)) 1)))
                (equal code (as <integer> #\@)) =>
                  (setf char (as <byte-character> #o00))
                (equal code (as <integer> #\[)) =>
                  (setf char (as <byte-character> #o33))
                (equal code (as <integer> #\\)) =>
                  (setf char (as <byte-character> #o34))
                (equal code (as <integer> #\])) =>
                  (setf char (as <byte-character> #o35))
                (equal code (as <integer> #\^)) =>
                  (setf char (as <byte-character> #o36))
                (equal code (as <integer> #\_)) =>
                  (setf char (as <byte-character> #o37)))
            (and (and (not char) (eq keysym :|tab|)) (equal modifiers 0)) =>
              (setf char #\Tab)
            (and (and (not char) (eq keysym :|return|)) (equal modifiers 0)) =>
              (setf char #\Return)
            (and (and (not char) (eq keysym :|return|)) (equal modifiers $shift-key)) =>
              (setf char #\Newline)
            (and (and (not char) (eq keysym :|newline|)) (equal modifiers 0)) =>
              (setf char #\Newline))
          (setf character char)))))
  character)

(defmethod read-gesture
    ((pane <deuce-pane>)) (declare (dylan-modifiers sealed)) (declare (dylan-results keysym char modifiers))
  (let ((gesture? nil)))
  (multiple-value-bind (keysym char modifiers) (values nil nil nil))
  (loop until gesture? do
    (let ((event (read-event pane))))
    (when (instance? event <key-press-event>)
      (setf keysym (event-key-name event))
      (setf char (event-character event))
      (setf modifiers (logand (event-modifier-state event)
                          (logior $shift-key $control-key $meta-key $super-key)))
      (when (or char (and keysym (not (modifier-key? keysym))))
        (when (and (and char (alpha-char? char))
              (not (zero? (logand modifiers $shift-key))))
          (setf ; If the shift key is on, make sure the character is upper case
          char (as-uppercase char))
          (setf modifiers (logand modifiers (lognot $shift-key))))
        (setf gesture? t))))
  (values keysym char (make-deuce-modifiers modifiers)))


(funcall ;/ DUIM -> Deuce conversions

assert (and (and (eq $control-key (* deuce/$control-key 2))
       (eq $meta-key (* deuce/$meta-key 2)))
       (eq $super-key (* deuce/$super-key 2)))
       "Deuce and DUIM modifier key constants inconsistent")

(assert (and (and (eq $left-button deuce/$left-button)
       (eq $middle-button deuce/$middle-button))
       (eq $right-button deuce/$right-button))
       "Deuce and DUIM mouse button constants inconsistent")

(defun make-deuce-modifiers
    ((modifier-state <integer>)) (declare (dylan-results (modifiers <integer>)))
  ; Shift the DUIM modifier state to get a Deuce modifier state,
  ; then set in the shift key if necessary
  (let ((modifiers (ash (logand modifier-state
                             (logior $control-key $meta-key $super-key))
                      -1))))
  (when (not (equal (logand modifier-state $shift-key) 0))
    (setf modifiers (logior modifiers deuce/$shift-key)))
  (setf ; we gratuitously ignore Hyper, AltGr, CapsLock
  modifiers (logand modifiers #xf))
  modifiers)
