;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ The Deuce commands

;/ Note that since most commands cons up simple BPs to hold their
;/ intermediate results, there is an implicit assumption that *buffer*
;/ is bound to the appropriate buffer.  Beware!

;/ Note that command methods assume that *editor-frame* is bound to the
;/ same value as the 'frame' argument.  Beware!

;---*** These commands really need to worry about locking...

; This just does 'define method' of the named function on <editor-state-mixin>,
; and installs the help for the command
(define-macro command-definer
  (dylan-brace define ? modifiers:* command ? : (name ? frame:name ? opt-args:*)
        ? documentation:expression
      ? : body
    end)
    => (dylan-brace define open generic ? (=> (name ? frame :: <editor-state-mixin> ? opt-args) nil)
         define ? modifiers (local-method ? (name) (values ? frame :: <editor-state-mixin> ? opt-args) (=>)
           ? body) name
         (initialize-command-help ? name ? documentation))
  (dylan-brace define ? modifiers:* command ? : (name ? frame:name :: ? type:name ? opt-args:*)
        ? documentation:expression
      ? : body
    end)
    => (dylan-brace define open generic ? (=> (name ? frame :: <editor-state-mixin> ? opt-args) nil)
         define ? modifiers (local-method ? (name) (values ? frame :: ? type ? opt-args) (=>)
           ? body) name
         (initialize-command-help ? name ? documentation)))

#|
//--- This is nicer, but it doesn't work in the emulator
define macro command-definer
  { define ?modifiers:* command ?:name (?frame:name ?opt-type, ?opt-args:*)
        ?documentation:expression
      ?:body
    end }
    => { define open generic ?name (?frame :: <editor-state-mixin>, ?opt-args) => ();
         define ?modifiers method ?name (?frame ?opt-type, ?opt-args) => ()
           ?body;
         end method ?name;
         initialize-command-help(?name, ?documentation); }
 opt-type:
  { :: ?type:expression } => { :: ?type }
  { } => { :: <editor-state-mixin> }
end macro command-definer;
|#


(defparameter $brief-command-help (make <table>) (declare (dylan-type $brief-command-help <object-table>)))
(defparameter $long-command-help (make <table>) (declare (dylan-type $long-command-help <object-table>)))

(defun initialize-command-help
    ((command <function>) (documentation <string>)) (declare (dylan-results))
  (let ((nl (position documentation #\Newline))))
  (cond (nl
    (setf (aref ; If there's a newline in the documentation string, use the first
    ; part as the brief documentation and use the entire string as the
    ; long documentation
    $brief-command-help command) (copy-sequence documentation :end nl))
    (setf (aref $long-command-help command) documentation))
  (t
    (setf (aref ; Otherwise, the string serves as both brief and long documentation
    $brief-command-help command) documentation))))


;/ Command errors

(defclass <simple-command-error> (<command-error>) () (declare (dylan-modifiers sealed)))

(defmethod make
    ((class (eql <command-error>)) &rest initargs &key &allow-other-keys) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (error <simple-command-error>)))
  (apply make <simple-command-error> initargs))

(define-domain make sealed singleton (<simple-command-error>))
(define-domain initialize sealed <simple-command-error>)

; Reset command reading state and signal a command error
(defun command-error
    ((format-string <string>) &rest format-args)
  (let ((frame *editor-frame*)) (declare (dylan-type frame <editor-state-mixin>)))
  (let ((window (frame-window frame))))
  (setf (frame-last-command-type frame) nil)
  (setf (frame-numeric-arg frame) 1)
  (setf (frame-numeric-arg-state frame) nil)
  (abort-keyboard-macro-definition frame)
  (error (make <command-error>
             :window window
             :format-string (concatenate-as <string> "Error: " format-string)
             :format-arguments (copy-sequence format-args))))


;/ Read-only errors

(defclass <read-only-command-error> (<command-error>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<read-only-command-error>))
(define-domain initialize sealed <read-only-command-error>)

(defun read-only-command-error
    ((format-string <string>) &rest format-args)
  (let ((frame *editor-frame*)) (declare (dylan-type frame <editor-state-mixin>)))
  (let ((window (frame-window frame))))
  (setf (frame-last-command-type frame) nil)
  (setf (frame-numeric-arg frame) 1)
  (setf (frame-numeric-arg-state frame) nil)
  (abort-keyboard-macro-definition frame)
  (error (make <read-only-command-error>
             :window window
             :format-string (concatenate-as <string> "Error: " format-string)
             :format-arguments (copy-sequence format-args))))

(defmethod check-read-only
    ((bp <basic-bp>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (check-read-only-line (bp-line bp)))

(defmethod check-read-only
    ((line <basic-line>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (check-read-only-line line))

(defmethod check-read-only-line
    ((line <basic-line>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results))
  (let ((buffer *buffer*)))
  (let ((home (cond ((composite-buffer? buffer) (section-home-buffer (line-section line)))
               (t buffer)))))
  (when (or (or (buffer-read-only? buffer)
        (and home (buffer-read-only? home)))
        (line-read-only? line))
    (read-only-command-error "Can't modify a read-only region")))

(defmethod check-read-only
    ((interval <basic-interval>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((buffer (interval-buffer interval))))
  (let ((composite? (composite-buffer? buffer))))
  (when (buffer-read-only? buffer)
    (read-only-command-error "Can't modify a read-only region"))
  (local (local-method read-only? ((line <basic-line>) si ei last?)
          (ignore si ei last?)
          (let ((home (cond (composite? (section-home-buffer (line-section line)))
                     (t buffer)))))
          (when (or (and home (buffer-read-only? home))
                (line-read-only? line))
            (read-only-command-error "Can't modify a read-only region"))))
  (do-lines read-only? interval))


;/ Character insertion

(define-command self-insert frame
    (concatenate 'string "Insert the character you just typed.
"
    "With a numeric argument, inserts that many copies of the character.")
  (let ((char (frame-command-character frame))) (declare (dylan-type char <byte-character>)))
  (let ((state (frame-numeric-arg-state frame))))
  (cond ((and (and (member? state (vector :|universal| :|universal-digits| :|universal-sign|))
      (eq (frame-last-command-type frame) :|number|))
      (or (digit-char? char) (eq char #\-)))
    ; The user typed something like control-U 1 0, treat it as a numeric arg
    (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
    (cond ((eq char #\-)
      (let ((n (cond ((eq state :|universal|) 1) (t (frame-numeric-arg frame))))) (declare (dylan-type n <integer>)))
      (setf (frame-numeric-arg frame) (- (abs n)))
      (setf (frame-numeric-arg-state frame) :|universal-sign|))
    (t
      (let ((n (cond ((eq state :|universal-digits|) (frame-numeric-arg frame)) (t 0)))) (declare (dylan-type n <integer>)))
      (let ((sign (cond ((or (< n 0) (eq state :|universal-sign|)) -1) (t 1)))) (declare (dylan-type sign <integer>)))
      (let ((digit (- (as <integer> char) (as <integer> #\0)))) (declare (dylan-type digit <integer>)))
      (setf (frame-numeric-arg frame) (+ (* n 10) (* digit sign)))
      (setf (frame-numeric-arg-state frame) :|universal-digits|)))
    (display-message window "%d-" (frame-numeric-arg frame)))
  (t
    (insert-character frame char))))

(define-command quoted-insert frame
    (concatenate 'string "Insert the non-standard character you just typed.
"
    "With a numeric argument, inserts the character with that code.")
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (cond ((eq (frame-numeric-arg-state frame) :|digits|)
    (let ((char (as <byte-character> (logand (frame-numeric-arg frame) #o377)))))
    (setf (frame-numeric-arg frame) 1)
    (insert-character frame char))
  (t
    (display-message window "Insert character: ")
    (let ((char (read-character window))))
    (insert-character frame char))))

(define-command insert-tab frame
    (concatenate 'string "Insert a tab at the current position.
"
    "With a numeric argument, inserts that many tab characters.")
  (let ((char #\Tab)) (declare (dylan-type char <byte-character>)))
  (insert-character frame char))

(defmethod insert-character
    ((frame <editor-state-mixin>) char) (declare (dylan-results))
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (cond ((<= n 0)
    (command-error "Can't insert a negative number of characters"))
  (t
    (let ((bp (point))))
    (let ((bp2 (and (typing-replaces-selection? (editor-policy (frame-editor frame))) (mark)))))
    (check-read-only bp)
    (let ((thing (cond ((> n 1) (make <byte-string> :size n :fill char))
                (t char)))))
    (cond (bp2
      (with-change-recording buffer <replace-change-record>
                             :start-bp bp :end-bp bp2 :moving? t
        (let ((interval (make-interval bp bp2))))
        (check-read-only interval)
        (queue-region-redisplay window bp bp2)
        (setf bp (or (kill! interval)
              (command-error "Can't delete across hard sections")))
        (clear-mark!)
        (insert-moving! bp thing)))
    (t
      (with-change-recording buffer <insert-change-record> :start-bp bp
        (clear-mark!)
        (insert-moving! bp thing))))
    (move-point! bp)
    (cond ((eq char #\Newline)
      (queue-redisplay window $display-text :centering n))
    (t
      (queue-redisplay window $display-line
                      :line (bp-line bp) :index (- (bp-index bp) n))))))
  (setf (frame-last-command-type frame) :|insert|))


(define-command toggle-overwrite frame
    "Toggle overwrite mode for this buffer."
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((overwrite-mode (find-mode <overwrite-mode>))))
  (cond ((member? overwrite-mode (buffer-minor-modes buffer))
    (exit-mode buffer overwrite-mode))
  (t
    (enter-mode buffer overwrite-mode))))


;/ Numeric arguments

(define-command numeric-argument frame
    "Accumulate another digit into the numeric argument."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((state (frame-numeric-arg-state frame))))
  (let ((n (cond ((and state (not (eq state :|sign|))) (frame-numeric-arg frame)) (t 0)))) (declare (dylan-type n <integer>)))
  (let ((sign (cond ((or (< n 0) (eq state :|sign|)) -1) (t 1)))) (declare (dylan-type sign <integer>)))
  (let ((char (frame-command-character frame))) (declare (dylan-type char <byte-character>)))
  (let ((digit (- (as <integer> char) (as <integer> #\0)))) (declare (dylan-type digit <integer>)))
  (setf (frame-numeric-arg frame) (+ (* n 10) (* digit sign)))
  (setf (frame-numeric-arg-state frame) :|digits|)
  (display-message window "%d-" (frame-numeric-arg frame))
  (setf (frame-last-command-type frame) :|number|))

(define-command numeric-negative frame
    "Make the accumulated numeric argument be negative."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (setf (frame-numeric-arg frame) (- (abs n)))
  (setf (frame-numeric-arg-state frame) :|sign|)
  (display-message window "%d-" (frame-numeric-arg frame))
  (setf (frame-last-command-type frame) :|number|))

(define-command universal-argument frame
    "Multiply the current numeric argument by 4."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (setf (frame-numeric-arg frame) (* n 4))
  (setf (frame-numeric-arg-state frame) :|universal|)
  (display-message window "%d-" (frame-numeric-arg frame))
  (setf (frame-last-command-type frame) :|number|))


(define-command cancel-command frame
    "Cancel the current command."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (setf (frame-numeric-arg frame) 1)
  (setf (frame-numeric-arg-state frame) nil)
  (let ((aborted? (abort-keyboard-macro-definition frame))))
  (cond ((eq (frame-command-state frame) (standard-command-table (frame-command-set frame)))
    (clear-mark!)
    (queue-redisplay window $display-region))
  (t
    (setf (frame-command-state frame) (standard-command-table (frame-command-set frame)))))
  (cond (aborted?
    (display-error-message window "Cancel macro definition"))
  (t
    (display-error-message window "Cancel")))
  (setf (frame-last-command-type frame) :|cancel|))


;/ Help

(defparameter $editor-help-cache (vector nil nil nil))

(define-command editor-help frame
    "Show help for all the current key bindings."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (local (local-method get-command
            ((window <basic-window>) (comtab <command-table>) (message <byte-string>))
         (declare (dylan-results command))
          (block return
            (loop while t do
              (display-message window message)
              (multiple-value-bind (keysym char modifiers) (read-gesture window))
              (let ((gesture (vector (or char keysym) modifiers))))
              (let ((command (find-command comtab gesture))))
              (dylan-case
                (instance? command <command-table>) =>
                  (setf ; It's a command prefix (c-X), so change the state
                  comtab command)
                command =>
                  (funcall ; We've gotten to a command, all done
                  return command)
                otherwise =>
                  (return nil))))))
  (display-message window "Help: ")
  (let ((char (read-character window))))
  (dylan-select char
    #\? =>
      (display-message window
                      "Help: Use 'b' to see all bindings, 'k' to see what a key is bound to.")
    #\b , #\B =>
      (display-message window
                      "Help: All current key bindings.")
      (editor-key-bindings frame)
    #\c , #\C =>
      (let ((comtab (standard-command-table (frame-command-set frame)))))
      (let ((command (get-command window comtab "Brief help for key: "))))
      (cond (command
        (let ((documentation (gethash $brief-command-help command))))
        (when documentation
          (display-message window "%s" documentation)))
      (t
        (display-error-message window "No binding for that key")))
    #\k , #\K =>
      (let ((comtab (standard-command-table (frame-command-set frame)))))
      (let ((command (get-command window comtab "Help for key: "))))
      (cond (command
        (let ((documentation (or (gethash $long-command-help command) (gethash $brief-command-help command)))))
        (when documentation
          (display-message window "%s" documentation)))
      (t
        (display-error-message window "No binding for that key")))
    otherwise =>
      (error (make <command-error> :window window)))
  (setf (frame-last-command-type frame) :|display|))

(define-command editor-key-bindings frame
    "Show help for all the current key bindings."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((name "Key bindings")))
  (let ((editor (frame-editor frame))))
  (let ((buffer (or (find-buffer editor name)
               (make-empty-buffer <simple-display-buffer>
                                   :name name
                                   :major-mode (find-mode <text-mode>)
                                   :read-only? t
                                   :editor editor)))))
  (let ((command-set (frame-command-set frame))))
  (let ((set-name (command-set-name command-set))))
  (unless (and (eq (get-property (buffer-properties buffer) :|command-set|) command-set)
          (eq (get-property (buffer-properties buffer) :|command-set-name|) set-name))
    (put-property! (buffer-properties buffer) :|command-set| command-set)
    (put-property! (buffer-properties buffer) :|command-set-name| set-name)
    (let ((lines (compute-key-binding-documentation command-set))))
    (let ((section (make <section>
                       :start-line nil :end-line nil))))
    (let ((first-line nil)) (declare (dylan-type first-line (false-or <basic-line>))))
    (let ((last-line nil)) (declare (dylan-type last-line (false-or <basic-line>))))
    (loop for line in lines do
      (let ((line (make <text-line>
                      :contents line
                      :section section))))
      (unless first-line
        (setf first-line line))
      (setf (line-previous line) last-line)
      (when last-line
        (setf (line-next last-line) line))
      (setf last-line line))
    (cond (first-line
      ; Be flashy and use italics...
      (let ((contents "Binding		Command")))
      (let ((changes (vector (make <style-change>
                                 :index 0
                                 :font (window-default-italic-font window))))))
      (let ((line (make <rich-text-line>
                          :contents contents
                          :length (size contents)
                          :section section
                          :style-changes changes))))
      (setf (line-next line) first-line)
      (setf (line-previous first-line) line)
      (setf first-line line))
    (t
      (setf first-line (make <text-line>
                         :contents "No help available"
                         :section section))
      (setf last-line first-line)))
    (setf (section-start-line section) first-line)
    (setf (section-end-line section) last-line)
    (let ((node (make-section-node buffer section))))
    (setf (node-buffer node) buffer)
    (setf (section-nodes section) (list node))
    (setf (buffer-start-node buffer) node)
    (setf (buffer-end-node buffer) node))
  (select-buffer-in-appropriate-window window buffer)
  (setf (frame-last-command-type frame) :|display|))

(defmethod compute-key-binding-documentation
    ((command-set <command-set>)) (declare (dylan-results (commands <stretchy-object-vector>)))
  (let ((set-name (command-set-name command-set))))
  (unless (and (eq (aref $editor-help-cache 0) command-set)
          (eq (aref $editor-help-cache 1) set-name))
    (let ((standard-commands (standard-command-table command-set))))
    (let ((control-x-commands (control-x-command-table command-set))))
    (let ((control-c-commands (control-c-command-table command-set))))
    (let ((escape-commands (escape-command-table command-set))))
    (local (local-method find-binding
              ((comtab <command-table>) command) (declare (dylan-results binding))
            (block return
              (loop for bucket in comtab . %key-table ,
                   code :: <integer> from 0 do
                (let ((bits (position bucket command))))
                (when bits
                  (let ((char (as <byte-character> code))) (declare (dylan-type char <byte-character>)))
                  (when (upper-case? char)
                    (setf bits (logior bits $shift-key)))
                  (return (vector char bits))))
              (loop for bucket keyed-by keysym in comtab . %keysym-table do
                (let ((bits (position bucket command))))
                (when bits
                  (return (vector keysym bits))))
              nil)))
    (let ((commands (make <stretchy-vector>))) (declare (dylan-type commands <stretchy-object-vector>)))
    (local (local-method print-bindings
              ((comtab (false-or <command-table>)) &key prefix) (declare (dylan-results))
            (when comtab
              (loop for bucket in comtab . %key-table ,
                   code :: <integer> from 0 do
                (loop for command in bucket ,
                     bits :: <integer> from 0 do
                  (let ((keysym (as <byte-character> code))))
                  (let ((bits (cond ((upper-case? keysym) (logior bits $shift-key)) (t bits)))) (declare (dylan-type bits <integer>)))
                  (print-binding prefix bits (cond ((equal keysym #\Space) "Space") (t (as-uppercase keysym))) command)))
              (loop for bucket keyed-by keysym in comtab . %keysym-table do
                (loop for command in bucket ,
                     bits :: <integer> from 0 do
                  (let ((keysym (dylan-select keysym
                        :|prior| => "PageUp"
                        :|next| => "PageDn"
                        otherwise => (string-capitalize (as <string> keysym))))))
                  (print-binding prefix bits keysym command)))))
          (local-method print-binding
              (prefix (bits <integer>) keysym command) (declare (dylan-results))
            (when (and (and command
                  (not (eq command self-insert)))
                  (not (eq command numeric-argument)))
              (let ((documentation (gethash $brief-command-help command))))
              (when documentation
                (let ((binding (cond (prefix
                      (format-to-string "%s %s%s" prefix (aref $modifier-key-names bits) keysym))
                    (t
                      (format-to-string "%s%s" (aref $modifier-key-names bits) keysym))))))
                (cond ((< (size binding) 8)
                  (add! commands (format-to-string "%s		%s" binding documentation)))
                (t
                  (add! commands (format-to-string "%s	%s" binding documentation))))))))
    (when (find-binding standard-commands numeric-argument)
      (add! commands "c-<digit>	Numeric argument")
      (add! commands "m-<digit>	Numeric argument"))
    (print-bindings standard-commands)
    (print-bindings control-x-commands :prefix "c-X")
    (print-bindings control-c-commands :prefix "c-C")
    (print-bindings escape-commands :prefix "Esc")
    (setf (aref $editor-help-cache 0) command-set)
    (setf (aref $editor-help-cache 1) set-name)
    (setf (aref $editor-help-cache 2) commands))
  (let ((commands (aref $editor-help-cache 2))))
  commands)


;/ Scrolling and redisplay

(define-command scroll-forward frame
    (concatenate 'string "Scroll forward a page, or N lines.
"
    "With a numeric argument, scroll by lines; otherwise scroll a page.")
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (unless (equal n 0)
    (let ((state (frame-numeric-arg-state frame))))
    (let ((direction (cond ((< n 0) :|backward|) (t :|forward|)))))
    (scroll-forward-or-backward frame direction (abs n) state)))

(define-command scroll-backward frame
    (concatenate 'string "Scroll backward a page, or N lines.
"
    "With a numeric argument, scroll by lines; otherwise scroll a page.")
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (unless (equal n 0)
    (let ((state (frame-numeric-arg-state frame))))
    (let ((direction (cond ((< n 0) :|forward|) (t :|backward|)))))
    (scroll-forward-or-backward frame direction (abs n) state)))

(define-command scroll-forward-ext frame
    (concatenate 'string "Scroll forward a page, or N lines, extending the selection if the Shift key is held down.
"
    "With a numeric argument, scroll by lines; otherwise scroll a page.")
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (unless (equal n 0)
    (let ((state (frame-numeric-arg-state frame))))
    (let ((direction (cond ((< n 0) :|backward|) (t :|forward|)))))
    (set-or-clear-mark frame)
    (scroll-forward-or-backward frame direction (abs n) state)))

(define-command scroll-backward-ext frame
    (concatenate 'string "Scroll backward a page, or N lines, extending the selection if the Shift key is held down.
"
    "With a numeric argument, scroll by lines; otherwise scroll a page.")
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (unless (equal n 0)
    (let ((state (frame-numeric-arg-state frame))))
    (let ((direction (cond ((< n 0) :|forward|) (t :|backward|)))))
    (set-or-clear-mark frame)
    (scroll-forward-or-backward frame direction (abs n) state)))

(defmethod scroll-forward-or-backward
    ((frame <editor-state-mixin>) direction (n <integer>) state) (declare (dylan-results))
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((dlines (window-display-lines window))) (declare (dylan-type dlines <simple-object-vector>)))
  (let ((n-lines (window-n-display-lines window))) (declare (dylan-type n-lines <integer>)))
  (let ((degree $display-all)) (declare (dylan-type degree <redisplay-degree>)))
  (let ((line (bp-line (point)))) (declare (dylan-type line <basic-line>)))
  (let ((fraction nil)) (declare (dylan-type fraction (false-or <real>))))
  (block break
    (multiple-value-bind (dline hint) (find-display-line window line))
    (let ((index (and dline (- hint 1)))))
    (dylan-case
      (or (eq state nil) (eq state :|sign|)) =>
        ; Scrolling forward/backward one page
        (dylan-select direction
          :|forward| =>
            (cond ((and (and (eq line (bp-line (interval-end-bp buffer))) index) (equal index 0))
              (break))
            (t
              (let ((dline (aref dlines (- n-lines 1)))) (declare (dylan-type dline <display-line>)))
              (let ((line (display-line-line dline))) (declare (dylan-type line <basic-line>)))
              (move-point! line :index 0)
              (recenter-window window line :|top|)
              (setf fraction 0.0))                ; caret goes to the top of the window
            )
          :|backward| =>
            (cond ((eq line (bp-line (interval-start-bp buffer)))
              (break))
            (t
              (let ((dline (aref dlines 0))) (declare (dylan-type dline <display-line>)))
              (let ((line (display-line-line dline))) (declare (dylan-type line <basic-line>)))
              (move-point! line :index 0)
              (recenter-window window line :|bottom|)
              (setf fraction 1.0))                ; caret goes to the bottom of the window
            ))
      otherwise =>
        ; Otherwise scroll forward/backward n lines
        (dylan-select direction
          :|forward| =>
            (dylan-case
              (and (and (eq line (bp-line (interval-end-bp buffer))) index) (equal index 0)) =>
                (break)
              (< n n-lines) =>
                (funcall ; If we're only scrolling a little, we can do this faster
                scroll-n-lines window n :move-point? t)
                (break)
              otherwise =>
                (scroll-n-lines-slowly window n :move-point? t)
                (break))
          :|backward| =>
            (dylan-case
              (eq line (bp-line (interval-start-bp buffer))) =>
                (break)
              (< n n-lines) =>
                (scroll-n-lines window (- n) :move-point? t)
                (break)
              otherwise =>
                (scroll-n-lines-slowly window (- n) :move-point? t)
                (break))))
    (setf (window-centering-fraction window) fraction)
    (queue-redisplay window degree))
  (setf (frame-last-command-type frame) :|scroll|))


(define-command start-of-page frame
    "Put the point at the starting line on the page."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (window-buffer window))) (declare (dylan-type buffer <basic-buffer>)))
  (block break
    (local (local-method find-page-break ((line <basic-line>) si ei last?)
            (ignore last?)
            (let ((index (position (line-contents line) #\Page :start si :end ei :from-end? t))))
            (when index
              (move-point! line :index index)
              (break))))
    (let ((interval (make-interval (interval-start-bp buffer) (point)))))
    (do-lines find-page-break interval :from-end? t)
    (move-point! (interval-start-bp buffer)))
  (queue-redisplay window $display-point :centering -1)
  (setf (frame-last-command-type frame) :|motion|))

(define-command end-of-page frame
    "Put the point at the ending line on the page."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (window-buffer window))) (declare (dylan-type buffer <basic-buffer>)))
  (block break
    (local (local-method find-page-break ((line <basic-line>) si ei last?)
            (ignore last?)
            (let ((index (position (line-contents line) #\Page :start si :end ei :from-end? nil))))
            (when index
              (move-point! line :index (+ index 1))
              (break))))
    (let ((interval (make-interval (point) (interval-end-bp buffer)))))
    (do-lines find-page-break interval :from-end? nil)
    (move-point! (interval-end-bp buffer)))
  (queue-redisplay window $display-point :centering 1)
  (setf (frame-last-command-type frame) :|motion|))


(define-command force-recenter frame
    (concatenate 'string "Recenter the point in this window.
"
    "With no numeric argument, put the current line at the center of the window.
"
    "With a positive numeric argument, put the current line near the top.
"
    "With a negative numeric argument, put the current line near the bottom.")
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (let ((state (frame-numeric-arg-state frame))))
  (let ((line (bp-line (point)))))
  (dylan-case
    state =>
      (funcall ; Put this line at the n'th line on the screen
      recenter-window window line n)
    otherwise =>
      (funcall ; Put this line at the center of the screen
      recenter-window window line :|center|))
  (set-scroll-position window 0 nil)
  (do-force-redisplay frame))

(define-command force-redisplay frame
    "Forcibly redisplay the window."
  (do-force-redisplay frame))

; Split this out from 'force-redisplay' so that 'force-recenter'
; doesn't inadvertently reload colorization information
;--- It's a modularity kludge that we do it this way, but what the heck
(defmethod do-force-redisplay
    ((frame <editor-state-mixin>)) (declare (dylan-results))
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (window-buffer window))) (declare (dylan-type buffer <basic-buffer>)))
  (funcall ; Re-sectionize any changed sections
  resectionize-changed-sections buffer)
  ; Clear the whole window so all the bits get repainted
  (multiple-value-bind (width height) (window-size window))
  (clear-area window 0 0 width height)
  (queue-redisplay window $display-all)
  (setf (frame-last-command-type frame) :|display|))


(define-command show-position frame
    "Display information about the current position"
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((interval (cond ((mark) (make-interval (point) (mark)))
      (t buffer)))))
  (let ((in-region (cond ((mark) "in region ") (t "")))))
  (let ((n-lines (count-lines interval))))
  (let ((line-no (count-lines (make-interval (interval-start-bp interval) (point))))))
  (let ((percent (floor (/ (* 100 (as <single-float> line-no)) (as <single-float> n-lines))))))
  (let ((index (+ (bp-index (point)) 1))))
  (let ((char (bp-character (point)))))
  (let ((code (as <integer> char))))
  (cond ((or (< code #o40) (> code #o176))
    (display-message window "Line %d of %d %s(%d%%), column %d, char code #o%o #x%x"
                    line-no n-lines in-region percent index code code))
  (t
    (display-message window "Line %d of %d %s(%d%%), column %d, char '%c' (#o%o #x%x)"
                    line-no n-lines in-region percent index char code code)))
  (setf (frame-last-command-type frame) :|display|))


;/ Simple forward and backward motion

(define-command forward-character frame
    "Move forward N characters."
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (forward-or-backward-thing frame move-over-characters n))

(define-command backward-character frame
    "Move backward N characters."
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (forward-or-backward-thing frame move-over-characters (- n)))


; The Windows-like version of 'forward-character'
(define-command forward-character-ext frame
    "Move forward N characters, extending the selection if the Shift key is held down."
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (set-or-clear-mark frame)
  (forward-or-backward-thing frame move-over-characters n))

(define-command backward-character-ext frame
    "Move backward N characters, extending the selection if the Shift key is held down."
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (set-or-clear-mark frame)
  (forward-or-backward-thing frame move-over-characters (- n)))

(defmethod set-or-clear-mark ((frame <editor-state-mixin>)) (declare (dylan-results))
  (let ((state (frame-command-modifiers frame))))
  (cond ((mark)
    ; If there is already a mark and the motion command is not "shifted",
    ; but we set the original mark with a shift, then we clear the mark
    (when (and (equal (logand state $shift-key) 0)
            (window-mark-with-shift (frame-window frame)))
      (clear-mark!)))
  (t
    ; If there is not already a mark and the motion command is "shifted",
    ; then we set the mark
    (unless (equal (logand state $shift-key) 0)
      (move-mark! (point) :volatile? t)))))


(define-command forward-word frame
    "Move forward N words."
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (forward-or-backward-thing frame move-over-words n))

(define-command backward-word frame
    "Move backward N words."
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (forward-or-backward-thing frame move-over-words (- n)))


; The Windows-like version of 'forward-word'
(define-command forward-word-ext frame
    "Move forward N words, extending the selection if the Shift key is held down."
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (set-or-clear-mark frame)
  (forward-or-backward-thing frame move-over-words n))

(define-command backward-word-ext frame
    "Move backward N words, extending the selection if the Shift key is held down."
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (set-or-clear-mark frame)
  (forward-or-backward-thing frame move-over-words (- n)))


(define-command forward-list frame
    "Move forward over N balanced lists -- (), [], {}."
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (let ((bp (point))))
  (let ((node (or (bp-node bp) (bp-buffer bp)))))
  (local (local-method move ((bp <basic-bp>) (n <integer>) &key (fixup? t))
                 (declare (dylan-results (bp (false-or <basic-bp>))))
          (move-over-lists bp n :fixup? fixup? :interval node)))
  (forward-or-backward-thing frame move n :message "Unbalanced parentheses"))

(define-command backward-list frame
    "Move backward over N balanced lists -- (), [], {}."
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (let ((bp (point))))
  (let ((node (or (bp-node bp) (bp-buffer bp)))))
  (local (local-method move ((bp <basic-bp>) (n <integer>) &key (fixup? t))
                 (declare (dylan-results (bp (false-or <basic-bp>))))
          (move-over-lists bp n :fixup? fixup? :interval node)))
  (forward-or-backward-thing frame move (- n) :message "Unbalanced parentheses"))


(define-command forward-expression frame
    "Move forward over N language expressions."
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (let ((bp (point))))
  (let ((node (or (bp-node bp) (bp-buffer bp)))))
  (local (local-method move ((bp <basic-bp>) (n <integer>) &key (fixup? t))
                 (declare (dylan-results (bp (false-or <basic-bp>))))
          (move-over-expressions bp n :fixup? fixup? :interval node)))
  (forward-or-backward-thing frame move n :message "Unbalanced parentheses"))

(define-command backward-expression frame
    "Move backward over N language expressions."
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (let ((bp (point))))
  (let ((node (or (bp-node bp) (bp-buffer bp)))))
  (local (local-method move ((bp <basic-bp>) (n <integer>) &key (fixup? t))
                 (declare (dylan-results (bp (false-or <basic-bp>))))
          (move-over-expressions bp n :fixup? fixup? :interval node)))
  (forward-or-backward-thing frame move (- n) :message "Unbalanced parentheses"))


(defmethod forward-or-backward-thing
    ((frame <editor-state-mixin>) (function <function>) (n <integer>)
     &key message) (declare (dylan-results))
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((bp (function (point) n :fixup? (> (abs n) 1)))) (declare (dylan-type bp (false-or <basic-bp>))))
  (cond (bp
    (move-point! bp)
    (queue-redisplay window $display-point :centering n)
    (setf (frame-last-command-type frame) :|motion|))
  (t
    (command-error (or message "Can't move any further")))))


;/ Simple "up" and "down" motion

(define-command next-line frame
    "Move to the N'th next line."
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (next-or-previous-line frame n))

(define-command previous-line frame
    "Move to the N'th previous line."
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (next-or-previous-line frame (- n)))

; The Windows-like version of 'next-line'
(define-command next-line-ext frame
    "Move to the N'th next line, extending the selection if the Shift key is held down."
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (set-or-clear-mark frame)
  (next-or-previous-line frame n))

(define-command previous-line-ext frame
    "Move to the N'th previous line, extending the selection if the Shift key is held down."
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (set-or-clear-mark frame)
  (next-or-previous-line frame (- n)))

(defmethod next-or-previous-line
    ((frame <editor-state-mixin>) (n <integer>) &key (preferred-x nil)) (declare (dylan-results))
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((mode (buffer-major-mode buffer))))
  (let ((bp (point))))
  (let ((nbp (move-over-lines bp n :fixup? (> (abs n) 1)))))
  (cond ((not nbp)
    ; Moved past the end of the buffer
    (cond ((or (< n 0) (not (next-line-adds-newline? (editor-policy (frame-editor frame)))))
      (command-error "Can't move any further"))
    (t
      ; Moved one line past the end -- insert a new line
      (let ((ebp (interval-end-bp buffer))))
      (check-read-only ebp)
      (with-change-recording buffer <paste-change-record> :start-bp ebp
        (move-point! (insert-moving! ebp #\Newline)))
      (queue-redisplay window $display-text :centering n))))
  (t
    (let ((line (bp-line nbp))))
    (let ((goal-x (or (or preferred-x
                 (window-goal-x-position window))
                 (index->position (bp-line bp) mode window (bp-index bp))))))
    (let ((index (position->index line mode window goal-x))))
    (move-point! line :index index)
    (queue-redisplay window $display-point :centering n)))
  (setf (frame-last-command-type frame) :|line-motion|))


(define-command start-of-line frame
    "Move to the start of the current line."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((line (bp-line (point)))))
  (move-point! line :index 0)
  (queue-redisplay window $display-point :centering -1)
  (setf (frame-last-command-type frame) :|motion|))

(define-command end-of-line frame
    "Move to the end of the current line."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((line (bp-line (point)))))
  (move-point! line :index (line-length line))
  (queue-redisplay window $display-point :centering 1)
  (setf (frame-last-command-type frame) :|motion|))


; The Windows-like version of 'start-of-line'
(define-command start-of-line-ext frame
    "Move to the start of the current line, extending the selection if the Shift key is held down."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((bp (point))))
  (let ((line (bp-line bp))))
  (set-or-clear-mark frame)
  (cond ((not (equal (bp-index bp) 0))
    (move-point! line :index 0))
  (t
    ; If already at the beginning of the line, move over the whitespace
    (let ((bp (forward-over! (line-start line) (vector #\Space #\Tab)))))
    (move-point! bp)))
  (queue-redisplay window $display-point :centering -1)
  (setf (frame-last-command-type frame) :|motion|))

(define-command end-of-line-ext frame
    "Move to the end of the current line, extending the selection if the Shift key is held down."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((line (bp-line (point)))))
  (set-or-clear-mark frame)
  (move-point! line :index (line-length line))
  (queue-redisplay window $display-point :centering 1)
  (setf (frame-last-command-type frame) :|motion|))


(define-command start-of-buffer frame
    "Move to the start of the buffer."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (push-point-pdl! window (point))
  (move-point! (interval-start-bp buffer))
  (queue-redisplay window $display-point :centering -1)
  (setf (frame-last-command-type frame) :|motion|))

(define-command end-of-buffer frame
    "Move to the end of the buffer."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (push-point-pdl! window (point))
  (move-point! (interval-end-bp buffer))
  (queue-redisplay window $display-point :centering 1)
  (setf (frame-last-command-type frame) :|motion|))


(define-command start-of-section frame
    "Move to the start of the section."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((bp (point))))
  (push-point-pdl! window bp)
  (let ((line (section-start-line (line-section (bp-line bp))))))
  (when (eq (bp-line bp) line)
    ; Already at the beginning of this section, move to the previous one
    (let ((node (line-node line))))
    (let ((prev (and node (node-previous node)))))
    (when prev
      (setf line (section-start-line (node-section prev)))))
  (move-point! line :index 0)
  (queue-redisplay window $display-point :centering -1)
  (setf (frame-last-command-type frame) :|motion|))

(define-command end-of-section frame
    "Move to the end of the section."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((bp (point))))
  (push-point-pdl! window bp)
  (let ((line (section-end-line (line-section (bp-line bp))))))
  (when (eq (bp-line bp) line)
    ; Already at the end of this section, move to the next one
    (let ((node (line-node line))))
    (let ((next (and node (node-next node)))))
    (when next
      (setf line (section-end-line (node-section next)))))
  (move-point! line :index 0)
  (queue-redisplay window $display-point :centering 1)
  (setf (frame-last-command-type frame) :|motion|))


;/ Complex motion

(define-command down-list frame
    "Move down into the next nested list -- (), [], {}."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (let ((bp (point))))
  (let ((node (or (bp-node bp) (bp-buffer bp)))))
  (move-point! (or (move-up-or-down-lists bp n :fixup? (> (abs n) 1) :interval node)
              (command-error "Can't move any further down in the nesting")))
  (queue-redisplay window $display-point :centering n)
  (setf (frame-last-command-type frame) :|motion|))

(define-command up-list frame
    "Move up out of this nested list -- (), [], {}."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (let ((bp (point))))
  (let ((node (or (bp-node bp) (bp-buffer bp)))))
  (move-point! (or (move-up-or-down-lists bp (- n) :fixup? (> (abs n) 1) :interval node)
              (command-error "Can't move any further up in the nesting")))
  (queue-redisplay window $display-point (- :centering n))
  (setf (frame-last-command-type frame) :|motion|))


(define-command down-expression frame
    "Move down into the next nested language expression."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (let ((bp (point))))
  (let ((node (or (bp-node bp) (bp-buffer bp)))))
  (move-point! (or (move-up-or-down-expressions bp n :fixup? (> (abs n) 1) :interval node)
              (command-error "Can't move any further")))
  (queue-redisplay window $display-point :centering n)
  (setf (frame-last-command-type frame) :|motion|))

(define-command up-expression frame
    "Move up out of this nested language expression."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (let ((bp (point))))
  (let ((node (or (bp-node bp) (bp-buffer bp)))))
  (move-point! (or (move-up-or-down-expressions bp (- n) :fixup? (> (abs n) 1) :interval node)
              (command-error "Can't move any further")))
  (queue-redisplay window $display-point (- :centering n))
  (setf (frame-last-command-type frame) :|motion|))


;/ Direct navigation

(define-command goto-character frame
    "Go to the N'th character in the buffer."
  (goto-thing frame :|character|))

(define-command goto-line frame
    "Go to the N'th line in the buffer."
  (goto-thing frame :|line|))

(defmethod goto-thing
    ((frame <editor-state-mixin>) (what (false-or <goto-target-type>))) (declare (dylan-results))
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((n nil)) (declare (dylan-type n (false-or <integer>))))
  (cond ((frame-numeric-arg-state frame)
    (setf ; Use the numeric arg...
    n (frame-numeric-arg frame)))
  (t
    ; ...or pop up a dialog if no arg was set (usual on Windows)
    (multiple-value-bind (_n _what) (goto-position-dialog window (or what :|line|)))
    (setf n _n)
    (setf what _what)))
  (when (and n (> n 0))
    (let ((bp (dylan-select what
          :|line| => (line-index->bp buffer (- n 1))
          :|character| => (char-index->bp buffer (- n 1))))))
    (when bp
      (queue-redisplay window $display-point :centering 0)
      (unless (equal (bp-line bp) (bp-line (point)))
        (push-point-pdl! window (point)))
      (move-point! bp)))
  (setf (frame-last-command-type frame) :|motion|))


;/ Deletion

(define-command delete-character frame
    "Delete the next N characters, or the current selection."
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (delete-or-rubout-char frame n))

(define-command rubout-character frame
    "Delete the previous N characters, or the current selection."
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (delete-or-rubout-char frame (- n)))

(defmethod delete-or-rubout-char
    ((frame <editor-state-mixin>) (n <integer>)) (declare (dylan-results))
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (cond ((and (typing-replaces-selection? (editor-policy (frame-editor frame))) (mark))
    (let ((bp1 (point))))
    (let ((bp2 (mark))))
    (let ((interval (make-interval bp1 bp2))))
    (check-read-only interval)
    (clear-mark!)
    (queue-region-redisplay window bp1 bp2)
    (with-change-recording buffer <kill-change-record> :interval interval
      (move-point! (or (kill! interval
                        :merge? (eq (frame-last-command-type frame) :|kill|))
                  (command-error "Can't delete across hard sections"))))
    (setf (frame-last-command-type frame) :|delete|))
  (t
    (let ((bp1 (point))))
    (let ((bp2 (move-over-characters bp1 n))))
    (let ((interval (make-interval bp1 bp2))))
    (check-read-only interval)
    (clear-mark!)
    (queue-region-redisplay window bp1 bp2)
    ; Regions longer than a single character and diagram lines go onto
    ; the kill ring, otherwise let undo take care of it
    (let ((kill? (or (diagram-line? (bp-line bp1)) (> (abs n) 1)))))
    (let ((class (cond (kill? <kill-change-record>) (t <delete-change-record>)))))
    (with-change-recording buffer class :interval interval
      (cond (kill?
        (move-point! (or (kill! interval
                          :merge? (eq (frame-last-command-type frame) :|kill|)
                          :reverse? (< n 0))
                    (command-error "Can't delete across hard sections")))
        (setf (frame-last-command-type frame) :|kill|))
      (t
        (move-point! (or (delete! interval)
                    (command-error "Can't delete across hard sections")))
        (setf (frame-last-command-type frame) :|delete|)))))))


(define-command delete-word frame
    "Delete the next N words."
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (kill-region frame n move-over-words))

(define-command rubout-word frame
    "Delete the previous N words."
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (kill-region frame (- n) move-over-words))


(define-command delete-list frame
    "Delete the next N lists -- (), [], {}."
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (kill-region frame n move-over-lists))

(define-command rubout-list frame
    "Delete the previous N lists -- (), [], {}."
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (kill-region frame (- n) move-over-lists))


(define-command delete-expression frame
    "Delete the next N language expressions."
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (kill-region frame n move-over-expressions))

(define-command rubout-expression frame
    "Delete the previous N language expressions."
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (kill-region frame (- n) move-over-expressions))


(defmethod kill-region
    ((frame <editor-state-mixin>) (n <integer>) (function <function>)) (declare (dylan-results))
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((bp1 (point))))
  (let ((bp2 (function bp1 n))))
  (let ((interval (make-interval bp1 bp2))))
  (check-read-only interval)
  (clear-mark!)
  (queue-region-redisplay window bp1 bp2 :centering n)
  (with-change-recording buffer <kill-change-record> :interval interval
    (move-point! (or (kill! interval
                      :merge? (eq (frame-last-command-type frame) :|kill|)
                      :reverse? (< n 0))
                (command-error "Can't delete across hard sections"))))
  (setf (frame-last-command-type frame) :|kill|))


;/ Cut and paste

(define-command cut-region frame
    "Cut the current selection and add to the clipboard and the kill ring."
  (cut-or-delete-region frame :clipboard? t))

(define-command delete-region frame
    "Delete the current selection and add it to the kill ring but not the clipboard."
  (cond ((mark)
    (cut-or-delete-region frame :clipboard? nil))
  (t
    (delete-character frame))                ;--- kludge for Delete accelerator on Windows
  ))

(defmethod cut-or-delete-region
    ((frame <editor-state-mixin>) &key (clipboard? $unsupplied)) (declare (dylan-results))
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((bp1 (point))))
  (let ((bp2 (mark))))
  (cond (bp2
    (let ((interval (make-interval bp1 bp2))))
    (check-read-only interval)
    (clear-mark!)
    (queue-region-redisplay window bp1 bp2)
    (with-change-recording buffer <kill-change-record> :interval interval
      (move-point! (or (kill! interval
                        :merge? (eq (frame-last-command-type frame) :|kill|)
                        :clipboard? clipboard?)
                  (command-error "Can't delete across hard sections"))))
    (setf (frame-last-command-type frame) :|kill|))
  (t
    (command-error "There is no selected region"))))

(define-command copy-region frame
    "Copy the current selection to the clipboard and the kill ring."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((bp1 (point))))
  (let ((bp2 (mark))))
  (let ((policy (editor-policy (frame-editor frame)))))
  (when (and (not bp2) (eq (unselected-copy-policy policy) :|copy-line|))
    (let ((nbp (move-over-lines bp1 1 :fixup? nil))))
    (setf bp1 (line-start (bp-line bp1)))
    (setf bp2 (cond (nbp (line-start (bp-line nbp))) (t (line-end (bp-line bp1))))))
  (cond (bp2
    (unless (typing-replaces-selection? policy)                (funcall ; i.e., when Emacs-like
      clear-mark!))
    (queue-redisplay window $display-region)
    (let ((interval (make-interval bp1 bp2))))
    (add-to-clipboard window interval)
    (let ((kill-ring (editor-kill-history (frame-editor frame)))))
    (history-push kill-ring (copy-interval interval))
    (setf (frame-last-command-type frame) :|kill|))
  (t
    (command-error "There is no selected region"))))

(define-command paste frame
    "Paste the most recent clipboard item at the current position."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((elt (get-from-clipboard window <byte-string>))))
  (let ((temp? (window-temporary-mark? window))))
  (let ((replace? (and (mark) (typing-replaces-selection? (editor-policy (frame-editor frame)))))))
  (cond (elt
    (when (and temp? (not (eq temp? t)))
      (funcall ; If it's a temporary region indicated by a BP, move the
      ; point to that BP.  See 'with-temporary-region' for details
      move-point! temp?))
    (insert-yanked-element frame elt :replace? (and replace? (not temp?))))
  (t
    (command-error "There is nothing on the clipboard"))))

(define-command yank frame
    (concatenate 'string "Paste the most recent clipboard or kill ring item at the current position.
"
    "With a numeric argument N, insert the N'th most recently killed selection.")
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((state (frame-numeric-arg-state frame))))
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (unless (equal n 0)
    (let ((kill-ring (editor-kill-history (frame-editor frame)))))
    (initialize-yank-state kill-ring)
    (let ((index (and (and state (not (eq state :|universal|))) n))))
    (let ((elt (yank-from-kill-ring kill-ring window :index index))))
    (cond (elt
      (insert-yanked-element frame elt))
    (t
      (command-error "There is nothing on the kill ring")))))

(define-command yank-next frame
    (concatenate 'string "Paste the next kill ring item at the current position, rotating the kill ring.
"
    "With a numeric argument N, insert the N'th most recently killed selection.")
  (cond ((or (eq (frame-last-command-type frame) :|yank|)
      (eq (frame-last-command-type frame) :|yank-no-motion|))
    (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
    (let ((state (frame-numeric-arg-state frame))))
    (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
    (unless (equal n 0)
      (let ((kill-ring (editor-kill-history (frame-editor frame)))))
      (let ((index (and (and state (not (eq state :|universal|))) n))))
      (let ((elt (yank-from-kill-ring kill-ring window :index index))))
      (when elt
        (insert-yanked-element frame elt :replace? t))))
  (t
    (command-error "The last command was not a yank"))))

(defmethod insert-yanked-element
    ((frame <editor-state-mixin>) elt &key (replace? nil)) (declare (dylan-results))
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((bp1 (copy-bp (point)))))
  (let ((bp2 (and replace? (or (mark) (window-last-mark window))))))
  (let ((nlines 0)))
  ; Don't move the point on commands like c-U c-Y...
  (let ((move? (not (or (eq (frame-numeric-arg-state frame) :|universal|)
                 (eq (frame-last-command-type frame) :|yank-no-motion|))))))
  (clear-mark!)
  (with-change-recording buffer <paste-change-record> :start-bp bp1 :end-bp bp2
    (when bp2
      (let ((interval (make-interval bp1 bp2))))
      (check-read-only interval)
      (dec! nlines (- (count-lines interval :skip-test nil) 1))
      (setf bp1 (delete! interval)))
    (check-read-only bp1)
    (funcall ; We don't set the mark directly, because that will cause the yanked
    ; stuff to get highlighted, which is both ugly and slows down redisplay
    inc! nlines (- (count-lines elt :skip-test nil) 1))
    (let ((bp2 (insert! bp1 elt))))
    (cond (move?
      (setf (window-last-mark window) (copy-bp bp1))
      (move-point! bp2))
    (t
      (setf (window-last-mark window) (copy-bp bp2))))
    ; Try to use $display-blt if it will do us some good
    (let ((line (bp-line bp1))))
    (multiple-value-bind (dline hint) (find-display-line window line))
    (let ((index (and dline (- hint 1)))))
    (dylan-case
      (<= nlines 0) =>
        (funcall ; If we're not adding any new line, there's no need to recenter
        queue-region-redisplay window bp1 bp2 :centering nil)
      (>= (+ index nlines) (window-n-display-lines window)) =>
        (funcall ; The end of the display is off the screen, so we need to recenter
        queue-region-redisplay window bp1 bp2 :centering 1)
      otherwise =>
        (funcall ; All the new lines will be on-screen, so we can use bitblt
        queue-redisplay window $display-blt :line line :index nlines)))
  (setf (frame-last-command-type frame) (cond (move? :|yank|) (t :|yank-no-motion|))))


;/ Line hacking

(define-command insert-newline frame
    "Insert a newline at the current position."
  (do-insert-newline frame)
  (setf (frame-last-command-type frame) :|insert|))

(define-command indent-newline frame
    "Insert a newline at the current position and indent the new line."
  (do-insert-newline frame)
  (indent-line frame)
  (setf (frame-last-command-type frame) :|insert|))

(defmethod do-insert-newline
    ((frame <editor-state-mixin>)) (declare (dylan-results (bp <basic-bp>)))
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((bp (point))))
  (let ((bp2 (and (typing-replaces-selection? (editor-policy (frame-editor frame))) (mark)))))
  (check-read-only bp)
  (cond (bp2
    (with-change-recording buffer <replace-change-record>
                           :start-bp bp :end-bp bp2 :moving? t
      (let ((interval (make-interval bp bp2))))
      (check-read-only interval)
      (queue-region-redisplay window bp bp2)
      (setf bp (or (kill! interval)
            (command-error "Can't delete across hard sections")))
      (clear-mark!)
      (move-point! (insert-moving! bp #\Newline))))
  (t
    (clear-mark!)
    (let ((line (bp-line bp))))
    (with-change-recording buffer <paste-change-record> :start-bp bp
      (move-point! (insert-moving! bp #\Newline)))
    ; Center the new line near the bottom of the window, avoiding bitblt
    ; if it's a new final line in the buffer
    (let ((last? (eq (bp-line bp) (bp-line (interval-end-bp buffer))))))
    (cond (last?
      (queue-redisplay window $display-text :centering 1))
    (t
      (queue-redisplay window $display-blt :line line :index 1 :centering 1)))))
  bp)


(define-command open-line frame
    "Open up a new line at the current position."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((bp (copy-bp (point)))))
  (let ((line (bp-line bp))))
  (check-read-only bp)
  (clear-mark!)
  (with-change-recording buffer <paste-change-record> :start-bp bp
    (insert! bp #\Newline))
  (queue-redisplay window $display-blt :line line :index 1)
  (setf (frame-last-command-type frame) :|insert|))

(define-command split-line frame
    "Split the line at the current position."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((mode (buffer-major-mode buffer))))
  (let ((bp (copy-bp (point)))))
  (let ((line (bp-line bp))))
  (check-read-only bp)
  (clear-mark!)
  (with-change-recording buffer <paste-change-record> :start-bp bp
    (let ((space-width (string-size window " "))))
    (let ((indentation (- (index->position line mode window (bp-index bp)) (line-margin line mode window)))))
    (let ((n-spaces (floor/ indentation space-width))))
    (let ((spaces (make <byte-string> :size n-spaces :fill #\Space))))
    (insert-moving! bp #\Newline)
    (insert-moving! bp spaces))
  (queue-redisplay window $display-blt :line line :index 1)
  (setf (frame-last-command-type frame) :|insert|))


(define-command kill-line frame
    (concatenate 'string "Kill the current line starting from the current position.
"
    "With a numeric argument, kill that many lines.")
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((bp1 (point))))
  (let ((bp2 nil)))
  (let ((line (bp-line bp1))))
  (let ((index (bp-index bp1))))
  (let ((reverse? nil)))
  (clear-mark!)
  (dylan-case
    (frame-numeric-arg-state frame) =>
      ; Numeric arg means to kill that many lines
      (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
      (unless (equal n 0)
        (setf bp2 (move-over-lines bp1 n))
        (setf reverse? (< n 0)))
    (line-empty? line :index index) =>
      ; If the line has nothing but whitespace past the current position,
      ; merge the next line to the end of this one
      (let ((next (line-next-in-buffer line buffer))))
      (cond (next
        (setf bp2 (line-start next)))
      (t
        (command-error "Nothing to delete")))
    otherwise =>
      (setf ; Otherwise just truncate this line from the current point
      bp2 (line-end line)))
  (when bp2
    (let ((interval (make-interval bp1 bp2))))
    (check-read-only interval)
    (funcall ;--- This should somehow use $display-blt as its redisplay degree
    queue-region-redisplay window bp1 bp2)
    (with-change-recording buffer <kill-change-record> :interval interval
      (move-point! (or (kill! interval
                        :merge? (eq (frame-last-command-type frame) :|kill|)
                        :reverse? reverse?)
                  (command-error "Can't delete across hard sections")))))
  (setf (frame-last-command-type frame) :|kill|))

(define-command join-lines frame
    "Join this line to the previous line."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((bp (point))))
  (let ((this-bp (cond ((line-empty? (bp-line bp)) bp)
                (t (forward-over! (line-start (bp-line bp)) (vector #\Space #\Tab)))))))
  (let ((prev-bp (move-over-lines this-bp -1))))
  (let ((this-line (bp-line this-bp))))
  (let ((prev-line (bp-line prev-bp))))
  (unless (eq this-line prev-line)
    (let ((bp1 (line-end prev-line))))
    (let ((bp2 this-bp)))
    (let ((interval (make-interval bp1 bp2))))
    (check-read-only interval)
    (queue-redisplay window $display-text)
    (with-change-recording buffer <replace-change-record> :interval interval
      (let ((bp (delete! interval))))
      (cond ((and (eq (word-syntax (bp-character bp)) $word-alphabetic)
          (eq (word-syntax (bp-character-before bp)) $word-alphabetic))
        (move-point! (insert-moving! bp #\Space)))
      (t
        (move-point! bp)))))
  (setf (frame-last-command-type frame) :|delete|))


;/ Tranposition commands

(define-command transpose-characters frame
    "Transpose the two characters around the current position."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((this (copy-bp (point)))))
  (when (end-of-line? this)
    (setf this (decrement-bp! this :fixup? nil)))
  (let ((n (cond ((start-of-line? this) -2) (t -1)))) (declare (dylan-type n <integer>)))
  (let ((prev (and this (move-over-characters this n :fixup? nil)))))
  (let ((next (and this (move-over-characters this 1 :fixup? nil)))))
  (when (and prev next)
    (let ((ch1 (bp-character this))))
    (let ((ch2 (bp-character prev))))
    (unless (or (equal ch1 #\Newline) (equal ch2 #\Newline))
      (check-read-only this)
      (check-read-only prev)
      (with-change-recording buffer <replace-change-record>
                             :start-bp prev :end-bp next
        (setf (bp-character this) ch2)
        (setf (bp-character prev) ch1)
        (note-line-changed (bp-line this))
        (note-line-changed (bp-line prev)))
      (queue-region-redisplay window prev this)
      (move-point! (increment-bp! this))))
  (setf (frame-last-command-type frame) :|insert|))


(define-command transpose-words frame
    "Transpose the two words around the current position."
  (transpose-regions frame move-over-words))

(define-command transpose-lists frame
    "Transpose the two lists around the current position."
  (transpose-regions frame move-over-lists))

(define-command transpose-expressions frame
    "Transpose the two language expressions around the current position."
  (transpose-regions frame move-over-expressions))

(define-command transpose-lines frame
    "Transpose the current line with the previous one."
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((line (bp-line (point)))))
  (let ((prev (line-previous-in-buffer line buffer))))
  (cond (prev
    (do-transpose-regions
      frame (line-start prev) (line-end prev) (line-start line) (line-end line)))
  (t
    (command-error "There is no previous line"))))

(defmethod transpose-regions
    ((frame <editor-state-mixin>) (function <function>)) (declare (dylan-results))
  (let ((bp (point))))
  (let ((end2 (function bp 1 :fixup? nil))))
  (let ((start2 (and end2 (function end2 -1 :fixup? nil)))))
  (let ((start1 (and start2 (function start2 -1 :fixup? nil)))))
  (let ((end1 (and start1 (function start1 1 :fixup? nil)))))
  (when (and end1 (not (equal start1 start2)))
    (do-transpose-regions frame start1 end1 start2 end2)))

(defmethod do-transpose-regions
    ((frame <editor-state-mixin>)
     (start1 <basic-bp>) (end1 <basic-bp>)
     (start2 <basic-bp>) (end2 <basic-bp>)) (declare (dylan-results))
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((interval1 (make-interval start1 end1 :in-order? t))))
  (let ((interval2 (make-interval end1 start2 :in-order? t))))
  (let ((interval3 (make-interval start2 end2 :in-order? t))))
  (check-read-only interval1)
  (check-read-only interval2)
  (let ((s1 (as <byte-string> interval1))))
  (let ((s2 (as <byte-string> interval2))))
  (let ((s3 (as <byte-string> interval3))))
  (queue-region-redisplay window start1 end2)
  (with-change-recording buffer <replace-change-record>
                         :start-bp start1 :end-bp end2
    (cond ((equal s2 "
")
      (funcall ; Be a bit more efficient when twiddling around a newline
      delete! interval1)
      (delete! interval3)
      (insert! start1 s3)
      (insert-moving! start2 s1)
      (move-point! start2))
    (t
      (delete! (make-interval start1 end2 :in-order? t))
      (insert-moving! start1 s3)
      (insert-moving! start1 s2)
      (insert-moving! start1 s1)
      (move-point! start1))))
  (setf (frame-last-command-type frame) :|insert|))


;/ Case-changing commands

(define-command upcase-word frame
    "Make the next N words be all uppercase."
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (change-word-case frame n as-uppercase))

(define-command downcase-word frame
    "Make the next N words be all lowercase."
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (change-word-case frame n as-lowercase))

(defmethod change-word-case
    ((frame <editor-state-mixin>) (n <integer>) (function <function>)) (declare (dylan-results))
  (let ((bp1 (copy-bp (point)))))
  (let ((bp2 (move-over-words bp1 n))))
  (change-region-case frame bp1 bp2 function (< n 0)))


(define-command upcase-region frame
    "Uppercase the current selection."
  (let ((bp1 (copy-bp (point)))))
  (let ((bp2 (mark))))
  (cond (bp2
    (change-region-case frame bp1 bp2 as-uppercase (bp-less? bp2 bp1)))
  (t
    (upcase-word frame))                ; upcase the next word if there's no region
  ))

(define-command downcase-region frame
    "Lowercase the current selection."
  (let ((bp1 (copy-bp (point)))))
  (let ((bp2 (mark))))
  (cond (bp2
    (change-region-case frame bp1 bp2 as-lowercase (bp-less? bp2 bp1)))
  (t
    (downcase-word frame))        ; downcase the next word if there's no region
  ))

(defmethod change-region-case
    ((frame <editor-state-mixin>) (bp1 <basic-bp>) (bp2 <basic-bp>)
     (function <function>) (reverse? <boolean>)) (declare (dylan-results))
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((interval (make-interval bp1 bp2))))
  (check-read-only interval)
  (local (local-method change-case ((line <line>) (si <integer>) (ei <integer>) last?)
          (ignore last?)
          (let ((line (note-line-changed line))))
          (let ((contents (line-contents line))))
          (loop for i :: <integer> from si below ei do
            (let ((old (aref contents i))))
            (let ((new (function old))))
            (setf (aref contents i) new)
            ; Start redisplay at the first changed character
            (unless (eq old new)
              (move-bp! bp1 line i)))))
  (clear-mark!)
  (queue-region-redisplay window bp1 bp2 :centering nil)
  (with-change-recording buffer <replace-change-record> :interval interval
    (do-lines change-case interval :skip-test diagram-line?))
  (move-point! (interval-end-bp interval))
  (setf (frame-last-command-type frame) :|insert|))


(define-command capitalize-word frame
    "Capitalize the next N words."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (let ((bp (copy-bp (point)))))
  (when (< n 0)
    (setf bp (move-over-words bp n :fixup? t))
    (setf n (abs n)))
  (when (> n 0)
    (loop for i :: <integer> from 0 below n ,
         :while bp do
      (let ((sbp bp)))
      (let ((ebp (move-over-words sbp 1 :fixup? nil))))
      (when ebp
        (let ((interval (make-interval sbp ebp))))
        (check-read-only interval)
        (clear-mark!)
        (queue-region-redisplay window sbp ebp :centering 1)
        (with-change-recording buffer <replace-change-record> :interval interval
          (do-lines (lambda ((line <line>) si ei last?)
                     (ignore si ei last?)
                     (note-line-changed line)) interval :skip-test diagram-line?)
          (let ((state nil)))
          (loop until (equal sbp ebp) do
            (let ((ch (bp-character sbp))) (declare (dylan-type ch <byte-character>)))
            (cond (state
              (cond ((alpha-char? ch)
                (setf (bp-character sbp) (as-lowercase ch)))
              (t
                (setf state nil))))
            (t
              (when (alpha-char? ch)
                (setf (bp-character sbp) (as-uppercase ch))
                (setf state t))))
            (increment-bp! sbp)))
        (move-point! ebp))
      (setf bp ebp))))


;/ Font-changing commands

(define-command change-region-font frame
    "Change the font of the current selection."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (multiple-value-bind (bp1 bp2) (cond ((mark)
        (values (point) (mark)))
      (t
        (let ((bp1 (copy-bp (point)))))
        (let ((bp2 (move-over-words bp1 n))))
        (values bp1 bp2))))
  (display-message window "Change font: ")
  (let ((char (read-character window))))
  (dylan-select char
    #\b , #\B =>
      (display-message window "Change font: weight to bold")
      (change-font frame bp1 bp2 :weight :|bold|)
    #\n , #\N =>
      (display-message window "Change font: weight to normal")
      (change-font frame bp1 bp2 :weight :|normal|)
    #\i , #\I =>
      (display-message window "Change font: slant to italic")
      (change-font frame bp1 bp2 :slant :|italic|)
    #\r , #\R =>
      (display-message window "Change font: slant to roman")
      (change-font frame bp1 bp2 :slant :|roman|)
    #\+ =>
      (display-message window "Change font: larger size")
      (change-font frame bp1 bp2 :size :|larger|)
    #\- =>
      (display-message window "Change font: smaller size")
      (change-font frame bp1 bp2 :size :|smaller|)
    #\f , #\F =>
      (display-message window "Change font: face: ")
      (let ((char (read-character window))))
      (let ((face (dylan-select char
                   #\s , #\S => :|serif|        ; 's' for Swiss or Serif
                   #\n , #\N => :|sans-serif|        ; 'n' for saNs-serif
                   #\h , #\H => :|sans-serif|        ; 'h' for Helvetica
                   #\f , #\F => :|fixed|        ; 'f' for Fixed
                   #\c , #\C => :|fixed|        ; 'c' for Courier
                   #\? =>
                     (display-message window
                                     "'s' for serif, 'n' for sans-serif, 'f' for fixed.")
                     nil
                   otherwise =>
                     (error (make <command-error> :window window))))))
      (when face
        (display-message window "Change font: face to %s"
                        (cond ((eq face :|serif|) "serif")
                        ((eq face :|sans-serif|) "sans-serif")
                        (t "fix")))
        (change-font frame bp1 bp2 :face face))
    #\? =>
      (display-message window
                      (concatenate 'string "'b' or 'n' for weight, 'i' or 'r' for slant, "
                      "'+' or '-' for size, 'f' for face."))
    otherwise =>
      (error (make <command-error> :window window))))

; We define this as a standalone command for use by tool bars
(define-command change-region-weight frame
    "Change the weight of the current selection to be bold (or back to normal)."
  (multiple-value-bind (bp1 bp2) (cond ((mark) (values (point) (mark))) (t (atom-under-bp (point)))))
  (let ((weight (cond ((frame-numeric-arg-state frame) :|normal|) (t :|bold|)))))
  (change-font frame bp1 bp2 :weight weight))

; We define this as a standalone command for use by tool bars
(define-command change-region-slant frame
    "Change the slant of the current selection to be italic (or back to roman)."
  (multiple-value-bind (bp1 bp2) (cond ((mark) (values (point) (mark))) (t (atom-under-bp (point)))))
  (let ((slant (cond ((frame-numeric-arg-state frame) :|roman|) (t :|italic|)))))
  (change-font frame bp1 bp2 :slant slant))

(defmethod change-font
    ((frame <editor-state-mixin>) (bp1 <basic-bp>) (bp2 <basic-bp>)
     &key (face nil) (weight nil) (slant nil) (size nil)) (declare (dylan-results))
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((reverse? (bp-less? bp2 bp1))))
  (let ((interval (make-interval bp1 bp2 :in-order? (not reverse?)))))
  (check-read-only interval)
  (local (local-method set-font ((line <line>) (si <integer>) (ei <integer>) last?)
          (ignore last?)
          (let ((line (note-line-changed line))))
          ;---*** Do it
          ;---*** Requires "fattening" and "thinning" lines as needed,
          ;---*** but how do we maintain line identity in the current design?
        ))
  (clear-mark!)
  (queue-region-redisplay window bp1 bp2 :centering nil)
  (with-change-recording buffer <replace-change-record> :interval interval
    (do-lines set-font interval :skip-test diagram-line?))
  (move-point! (interval-end-bp interval))
  (setf (frame-last-command-type frame) :|insert|))


;/ Searching and replacing

(define-command find-string frame
    "Display the string search dialog."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((editor (frame-editor frame))) (declare (dylan-type editor <basic-editor>)))
  (funcall ; Display the modeless string search dialog, which updates the
  ; frame state as the user messes around with it
  string-search-dialog window
                       :string (editor-search-string editor)
                       :reverse? (editor-reverse-search? editor)
                       :case-sensitive? (editor-case-sensitive-search? editor)
                       :whole-word? (editor-whole-word-search? editor)))

(define-command find-next-string frame
    "Find the next occurrence of the search string."
  (let ((editor (frame-editor frame))) (declare (dylan-type editor <basic-editor>)))
  (cond ((and (editor-search-string editor) (not (empty? (editor-search-string editor))))
    (find-next-or-previous-string frame :reverse? nil))
  (t
    (setf (editor-reverse-search? editor) nil)
    (find-string frame))))

(define-command find-previous-string frame
    "Find the previous occurrence of the search string."
  (let ((editor (frame-editor frame))) (declare (dylan-type editor <basic-editor>)))
  (cond ((and (editor-search-string editor) (not (empty? (editor-search-string editor))))
    (find-next-or-previous-string frame :reverse? t))
  (t
    (setf (editor-reverse-search? editor) t)
    (find-string frame))))

(defmethod find-next-or-previous-string
    ((frame <editor-state-mixin>)
     &key (reverse? $unsupplied)) (declare (dylan-results))
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((editor (frame-editor frame))) (declare (dylan-type editor <basic-editor>)))
  (let ((string (editor-search-string editor))))
  (let ((reverse? (cond ((supplied? reverse?) reverse?) (t (editor-reverse-search? editor))))))
  (let ((policy (editor-policy editor))))
  (let ((wrap-search? (wrap-searches? policy))))
  (let ((whole-word? (editor-whole-word-search? editor))))
  (let ((syntax-table (and whole-word? (list-syntax-table (buffer-major-mode buffer))))))
  (let ((case-sensitive? (editor-case-sensitive-search? editor))))
  (when string
    (clear-mark! :window window :redisplay? t)
    (let ((test (cond (case-sensitive? =) (t char-equal?)))))
    (unless (and (editor-skip-table editor) (editor-reoccurrence-table editor))
      (multiple-value-bind (skip-table reoccurrence-table) (compute-boyer-tables string
                               :skip-table (editor-skip-table editor)
                               :reoccurrence-table (editor-reoccurrence-table editor)
                               :test test))
      (setf (editor-skip-table editor) skip-table)
      (setf (editor-reoccurrence-table editor) reoccurrence-table))
    (let ((start-bp (point))))
    (let ((state t)) (declare (dylan-type state <boolean>)))
    (display-message window "Searching for: %s" string)
    (loop while state do
      (let ((bp (search (point) string
                      :test test :reverse? reverse?
                      :syntax-table syntax-table
                      :skip-table (editor-skip-table editor)
                      :reoccurrence-table (editor-reoccurrence-table editor)))))
      (cond (bp
        (setf (frame-search-string-found? frame) buffer)
        (let ((length (size string))))
        (multiple-value-bind (pbp mbp) (cond (reverse? (values bp (move-over-characters bp length)))
            (t (values (move-over-characters bp length) bp))))
        (move-point! pbp :window window)
        (when mbp
          (move-mark! mbp :window window))
        (queue-redisplay window $display-point :centering 0)
        (setf state nil))                ; force the search to end
      (t
        (setf (frame-search-string-found? frame) nil)
        (cond (wrap-search?
          (display-message window "Wrapping search for: %s" string)
          (cond (reverse?
            (move-point! (interval-end-bp buffer) :window window))
          (t
            (move-point! (interval-start-bp buffer) :window window)))
          (setf state wrap-search?)
          (setf wrap-search? nil))        ; give up next time around
        (t
          (move-point! start-bp :window window)
          (command-error "Search failed for: %s" string)))))
      (setf (frame-last-command-type frame) :|motion|))))


(define-command replace-string frame
    "Display the string replace dialog."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((editor (frame-editor frame))) (declare (dylan-type editor <basic-editor>)))
  (string-replace-dialog window
                        :string (editor-search-string editor)
                        :replace (editor-replace-string editor)
                        :reverse? (editor-reverse-search? editor)
                        :case-sensitive? (editor-case-sensitive-search? editor)
                        :whole-word? (editor-whole-word-search? editor)))

(define-command query-replace-string frame
    "Display the string replace dialog."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((editor (frame-editor frame))) (declare (dylan-type editor <basic-editor>)))
  (string-replace-dialog window
                        :string (editor-search-string editor)
                        :replace (editor-replace-string editor)
                        :reverse? (editor-reverse-search? editor)
                        :case-sensitive? (editor-case-sensitive-search? editor)
                        :whole-word? (editor-whole-word-search? editor)))

(defmethod replace-next-or-previous-string
    ((frame <editor-state-mixin>)
     &key (reverse? $unsupplied) (replace-all? <boolean> nil)) (declare (dylan-results))
  (local (local-method compare-strings
            ((char-test <function>) (s1 <byte-string>) (s2 <byte-string>))
         (declare (dylan-results (equal? <boolean>)))
          ; Automatically not equal if they're not the same size.
          (let ((equal? (equal (size s1) (size s2)))))
          (loop for c1 in s1 , c2 in s2 , :until ~ equal? do
            (setf equal? (char-test c1 c2)))
          equal?))
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((editor (frame-editor frame))) (declare (dylan-type editor <basic-editor>)))
  (let ((string (editor-search-string editor))))
  (let ((replace (editor-replace-string editor))))
  (let ((reverse? (cond ((supplied? reverse?) reverse?) (t (editor-reverse-search? editor))))))
  (let ((whole-word? (editor-whole-word-search? editor))))
  (let ((syntax-table (and whole-word? (list-syntax-table (buffer-major-mode buffer))))))
  (let ((case-sensitive? (editor-case-sensitive-search? editor))))
  (let ((n-replaced 0)) (declare (dylan-type n-replaced <integer>)))
  (when string
    (let ((test (cond (case-sensitive? =) (t char-equal?)))))
    (unless (and (editor-skip-table editor) (editor-reoccurrence-table editor))
      (multiple-value-bind (skip-table reoccurrence-table) (compute-boyer-tables string
                               :skip-table (editor-skip-table editor)
                               :reoccurrence-table (editor-reoccurrence-table editor)
                               :test test))
      (setf (editor-skip-table editor) skip-table)
      (setf (editor-reoccurrence-table editor) reoccurrence-table))
    (let ((bp (point))))
    (let ((found? (frame-search-string-found? frame))))
    (setf (frame-search-string-found? frame) nil)        ; string is now unfound...
    (loop while bp do
      (let ((ebp (window-mark window))))
      (let ((interval (and ebp (make-interval bp ebp)))))
      ; If the search string has already been found and there's a selected
      ; region matching it, use that; otherwise, go searching
      (unless (and (and (eq found? buffer) interval)
              (compare-strings test (as <string> interval) string))
        (setf ; String was found but is not selected now, so we'll have to search
        bp (search bp string
                     :test test :reverse? reverse?
                     :syntax-table syntax-table
                     :skip-table (editor-skip-table editor)
                     :reoccurrence-table (editor-reoccurrence-table editor)))
        (cond (bp
          (setf ebp (move-over-characters bp (size string)))
          (setf interval (make-interval bp ebp)))
        (t
          (setf interval nil))))
      (cond (interval
        (check-read-only interval)
        (queue-region-redisplay window bp ebp :centering nil)
        (inc! n-replaced)
        (cond (replace
          (with-change-recording buffer <replace-change-record>
                                 :interval interval :moving? t
            (let ((dbp (delete! interval))))
            (let ((nbp (insert! (interval-start-bp interval) replace))))
            (setf bp (cond (reverse? dbp) (t nbp)))))
        (t
          (with-change-recording buffer <kill-change-record> :interval interval
            (let ((dbp (delete! interval))))
            (setf bp dbp))))
        (move-point! bp))
      (t
        (cond (replace-all?
          (display-message window "Replaced %d items" n-replaced))
        (t
          (funcall ;--- What about search wrapping?
          command-error "Search failed for: %s" string)))))
      ; Stop after one replacement if we're not replacing everything
      (unless replace-all?
        (setf bp nil)))))


;/ Show matching/non-matching lines, sort lines, etc...

(define-command hack-matching-lines frame
    "Create a new buffer showing all the lines that match (or don't match) a given string."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (multiple-value-bind (string operation) (hack-matching-lines-dialog window))
  (when string
    (dylan-select operation
      :|show-matching| =>
        (show-matching-lines frame :string string)
      :|show-non-matching| =>
        (show-non-matching-lines frame :string string))))

(defun do-hack-matching-lines
    ((frame <editor-state-mixin>) (title <byte-string>)
     (string <byte-string>) (filter <function>)) (declare (dylan-results))
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((editor (frame-editor frame))))
  (let ((name (format-to-string title string))))
  (let ((result-buffer (or (find-buffer editor name)
      (make-empty-buffer <non-file-buffer>
                          :name name
                          :major-mode (find-mode <text-mode>)
                          :editor editor)))))
  (let ((node (buffer-start-node result-buffer))))
  (let ((section (node-section node))))
  (let ((first-line nil)) (declare (dylan-type first-line (false-or <basic-line>))))
  (let ((last-line nil)) (declare (dylan-type last-line (false-or <basic-line>))))
  (let ((interval (cond ((mark) (make-interval (point) (mark)))
      (t (make-interval (point) (interval-end-bp buffer)))))))
  (clear-mark!)
  ;--- Provide some way to get back to the original line...
  (local (local-method hack-line ((line <basic-line>) si ei last?)
          (ignore last?)
          (when (filter string line si ei)
            (let ((line (copy-line line :start si :end ei))))
            (setf (line-section line) section)
            (unless first-line
              (setf first-line line))
            (setf (line-previous line) last-line)
            (when last-line
              (setf (line-next last-line) line))
            (setf last-line line))))
  (do-lines hack-line interval)
  (setf (section-start-line section) first-line)
  (setf (section-end-line section) last-line)
  (move-bp! (interval-start-bp node) first-line 0)
  (move-bp! (interval-end-bp node) last-line (line-length last-line))
  (select-buffer-in-appropriate-window window result-buffer))

(define-command show-matching-lines
    frame , &key string :: false-or (<byte-string>) = nil
    "Create a new buffer showing all the lines that match a given string."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((string (or string (choose-string-dialog window
                                             :title "Show Matching Lines")))))
  (when string
    (local (local-method filter-line
              ((string <byte-string>)
               (line <basic-line>) (si <integer>) (ei <integer>))
           (declare (dylan-results (keep? <boolean>)))
            (not (eq (string-search string (line-contents line) :start si :end ei) nil))))
    (do-hack-matching-lines frame "Lines matching \"%s\"" string filter-line))
  (setf (frame-last-command-type frame) :|display|))

(define-command show-non-matching-lines
    frame , &key string :: false-or (<byte-string>) = nil
    "Create a new buffer showing all the lines that don't match a given string."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((string (or string (choose-string-dialog window
                                             :title "Show Non-matching Lines")))))
  (when string
    (local (local-method filter-line
              ((string <byte-string>)
               (line <basic-line>) (si <integer>) (ei <integer>))
           (declare (dylan-results (keep? <boolean>)))
            (eq (string-search string (line-contents line) :start si :end ei) nil)))
    (do-hack-matching-lines frame "Lines not matching \"%s\"" string filter-line))
  (setf (frame-last-command-type frame) :|display|))


;/ Point and mark

(define-command set-mark frame
    (concatenate 'string "Set mark at the current position, or jump to a saved mark.
"
    "With no numeric argument, push the old mark onto the mark ring and set the new mark.
"
    "With c-U argument, pop the saved mark and set the point to it.
"
    "With c-U c-U argument, pop the saved mark and discard it.
")
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (let ((state (frame-numeric-arg-state frame))))
  (let ((degree $display-point)))
  (dylan-case
    (eq state nil) =>                        (funcall ; c-Space
      push-point-pdl! window (point))
      (move-mark! (point))
    (and (eq state :|universal|) (equal n 4)) =>        (funcall ; c-U c-Space
      clear-mark!)
      (let ((bp (pop-point-pdl! window))))
      (cond (bp
        (display-message window "Saved cursor position restored")
        (move-point! bp))
      (t
        (command-error "The point stack is empty")))
    (and (eq state :|universal|) (equal n 16)) =>        (funcall ; c-U c-U c-Space
      clear-mark!)
      (let ((bp (pop-point-pdl! window))))
      (cond (bp
        (display-message window "Saved cursor position discarded")
        (setf degree $display-region))
      (t
        (command-error "The point stack is empty")))
    otherwise =>
      nil)
  (queue-redisplay window degree)
  (setf (frame-last-command-type frame) :|motion|))

(define-command exchange-point-pdl frame
    "Swap the point with the top of the point stack."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((bp (pop-point-pdl! window))))
  (when bp
    (push-point-pdl! window (point) :display-message? nil)
    (move-point! bp)
    (queue-redisplay window $display-point))
  (setf (frame-last-command-type frame) :|motion|))

(define-command swap-point-and-mark frame
    "Swap the point and mark."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (cond ((mark)
    (swap-point-and-mark! window)
    (queue-redisplay window $display-point :centering 0))
  (t
    ; If there's no current mark, but there is a "last mark",
    ; swap the point and the "last mark"
    (let ((bp1 (copy-bp (point)))))
    (let ((bp2 (window-last-mark window))))
    (when (and bp2 (not (equal bp1 bp2)))
      (move-point! bp2)
      (move-mark! bp1)
      (queue-redisplay window $display-point :centering 0))))
  (setf (frame-last-command-type frame) :|motion|))


(define-command mark-buffer frame
    "Select the entire buffer."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (move-point! (interval-start-bp buffer))
  (move-mark! (interval-end-bp buffer))
  (queue-redisplay window $display-point :centering -1)
  (setf (frame-last-command-type frame) :|mark|))

(define-command mark-to-beginning frame
    "Select from the current position to the beginning of the buffer."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (move-mark! (interval-start-bp buffer))
  (queue-redisplay window $display-point)
  (setf (frame-last-command-type frame) :|mark|))

(define-command mark-to-end frame
    "Select from the current position to the end of the buffer."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (move-mark! (interval-end-bp buffer))
  (queue-redisplay window $display-point)
  (setf (frame-last-command-type frame) :|mark|))


(define-command mark-next-word frame
    "Select the next N words."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (let ((sbp (point))))
  (let ((ebp (move-over-words sbp n))))
  (move-mark! ebp)
  (queue-redisplay window $display-point)
  (setf (frame-last-command-type frame) :|mark|))

(define-command mark-word frame
    "Select the whole word around the point."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((bp (point))))
  (let ((node (or (bp-node bp) (bp-buffer bp)))))
  (let ((sbp (cond ((eq (word-syntax (bp-character-before bp)) $word-delimiter)
              (forward-over bp (vector #\Space #\Tab #\Page) :interval node))
            (t
              (move-over-words bp -1 :interval node))))))
  (let ((ebp (move-over-words sbp 1 :interval node))))
  (move-mark! sbp)
  (move-point! ebp)
  (queue-redisplay window $display-point)
  (setf (frame-last-command-type frame) :|mark|))


(define-command mark-next-atom frame
    "Select the next N atoms."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (let ((sbp (point))))
  (let ((ebp (move-over-atoms sbp n))))
  (move-mark! ebp)
  (queue-redisplay window $display-point)
  (setf (frame-last-command-type frame) :|mark|))

(define-command mark-atom frame
    "Select the whole atom around the point."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (select-atom-under-bp window (point))
  (setf (frame-last-command-type frame) :|mark|))


(define-command mark-next-expression frame
    "Select the next N language expressions."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (let ((sbp (point))))
  (let ((ebp (move-over-expressions sbp n))))
  (move-mark! ebp)
  (queue-redisplay window $display-point)
  (setf (frame-last-command-type frame) :|mark|))


;/ Registers

(defconstant $register-point-table (make <table>) (declare (dylan-type $register-point-table <object-table>)))

(define-command save-point-in-register frame
    "Store the current point in the given register."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((register (get-register-name window "Save point in register: "))))
  (let ((bp (point))))
  (let ((bp (make <bp>
                :line (bp-line bp) :index (bp-index bp)
                :buffer (bp-buffer bp)
                :moving? t))))
  (setf (gethash $register-point-table register) bp)
  (setf (frame-last-command-type frame) :|motion|))

(define-command restore-point-from-register frame
    "Restore the current point from the given register."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((register (get-register-name window "Restore point from register: "))))
  (let ((bp (gethash $register-point-table register))))
  (cond ((and bp (member? (bp-buffer bp) (editor-buffers (frame-editor frame))))
    (unless (eq (bp-buffer bp) buffer)
      (select-buffer-in-appropriate-window window (bp-buffer bp)
                                          :line (bp-line bp) :index (bp-index bp))
      (queue-redisplay window $display-all))
    (move-point! bp)
    (queue-redisplay window $display-point)
    (setf (frame-last-command-type frame) :|motion|))
  (t
    (command-error "The register '%c' does not point to a known location" register))))


(defconstant $register-string-table (make <table>) (declare (dylan-type $register-string-table <object-table>)))

(define-command save-string-in-register frame
    (concatenate 'string "Copy the current region into the given register.
"
    "With a numeric argument, appends to the register.")
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((register (get-register-name window "Save region in register: "))))
  (let ((bp1 (point))))
  (let ((bp2 (mark))))
  (let ((old-string (gethash $register-string-table register))))
  (let ((new-string (cond (bp2 (as <string> (make-interval bp1 bp2))) (t "")))))
  (setf (gethash $register-string-table register)
    (cond ((and (frame-numeric-arg-state frame) old-string)
         (concatenate-as <string> old-string new-string))
       (t
         new-string)))
  (setf (frame-last-command-type frame) :|kill|))

(define-command insert-string-from-register frame
    "Insert the contents of the given register at the current point."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((register (get-register-name window "Insert string from register: "))))
  (let ((string (gethash $register-string-table register))))
  (cond (string
    (insert-yanked-element frame string :replace? nil)
    (setf (frame-last-command-type frame) :|insert|))
  (t
    (command-error "The register '%c' does not contain anything" register))))

;---*** This won't interact properly with keyboard macro recording!
(defmethod get-register-name
    ((window <basic-window>) (prompt <string>)) (declare (dylan-results register))
  (display-message window prompt)
  (let ((register (read-character window))))
  (cond ((graphic-char? register)
    (display-message window (concatenate prompt "%c") register)
    register)
  (t
    (command-error "The register must be named by a printable character"))))


;/ Undo and redo

(define-command undo-command frame
    (concatenate 'string "Undo the previously executed command.
"
    "With a numeric argument, undoes that many previous commands.")
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (window-buffer window))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((section (line-section (bp-line (window-point window))))))
  (multiple-value-bind (history home-buffer) (and buffer (buffer-undo-history buffer :section section)))
  (when history
    (multiple-value-bind (n-undo n-redo) (undo-history-state history))
    (ignore n-redo)
    (cond ((> n-undo 0)
      (let ((n (min (frame-numeric-arg frame) n-undo))) (declare (dylan-type n <integer>)))
      (loop for i :: <integer> from 0 below n do
        (undo! window home-buffer history)))
    (t
      (command-error "Nothing to undo"))))
  (setf (frame-last-command-type frame) :|undo|))

(define-command undo-all-commands frame
    "Undo all of the previously executed commands."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (window-buffer window))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((section (line-section (bp-line (window-point window))))))
  (multiple-value-bind (history home-buffer) (and buffer (buffer-undo-history buffer :section section)))
  (when history
    (undo-all! window home-buffer history))
  (setf (frame-last-command-type frame) :|undo|))

(define-command redo-command frame
    (concatenate 'string "Redo the previously undone command.
"
    "With a numeric argument, redoes that many previously undone commands.")
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (window-buffer window))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((section (line-section (bp-line (window-point window))))))
  (multiple-value-bind (history home-buffer) (and buffer (buffer-undo-history buffer :section section)))
  (when history
    (multiple-value-bind (n-undo n-redo) (undo-history-state history))
    (ignore n-undo)
    (cond ((> n-redo 0)
      (let ((n (min (frame-numeric-arg frame) n-redo))) (declare (dylan-type n <integer>)))
      (loop for i :: <integer> from 0 below n do
        (redo! window home-buffer history)))
    (t
      (command-error "Nothing to redo"))))
  (setf (frame-last-command-type frame) :|redo|))

(define-command redo-all-commands frame
    "Redo all of the previously undone commands."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (window-buffer window))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((section (line-section (bp-line (window-point window))))))
  (multiple-value-bind (history home-buffer) (and buffer (buffer-undo-history buffer :section section)))
  (when history
    (redo-all! window home-buffer history))
  (setf (frame-last-command-type frame) :|redo|))


;/ Indentation

(define-command indent-line frame
    "Indent the current line."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((bp (point))))
  (let ((line (bp-line bp))))
  (check-read-only bp)
  (queue-redisplay window $display-line
                  :line line :index 0 :centering nil)
  (let ((bp1 (line-start line))))
  (let ((bp2 (forward-over bp1 (vector #\Space #\Tab)))))
  (let ((at-start? (equal (forward-over bp (vector #\Space #\Tab)) bp2))))
  (with-change-recording buffer <replace-change-record>
                         :start-bp bp1 :end-bp bp2 :moving? t
    (multiple-value-bind (ebp nchars) (do-indent-line (buffer-major-mode buffer) line))
    (dylan-case
      (not ebp) =>
        (command-error "Can't indent this line")
      at-start? =>
        (move-point! ebp)        ; don't move the point if it was not at the start
      otherwise =>
        (move-point! line :index (+ (bp-index bp) nchars))))
  (setf (frame-last-command-type frame) :|insert|))

(define-command indent-expression frame
    "Indent the entire next language expression."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((bp1 (point))))
  (let ((bp2 (move-over-expressions bp1 1))))
  (let ((interval (make-interval bp1 bp2))))
  (check-read-only interval)
  (clear-mark!)
  (queue-region-redisplay window bp1 bp2 :centering nil)
  (with-change-recording buffer <indentation-change-record> :interval interval
    (do-indent-region (buffer-major-mode buffer) interval))
  (setf (frame-last-command-type frame) :|insert|))

(define-command indent-region frame
    "Indent all the lines in the current selection."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((bp1 (point))))
  (let ((bp2 (mark))))
  (cond (bp2
    (let ((interval (make-interval bp1 bp2))))
    (check-read-only interval)
    (clear-mark!)
    (queue-region-redisplay window bp1 bp2 :centering nil)
    (with-change-recording buffer <indentation-change-record> :interval interval
      (do-indent-region (buffer-major-mode buffer) interval)))
  (t
    (indent-line frame))                ; no region, just indent the line
  )
  (setf (frame-last-command-type frame) :|insert|))


(define-command indent-rigidly frame
    (concatenate 'string "Indent all the lines in the current selection by the given amount.
"
    "With a negative argument, \"outdents\" the lines in the selection.")
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((n (frame-numeric-arg frame))) (declare (dylan-type n <integer>)))
  (unless (equal n 0)
    (let ((bp1 (point))))
    (let ((bp2 (mark))))
    (cond (bp2
      (let ((interval (make-interval bp1 bp2))))
      (check-read-only interval)
      (clear-mark!)
      (queue-region-redisplay window bp1 bp2 :centering nil)
      (cond ((> n 0)
        (let ((spaces (make <byte-string> :size n :fill #\Space))))
        (local (local-method indent ((line <basic-line>) si ei last?)
                (ignore last?)
                ; Indent the line only if the start index is zero and
                ; the end index is not zero
                (when (and (equal si 0) (not (equal ei 0)))
                  (insert-into-line line 0 spaces))))
        (with-change-recording buffer <indentation-change-record> :interval interval
          (do-lines indent interval :skip-test diagram-line?)))
      (t
        (let ((n (- n))) (declare (dylan-type n <integer>)))
        (let ((interval (make-interval bp1 bp2))))
         (local (local-method unindent ((line <basic-line>) si ei last?)
                (ignore last?)
                ; Indent the line only if the start index is zero and
                ; the end index is not zero
                (when (and (equal si 0) (not (equal ei 0)))
                (ignore si ei)
                  (let ((contents (line-contents line))))
                  (loop for i :: <integer> from 0 below min (line-length (line) , n) ,
                       :while whitespace-char? (contents [i]) do
                  finally
                    (when (> i 0)
                      (move-bp! (interval-start-bp interval) line 0)
                      (move-bp! (interval-end-bp interval) line i)
                      (delete! interval))))))
        (with-change-recording buffer <indentation-change-record> :interval interval
          (do-lines unindent interval :skip-test diagram-line?)))))
    (t
      (command-error "There is no selected region"))))
  (setf (frame-last-command-type frame) :|insert|))

(define-command unindent-rigidly frame
    "Unindent all the lines in the current selection by the given amount."
  (setf (frame-numeric-arg frame) (- (frame-numeric-arg frame)))
  (indent-rigidly frame))


(defparameter *comment-start-column* 40 (declare (dylan-type *comment-start-column* <integer>)))

(define-command insert-comment frame
    "Insert a comment in the current line."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((mode (buffer-major-mode buffer))))
  (let ((line (bp-line (point)))))
  (let ((column (cond ((line-empty? line) nil) (t *comment-start-column*)))))
  (let ((bp (cond (column (line-end line)) (t (line-start line))))))
  (with-change-recording buffer <paste-change-record> :start-bp bp
    (clear-mark!)
    (let ((bp (do-insert-comment mode line :column column))))
    (when bp
      (move-point! bp)
      (queue-redisplay window $display-line :line line :index 0)))
  (setf (frame-last-command-type frame) :|insert|))

(define-command comment-region frame
    (concatenate 'string "Comment out the current selection.
"
    "With a numeric argument, \"uncomments\" the selection.")
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((mode (buffer-major-mode buffer))))
  (let ((bp1 (point))))
  (let ((bp2 (mark))))
  (cond (bp2
    (let ((interval (make-interval bp1 bp2))))
    (check-read-only interval)
    (clear-mark!)
    (queue-region-redisplay window bp1 bp2 :centering nil)
    (with-change-recording buffer <replace-change-record> :interval interval
      (do-comment-region mode interval :comment? (not (frame-numeric-arg-state frame)))))
  (t
    (command-error "There is no selected region")))
  (setf (frame-last-command-type frame) :|insert|))


(define-command delete-whitespace frame
    "Delete all whitespace around the point."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((bp (point))))
  (let ((bp1 (backward-over bp (vector #\Space #\Tab)))))
  (let ((bp2 (forward-over bp (vector #\Space #\Tab)))))
  (unless (equal bp1 bp2)
    (let ((interval (make-interval bp1 bp2 :in-order? t))))
    (check-read-only interval)
    (clear-mark!)
    (queue-region-redisplay window bp1 bp2 :centering nil)
    (with-change-recording buffer <kill-change-record> :interval interval
      (move-point! (or (delete! interval)
                  (command-error "Can't delete across hard sections")))))
  (setf (frame-last-command-type frame) :|delete|))


;/ File and buffer commands

(define-command find-file frame
    (concatenate 'string "Create a buffer with this file in it.
"
    "With a numeric argument, the buffer is put in \"fundamental\" mode.")
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))))        ; might get called before there's a buffer
  (let ((home (cond ((composite-buffer? buffer) (section-home-buffer (line-section (bp-line (point)))))
      (t buffer)))))
  (let ((default (and home (buffer-default-pathname home)))))
  (let ((type (and home (source-file-type (buffer-major-mode home))))))
  (let ((pathname (open-file-dialog window :default default :default-type type))))
  (when pathname
    (with-busy-cursor window
      (let ((editor (frame-editor frame))))
      (let ((buffer (find-buffer-from-pathname editor pathname))))
      (cond (buffer
        (revert-buffer-if-necessary buffer :window window))
      (t
        (let ((mode (and (frame-numeric-arg-state frame) (find-mode <fundamental-mode>)))))
        (setf buffer (do-find-file editor pathname :direction :|input| :major-mode mode))))
      (cond (buffer
        (select-buffer-in-appropriate-window window buffer))
      (t
        (command-error "Couldn't find file %s" (as <string> pathname))))))
  (setf (frame-last-command-type frame) :|file|))

(define-command new-file frame
    (concatenate 'string "Create an empty file buffer.
"
    "With a numeric argument, the buffer is put in \"fundamental\" mode.")
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))))        ; might get called before there's a buffer
  (let ((home (cond ((composite-buffer? buffer) (section-home-buffer (line-section (bp-line (point)))))
      (t buffer)))))
  (let ((editor (frame-editor frame))))
  (cond ((new-file-buffer? (editor-policy editor))
    (let ((default (and home (buffer-default-pathname home)))))
    (let ((type (and home (source-file-type (buffer-major-mode home))))))
    (let ((pathname (new-file-dialog window :default default :default-type type))))
    (when pathname
      (with-busy-cursor window
        (let ((mode (and (frame-numeric-arg-state frame) (find-mode <fundamental-mode>)))))
        (let ((buffer (or (find-buffer-from-pathname editor pathname)
                     (do-find-file editor pathname :direction :|output| :major-mode mode)))))
        (cond (buffer
          (when (and (not mode) (equal (interval-start-bp buffer) (interval-end-bp buffer)))
            ; If the buffer is empty, at least enter the proper major mode
            (let ((mode (find-mode-from-pathname pathname))))
            (enter-mode buffer mode))
          (select-buffer-in-appropriate-window window buffer))
        (t
          (command-error "Couldn't open file %s" (as <string> pathname)))))))
  (t
    (let ((buffer (make-empty-buffer <non-file-buffer> :editor editor))))
    (select-buffer-in-appropriate-window window buffer)))
  (setf (frame-last-command-type frame) :|file|))

(defmethod do-find-file
    ((editor <basic-editor>) (pathname <pathname>)
     &key direction major-mode)
 (declare (dylan-results (buffer (false-or <basic-buffer>))))
  (let ((container (find-source-container editor (source-container-class pathname) pathname))) (declare (dylan-type container <source-container>)))
  (let ((buffer (make-empty-buffer <file-buffer>
                        :name (pathname->buffer-name pathname)
                        :major-mode (or major-mode (find-mode <text-mode>))
                        :container container
                        :editor editor))) (declare (dylan-type buffer (false-or <file-buffer>))))
  (block
    (funcall ; Always try to revert the buffer, even for output files
    revert-buffer buffer :major-mode major-mode)
  (dylan-exception <file-does-not-exist-error>
    (when (eq direction :|input|)
      (remove! (editor-buffers editor) buffer)
      (setf buffer nil))))
  buffer)


(define-command insert-file frame
    "Insert the contents of a file into the current buffer."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((home (cond ((composite-buffer? buffer) (section-home-buffer (line-section (bp-line (point)))))
      (t buffer)))))
  (let ((default (and home (buffer-default-pathname home)))))
  (let ((type (and home (source-file-type (buffer-major-mode home))))))
  (let ((pathname (open-file-dialog window :default default :default-type type))))
  (when pathname
    (with-busy-cursor window
      ; Read the contents of the file into a section
      (let ((section (make <section>
                         :container nil
                         :start-line nil :end-line nil))))
      (let ((stream (make <file-stream>
                         :locator pathname :direction :|input|))))
      (block
        (read-section-contents-from-stream section stream)
      (dylan-cleanup
        (when (and stream (stream-open? stream))
          (close stream))))
      ; Splice all the lines into the current buffer
      (let ((bp (point))))
      (let ((interval (make-interval (line-start (section-start-line section))
                                   (line-end (section-end-line section))
                                   :in-order? t))))
      (with-change-recording buffer <paste-change-record> :start-bp bp
        (clear-mark!)
        (insert! bp interval))
      (when (sectionize-buffer buffer)
        (queue-redisplay window $display-all))))
  (setf (frame-last-command-type frame) :|file|))


(define-command save-file frame
    "Save this buffer into the file it came from."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (cond ((saves-like-file-buffer? buffer)
    (cond ((buffer-modified? buffer)
      (with-busy-cursor window
        (multiple-value-bind (pathname condition) (save-buffer buffer :frame frame))
        (ignore condition)
        (cond (pathname
          (display-message window "Saved to %s" (as <string> pathname))
          (note-buffer-changed-everywhere buffer nil)
          (setf (frame-last-command-type frame) :|file|)
          (when (resectionize-changed-sections buffer)
            (queue-redisplay window $display-all)        ; might want to redraw sections...
          ))
        (t
          (command-error "Couldn't save file %s"
                        (as <string> (buffer-default-pathname buffer)))))))
    (t
      (display-message window "No changes need to be saved for %s"
                      (as <string> (buffer-default-pathname buffer))))))
  (t
    (save-file-as frame))))

(define-command save-file-as frame
    "Save this buffer into a new file."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (do-save-file-as frame buffer)
  (when (resectionize-changed-sections buffer)
    (queue-redisplay window $display-all)        ; might want to redraw sections...
  ))

; This is split out so that frames can do "Save As" on buffers other
; than their own frame's buffer, for use in 'save-all-files'
(defmethod do-save-file-as
    ((frame <editor-state-mixin>) (buffer <basic-buffer>))
 (declare (dylan-results (pathname (false-or <pathname>))))
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((home (cond ((composite-buffer? buffer) (section-home-buffer (line-section (bp-line (point)))))
      (t buffer)))))
  (let ((default (buffer-default-pathname home))))
  (let ((type (source-file-type (buffer-major-mode home)))))
  (let ((pathname (new-file-dialog window :default default :default-type type))))
  (let ((result nil)))
  (when pathname
    (with-busy-cursor window
      (setf result (save-buffer-as (source-container-class pathname) buffer pathname
                               :frame frame)))
    (cond (result
      (when (and (not (file-buffer? buffer)) (not (special-purpose-buffer? buffer)))
        ; If we saved out a simple non-file buffer, "upgrade" it
        ; to be a file buffer by creating a new (saved) file buffer
        ; and killing the old buffer
        (let ((new-buffer (as-file-buffer <file-buffer> buffer result (frame-editor frame)))))
        ; Kill the old buffer gently and select the new one
        (let ((editor (frame-editor frame))))
        (remove! (editor-buffers editor) buffer)
        (loop for window :: <basic-window> in editor-windows (editor) do
          (let ((buffers (window-selected-buffers window))))
          (let ((entry (find-element buffers (lambda (s) (eq (selection-buffer s) buffer))))))
          (when entry
            (remove! buffers entry))
          (when (eq (window-buffer window) buffer)
            (select-buffer window new-buffer)))
        (queue-redisplay window $display-all)
        (setf buffer new-buffer))
      (note-buffer-changed-everywhere buffer nil)
      (display-buffer-name-everywhere buffer)
      (display-message window "Saved to %s" (as <string> result)))
    (t
      (command-error "Couldn't save file %s" (as <string> pathname)))))
  (setf (frame-last-command-type frame) :|file|)
  result)

(define-command save-all-files
  frame , &key reason :: false-or (<string>) , buffers :: false-or (<sequence>)
    "Save all buffers, even if they're not modified or not file-buffers."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  ;--- It's not standard on Windows to prompt during Save All, but
  ;--- until we are smarter about only saving new or modified buffers,
  ;--- that's what we do to avoid saving unmodified buffers
  (multiple-value-bind (buffers no-buffers?) (save-buffers-dialog window :reason reason :buffers buffers))
  (cond (no-buffers?
    (display-message window "No documents need to be saved"))
  (t
    (dylan-select buffers
      nil => nil
      :|cancel| => nil
      otherwise =>
        (do-save-all-files frame buffers (curry display-message window)))))
  (funcall ;--- This should 'display-buffer-name' for all for all editor windows
  ;--- Fix D-environment-editor-backends-deuce!deuce-backend.dylan, too
  display-buffer-name window buffer)
  (setf (frame-last-command-type frame) :|file|))

(defmethod do-save-all-files
    ((frame <editor-state-mixin>) (buffers <sequence>)
     (display-message-function <function>)) (declare (dylan-results))
  ; We dynamic-bind *editor-frame* for 'save-buffer', in case we're being
  ; called from a thread where it's not bound (e.g., when DW is saving all
  ; files as the last project window is closing).  We don't need to bind
  ; *buffer*, since 'save-buffer' does that itself.
  (dynamic-bind (equal *editor-frame* frame)
    (loop for buffer :: <basic-buffer> in buffers do
      (try-to-save-buffer frame buffer display-message-function))))

(defmethod try-to-save-buffer
    ((frame <editor-state-mixin>) (buffer <basic-buffer>)
     (display-message-function <function>))
 (declare (dylan-results (pathname (false-or <pathname>))))
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((name (as <string> (or (buffer-pathname buffer) (buffer-name buffer))))))
  (let ((pathname (block
        (cond ((file-buffer? buffer)
          (with-busy-cursor window
            (let ((pathname (save-buffer buffer :frame frame))))
            (when pathname
              (note-buffer-changed-everywhere buffer nil))
            pathname))
        (t
          (do-save-file-as frame buffer)))
      (dylan-exception <command-error>
        (command-error "Couldn't save file %s" (as <string> name))
        nil)))))
  (when pathname
    (display-message-function "Saved %s" (as <string> name)))
  pathname)


; A bit of a misnomer -- it actually reverts the contents of the _buffer_
(define-command revert-file frame
    "Revert the contents of this buffer to its initial state."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((container (buffer-source-container buffer))))
  (let ((pathname (and container (container-pathname container)))))
  (cond ((and (and (file-buffer? buffer) pathname) (not (file-exists? pathname)))
    (funcall ; If the file is gone, don't revert
    warning-dialog window "%s no longer exists on disk; revert cancelled."
                   (as <string> pathname)))
  (t
    (when (or (not (buffer-modified? buffer))
          (yes-or-no-dialog window "The document is modified; really revert it?"))
      (let ((line (bp->line-index (point)))))
      (with-busy-cursor window
        (when (revert-buffer buffer)
          (restore-previous-position buffer window line)
          (queue-redisplay window $display-all))))))
  (setf (frame-last-command-type frame) :|file|))

; Try to move to where we were before the buffer was reverted
(defmethod restore-previous-position
    ((buffer <basic-buffer>) (window <basic-window>) (line (false-or <integer>))) (declare (dylan-results))
  (multiple-value-bind ((tbp <basic-bp>) centering) (cond (line
        (let ((bp (line-index->bp buffer line))))
        (cond (bp (values bp :|center|))
        (t (values (interval-start-bp buffer) :|top|))))
      (t
        (values (interval-start-bp buffer) :|top|))))
  (let ((bp (make <bp> :line (bp-line tbp) :index (bp-index tbp) :buffer buffer))))
  (setf (window-point window) (as <permanent-bp> bp))
  (setf (window-mark window) nil)
  (recenter-window window (bp-line bp) centering)
  (setf (window-goal-x-position window) nil)
  (setf (window-total-lines window) nil)
  (queue-redisplay window $display-all)
  (note-buffer-changed-everywhere buffer nil))

; Another misnomer -- it's really just the interface to 'kill-buffer'
(define-command close-file frame
    "Close the buffer, offering to save its underlying file if it is modified."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  ; Only confirm when the command came from the keyboard and the
  ; user has got the confirmation policy turned on
  (let ((buffers (cond ((and (confirm-kill-buffer? (editor-policy (frame-editor frame)))
          (frame-command-character frame))        (funcall ; kludge-o-rama
        choose-buffers-dialog window
                              :title "Documents to Close"
                              :ok-label "&Close" :all-label "Close &All"
                              :buffer buffer))
      (t
        (vector buffer))))))
  (when buffers
    (let ((killed? nil)))
    (block break
      (loop for b in buffers do
        (unless (eq b buffer)                ; kill the current buffer last
          (let ((result (maybe-save-buffer window b))))
          (dylan-select result
            nil =>
              (funcall ; Note that this might exit in the one-frame-per-buffer policy...
              kill-buffer b :frame frame)
              (setf killed? t)
            t => nil
            :|cancel| => (break))))
      (when (member? buffer buffers)
        (let ((result (maybe-save-buffer window buffer))))
        (dylan-select result
          nil =>
            (kill-buffer buffer :frame frame)
            (setf killed? t)
          t => nil
          :|cancel| => (break))))
    (when killed?
      (queue-redisplay window $display-all)
      (display-buffer-name window (window-buffer window))))
  (setf (frame-last-command-type frame) :|file|))

(define-command print-file frame
    "Print the contents of the buffer."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (unless (maybe-save-buffer window buffer)
    (setf (funcall ;---*** Print the file
    frame-last-command-type frame) :|file|)))

; Returns #f if the "Save file" succeeded, #t if the save operation failed,
; or #"cancel" if the "Save file" query was cancelled by the user
(defmethod maybe-save-buffer
    ((window <basic-window>) (buffer <basic-buffer>))
 (declare (dylan-results (failed? (type-union <boolean> (singleton :|cancel|)))))
  ; Obviously if the buffer's not modified, we don't need save it.
  ; Less obviously, if it's a special-purpose buffer, the modification
  ; state is irrelevant -- we never offer to save it
  (cond ((or (not (buffer-modified? buffer))
      (special-purpose-buffer? buffer))
    nil)                                ; succeeded, after a fashion
  (t
    (let ((result (yes-no-or-cancel-dialog window "Do you want to save changes to %s?"
                                         (buffer-name buffer)))))
    (dylan-select result
      t =>                ; "Yes"
        (let ((pathname (try-to-save-buffer (window-frame window) buffer (curry display-message window)))))
        (not pathname)                ; pathname => succeeded, no pathname => failed
      nil => nil                ; "No"     => succeeded, after a fashion
      otherwise => :|cancel|        ; "Cancel" => failed
    ))))


; One more misnomer -- it sectionizes the contents of the _buffer_
(define-command sectionize-file frame
    "Sectionize the contents of this buffer."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (when (sectionize-buffer buffer)
    (queue-redisplay window $display-all))
  (setf (frame-last-command-type frame) :|file|))


(define-command mark-unmodified frame
    "Mark the current buffer as being unmodified."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (setf (buffer-modified? buffer) nil)
  (display-message window "Buffer marked unmodified")
  (setf (frame-last-command-type frame) :|file|))

(define-command toggle-read-only frame
    "Toggle the read-only status of a region or the entire buffer."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (cond ((mark)
    (let ((interval (make-interval (point) (mark)))))
    (let ((read-only? (interval-read-only? interval))))
    (setf (interval-read-only? interval) (not read-only?))
    (display-message window
                    (cond (read-only? "Region now writable") (t "Region now read-only"))))
  (t
    (let ((read-only? (buffer-read-only? buffer))))
    (setf (buffer-read-only? buffer) (not read-only?))
    (display-message window
                    (cond (read-only? "Buffer now writable") (t "Buffer now read-only")))))
  (setf (frame-last-command-type frame) :|file|))


(define-command choose-buffer frame
    (concatenate 'string "Select a buffer to be shown in the current window.
"
    "With a numeric argument, creates a new non-file buffer.")
  (cond ((frame-numeric-arg-state frame)
    (new-buffer frame))
  (t
    (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
    (let ((buffer (choose-buffer-dialog window
                             :title "Select Document"
                             :buffer (previously-selected-buffer window 1)))) (declare (dylan-type buffer (false-or <basic-buffer>))))
    (when buffer
      (select-buffer-in-appropriate-window window buffer))
    (setf (frame-last-command-type frame) :|motion|)
    (funcall ; Do the redisplay right here so that we can tell it not to move
    ; the point.  Otherwise, Deuce will always recenter around the new
    ; point because we haven't yet computed the dlines for the newly
    ; selected buffer.  And that would break "poor man's source compare",
    ; which I would find very depressing...
    redisplay-window window :move-point? nil :move-viewport? t))))

(define-command switch-buffers frame
    "Switch to the N'th buffer in the set of recently selected buffers."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  ; N gives the number of buffers through which to rotate
  (let ((n (cond ((frame-numeric-arg-state frame) (frame-numeric-arg frame)) (t 2)))) (declare (dylan-type n <integer>)))
  (dylan-case
    (equal n 0) =>
      (let ((buffers (map selection-buffer (window-selected-buffers window)))))
      (let ((buffer (choose-buffer-dialog window
                               :title "Select Document"
                               :buffers buffers
                               :buffer (previously-selected-buffer window 1)))) (declare (dylan-type buffer (false-or <basic-buffer>))))
      (when buffer
        (select-buffer-in-appropriate-window window buffer))
    (> n 1) =>
      (let ((buffer (previously-selected-buffer window (- n 1)))))
      (cond (buffer
        (when (not (equal buffer (window-buffer window)))
          (select-buffer-in-appropriate-window window buffer)))
      (t
        (command-error "This window hasn't shown that many documents")))
    otherwise =>
      nil)
  (setf (frame-last-command-type frame) :|motion|)
  (funcall ; See comments in 'choose-buffer' above...
  redisplay-window window :move-point? nil :move-viewport? t))

(defmethod previously-selected-buffer
    ((window <basic-window>) (n <integer>)) (declare (dylan-results (buffer (false-or <basic-buffer>))))
  (let ((buffers (window-selected-buffers window))))
  (and (< n (size buffers))
  (selection-buffer (aref buffers n))))

(define-command new-buffer frame
    "Create a new non-file buffer to be shown in the current window."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((name (new-buffer-dialog window))))
  (when name
    (let ((editor (frame-editor frame))))
    (let ((buffer (make-empty-buffer <non-file-buffer>
                                   :name (and (not (empty? name)) name)
                                   :major-mode (find-mode <text-mode>)
                                   :editor editor))))
    (select-buffer-in-appropriate-window window buffer))
  (setf (frame-last-command-type frame) :|motion|))


;/ Configuration

(define-command choose-configuration frame
    "Set up various configuration parameters"
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((editor (frame-editor frame))))
  (let ((old-policy (editor-policy editor))))
  (let ((new-policy (configuration-dialog window))))
  (when new-policy
    (setf (editor-policy editor) new-policy)
    (when (not (eq (command-set-policy new-policy) (command-set-policy old-policy)))
      (install-command-set editor (command-set-policy new-policy)))
    (loop for window :: <basic-window> in editor-windows (editor) do
      (window-note-policy-changed window new-policy old-policy)
      (redisplay-window window))))


;/ Language (major mode) based commands

(define-command start-of-definition frame
    "Move to the beginning of the current language definition."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((bp (point))))
  (push-point-pdl! window bp)
  (let ((line (section-defining-line (line-section (bp-line bp))))))
  (when (eq (bp-line bp) line)
    ; Already at the beginning of this definition, move to the previous one
    (let ((node (line-node line))))
    (let ((prev (and node (node-previous node)))))
    (when prev
      (setf line (section-defining-line (node-section prev)))))
  (move-point! line :index 0)
  (queue-redisplay window $display-point :centering -1)
  (setf (frame-last-command-type frame) :|motion|))

(define-command end-of-definition frame
    "Move to the end of the current language definition."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((bp (point))))
  (push-point-pdl! window bp)
  (let ((line (section-end-line (line-section (bp-line bp))))))
  (when (eq (bp-line bp) line)
    ; Already at the end of this definition, move to the next one
    (let ((node (line-node line))))
    (let ((next (and node (node-next node)))))
    (when next
      (setf line (section-end-line (node-section next)))))
  (move-point! line :index 0)
  (queue-redisplay window $display-point :centering 1)
  (setf (frame-last-command-type frame) :|motion|))


(define-command edit-definition frame
    "Edit the named definition."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((interval (selected-language-object))))
  (let ((name (unless (mark)
        (let ((name (edit-definition-dialog window (as <string> interval)))))
        (or name (error (make <command-error> :window window)))))))
  (unless (do-edit-definition (buffer-major-mode buffer) interval window :name name)
    (command-error "Couldn't find the definition for %s" (as <string> interval)))
  (setf (frame-last-command-type frame) :|motion|))


(define-command complete-name frame
    "Perform completion of the name at the current point."
  (do-completion frame do-complete-name)
  (setf (frame-last-command-type frame) :|complete|))

(define-command dynamic-complete-name frame
    "Expand the word at the current point \"dynamically\"."
  (let ((state (reset-dynamic-completion-state frame))))
  (do-completion frame do-complete-dynamically :completion-state state)
  (setf (frame-last-command-type frame) :|dynamic-complete|))

(defmethod do-completion
    ((frame <editor-state-mixin>)
     (completer <function>) &rest completer-args) (declare (dylan-results))
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (multiple-value-bind (sbp ebp) (atom-under-bp (point)))
  (let ((interval (make-interval sbp ebp :in-order? t))))
  (check-read-only interval)
  (multiple-value-bind (completion ambiguous?) (apply completer (buffer-major-mode buffer) interval window
            :menu? (not (eq (frame-numeric-arg-state frame) nil)) completer-args))
  (dylan-case
    (not completion) =>
      (command-error "No completion for \"%s\"" (as <string> interval))
    (eq completion t) =>
      nil
    (string-equal? completion (as <string> interval)) =>
      (move-point! ebp)
    otherwise =>
      (queue-redisplay window $display-line
                      :line (bp-line sbp) :index (bp-index sbp) :centering nil)
      (with-change-recording buffer <replace-change-record>
                             :interval interval :moving? t
        (delete! interval)
        (let ((ebp (insert-moving! sbp completion))))
        (move-point! ebp)))
  (when (and completion ambiguous?)
    (display-message window "The completion for \"%s\" was ambiguous"
                    (as <string> interval))))


(define-command show-value frame
    "Show the value of the selected language object."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((interval (selected-language-object))))
  (setf (funcall ;---*** Do this via major mode
  frame-last-command-type frame) :|browse|))

(define-command describe-object frame
    "Describe the value of the selected language object."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((interval (selected-language-object))))
  (let ((name (unless (mark)
        (let ((name (edit-definition-dialog window (as <string> interval)
                                          :title "Describe Object"))))
        (or name (error (make <command-error> :window window)))))))
  (unless (do-describe-object (buffer-major-mode buffer) interval window :name name)
    (command-error "Couldn't describe %s" (as <string> interval)))
  (setf (frame-last-command-type frame) :|browse|))

(define-command browse-object frame
    "Browse the value of the selected language object."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((interval (selected-language-object))))
  (let ((name (unless (mark)
        (let ((name (edit-definition-dialog window (as <string> interval)
                                          :title "Browse Object"))))
        (or name (error (make <command-error> :window window)))))))
  (unless (do-browse-object (buffer-major-mode buffer) interval window :name name)
    (command-error "Couldn't browse %s" (as <string> interval)))
  (setf (frame-last-command-type frame) :|browse|))

(define-command browse-class frame
    "Browse the class of the selected language object."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((interval (selected-language-object))))
  (let ((name (unless (mark)
        (let ((name (edit-definition-dialog window (as <string> interval)
                                          :title "Browse Class"))))
        (or name (error (make <command-error> :window window)))))))
  (unless (do-browse-class (buffer-major-mode buffer) interval window :name name)
    (command-error "Couldn't browse the class of %s" (as <string> interval)))
  (setf (frame-last-command-type frame) :|browse|))

(define-command browse-function frame
    "Browse the generic function of the selected language object."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((interval (selected-language-object))))
  (let ((name (unless (mark)
        (let ((name (edit-definition-dialog window (as <string> interval)
                                          :title "Browse Function"))))
        (or name (error (make <command-error> :window window)))))))
  (unless (do-browse-function (buffer-major-mode buffer) interval window :name name)
    (command-error "Couldn't browse the function %s" (as <string> interval)))
  (setf (frame-last-command-type frame) :|browse|))

(defun selected-language-object
    () (declare (dylan-results (interval <basic-interval>)))
  (multiple-value-bind (sbp ebp) (cond ((mark) (order-bps (point) (mark))) (t (atom-under-bp (point)))))
  (make-interval sbp ebp :in-order? t))


(define-command show-arglist frame
    "Show the parameter list of the selected language object."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((interval (cond ((mark) (make-interval (point) (mark)))
      (t (relevant-function-interval (point)))))))
  (let ((name (unless (mark)
        (let ((name (edit-definition-dialog window (as <string> interval)
                                          :title "Show Parameters"))))
        (or name (error (make <command-error> :window window)))))))
  (unless (do-show-arglist (buffer-major-mode buffer) interval window :name name)
    (command-error "Couldn't show the parameters for %s" (as <string> interval)))
  (setf (frame-last-command-type frame) :|browse|))

(define-command show-documentation frame
    "Show the on-line documentation for the selected language object."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((interval (selected-language-object))))
  (let ((name (unless (mark)
        (let ((name (edit-definition-dialog window (as <string> interval)
                                          :title "Show Documentation"))))
        (or name (error (make <command-error> :window window)))))))
  (unless (do-show-documentation (buffer-major-mode buffer) interval window :name name)
    (command-error "Couldn't show the documentation for %s" (as <string> interval)))
  (setf (frame-last-command-type frame) :|browse|))


(define-command evaluate-definition frame
    "Interactively compile the current definition."
  (let ((interval (definition-interval (point)))))
  (compile-to-core frame interval "definition"))

(define-command evaluate-region frame
    (concatenate 'string "Interactively compile the selection, or the current definition if there's no selection.
"
    "With a numeric argument, compiles the entire buffer.")
  (cond ((frame-numeric-arg-state frame)
    (evaluate-buffer frame))
  (t
    (multiple-value-bind (interval what) (cond ((mark)
          (values (make-interval (point) (mark)) "region"))
        (t
          (values (definition-interval (point)) "definition"))))
    (compile-to-core frame interval what))))

(define-command evaluate-buffer frame
    "Interactively compile the entire buffer."
  (let ((buffer (frame-buffer frame))))
  (let ((interval (make-interval (interval-start-bp buffer) (interval-end-bp buffer)))))
  (compile-to-core frame interval "buffer"))

(defmethod compile-to-core
    ((frame <editor-state-mixin>) interval what) (declare (dylan-results))
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (display-message window "Compiling %s... " what)
  (do-compile-to-core (buffer-major-mode buffer) interval)
  (display-message window "Compiling %s... compiled" what)
  (setf (frame-last-command-type frame) :|compile|))


(define-command macroexpand-region frame
    (concatenate 'string "Macroexpand the selection, or the current definition if there's no selection.
"
    "With a numeric argument, inserts the expansion into a \"results\" buffer.")
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((interval (cond ((mark) (make-interval (point) (mark)))
                 (t (definition-interval (point)))))))
  (let ((stream (make <string-stream> :direction :|output|))))
  (do-macroexpand (buffer-major-mode buffer) interval stream)
  (let ((expansion (stream-contents stream))))
  (cond ((frame-numeric-arg-state frame)
    ;---*** Display the expansion somewhere
    nil)
  (t
    (with-change-recording buffer <paste-change-record> :start-bp (interval-end-bp interval)
      (let ((bp1 (interval-end-bp interval))))
      (let ((bp2 (insert! bp1 expansion))))
      (move-point! bp1)
      (move-mark! bp2))
    (queue-redisplay window $display-all)))
  (setf (frame-last-command-type frame) :|compile|))


(define-command compile-file frame
    "Compile the indicated file."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((home (cond ((composite-buffer? buffer) (section-home-buffer (line-section (bp-line (point)))))
      (t buffer)))))
  (let ((default (and home (buffer-default-pathname home)))))
  (let ((type (and home (source-file-type (buffer-major-mode home))))))
  (let ((pathname (open-file-dialog window :default default :default-type type))))
  (when pathname
    (let ((mode (find-mode-from-pathname pathname))))
    (when (compilation-supported? mode)
      (display-message window "Compiling file... ")
      (do-compile-file mode pathname)
      (display-message window "Compiling file... compiled")))
  (setf (frame-last-command-type frame) :|compile|))

(define-command load-file frame
    "Load the indicated file."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((home (cond ((composite-buffer? buffer) (section-home-buffer (line-section (bp-line (point)))))
      (t buffer)))))
  (let ((default (and home (buffer-default-pathname home)))))
  (let ((type (and home (binary-file-type (buffer-major-mode home))))))
  (let ((pathname (open-file-dialog window :default default :default-type type))))
  (when pathname
    (let ((mode (find-mode-from-pathname pathname))))
    (when (compilation-supported? mode)
      (display-message window "Loading file... ")
      (do-load-file mode pathname)
      (display-message window "Loading file... loaded")))
  (setf (frame-last-command-type frame) :|compile|))


(define-command parse-project frame
    "Partially compile the project associated with this buffer."
  (build-buffer-project frame :|project-parse| "Partially compiling" "compiled"))

(define-command compile-project frame
    "Compile the project associated with this buffer."
  (build-buffer-project frame :|project-compile| "Compiling" "compiled"))

(define-command clean-compile-project frame
    "Cleanly recompile the project associated with this buffer."
  (build-buffer-project frame :|project-clean-compile| "Cleanly compiling" "compiled"))

(define-command link-project frame
    "Link the project associated with this buffer."
  (build-buffer-project frame :|project-link| "Linking" "linked"))

(define-command build-project frame
    "Build (compile then link) the project associated with this buffer."
  (build-buffer-project frame :|project-build| "Building" "built"))

(define-command clean-build-project frame
    "Cleanly build (clean compile then link) the project associated with this buffer."
  (build-buffer-project frame :|project-clean-build| "Cleanly building" "built"))

(defmethod build-buffer-project
    ((frame <editor-state-mixin>) (scope <symbol>) what what-done) (declare (dylan-results))
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((mode (buffer-major-mode buffer))))
  (when (compilation-supported? mode)
    (funcall ; display-message(window, "%s project... ", what);
    do-build-project (buffer-major-mode buffer) buffer scope)
    ; display-message(window, "%s project... %s", what, what-done)
  )
  (setf (frame-last-command-type frame) :|compile|))


;/ Browsing commands

(define-command edit-class-subclasses frame
    "Create a browsing buffer containing the subclasses of a class."
  (make-definition-browser frame :|class-subclasses|
                          :buffer-class <subclasses-browsing-buffer>))

(define-command edit-class-superclasses frame
    "Create a browsing buffer containing the superclasses of a class."
  (make-definition-browser frame :|class-superclasses|
                          :buffer-class <superclasses-browsing-buffer>))

(define-command edit-class-methods frame
    "Create a browsing buffer containing the methods of a class."
  (make-definition-browser frame :|class-methods|
                          :buffer-class <class-methods-browsing-buffer>))

(define-command edit-generic-function-methods frame
    "Create a browsing buffer containing the methods of a generic function."
  (make-definition-browser frame :|generic-function-methods|
                          :buffer-class <generic-function-methods-browsing-buffer>))

(define-command edit-callers frame
    "Create a browsing buffer containing the callers of a function."
  (make-definition-browser frame :|function-callers|
                          :buffer-class <callers-browsing-buffer>))

(define-command edit-callees frame
    "Create a browsing buffer containing the callees of a function."
  (make-definition-browser frame :|function-callees|
                          :buffer-class <callees-browsing-buffer>))

(defmethod make-definition-browser
    ((frame <editor-state-mixin>) (what <symbol>) &key buffer-class)
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((mode (buffer-major-mode buffer))) (declare (dylan-type mode <major-mode>)))
  (let ((editor (frame-editor frame))))
  (let ((interval (selected-language-object))))
  (multiple-value-bind (definition name-key generator major-mode node-class) (definition-browser-parameters mode interval what))
  (when definition
    (let ((buffer (make-empty-buffer buffer-class
                                   :name (as <string> what)
                                   :definition definition
                                   :name-key name-key
                                   :generator generator
                                   :major-mode major-mode
                                   :node-class node-class
                                   :editor editor))))
    (with-busy-cursor window
      (revert-buffer buffer))
    (select-buffer-in-appropriate-window window buffer))
  (setf (frame-last-command-type frame) :|file|))


;/ Debugging redisplay

(define-command redisplay-toggle-bitblt frame
    "Toggle the state of bitblt scrolling."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (setf $scroll-with-bitblt? (not $scroll-with-bitblt?))
  (display-message window (cond ($scroll-with-bitblt?
                            "Bitblt scrolling enabled")
                          (t
                            "Bitblt scrolling disabled"))))

(define-command redisplay-toggle-debugging frame
    "Toggle the state of display debugging."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (setf $debug-redisplay? (not $debug-redisplay?))
  (setf $debug-scrolling? $debug-redisplay?)
  (display-message window (cond ($debug-redisplay?
                            "Redisplay debugging enabled")
                          (t
                            "Redisplay debugging disabled"))))

; Unattached Dylan comments
                ; so we can set it to #f below...
    
