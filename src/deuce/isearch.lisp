;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Emacs-style incremental searching

; As you type characters, they are processed as follows:
;  - Ordinary characters are added to the search string, and then Deuce
;    looks for next occurrence of the search string in the current direction.
;    If you type this command immediately after the first control-s or control-r,
;    the character replaces the old search string rather than augmenting it.
;  - Control-s means to reuse the previous search string and search forward for
;    next occurrence.  If done after a failed search, wrap the search and try again.
;  - Control-r means to reuse the previous search string and search backward for
;    next occurrence.  If done after a failed search, wrap the search and try again.
;  - Backspace means to remove the last character from the search string and
;    restore the caret position to the previous successful position.
;  - Control-w means to grab the remainder of the word (not atom!) at the current
;    caret position, and add it to the search string.  Don't do another search yet.
;  - Control-y means means grab the top of the kill ring and add it to the search
;    ring.  Don't do another search yet.
;  - Control-q can be used to quote a bucky character to search for it.
;  - Control-g -- if done after a failed search, undo as many characters as
;    necessary to get back to the last point and search string contents that
;    succeeded.  If done after a successful search, abort the search and return
;    the caret to its location before the search was started.
;  - Other bucky characters terminate the search and are then executed normally.

(define-command incremental-search-forward frame
    "Start an incremental search, searching forward."
  (cond ((use-isearch? (editor-policy (frame-editor frame)))
    (start-incremental-search frame :direction :|forward|))
  (t
    (find-next-string frame))))

(define-command incremental-search-backward frame
    "Start an incremental search, searching backward."
  (cond ((use-isearch? (editor-policy (frame-editor frame)))
    (start-incremental-search frame :direction :|backward|))
  (t
    (find-previous-string frame))))


(defconstant <incremental-search-state> (one-of :|input| :|continue| :|fail| :|wrap| :|wrap-fail|))

(defclass <incremental-search-entry> (<object>) ((dylan-slot
  sealed constant slot %start-bp :: <basic-bp> ,
    :required-init-keyword :start-bp) (dylan-slot
  sealed constant slot %string :: <byte-string> ,
    :required-init-keyword :string) (dylan-slot
  sealed slot %state :: <incremental-search-state> = :|input| ,
    :init-keyword :state)) (declare (dylan-modifiers sealed)))


(defmethod start-incremental-search
    ((frame <editor-state-mixin>)
     &key (direction <incremental-search-direction>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (frame-isearch-trail frame) (list))
  (setf (frame-isearch-direction frame) direction)
  (setf (frame-isearch-move-mark? frame) (not (mark)))        (funcall ; if a mark is set, don't ever move it
  display-isearch-message frame))

(defmethod finish-incremental-search
    ((frame <editor-state-mixin>) &key keep-mark?) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (unless keep-mark?
    (clear-mark! :window window :redisplay? t))
  (let ((trail (frame-isearch-trail frame))))
  (let ((entry (cond ((empty? trail) nil) (t (head trail))))))
  (let ((string (cond (entry (%string entry)) (t "")))))
  (setf (frame-isearch-last-string frame) string)
  (setf (frame-isearch-trail frame) (list))
  (setf (frame-isearch-direction frame) nil))


;---*** This won't interact properly with keyboard macro recording!
(defmethod continue-incremental-search
    ((frame <editor-state-mixin>) &key keysym) (declare (dylan-modifiers sealed)) (declare (dylan-results (finished? <boolean>)))
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((char (frame-command-character frame))))
  (let ((bits (frame-command-modifiers frame))))
  (let ((trail (frame-isearch-trail frame))))
  (let ((entry (cond ((empty? trail) nil) (t (head trail))))))
  (multiple-value-bind (string state) (cond (entry (values (%string entry) (%state entry))) (t (values "" nil))))
  (let ((move-mark? (frame-isearch-move-mark? frame))))
  (local (local-method add-entry ((string <byte-string>)) (declare (dylan-results))
          (let ((entry (make <incremental-search-entry>
                   :start-bp (copy-bp (window-point window))
                   :string string
                   :state (or state :|input|)))) (declare (dylan-type entry <incremental-search-entry>)))
          (setf trail (pair entry trail))
          (setf (frame-isearch-trail frame) trail))
        (local-method add-to-search-string ((new <byte-string>) &key (prepend? nil)) (declare (dylan-results))
          (let ((offset (size string))))
          (let ((string (cond (prepend? (concatenate-as <byte-string> new string))
              (t (concatenate-as <byte-string> string new))))))
          (add-entry string)
          (unless (or (eq state :|fail|) (eq state :|wrap-fail|))
            (incremental-search frame :offset offset))
          (display-isearch-message frame)))
  (dylan-case
    (and char (equal (logand bits (logior $control-key $meta-key $super-key)) 0)) =>
      (let ((new (make <byte-string> :size 1 :fill char))))
      (add-to-search-string new)
      nil
    (eq keysym :|backspace|) =>
      (when entry
        (let ((reverse? (eq (frame-isearch-direction frame) :|backward|))))
        (dylan-select state
          :|input| , :|fail| , :|wrap-fail| =>
            (setf ; If the last isearch command was some input, remove the last bit
            ; of input and back up
            trail (tail trail))
            (setf (frame-isearch-trail frame) trail)
            (let ((bp (%start-bp entry))))
            (let ((entry (cond ((empty? trail) nil) (t (head trail))))))
            (let ((string (and entry (%string entry)))))
            (let ((length (and string (size string)))))
            (multiple-value-bind (pbp mbp) (dylan-case
                  (not length) => (values bp bp)
                  reverse? => (values (move-over-characters bp (- length)) bp)
                  otherwise => (values bp (move-over-characters bp (- length)))))
            (when (and move-mark? (or (not length) (not (equal (window-mark window) mbp))))
              (clear-mark! :window window :redisplay? t))
            (move-point! pbp :window window)
            (when move-mark?
              (cond ((equal mbp pbp)
                (clear-mark! :window window))
              (t
                (move-mark! mbp :window window))))
            (queue-redisplay window $display-point :centering 0)
            (redisplay-window window)
            (display-isearch-message frame)
          :|continue| , :|wrap| =>
            (let ((success? (incremental-search frame :limit (%start-bp entry) :reverse? (not reverse?)))))
            (unless success?
              (setf (%state entry) :|input|))
            (display-isearch-message frame)))
      nil
    (eq keysym :|escape|) =>
      (finish-incremental-search frame :keep-mark? t)
      nil
    (equal bits $control-key) =>
      (dylan-select char by =
        #\s =>
          (when (and (not entry) (frame-isearch-last-string frame))
            (add-entry (frame-isearch-last-string frame)))
          (cond ((empty? trail)
            (display-isearch-error frame))
          (t
            (let ((entry (head trail))) (declare (dylan-type entry <incremental-search-entry>)))
            (cond ((eq (frame-isearch-direction frame) :|forward|)
              (when (or (eq state nil) (eq state :|input|))
                (setf (%state entry) :|continue|)))
            (t
              (setf (frame-isearch-direction frame) :|forward|)
              (setf (%state entry) :|continue|)))
            (incremental-search frame)
            (display-isearch-message frame)))
          nil
        #\r =>
          (when (and (not entry) (frame-isearch-last-string frame))
            (add-entry (frame-isearch-last-string frame)))
          (cond ((empty? trail)
            (display-isearch-error frame))
          (t
            (let ((entry (head trail))) (declare (dylan-type entry <incremental-search-entry>)))
            (cond ((eq (frame-isearch-direction frame) :|backward|)
              (when (or (eq state nil) (eq state :|input|))
                (setf (%state entry) :|continue|)))
            (t
              (setf (frame-isearch-direction frame) :|backward|)
              (setf (%state entry) :|continue|)))
            (incremental-search frame)
            (display-isearch-message frame)))
          nil
        #\w =>
          (let ((n (cond ((eq (frame-isearch-direction frame) :|backward|) -1) (t 1)))))
          (let ((bp1 (window-point window))))
          (let ((bp2 (or (and (empty? trail) (window-mark window)) (move-over-words bp1 n)))))
          (let ((new (as <byte-string> (make-interval bp1 bp2)))))
          (add-to-search-string new :prepend? (< n 0))
          nil
        #\y =>
          (let ((elt (history-top (editor-kill-history (frame-editor frame))))))
          (let ((new (and elt (as <byte-string> elt)))))
          (cond (new
            (add-to-search-string new))
          (t
            (display-isearch-error frame)))
          nil
        #\q =>
          (let ((char (read-character window))))
          (let ((new (make <byte-string> :size 1 :fill char))))
          (add-to-search-string new)
          nil
        #\g =>
          (let ((entry (cond ((empty? trail) nil) (t (last trail))))))
          (when entry
            (move-point! (%start-bp entry) :window window))
          (funcall ; Redisplay by hand, because 'command-error' won't do it for us
          clear-mark! :window window)
          (queue-redisplay window $display-point :centering 0)
          (redisplay-window window)
          (finish-incremental-search frame)
          (command-error "Search cancelled")
          nil
        otherwise =>
          (funcall ; Unknown control character, process it as a command
          ; Keep the mark if the user had one set before the search started,
          ; otherwise clear it
          finish-incremental-search frame :keep-mark? (not move-mark?))
          t)
    otherwise =>
      (funcall ; Unknown bucky character, process it as a command
      finish-incremental-search frame :keep-mark? (not move-mark?))
      t))

(defmethod incremental-search
    ((frame <editor-state-mixin>)
     &key offset limit
          (reverse? (eq (frame-isearch-direction frame) :|backward|))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (success? <boolean>)))
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((trail (frame-isearch-trail frame))))
  (let ((entry (head trail))) (declare (dylan-type entry <incremental-search-entry>)))
  (multiple-value-bind (string state) (values (%string entry) (%state entry)))
  (let ((move-mark? (frame-isearch-move-mark? frame))))
  (local (local-method mark-result ((bp <basic-bp>)) (declare (dylan-results))
          (let ((length (size string))))
          (multiple-value-bind (pbp mbp) (cond (reverse? (values bp (move-over-characters bp length)))
              (t (values (move-over-characters bp length) bp))))
          (when (and move-mark? (not (equal (window-mark window) mbp)))
            (clear-mark! :window window :redisplay? t))
          (move-point! pbp :window window)
          (when move-mark?
            (move-mark! mbp :window window))
          (queue-redisplay window $display-point :centering 0)
          (redisplay-window window)))
  (unless (eq state :|wrap-fail|)
    (let ((bp (cond ((eq state :|fail|)
          (setf state :|wrap|)
          (cond (reverse? (interval-end-bp buffer))
          (t (interval-start-bp buffer))))
        (t
          (let ((bp (window-point window))))
          (dylan-case
            (and offset reverse?) => (move-over-characters bp (+ offset 1))
            (and offset (not reverse?)) => (move-over-characters bp (- (+ offset 1)))
            otherwise => bp))))))
    (let ((bp (search bp string :test char-equal? :reverse? reverse?))))
    (let ((success? (cond (limit
          (cond (reverse?
            (and bp (not (bp-less? bp limit))))
          (t
            (and bp (bp-less? bp limit)))))
        (t
          (and bp t))))))
    (cond (success?
      (mark-result bp))
    (t
      (when move-mark?
        (clear-mark! :window window :redisplay? t))
      (cond ((eq state :|wrap|) (setf state :|wrap-fail|))
      (t (setf state :|fail|)))
      (let ((kbdmac (frame-keyboard-macro frame))))
      (when (and kbdmac (not (keyboard-macro-closed? kbdmac)))
        (command-error "Search failed"))))
    (setf (%state entry) state)
    success?))


(defmethod display-isearch-message
    ((frame <editor-state-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (do-display-isearch-message frame display-message))

(defmethod display-isearch-error
    ((frame <editor-state-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (do-display-isearch-message frame display-error-message))

(defmethod do-display-isearch-message
    ((frame <editor-state-mixin>) (function <function>)) (declare (dylan-results))
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((trail (frame-isearch-trail frame))))
  (let ((entry (cond ((empty? trail) nil) (t (head trail))))))
  (multiple-value-bind (string state) (cond (entry (values (%string entry) (%state entry))) (t (values "" nil))))
  (let ((reverse? (eq (frame-isearch-direction frame) :|backward|))))
  (function window "%s%s%s"
           (dylan-select state
             :|fail| => "Failing "
             :|wrap| => "Wrapped "
             :|wrap-fail| => "Failing wrapped "
             otherwise => "")
           (cond (reverse? "I-search backward: ")
           (t "I-search: ")) string))
