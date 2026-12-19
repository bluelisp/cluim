;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Editors

(define-protocol <<editor>>
  getter (editor-frames
    editor :: <editor>) (=> frames :: <stretchy-sequence>)
  setter (editor-frames-setter
    frames :: <stretchy-sequence> editor :: <editor>)
 (=> frames :: <stretchy-sequence>)
  getter (editor-windows
    editor :: <editor>) (=> windows :: <stretchy-sequence>)
  setter (editor-windows-setter
    windows :: <stretchy-sequence> editor :: <editor>)
 (=> windows :: <stretchy-sequence>)
  getter (editor-buffers
    editor :: <editor>) (=> buffers :: <stretchy-sequence>)
  setter (editor-buffers-setter
    buffers :: <stretchy-sequence> editor :: <editor>)
 (=> buffers :: <stretchy-sequence>)
  getter (editor-source-containers
    editor :: <editor>) (=> containers :: <stretchy-collection>)
  setter (editor-source-containers-setter
    containers :: <stretchy-collection> editor :: <editor>)
 (=> containers :: <stretchy-collection>)
  getter (editor-kill-history
    editor :: <editor>) (=> history :: <kill-history>)
  getter (editor-lock
    editor :: <editor>) (=> lock :: <recursive-lock>))

; An <editor> is a class that maintains the global state for a set of
; editor frames.  For example, all the buffers managed by an editor have
; their redisplay tracked in all of the windows managed by the same editor.
; Deuce back-ends are expected to supply a concrete implementation class
; that is a subclass of <basic-editor>.
(defclass <basic-editor> (<editor>) ((dylan-slot
  ; Stretchy vectors are thread-safe, so we don't need to lock them
  sealed slot editor-frames :: <stretchy-object-vector> = make (<stretchy-vector>) ,
    :init-keyword :frames) (dylan-slot
  sealed slot editor-windows :: <stretchy-object-vector> = make (<stretchy-vector>) ,
    :init-keyword :windows) (dylan-slot
  sealed slot editor-buffers :: <stretchy-object-vector> = make (<stretchy-vector>) ,
    :init-keyword :buffers) (dylan-slot
  ;--- Should this be a case-insensitive string table?
  sealed slot editor-source-containers :: <string-table> = make (<string-table>) ,
    :init-keyword :containers) (dylan-slot
  sealed slot editor-kill-history :: <kill-history> = make (<kill-history>) ,
    :init-keyword :kill-history) (dylan-slot
  sealed slot editor-policy :: <editor-policy> = copy-policy ($default-editor-policy) ,
    :init-keyword :policy) (dylan-slot
  sealed constant slot editor-lock :: <recursive-lock> = make (<recursive-lock>)) (dylan-slot
  ; Cached tables for Boyer-Moore searching, shared by all frames
  sealed slot editor-search-string :: false-or (<byte-string>) = nil ,
    :setter %search-string-setter) (dylan-slot
  sealed slot editor-replace-string :: false-or (<byte-string>) = nil) (dylan-slot
  sealed slot editor-reverse-search? :: <boolean> = nil) (dylan-slot
  sealed slot editor-case-sensitive-search? :: <boolean> = nil) (dylan-slot
  sealed slot editor-whole-word-search? :: <boolean> = nil) (dylan-slot
  sealed slot editor-skip-table :: false-or (<vector>) = nil) (dylan-slot
  sealed slot editor-reoccurrence-table :: false-or (<vector>) = nil)) (declare (dylan-modifiers open abstract)))

(defclass <simple-editor> (<basic-editor>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<simple-editor>))
(define-domain initialize sealed <simple-editor>)

(defmethod editor-search-string-setter
    ((search-string (false-or <byte-string>)) (editor <basic-editor>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (search-string (false-or <byte-string>))))
  (unless (equal search-string (editor-search-string editor))
    (setf (%search-string ; Invalidate the Boyer-Moore search caches, but don't compute them
    ; until we need them
    editor) search-string)
    (setf (editor-skip-table editor) nil)
    (setf (editor-reoccurrence-table editor) nil)
    (loop for frame :: <editor-state-mixin> in editor-frames (editor) do
      (setf (frame-search-string-found? frame) nil))))


(defmethod find-buffer
    ((editor <basic-editor>) (name <byte-string>))
 (declare (dylan-results (buffer (false-or <basic-buffer>))))
  (find-buffer editor (lambda (b) (equal (buffer-name b) name))))

(defmethod find-buffer
    ((editor <basic-editor>) (test-function <function>))
  (find-element (editor-buffers editor) test-function))

(defmethod find-buffer-from-pathname
    ((editor <basic-editor>) (pathname <pathname>))
 (declare (dylan-results (buffer (false-or <basic-buffer>))))
  (let ((locator (as <file-locator> pathname))))
  (find-buffer editor (rcurry buffer-source-location-equals locator)))

(defmethod buffer-source-location-equals
    ((buffer <buffer>) (locator <file-locator>))
  nil)

(defmethod buffer-source-location-equals
    ((buffer <file-buffer-mixin>) (locator <file-locator>))
  (let ((buffer-pathname (container-pathname (buffer-source-container buffer)))))
  (equal locator (as <file-locator> buffer-pathname)))


;/ Editor frames

(defconstant <command-type> (one-of :|cancel| :|number|
             :|motion| :|line-motion| :|mark| :|scroll| :|display|
             :|insert| :|delete| :|kill| :|yank| :|yank-no-motion|
             :|undo| :|redo| :|file| :|compile| :|shell| :|macro|
             :|complete| :|dynamic-complete| :|browse|
             :|mail| :|version-control| nil))

(defconstant <argument-state> (one-of :|digits| :|sign| :|universal| :|universal-digits| :|universal-sign| nil))

(defconstant <incremental-search-direction> (one-of :|forward| :|backward| nil))

; Backend classes can add methods to this to be notified of a
; change in the search state.  The value is the buffer in which the
; search string was found.
(defgeneric frame-search-string-found?-setter
    ((found? (false-or <buffer>)) (frame <editor-frame>)) (declare (dylan-modifiers open)))
 (=> found? :: (false-or <buffer>))

; This class is separated out from <basic-editor-frame> because
; we sometimes want embedded panes to maintain all this stuff themselves
(defclass <editor-state-mixin> (<editor-frame>) ((dylan-slot
  ; Point back to the editor the owns this frame
  sealed slot frame-editor :: <basic-editor> = $null-editor ,
    :init-keyword :editor) (dylan-slot
  ; The current buffer and window
  sealed slot frame-buffer :: false-or (<basic-buffer>) = nil ,
    :init-keyword :buffer) (dylan-slot
  sealed slot frame-window :: false-or (<basic-window>) = nil ,
    :init-keyword :window) (dylan-slot
  ; The current command table, installed by the buffer's major mode
  sealed slot frame-command-set :: <command-set> = $standard-command-set ,
    :setter %command-set-setter ,
    :init-keyword :command-set) (dylan-slot
  ; State for reading of prefixed commands, e.g., c-X c-F
  sealed slot frame-command-state :: <command-table>
    = standard-command-table ($standard-command-set)) (dylan-slot
  sealed slot frame-command = nil) (dylan-slot
  sealed slot frame-command-character = nil) (dylan-slot
  sealed slot frame-command-modifiers :: <integer> = 0) (dylan-slot
  sealed slot frame-last-command = nil) (dylan-slot
  sealed slot frame-last-command-type :: <command-type> = nil) (dylan-slot
  ; Command hooks
  sealed slot frame-before-command-hooks = #()) (dylan-slot
  sealed slot frame-after-command-hooks = #()) (dylan-slot
  ; Accumulated argument state for commands
  sealed slot frame-numeric-arg :: <integer> = 1) (dylan-slot
  sealed slot frame-numeric-arg-state :: <argument-state> = nil) (dylan-slot
  ; Current keyboard macro, if any
  sealed slot frame-keyboard-macro :: false-or (<keyboard-macro>) = nil) (dylan-slot
  ; Incremental search state
  sealed slot frame-isearch-trail :: <list> = #()) (dylan-slot
  sealed slot frame-isearch-direction :: <incremental-search-direction> = nil) (dylan-slot
  sealed slot frame-isearch-move-mark? :: <boolean> = nil) (dylan-slot
  sealed slot frame-isearch-last-string :: false-or (<byte-string>) = nil) (dylan-slot
  ; Search&Replace state
  slot frame-search-string-found? :: false-or (<buffer>) = nil) (dylan-slot        ; _not_ sealed
  ; Dynamic completion state
  sealed slot frame-dynamic-completion-state = nil)) (declare (dylan-modifiers open abstract)))

(defmethod initialize
    ((frame <editor-state-mixin>) &key) (declare (dylan-results))
  (next-method)
  (let ((frames (editor-frames (frame-editor frame)))))
  (add! frames frame)
  (setf (frame-command-state frame) (standard-command-table (frame-command-set frame))))

(defmethod frame-command-set-setter
    ((command-set <command-set>) (frame <editor-state-mixin>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (command-set <command-set>)))
  (setf (%command-set frame) command-set)
  (setf (frame-command-state frame) (standard-command-table command-set))
  command-set)


; An editor frame is a single editor with a current buffer, displaying in
; a particular window.  The current buffer is one of the buffers managed
; by the owning <editor>.
; Deuce back-ends are expected to supply a concrete implementation class
; that is a subclass of <basic-editor-frame>.
(defclass <basic-editor-frame>
    (<editor-state-mixin>) () (declare (dylan-modifiers open abstract)))

(defclass <simple-editor-frame> (<basic-editor-frame>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<simple-editor-frame>))
(define-domain initialize sealed <simple-editor-frame>)


; NB: this may queue an exit event, and therefore not necessarily exit immediately
(defgeneric exit-editor ((frame <editor-frame>)) (declare (dylan-modifiers open))) (=>)

; Default method is a no-op
; In particular, embedded Deuce gadgets want this no-op behavior
(defmethod exit-editor ((frame <editor-frame>)) (declare (dylan-results))
  nil)


; The editor frame for "this" command loop
; The type is 'false-or' for bootstrapping reasons...
(defparameter *editor-frame* nil (declare (dylan-modifiers thread)) (declare (dylan-type *editor-frame* (false-or <editor-state-mixin>))))
