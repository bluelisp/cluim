;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Buffers

(define-protocol <<buffer>> <<interval>>
  getter (buffer-name
    buffer :: <buffer>) (=> name :: <string>)
  setter (buffer-name-setter
    name :: <string> buffer :: <buffer>) (=> name :: <string>)
  getter (buffer-pathname
    buffer :: <buffer>) (=> pathname :: (false-or <pathname>))
  setter (buffer-pathname-setter
    pathname :: (false-or <pathname>) buffer :: <buffer>) (=> pathname :: (false-or <pathname>))
  getter (buffer-default-pathname
    buffer :: <buffer>) (=> pathname :: <pathname>)
  getter (buffer-source-container
    buffer :: <buffer>) (=> container :: (false-or <source-container>))
  setter (buffer-source-container-setter
    container :: (false-or <source-container>) buffer :: <buffer>)
 (=> container :: (false-or <source-container>))
  getter (buffer-start-node
    buffer :: <buffer>) (=> node :: (false-or <node>))
  setter (buffer-start-node-setter
    node :: (false-or <node>) buffer :: <buffer>) (=> node :: (false-or <node>))
  getter (buffer-end-node
    buffer :: <buffer>) (=> node :: (false-or <node>))
  setter (buffer-end-node-setter
    node :: (false-or <node>) buffer :: <buffer>) (=> node :: (false-or <node>))
  getter (buffer-lock
    buffer :: <buffer>) (=> lock :: (false-or <recursive-lock>))
  getter (buffer-read-only?
    buffer :: <buffer>) (=> read-only? :: <boolean>)
  setter (buffer-read-only?-setter
    read-only? :: <boolean> buffer :: <buffer>) (=> read-only? :: <boolean>)
  getter (file-buffer?
    buffer :: <buffer>) (=> file? :: <boolean>)
  getter (saves-like-file-buffer?
    buffer :: <buffer>) (=> saves? :: <boolean>)
  getter (special-purpose-buffer?
    buffer :: <buffer>) (=> special-purpose? :: <boolean>)
  getter (buffer-anonymous?                ; could also be called 'buffer-invisible?'
    buffer :: <buffer>) (=> anonymous? :: <boolean>)
  getter (buffer-section-separator-style
    buffer :: <buffer>) (=> style :: <section-separator-style>)
  getter (buffer-major-mode
    buffer :: <buffer>) (=> mode :: <major-mode>)
  setter (buffer-major-mode-setter
    mode :: <major-mode> buffer :: <buffer>) (=> mode :: <major-mode>)
  getter (buffer-minor-modes
    buffer :: <buffer>) (=> modes :: <stretchy-sequence>)
  setter (buffer-minor-modes-setter
    modes :: <stretchy-sequence> buffer :: <buffer>) (=> modes :: <stretchy-sequence>)
  getter (buffer-undo-history
    buffer :: <buffer> &key section :: (false-or <section>))
 (=> history :: (false-or <undo-history>) buffer :: (false-or <buffer>))
  function (add-node!
    buffer :: <buffer> node :: <node> &key after) (=>)
  function (remove-node!
    buffer :: <buffer> node :: <node>) (=>)
  getter (buffer-modification-tick
    buffer :: <buffer>) (=> tick :: <integer>)
  setter (buffer-modification-tick-setter
    tick :: <integer> buffer :: <buffer>) (=> tick :: <integer>)
  getter (buffer-save-tick
    buffer :: <buffer>) (=> tick :: <integer>)
  setter (buffer-save-tick-setter
    tick :: <integer> buffer :: <buffer>) (=> tick :: <integer>)
  getter (buffer-modified?
    buffer :: <buffer>) (=> modified? :: <boolean>)
  setter (buffer-modified?-setter
    modified? :: <boolean> buffer :: <buffer>) (=> modified? :: <boolean>)
  getter (buffer-properties
    buffer :: <buffer>) (=> properties :: <sequence>)
  setter (buffer-properties-setter
    properties :: <sequence> buffer :: <buffer>) (=> properties :: <sequence>)
  getter (buffer-contents-properties
    buffer :: <buffer>) (=> properties :: <sequence>)
  setter (buffer-contents-properties-setter
    properties :: <sequence> buffer :: <buffer>) (=> properties :: <sequence>)
  getter (buffer-associated-buffers
    buffer :: <buffer>) (=> buffers :: <sequence>)
  setter (buffer-associated-buffers-setter
    buffers :: <sequence> buffer :: <buffer>) (=> buffers :: <sequence>)
  function (note-buffer-changed
    buffer :: <buffer>) (=>)
  getter (buffer-has-hard-sections?
    buffer :: <buffer>) (=> hard-sections? :: <boolean>)
  getter (buffer-contains-section?
    buffer :: <buffer> section :: <section>) (=> contains? :: <boolean>)
  getter (buffer-initial-point
    buffer :: <buffer> &key point :: (false-or <bp>)) (=> bp :: (false-or <bp>))
  getter (buffer-initial-mark
    buffer :: <buffer> &key mark :: (false-or <bp>)) (=> bp :: (false-or <bp>))
  getter (buffer-initial-line
    buffer :: <buffer> &key line :: (false-or <line>)) (=> line :: (false-or <line>))
  ; Higher level stuff
  function (sectionize-buffer
    buffer :: <buffer>) (=> sectionized? :: <boolean>)
  function (revert-buffer
    buffer :: <buffer> &key buffer-filler :: (false-or <function>) major-mode)
 (=> reverted? :: <boolean>)
  function (save-buffer
    buffer :: <buffer> &key frame editor)
 (=> pathname :: (false-or <pathname>) condition)        ; #f => failed to save
  function (save-buffer-as
    container-class buffer :: <buffer> pathname :: <pathname>
     &key frame editor format if-exists)
 (=> pathname :: (false-or <pathname>) condition)        ; #f => failed to save
  function (kill-buffer
    buffer :: <buffer> &key frame editor no-exit-frame) (=>)
  function (gc-buffer
    buffer :: <buffer>) (=>)
  ; Navigation
  function (line-next-in-buffer
    line :: <line> buffer :: (false-or <buffer>) &key skip-test)
 (=> next :: (false-or <line>))
  function (line-previous-in-buffer
    line :: <line> buffer :: (false-or <buffer>) &key skip-test)
 (=> prev :: (false-or <line>)))

; A buffer is used to group some set of data, and can be displayed in
; zero or more windows.  It contains a linked list of nodes which get
; created by some sort of generating function.
(defclass <basic-buffer> (<buffer>) ((dylan-slot
  sealed slot buffer-name :: <byte-string> = "" ,
    :setter %buffer-name-setter ,
    :init-keyword :name) (dylan-slot
  sealed slot buffer-start-node :: false-or (<basic-node>) = nil ,
    :init-keyword :start-node) (dylan-slot
  sealed slot buffer-end-node :: false-or (<basic-node>) = nil ,
    :init-keyword :end-node) (dylan-slot
  sealed slot buffer-read-only? :: <boolean> = nil ,
    :setter %read-only?-setter ,
    :init-keyword :read-only?) (dylan-slot
  ; Buffer modes
  sealed slot buffer-major-mode :: <major-mode> ,
    :required-init-keyword :major-mode) (dylan-slot
  sealed slot buffer-minor-modes :: <object-deque> = make (<deque>) ,
    :init-keyword :minor-modes) (dylan-slot
  sealed slot buffer-major-mode-undo-list :: <list> = #()) (dylan-slot
  ; The buffer is considered changed when the modification tick is greater
  ; than the save tick.  They are both initialized to the same value when
  ; the buffer is reverted.
  sealed slot buffer-modification-tick :: <integer> = *tick*) (dylan-slot
  sealed slot buffer-save-tick :: <integer> = *tick*) (dylan-slot
  sealed slot buffer-properties :: <list> = #() ,
    :init-keyword :properties) (dylan-slot
  sealed slot buffer-contents-properties :: <list> = #()) (dylan-slot
  ; All of the buffers associated with this buffer, e.g., a file buffer
  ; might have a list of all the composite buffers built from its sections
  sealed slot buffer-associated-buffers :: <list> = #()) (dylan-slot
  sealed constant slot buffer-lock :: false-or (<recursive-lock>) = nil ,
    :init-keyword :lock)) (declare (dylan-modifiers open abstract primary)))

(defmethod initialize
    ((buffer <basic-buffer>) &key (editor (frame-editor *editor-frame*))) (declare (dylan-results))
  (next-method)
  (let ((buffers (editor-buffers editor))))
  (setf (editor-buffers editor) (add! buffers buffer)))


; The currently selected buffer in "this" editor frame
; This is always kept in sync with 'frame-buffer(*editor-frame*)'
; The type is 'false-or' for bootstrapping reasons...
(defparameter *buffer* nil (declare (dylan-modifiers thread)) (declare (dylan-type *buffer* (false-or <basic-buffer>))))


; The default pathname to use for new file and save file dialogs
; This function exists because it's meant to return a default that
; won't cause these dialogs to explode, as would otherwise happen
; for hairy composite buffer names
(defmethod buffer-default-pathname
    ((buffer <basic-buffer>)) (declare (dylan-results (pathname <pathname>)))
  (or (buffer-pathname buffer) (buffer-name buffer)))

(defmethod buffer-name-setter
    ((name <byte-string>) (buffer <basic-buffer>))
 (declare (dylan-results (name <byte-string>)))
  (setf (%buffer-name buffer) name)
  (display-buffer-name-everywhere buffer)
  name)

(defmethod buffer-modified?
    ((buffer <basic-buffer>)) (declare (dylan-results (modified? <boolean>)))
  (< (buffer-save-tick buffer) (buffer-modification-tick buffer)))

(defmethod buffer-modified?-setter
    ((modified? <boolean>) (buffer <basic-buffer>)) (declare (dylan-results (modified? <boolean>)))
  (unless modified?
    (setf (funcall ;---*** How do we propagate "unmodifications" to the source container?
    buffer-save-tick buffer) (buffer-modification-tick buffer))
    (note-buffer-changed-everywhere buffer nil))
  modified?)

(defmethod note-buffer-changed
    ((buffer <basic-buffer>)) (declare (dylan-results))
  ; Avoid work if the buffer is already marked modified
  (unless (buffer-modified? buffer)
    (setf (buffer-modification-tick buffer) (tick))
    (note-buffer-changed-everywhere buffer t)))

(defmethod buffer-read-only?-setter
    ((read-only? <boolean>) (buffer <basic-buffer>)) (declare (dylan-results (read-only? <boolean>)))
  (unless (eq (buffer-read-only? buffer) read-only?)
    (setf (%read-only? buffer) read-only?)
    (note-buffer-read-only-everywhere buffer read-only?))
  read-only?)


; Notify every window that a buffer has changed its modification state
(defmethod note-buffer-changed-everywhere
    ((buffer <basic-buffer>) (modified? <boolean>)) (declare (dylan-results))
  (do-associated-windows window :: (equal <basic-window> *editor-frame*))
    (when (eq (window-buffer window) buffer)
      (window-note-buffer-changed window buffer modified?)))
end (local-method note-buffer-changed-everywhere (dylan:semicolon)

; Notify every window that a buffer has changed its read-only state
(defmethod note-buffer-read-only-everywhere
    ((buffer <basic-buffer>) (read-only? <boolean>)) (declare (dylan-results))
  (do-associated-windows window :: (equal <basic-window> *editor-frame*))
    (when (eq (window-buffer window) buffer)
      (window-note-buffer-read-only window buffer read-only?)))) note-buffer-read-only-everywhere

; Display the name of a buffer in every window showing it
(defmethod display-buffer-name-everywhere
    ((buffer <basic-buffer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (do-associated-windows window :: (equal <basic-window> *editor-frame*))
    (when (eq (window-buffer window) buffer)
      (display-buffer-name window buffer)))
end (local-method display-buffer-name-everywhere (dylan:semicolon)


(defmethod buffer-section-separator-style
    ((buffer <basic-buffer>)) (declare (dylan-results (style <section-separator-style>)))
  :|requested|)


(defmethod interval-start-bp
    ((buffer <basic-buffer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (bp (false-or <basic-bp>))))
  (let ((node (buffer-start-node buffer))))
  (and node (interval-start-bp node)))

(defmethod interval-end-bp
    ((buffer <basic-buffer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (bp (false-or <basic-bp>))))
  (let ((node (buffer-end-node buffer))))
  (and node (interval-end-bp node)))


(defmethod buffer-initial-point
    ((buffer <basic-buffer>) &key (point (false-or <basic-bp>) nil))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (or point (interval-start-bp buffer)))

(defmethod buffer-initial-mark
    ((buffer <basic-buffer>) &key (mark (false-or <basic-bp>) nil))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  mark)

(defmethod buffer-initial-line
    ((buffer <basic-buffer>) &key (line (false-or <basic-line>) nil))
 (declare (dylan-results (line (false-or <basic-line>))))
  (or line (bp-line (buffer-initial-point buffer))))


(defmethod revert-buffer
    ((buffer <basic-buffer>)
     &key (buffer-filler (false-or <function>) nil) major-mode)
 (declare (dylan-results (reverted? <boolean>)))
  (ignore buffer-filler major-mode)
  (error "There is no default method for 'revert-buffer'"))

(defmethod sectionize-buffer
    ((buffer <basic-buffer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (sectionized? <boolean>)))
  ; If the buffer has hard sections, those sections are definitive,
  ; so don't go sectionizing it
  (unless (buffer-has-hard-sections? buffer)
    (dynamic-bind (equal *buffer* buffer)
      (do-sectionize-buffer (buffer-major-mode buffer) buffer))))

(defmethod resectionize-changed-sections
    ((buffer <basic-buffer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (sectionized? <boolean>)))
  (let ((sectionized? nil)))
  (loop for node = buffer-start-node (buffer) then node-next (node) ,
       :until ~ node do
    (let ((section (node-section node))))
    (when section
      (setf sectionized? (or (resectionize-section section) sectionized?))))
  sectionized?)

(defmethod buffer-contains-section?
    ((buffer <basic-buffer>) (section <basic-section>))
 (declare (dylan-results (contains? <boolean>)))
  (block return
    (loop for node = buffer-start-node (buffer) then node-next (node) ,
         :until ~ node do
      (when (eq (node-section node) section)
        (return t)))
    nil))


; It's meaningless to save anything but file buffers...
(defmethod save-buffer
    ((buffer <basic-buffer>)
     &key (frame *editor-frame*) editor)
 (declare (dylan-results (pathname (false-or <pathname>)) condition))
  (ignore frame editor)
  (values nil nil))

; ... but "Save As" works on just about anything
(defmethod save-buffer-as
    ((container-class (eql <flat-file-source-container>))
     (buffer <basic-buffer>) (pathname <pathname>)
     &key (frame *editor-frame*) editor
          format (if-exists :|signal|))
 (declare (dylan-results (pathname (false-or <pathname>)) condition))
  (ignore editor format)
  (dynamic-bind (equal *buffer* buffer)
    (let ((window (frame-window frame))))
    (let ((pathname pathname)) (declare (dylan-type pathname (false-or <pathname>)))) ; so we can set it to #f below
    (let ((condition nil)))
    (loop for n :: <integer> from 0 below 2 do
      (block
        (with-open-file (equal stream pathname) :direction :|output| :if-exists if-exists
          (local (local-method dump ((line <line>) si ei last?)
                  (ignore si ei last?)
                  (funcall ;--- Uncomment this if we decide to GC lines on save
                  ; gc-line(line);
                  dump-line line stream)))
          (do-lines dump buffer)
          (setf n 2)                                ; terminate the loop
        )
      (dylan-exception <file-exists-error>
        (let ((save? (and (and (equal n 0) window)
            (yes-or-no-dialog window
                               "%s already exists.
Do you want to overwrite it?"
                               (as <string> (or pathname "The file")))))))
        (dylan-case
          save? =>
            (setf if-exists :|new-version|)        (equal ; try again, but this time overwrite
          n 0) =>
            (setf n 2)                                (setf ; give up now
            pathname nil)
          otherwise =>
            (warning-dialog window "Couldn't save %s.
The file already exists."
                           (as <string> (or pathname "the file")))
            (setf pathname nil)))
      (dylan-exception c :: <condition>
        (warning-dialog window "Couldn't save %s.
%s"
                       (as <string> (or pathname "the file")) (condition-to-string c))
        (setf n 2)
        (setf pathname nil)
        (setf condition c))))
    (when (and pathname (file-buffer? buffer))
      (setf (buffer-pathname buffer) pathname)
      (setf (container-modification-date (buffer-source-container buffer))
        (get-file-property pathname :|modification-date| :default (current-date))))
    (values pathname condition)))

; In the one-frame-per-buffer policy, we want to exit when we kill the
; buffer.  'exit-editor?' is necessary to prevent infinite recursion
; the buffer gets killed via File->Exit as opposed to File->Close.
(defmethod kill-buffer
    ((buffer <basic-buffer>)
     &key (frame *editor-frame*) editor
          (no-exit-frame (false-or <editor-state-mixin>) nil)) (declare (dylan-results))
  (let ((editor (or editor (frame-editor frame)))))
  (funcall ; Call 'exit-mode' to undo any side-effects, and revert to fundamental
  ; mode in case we fail to kill the buffer
  exit-mode buffer (buffer-major-mode buffer))
  (enter-mode buffer (find-mode <fundamental-mode>))
  ; Clean up all the pointers to the nodes in this buffer
  (loop for node = buffer-start-node (buffer) then node-next (node) ,
       :until ~ node do
    (let ((section (node-section node))))
    (when section
      (setf (funcall ;--- Should this clean up 'line-bps' of all the lines in the section?
      section-nodes section) (remove! (section-nodes section) node))))
  ; Remove any BP's that point into this buffer
  (loop for bp keyed-by register in $register-point-table do
    (when (and (not (simple-bp? bp)) (eq (bp-buffer bp) buffer))
      (kill-bp! bp)
      (remove-key! $register-point-table register)))
  ; Remove all other references to this buffer
  (let ((buffers (remove! (editor-buffers editor) buffer))))
  (do-associated-windows window :: (equal <basic-window> frame))
    (let ((selected-buffers (window-selected-buffers window))))
    (let ((entry (find-element selected-buffers (lambda (s) (eq (selection-buffer s) buffer))))))
    (when entry
      (remove! selected-buffers entry))
    ; If this window's buffer is the one we're killing, we must do something
    (when (eq buffer (window-buffer window))
      (let ((policy (editor-policy editor))))
      (cond ((fixed-frame-buffer? policy)
        ; One-frame-per-buffer, so exit this window now, unless it will be
        ; exited on our return
        (let ((frame (window-frame window))))
        (unless (eq frame no-exit-frame)
          (exit-editor frame)))
      (t
        ; If this window isn't going away, we need a new buffer for it
        (let ((new-buffer (cond ((empty? selected-buffers)
              ; If it's the last buffer from those ever shown in this
              ; window, try a non-anonymous buffer from any old window.
              ; If there are no other buffers at all, create a new one.
              (let ((new-buffer (find-element buffers (lambda (b) (not (buffer-anonymous? b)))))))
              (or new-buffer (make-initial-buffer :editor editor)))
            (t
              (funcall ; Otherwise, choose buffer most recently shown in this window
              selection-buffer (aref selected-buffers 0)))))))
        (select-buffer window new-buffer)
        (queue-redisplay window $display-all)))))) kill-buffer

(defmethod gc-buffer
    ((buffer <basic-buffer>)) (declare (dylan-results))
  (funcall ;--- Can we arrange to GC only the nodes that have been modified?
  do-lines gc-line buffer))


;/ Non-file buffers

; Mixin for buffers that contain random textual/graphical data,
; but are not associated with a source container
(defclass <non-file-buffer-mixin> (<buffer>) ((dylan-slot
  constant slot buffer-anonymous? :: <boolean> = nil ,
    :init-keyword :anonymous?) (dylan-slot
  sealed constant slot %undo-history :: <undo-history> = make (<undo-history>))) (declare (dylan-modifiers open abstract)))

(defmethod buffer-modified?
    ((buffer <non-file-buffer-mixin>)) (declare (dylan-results (modified? <boolean>)))
  (not (equal (funcall ; If there's any data in the buffer, claim that it's modified,
  ; irrespective of the state of the buffer ticks
  interval-start-bp buffer) (interval-end-bp buffer))))

(defmethod buffer-undo-history
    ((buffer <non-file-buffer-mixin>) &key (section (false-or <section>)))
 (declare (dylan-results (history (false-or <undo-history>)) (buffer (false-or <buffer>))))
  (ignore section)
  (values (%undo-history buffer) buffer))

(defmethod buffer-has-hard-sections?
    ((buffer <non-file-buffer-mixin>)) (declare (dylan-results (hard-sections? <boolean>)))
  nil)

(defmethod revert-buffer
    ((buffer <non-file-buffer-mixin>)
     &key (buffer-filler (false-or <function>) nil) major-mode)
 (declare (dylan-results (reverted? <boolean>)))
  (ignore buffer-filler major-mode)
  nil)


(defclass <non-file-buffer>
    (<non-file-buffer-mixin> <basic-buffer>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<non-file-buffer>))
(define-domain initialize sealed <non-file-buffer>)


(defclass <simple-display-buffer>
    (<non-file-buffer-mixin> <basic-buffer>) () (declare (dylan-modifiers sealed)))

(defmethod buffer-modified?
    ((buffer <simple-display-buffer>)) (declare (dylan-results (modified? <boolean>)))
  nil)

(define-domain make sealed singleton (<simple-display-buffer>))
(define-domain initialize sealed <simple-display-buffer>)


(defparameter *untitled-buffer-count* 0 (declare (dylan-type *untitled-buffer-count* <integer>)))

(defmethod make-empty-buffer
    ((buffer-class (subclass <buffer>))
     &rest buffer-initargs
     &key buffer name
          (major-mode (find-mode <fundamental-mode>))
          (section-class <section>)
          (node-class <section-node>)
          (editor (frame-editor *editor-frame*))
     &allow-other-keys)
 (declare (dylan-results (buffer <buffer>)))
  (ignore editor)
  (unless name
    (inc! *untitled-buffer-count*)
    (setf name (format-to-string "Untitled %d" *untitled-buffer-count*)))
  (with-keywords-removed (equal buffer-initargs buffer-initargs)
                         (vector :name :major-mode :section-class :node-class)
    (let ((buffer (or buffer
                 (apply make buffer-class
                         :name name
                         :major-mode major-mode
                         buffer-initargs)))))
    (let ((node (make-empty-section-node buffer
                                       :section-class section-class
                                       :node-class node-class))))
    (setf (node-buffer node) buffer)
    (setf (buffer-start-node buffer) node)
    (setf (buffer-end-node buffer) node)
    buffer))

(defun make-initial-buffer
    (&key (editor (frame-editor *editor-frame*)))
 (declare (dylan-results (buffer <buffer>)))
  (let ((name "Initial buffer")))
  (let ((buffer (or (find-buffer editor name)
               (make-empty-buffer <non-file-buffer> :name name :editor editor)))))
  buffer)


;/ File buffers

; Mixin for buffers that contain textual/graphical data gotten by
; reading the contents of some source container.  The name is a bit
; inaccurate, but hey, I'm a dinosaur.
(defclass <file-buffer-mixin> (<buffer>) ((dylan-slot
  sealed slot buffer-source-container :: false-or (<source-container>) = nil ,
    :init-keyword :container)) (declare (dylan-modifiers open abstract)))

(defmethod initialize
    ((buffer <file-buffer-mixin>) &key name) (declare (dylan-results))
  (next-method)
  (unless name
    ; Create a reasonable buffer name from the source container
    (let ((container (buffer-source-container buffer))))
    (when container
      (setf (buffer-name buffer)
        (pathname->buffer-name (container-pathname container))))))

(defun pathname->buffer-name
    ((pathname <pathname>)) (declare (dylan-results (name <byte-string>)))
  (let ((locator (as <file-locator> pathname))))
  (let ((directory (locator-directory locator))))
  (let ((name (locator-name locator))))
  (cond (directory
    (concatenate name " (" (as <string> directory) ")"))
  (t
    name)))

; Buffers are non-file buffers by default
(defmethod file-buffer?
    ((buffer <buffer>)) (declare (dylan-results (file-buffer? (singleton nil))))
  nil)

(defmethod file-buffer?
    ((buffer <file-buffer-mixin>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (file-buffer? (singleton t))))
  t)

; By default, if it's a file buffer, it saves out like a file buffer
(defmethod saves-like-file-buffer?
    ((buffer <buffer>)) (declare (dylan-results (saves? <boolean>)))
  (file-buffer? buffer))


(defmethod buffer-anonymous?
    ((buffer <file-buffer-mixin>)) (declare (dylan-results (anonymous? <boolean>)))
  nil)


; The pathname of a file buffer is its container's pathname,
; if it has a container
(defmethod buffer-pathname
    ((buffer <file-buffer-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (pathname (false-or <pathname>))))
  (let ((container (buffer-source-container buffer))))
  (and container (container-pathname container)))

(defmethod buffer-pathname-setter
    ((pathname <pathname>) (buffer <file-buffer-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (pathname <pathname>)))
  (let ((container (buffer-source-container buffer))))
  (when container
    (setf (container-pathname container) pathname))
  (setf (buffer-name buffer) (pathname->buffer-name pathname))
  ; Compare the current mode with the one for the new pathname
  (let ((old-mode (buffer-major-mode buffer))))
  (let ((new-mode (find-mode-from-pathname pathname))))
  (unless (eq old-mode new-mode)
    (funcall ; If they're different, update the buffer and any windows showing it
    ;--- Maybe this could share code with 'revert-buffer'?
    exit-mode buffer old-mode)
    (enter-mode buffer new-mode)
    (do-associated-windows window :: (equal <basic-window> *editor-frame*))
      (when (eq (window-buffer window) buffer)
        (window-note-mode-entered window new-mode)
        (funcall ; Changing modes might change the display arbitrarily, so refresh
        queue-redisplay window $display-all))))
  pathname
end (local-method buffer-pathname-setter (dylan:semicolon)

; Default methods just return #f...
(defmethod buffer-pathname
    ((buffer <buffer>)) (declare (dylan-results (pathname (singleton nil))))
  nil)

(defmethod buffer-source-container
    ((buffer <buffer>)) (declare (dylan-results (container (singleton nil))))
  nil)


; File buffers use the lock for the source container
(defmethod buffer-lock
    ((buffer <file-buffer-mixin>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (lock (false-or <recursive-lock>))))
  (let ((container (buffer-source-container buffer))))
  (and container (container-lock container)))


(defmethod buffer-undo-history
    ((buffer <file-buffer-mixin>) &key (section (false-or <section>))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (history (false-or <undo-history>)) (buffer (false-or <buffer>))))
  (ignore section)
  (let ((container (buffer-source-container buffer))))
  (values (and container (container-undo-history container)) buffer))

; A file buffer has hard sections if its source container does
(defmethod buffer-has-hard-sections?
    ((buffer <file-buffer-mixin>)) (declare (dylan-results (hard-sections? <boolean>)))
  (let ((container (buffer-source-container buffer))))
  (and container (container-has-hard-sections? container)))

; We can do this much faster for file buffers...
(defmethod buffer-contains-section?
    ((buffer <file-buffer-mixin>) (section <basic-section>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (contains? <boolean>)))
  (eq (section-container section) (buffer-source-container buffer)))


(defmethod note-buffer-changed
    ((buffer <file-buffer-mixin>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  ; Don't do any work if the buffer is already modified...
  (unless (buffer-modified? buffer)
    (when *editor-frame*
      (let ((window (frame-window *editor-frame*))))
      ; If the container changed on disk the first time we increment
      ; the modification tick, offer to revert the buffer
      (let ((reverted? (revert-buffer-if-necessary buffer :window window))))
      (when reverted?
        (funcall ; Redisplay, then back to the command loop if we reverted
        redisplay-window window)
        (signal (make <command-error> :window window))))
    (funcall ; The method on <basic-buffer> will increment the modification tick
    ; and notify all the windows...
    next-method)))

(defmethod revert-buffer-if-necessary
    ((buffer <basic-buffer>) &key window) (declare (dylan-results (reverted? <boolean>)))
  (ignore window)
  nil)

; Offer to revert the buffer iff it has changed on disk
(defmethod revert-buffer-if-necessary
    ((buffer <file-buffer-mixin>) &key window) (declare (dylan-results (reverted? <boolean>)))
  (let ((window (or window (frame-window *editor-frame*)))))
  (let ((container (buffer-source-container buffer))))
  (let ((pathname (container-pathname container))))
  (cond ((and pathname (file-exists? pathname))
    (let ((cdate (container-modification-date container))))
    (let ((fdate (get-file-property pathname :|modification-date| :default (current-date)))))
    (when (and cdate (not (equal cdate fdate)))
      (when (yes-or-no-dialog window
                             "%s has been modified on disk.
Do you want to re-read it?"
                             (as <string> pathname))
        (let ((line (bp->line-index (point)))))
        (when (revert-buffer buffer)
          (restore-previous-position buffer window line)
          (queue-redisplay window $display-all))
        t)))
  (t
    (warning-dialog window "%s no longer exists on disk."
                   (as <string> pathname))
    nil)))


(defmethod revert-buffer
    ((buffer <file-buffer-mixin>)
     &key (buffer-filler (false-or <function>) fill-file-buffer) major-mode)
 (declare (dylan-results (reverted? <boolean>)))
  ; Exit the old mode and ensure we are in fundamental mode
  (let ((old-mode (buffer-major-mode buffer))))
  (exit-mode buffer old-mode)
  (enter-mode buffer (find-mode <fundamental-mode>))
  ; Reset the timestamps on the buffer
  (let ((tick (tick))))
  (setf (buffer-modification-tick buffer) tick)
  (setf (buffer-save-tick buffer) tick)
  (setf (buffer-contents-properties buffer) (list))
  ; Reset the buffer's (i.e., the container's) undo history
  (let ((history (buffer-undo-history buffer))))
  (when history
    (reset-undo-history history))
  ; Now go read the contents of the buffer
  (when buffer-filler
    (buffer-filler buffer))
  (let ((container (buffer-source-container buffer))))
  (setf (buffer-read-only? buffer) (container-read-only? container))
  ; Determine the major mode of the buffer, and go sectionize it
  (let ((mode (or major-mode (find-mode-from-pathname (container-pathname container))))))
  (enter-mode buffer mode)
  (do-associated-windows window :: (equal <basic-window> *editor-frame*))
    (when (eq (window-buffer window) buffer)
      (unless (eq mode old-mode)
        (window-note-mode-entered window mode))
      (window-note-buffer-selected window buffer)))
  (do-sectionize-buffer mode buffer)
  t) revert-buffer

(defmethod fill-file-buffer
    ((buffer <file-buffer-mixin>)) (declare (dylan-results))
  (read-container-contents (buffer-source-container buffer) buffer))

; Save the buffer to its home source container, first renaming the
; existing file to a backup pathname
(defmethod save-buffer
    ((buffer <file-buffer-mixin>)
     &key (frame *editor-frame*) editor)
 (declare (dylan-results (pathname (false-or <pathname>)) condition))
  (ignore editor)
  (let ((container (buffer-source-container buffer))))
  (let ((pathname (container-pathname container))))
  (let ((namestring (as <string> pathname))) (declare (dylan-type namestring <string>)))
  (let ((cdate (container-modification-date container))))
  (let ((fdate (get-file-property pathname :|modification-date| :default (current-date)))))
  ; Throw back to the command loop if the user declines to save.
  ; (We mention the full pathname instead of the basic name in case this
  ; happens in the middle of "save-all".)
  (when (and cdate (not (equal cdate fdate)))
    (let ((window (frame-window frame))))
    (unless (yes-or-no-dialog window
                             "%s has been modified on disk.
Do you want to save it anyway?"
                             (as <string> pathname))
      (signal (make <command-error> :window window))))
  ; Try to rename the original file to the backup pathname,
  ; ignoring any file system error we might encounter
  (let ((backup (backup-file-namestring pathname))) (declare (dylan-type backup (false-or <string>))))
  (when backup
    (block
      (rename-file namestring backup :if-exists :|replace|)
    (dylan-exception <file-system-error>
      nil)))
  ; Finally, write out the contents of the buffer
  (multiple-value-bind (pathname condition) (save-buffer-as (source-container-class pathname) buffer pathname
                     :frame frame
                     :if-exists :|new-version|))
  (when pathname
    (setf (buffer-modified? buffer) nil))
  (values pathname condition))

;---*** Locators should provide a portable way to generate backup pathnames
(defun backup-file-namestring
    ((pathname <pathname>)) (declare (dylan-results (backup-name (false-or <string>))))
  (concatenate (as <string> pathname) "~"))

(defmethod kill-buffer
    ((buffer <file-buffer-mixin>)
     &key (frame *editor-frame*) editor no-exit-frame) (declare (dylan-results))
  (ignore frame editor no-exit-frame)
  (next-method)
  (let ((container (buffer-source-container buffer))))
  (when container
    (setf (container-buffers container)
      (remove! (container-buffers container) buffer))))


(defclass <file-buffer>
    (<file-buffer-mixin> <basic-buffer>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<file-buffer>))
(define-domain initialize sealed <file-buffer>)


;/ Special purpose buffers

; Mixin for buffers that contain "special purpose" data, e.g.,
; a "List Callers", "Methods", or "Shell" buffer
(defclass <special-purpose-buffer-mixin> (<buffer>) ((dylan-slot
  sealed slot buffer-modified? :: <boolean> = nil) (dylan-slot
  sealed slot buffer-anonymous? :: <boolean> = nil ,
    :init-keyword :anonymous?) (dylan-slot
  sealed constant slot %undo-history :: false-or (<undo-history>) = nil ,
    :init-keyword :undo-history)) (declare (dylan-modifiers open abstract)))

; By default, buffers are not special-purpose
(defmethod special-purpose-buffer?
    ((buffer <buffer>)) (declare (dylan-results (special-purpose? (singleton nil))))
  nil)

(defmethod special-purpose-buffer?
    ((buffer <special-purpose-buffer-mixin>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (special-purpose? (singleton t))))
  t)


(defmethod buffer-undo-history
    ((buffer <special-purpose-buffer-mixin>) &key (section (false-or <section>)))
 (declare (dylan-results (history (false-or <undo-history>)) (buffer (false-or <buffer>))))
  (let ((history (%undo-history buffer))))
  (cond (history
    (values history buffer))
  (t
    ; This is where things get a bit weird!  We return the history
    ; for the container and its home buffer as well.  This is so that
    ; 'undo!' and 'redo!' can establish the right binding for *buffer*,
    ; so that temporary BPs in change records don't end up getting an
    ; unexpected value for 'bp-buffer'.  Yow!
    (let ((container (and (and section (buffer-has-hard-sections? buffer)) (section-container section)))))
    (let ((history (and container (container-undo-history container)))))
    (let ((buffer (and history (section-home-buffer section)))))
    (values history buffer))))

; By default, special purpose buffers have hard sections
(defmethod buffer-has-hard-sections?
    ((buffer <special-purpose-buffer-mixin>)) (declare (dylan-results (hard-sections? <boolean>)))
  t)


(defmethod note-buffer-changed
    ((buffer <special-purpose-buffer-mixin>)) (declare (dylan-results))
  (setf (buffer-modified? buffer) t)
  (next-method))


(defclass <basic-special-purpose-buffer>
    (<special-purpose-buffer-mixin> <basic-buffer>) () (declare (dylan-modifiers open abstract)))


;/ Buffer coercions

(defmethod as-file-buffer
    ((class (subclass <file-buffer-mixin>))
     (buffer <file-buffer-mixin>) (pathname <pathname>) (editor <editor>))
 (declare (dylan-results (file-buffer <file-buffer-mixin>)))
  buffer)

(defmethod as-file-buffer
    ((class (subclass <file-buffer-mixin>))
     (buffer <non-file-buffer-mixin>) (pathname <pathname>) (editor <editor>))
 (declare (dylan-results (file-buffer <file-buffer-mixin>)))
  (let ((container (find-source-container editor (source-container-class pathname) pathname))) (declare (dylan-type container <source-container>)))
  (let ((new-buffer (make-empty-buffer <file-buffer>
                        :name (pathname->buffer-name pathname)
                        :major-mode (find-mode <fundamental-mode>)
                        :container container
                        :editor editor))) (declare (dylan-type new-buffer <file-buffer>)))
  (local (local-method move-lines ((new-buffer <basic-buffer>))
          ; There's one node and one section in the new buffer --
          ; fill it in from the old buffer
          (let ((new-node (buffer-start-node new-buffer))))
          (let ((new-section (node-section (buffer-start-node new-buffer)))))
          ; First move the lines from the old buffer
          (let ((first-line (bp-line (interval-start-bp buffer)))) (declare (dylan-type first-line <basic-line>)))
          (let ((last-line (bp-line (interval-end-bp buffer)))) (declare (dylan-type last-line <basic-line>)))
          (let ((line first-line)) (declare (dylan-type line (false-or <basic-line>))))
          (let ((next nil)) (declare (dylan-type next (false-or <basic-line>))))
          (loop while line do
            (setf next (line-next-in-buffer line buffer))
            (setf (line-section line) new-section)
            (setf line next))
          (setf (funcall ; Then fix up the new buffer's node and section
          section-start-line new-section) first-line)
          (setf (section-end-line new-section) last-line)
          (setf (interval-start-bp new-node)
            (make <bp>
                    :line first-line :index 0 :buffer new-buffer))
          (setf (interval-end-bp new-node)
            (make <bp>
                    :line last-line :index (line-length last-line) :buffer new-buffer
                    :moving? t))))
  (revert-buffer new-buffer :buffer-filler move-lines)
  new-buffer)


;/ Navigation within buffers

(defmethod do-lines
    ((function <function>) (buffer <basic-buffer>)
     &key (from-end? nil) (skip-test line-for-display-only?)) (declare (dylan-results))
  (multiple-value-bind (start-node end-node (step <function>)) (cond (from-end?
        (values (buffer-end-node buffer) (buffer-start-node buffer) node-previous))
      (t
        (values (buffer-start-node buffer) (buffer-end-node buffer) node-next))))
  (block break
    (loop for node = start-node then step (node) do
      (when node
        (do-lines function node :from-end? from-end? :skip-test skip-test))
      (when (or (not node) (eq node end-node))
        (break)))))

(defmethod count-lines
    ((buffer <basic-buffer>)
     &key (skip-test line-for-display-only?) (cache-result? nil))
 (declare (dylan-results (nlines <integer>)))
  (let ((start-node (buffer-start-node buffer))))
  (let ((end-node (buffer-end-node buffer))))
  (let ((n 0)) (declare (dylan-type n <integer>)))
  (block break
    (loop for node = start-node then node-next (node) do
      (inc! n (count-lines node
                          :skip-test skip-test :cache-result? cache-result?))
      (when (eq node end-node)
        (break))))
  n)

(defmethod as
    ((class (subclass <string>)) (buffer <basic-buffer>))
 (declare (dylan-results (string <byte-string>)))
  (let ((bp1 (interval-start-bp buffer))))
  (let ((bp2 (interval-end-bp buffer))))
  (cond ((and bp1 bp2)
    (as <byte-string> (make-interval bp1 bp2 :in-order? t)))
  (t
    "")))


;/ Line navigation within buffers

; 'line-next' returns #f for the last line in a section, so you need to
; use 'line-next-in-buffer' to navigate through the lines of a buffer.
; If a skip-test is supplied, any lines satisfying that test are skipped.
(defmethod line-next-in-buffer
    ((line <basic-line>) (buffer (false-or <basic-buffer>))
     &key (skip-test line-for-display-only?))
 (declare (dylan-results (next (false-or <basic-line>))))
  (let ((next-line (or (line-next line)
      (when buffer
          (let ((node (line-node line :buffer buffer))))
          (let ((next-node (and node (node-next node)))))
          (and next-node (bp-line (interval-start-bp next-node))))))))
  (cond ((and (and next-line skip-test) (skip-test next-line))
    (line-next-in-buffer next-line buffer :skip-test skip-test))
  (t
    next-line)))

; Same deal as 'line-next-in-buffer'
(defmethod line-previous-in-buffer
    ((line <basic-line>) (buffer (false-or <basic-buffer>))
     &key (skip-test line-for-display-only?))
 (declare (dylan-results (previous (false-or <basic-line>))))
  (let ((prev-line (or (line-previous line)
      (when buffer
          (let ((node (line-node line :buffer buffer))))
          (let ((prev-node (and node (node-previous node)))))
          (and prev-node (bp-line (interval-end-bp prev-node))))))))
  (cond ((and (and prev-line skip-test) (skip-test prev-line))
    (line-previous-in-buffer prev-line buffer :skip-test skip-test))
  (t
    prev-line)))


; Returns #t iff line1 is before line2 in the buffer
(defmethod line-less?
    ((buffer <basic-buffer>)
     (line1 <basic-line>) (line2 <basic-line>))
 (declare (dylan-results (less? <boolean>)))
  (block return
    (let ((section1 (line-section line1))) (declare (dylan-type section1 (false-or <basic-section>))))
    (let ((section2 (line-section line2))) (declare (dylan-type section2 (false-or <basic-section>))))
    (dylan-case
      (eq section1 section2) =>
        ; This catches the case where both sections are #f
        ;--- Note that this might be a bad idea!
        (loop for line = line1 then line-next (line) ,
             :until ~ line do
          (when (eq line line2)
            (return t)))
        nil
      (and section1 section2) =>
        (let ((section1 section1)) (declare (dylan-type section1 <basic-section>)))        ; force tighter type...
        (let ((section2 section2)) (declare (dylan-type section2 <basic-section>)))        (funcall ; force tighter type...
        ; line1 precedes line2 if its section precedes line2's
        ; section in the buffer
        section-less? buffer section1 section2)
      otherwise =>
        (assert (and section1 section2)
               "The lines %= and %= are in completely unrelated sections in 'line-less?'"
               line1 line2))))

; Returns #t iff section1 is before section2 in the buffer
(defmethod section-less?
    ((buffer <basic-buffer>)
     (section1 <basic-section>) (section2 <basic-section>))
 (declare (dylan-results (less? <boolean>)))
  (block return
    (loop for node = section-node (section1 , :buffer buffer) then node-next (node) ,
         :until ~ node do
      (when (eq (node-section node) section2)
        (return t)))
    nil))


; Given a section and a buffer, return the section's node within the buffer
; Returns #f if the section is not in the buffer
(defmethod section-node
    ((section <basic-section>) &key (buffer *buffer*))
 (declare (dylan-results (node (false-or <basic-node>))))
  (block return
    (loop for node :: <basic-node> in section-nodes (section) do
      (when (eq (node-buffer node) buffer)
        (return node)))
    nil))

(defmethod line-node
    ((line <basic-line>) &key (buffer *buffer*))
 (declare (dylan-results (node (false-or <basic-node>))))
  (let ((section (line-section line))))
  (and section (section-node section :buffer buffer)))

(defmethod bp-node
    ((bp <basic-bp>)) (declare (dylan-results (node (false-or <basic-node>))))
  (line-node (bp-line bp) :buffer (bp-buffer bp)))


;/ Adding and removing nodes to buffers

(defmethod add-node!
    ((buffer <basic-buffer>) (node <basic-node>)
     &key (after (type-union <basic-node> (one-of nil :|start| :|end|)) :|end|)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (assert (not (node-buffer node))
         "The node %= is already in the buffer %=" node (node-buffer node))
  (let ((section (node-section node))))
  (when section
    (loop for n :: <basic-node> in section-nodes (section) do
      (assert (or (eq n node) (not (eq (node-buffer n) buffer)))
             "The section for node %= is already in the buffer %=" node (node-buffer node))))
  (multiple-value-bind (next prev) (dylan-select after
        nil , :|start| =>
          (values (buffer-start-node buffer) nil)
        :|end| =>
          (values nil (buffer-end-node buffer))
        otherwise =>
          (assert (eq (node-buffer after) buffer)
                 "The 'after' node %= is not in the buffer %=" after buffer)
          (values (node-next after) after)))
  (setf (node-buffer node) buffer)
  (setf (node-next node) next)
  (setf (node-previous node) prev)
  (cond (next
    (setf (node-previous next) node))
  (t
    (setf (buffer-end-node buffer) node)))
  (cond (prev
    (setf (node-next prev) node))
  (t
    (setf (buffer-start-node buffer) node)))
  (update-buffer-line-count buffer node))

(defmethod remove-node!
    ((buffer <basic-buffer>) (node <basic-node>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (assert (eq (node-buffer node) buffer)
         "The node %= is not in the buffer %=" node buffer)
  (multiple-value-bind (next prev) (values (node-next node) (node-previous node)))
  (cond (next
    (setf (node-previous next) prev))
  (t
    (setf (buffer-end-node buffer) prev)))
  (cond (prev
    (setf (node-next prev) next))
  (t
    (setf (buffer-start-node buffer) next)))
  (setf (node-buffer node) nil)
  (setf (node-next node) nil)
  (setf (node-previous node) nil)
  (update-buffer-line-count buffer node))

(defmethod update-buffer-line-count
    ((buffer <basic-buffer>) (node <basic-node>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (funcall ; Update every window which has a buffer containing this node
  do-associated-windows window :: (equal <basic-window> *editor-frame*))
    (when (equal (window-buffer window) buffer)
      (setf (funcall ; We cache section line counts, so throwing info away won't really be slow
      window-total-lines window) nil)))
end (local-method update-buffer-line-count (dylan:semicolon)


;/ Mode syntax tables

(defmethod word-syntax-table
    ((buffer <basic-buffer>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (table <syntax-table>)))
  (word-syntax-table (buffer-major-mode buffer)))

(defun word-syntax
    ((char <byte-character>)) (declare (dylan-modifiers inline)) (declare (dylan-results (syntax <integer>)))
  (character-syntax char (word-syntax-table (buffer-major-mode *buffer*))))

(defmethod atom-syntax-table
    ((buffer <basic-buffer>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (table <syntax-table>)))
  (atom-syntax-table (buffer-major-mode buffer)))

(defun atom-syntax
    ((char <byte-character>)) (declare (dylan-modifiers inline)) (declare (dylan-results (syntax <integer>)))
  (character-syntax char (atom-syntax-table (buffer-major-mode *buffer*))))

(defmethod list-syntax-table
    ((buffer <basic-buffer>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (table <syntax-table>)))
  (list-syntax-table (buffer-major-mode buffer)))

(defun list-syntax
    ((char <byte-character>)) (declare (dylan-modifiers inline)) (declare (dylan-results (syntax <integer>)))
  (character-syntax char (list-syntax-table (buffer-major-mode *buffer*)))))
