;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Composite buffers

(defclass <composite-buffer-mixin> (<buffer>) () (declare (dylan-modifiers open abstract)))

(defmethod composite-buffer?
    ((buffer <buffer>)) (declare (dylan-results (composite? (singleton nil))))
  nil)

(defmethod composite-buffer?
    ((buffer <composite-buffer-mixin>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (composite? (singleton t))))
  t)

(defmethod buffer-section-separator-style
    ((buffer <composite-buffer-mixin>)) (declare (dylan-results (style <section-separator-style>)))
  :|always|)


; When we add a section node to a composite buffer, establish a two-way
; associated between the composite buffer and any other buffers that
; use the section
(defmethod add-node!
    ((buffer <composite-buffer-mixin>) (node <section-node>)
     &key (after (type-union <basic-node> (one-of nil :|start| :|end|)) :|end|)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore after)
  (next-method)
  (let ((section (node-section node))))
  (do-associated-buffers other :: (equal <basic-buffer> *editor-frame*))
    (when (and (not (eq buffer other))
          (buffer-contains-section? other section))
      (unless (member? buffer (buffer-associated-buffers other))
        (push! (buffer-associated-buffers other) buffer))
      (unless (member? other (buffer-associated-buffers buffer))
        (push! (buffer-associated-buffers buffer) other))))
end (local-method add-node! (dylan:semicolon)

(defmethod remove-node!
    ((buffer <composite-buffer-mixin>) (node <section-node>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((section (node-section node))))
  (do-associated-buffers other :: (equal <basic-buffer> *editor-frame*))
    (when (and (not (eq buffer other))
          (buffer-contains-section? other section))
      (setf (buffer-associated-buffers other) (remove! (buffer-associated-buffers other) buffer))))
  (next-method)) remove-node!

(defmethod buffer-default-pathname
    ((buffer <composite-buffer-mixin>)) (declare (dylan-results (pathname <pathname>)))
  "definitions")

; Composite buffers save like file buffers, but the 'save-buffer' method
; write out all of the associated file buffers.  Cool, huh?
(defmethod saves-like-file-buffer?
    ((buffer <composite-buffer-mixin>)) (declare (dylan-results (saves? <boolean>)))
  t)

; Saving a composite buffer causes all of the associated buffers to be saved.
; Note the "Save As" just saves the text of the buffer to the specified location,
; as it would for any other kind of buffer.
(defmethod save-buffer
    ((buffer <composite-buffer-mixin>)
     &key (frame *editor-frame*) editor)
 (declare (dylan-results (pathname (false-or <pathname>)) condition))
  (let ((editor (or editor (frame-editor frame)))))
  (let ((window (frame-window frame))))
  (let ((buffers (make <stretchy-vector>))) (declare (dylan-type buffers <stretchy-object-vector>)))
  ; Do this the hard way, so that we only offer to save buffers
  ; that have been modified by way of this composite buffer
  (loop for node = buffer-start-node (buffer) then node-next (node) ,
       :until ~ node do
    (let ((section (node-section node))) (declare (dylan-type section <basic-section>)))
    (when (> (section-modification-tick section) (section-sectionization-tick section))
      (let ((home-buffer (section-home-buffer section :editor editor))))
      (when (and home-buffer (file-buffer? home-buffer))
        (add-new! buffers home-buffer))))
  (do-save-all-files frame buffers (curry display-message window))
  (funcall ;--- A kludgy way of indicating the save succeeded...
  values "all home files" nil))

(defmethod kill-buffer
    ((buffer <composite-buffer-mixin>)
     &key (frame *editor-frame*) editor no-exit-frame) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore editor no-exit-frame)
  (loop for node = buffer-start-node (buffer) then node-next (node) ,
       :until ~ node do
    (let ((section (node-section node))))
    (do-associated-buffers other :: (equal <basic-buffer> frame))
      (when (and (not (eq buffer other))
            (buffer-contains-section? other section))
        (setf (buffer-associated-buffers other) (remove! (buffer-associated-buffers other) buffer)))))
  (next-method)
end (local-method kill-buffer (dylan:semicolon)


; A command that will get us from a section to its home buffer...
(define-command edit-home-definition frame , &key section
    "Edit this definition in its home buffer."
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (when (composite-buffer? buffer)
    (let ((section (or section (line-section (bp-line (point)))))))
    (let ((home (section-home-buffer section))))
    (when (and home (not (eq home buffer)))
      (select-buffer-in-appropriate-window window home
                                          :line (section-start-line section))))
  (setf (frame-last-command-type frame) :|motion|))


(defclass <composite-buffer>
    (<composite-buffer-mixin> <non-file-buffer-mixin> <basic-buffer>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<composite-buffer>))
(define-domain initialize sealed <composite-buffer>)


;/ Special-purpose buffers for browsing

(defclass <definition-browsing-buffer>
    (<composite-buffer-mixin>
     <basic-special-purpose-buffer>) ((dylan-slot
  ; The definition we'll browse
  ; Back-end clients get to define exactly what a definition is...
  sealed constant slot browsing-buffer-definition ,
    :required-init-keyword :definition) (dylan-slot
  ; The name-key applied to the definition gives a string
  sealed constant slot browsing-buffer-name-key :: <function> ,
    :required-init-keyword :name-key) (dylan-slot
  ; A format string for generating the name of the buffer, or #f
  ; (in which case the subclass may supply a 'buffer-name' method)
  sealed constant slot %format-string :: false-or (<string>) = nil ,
    :init-keyword :format-string) (dylan-slot
  sealed slot %browsing-buffer-name :: false-or (<byte-string>) = nil) (dylan-slot
  ; The generator applied to the definition produces a sequence of sections
  sealed constant slot browsing-buffer-generator :: <function> ,
    :required-init-keyword :generator) (dylan-slot
  sealed constant slot %node-class :: subclass (<definition-node>) = <definition-node> ,
    :init-keyword :node-class)) (declare (dylan-modifiers open abstract)))

(defmethod buffer-name
    ((buffer <definition-browsing-buffer>)) (declare (dylan-results (name <string>)))
  (or (%browsing-buffer-name buffer)
  (progn
      (let ((definition (browsing-buffer-definition buffer))))
      (let ((name-key (browsing-buffer-name-key buffer))))
      (let ((name (format-to-string (or (%format-string buffer) "%s") (name-key definition)))))
      (setf (%browsing-buffer-name buffer) name)
      name)))

(defmethod revert-buffer
    ((buffer <definition-browsing-buffer>)
     &key (buffer-filler (false-or <function>) fill-definition-browsing-buffer) major-mode)
 (declare (dylan-results (reverted? <boolean>)))
  (ignore major-mode)
  ; Reset the timestamps on the buffer
  ; Since the undo history is per-section, we don't need to reset it
  (let ((tick (tick))))
  (setf (buffer-modification-tick buffer) tick)
  (setf (buffer-save-tick buffer) tick)
  ; Now go read the contents of the buffer
  (when buffer-filler
    (buffer-filler buffer))
  t)

(defmethod fill-definition-browsing-buffer
    ((buffer <definition-browsing-buffer>)) (declare (dylan-results))
  (let ((definition (browsing-buffer-definition buffer))))
  (let ((generator (browsing-buffer-generator buffer))))
  (let ((sections (generator definition))) (declare (dylan-type sections (false-or <sequence>))))
  (setf (buffer-start-node buffer) nil)
  (setf (buffer-end-node buffer) nil)
  (cond ((and sections (not (empty? sections)))
    (loop for section :: <basic-section> in sections do
      (let ((node (make-section-node buffer section
                                   :node-class (%node-class buffer)))))
      (add-node! buffer node)))
  (t
    ; No definitions, so make an empty section node for the buffer
    (let ((node (make-empty-section-node buffer))))
    (add-node! buffer node))))


;/ Class and function browsing buffer classes

(defclass <subclasses-browsing-buffer>
    (<definition-browsing-buffer>) ((dylan-slot
  keyword :format-string = "Subclasses of %s")) (declare (dylan-modifiers sealed)))


(defclass <superclasses-browsing-buffer>
    (<definition-browsing-buffer>) ((dylan-slot
  keyword :format-string = "Superclasses of %s")) (declare (dylan-modifiers sealed)))


(defclass <class-methods-browsing-buffer>
    (<definition-browsing-buffer>) ((dylan-slot
  keyword :format-string = "Methods of class %s")) (declare (dylan-modifiers sealed)))


(defclass <generic-function-methods-browsing-buffer>
    (<definition-browsing-buffer>) ((dylan-slot
  keyword :format-string = "Methods of generic function of %s")) (declare (dylan-modifiers sealed)))


(defclass <callers-browsing-buffer>
    (<definition-browsing-buffer>) ((dylan-slot
  keyword :format-string = "Callers of %s")) (declare (dylan-modifiers sealed)))


(defclass <callees-browsing-buffer>
    (<definition-browsing-buffer>) ((dylan-slot
  keyword :format-string = "Callees of %s")) (declare (dylan-modifiers sealed))))
