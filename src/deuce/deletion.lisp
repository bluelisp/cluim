;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Deletion primitives

;/ Note that the deletion primitives don't check for read-only-ness.
;/ That is assumed to have been done at a higher level.

;/ Note that only 'delete!' does anything with the change history,
;/ and the more primitive helper functions do not

; Push the interval onto the kill ring, then delete it
(defmethod kill!
    ((interval <basic-interval>)
     &key (merge? nil) (reverse? nil) (clipboard? $unsupplied))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (when *editor-frame*
    (let ((editor (frame-editor *editor-frame*))))
    (let ((kill-ring (editor-kill-history editor))))
    (let ((new-elt (add-to-kill-ring kill-ring interval
                                     :merge? merge? :reverse? reverse?))))
    (when (or (eq clipboard? t)
          (and (unsupplied? clipboard?) (clipboard-policy (editor-policy editor))))
      (let ((window (frame-window *editor-frame*))))
      (add-to-clipboard window new-elt)))
  (delete! interval))


; Deletes the interval, returning the BP that points to the end of the interval
(defgeneric delete!
    ((interval <interval>))) (=> bp :: (false-or <bp>))

; This returns #f when it fails to delete across hard sections
; Note that this has an implicit assumption that no section appears
; more than once within a buffer
(defmethod delete!
    ((interval <basic-interval>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (let ((start-bp (interval-start-bp interval))) (declare (dylan-type start-bp <basic-bp>)))
  (let ((end-bp (interval-end-bp interval))) (declare (dylan-type end-bp <basic-bp>)))
  (let ((start-node (bp-node start-bp))))
  (let ((end-node (bp-node end-bp))))
  (let ((start-line (bp-line start-bp))))
  (let ((end-line (bp-line end-bp))))
  (let ((start-index (bp-index start-bp))))
  (let ((end-index (bp-index end-bp))))
  (assert (and (>= start-index 0) (<= start-index (line-length start-line)))
         "Start index %d is out of range for line %=" start-index start-line)
  (assert (and (>= end-index 0) (<= end-index (line-length end-line)))
         "End index %d is out of range for line %=" end-index end-line)
  ; Finalize the change record before we do the deletion
  (when *change-record*
    (extend-deletion-record *change-record* :interval interval))
  (cond ((eq start-line end-line)
    (delete-within-line start-line start-index end-index)
    ; We could return 'make-bp(end-line, start-index)', but that's
    ; exactly the same as just returning start-bp...
    start-bp)
  (t
    ; Deleting across multiple lines, maybe even multiple sections
    (let ((buffer (bp-buffer start-bp))))
    (let ((start-section (line-section start-line))))
    (let ((end-section (line-section end-line))))
    (let ((resectionize? (not (eq start-section end-section)))))
    ; Don't allow this deletion if the region spans sections
    ; in a buffer that has hard sections
    (unless (and (buffer-has-hard-sections? buffer)
            (not (eq start-section end-section)))
      (funcall ; First tell the major mode we're deleting multiple lines
      note-multi-line-deletion (buffer-major-mode buffer) interval)
      ;---*** Relocate moving BPs
      (let ((following-line (delete-across-lines start-line start-index end-line end-index))))
      (when start-section
        (let ((start-section start-section)) (declare (dylan-type start-section <basic-section>)))        (setf (%n-lines ; force tighter type...
        start-section) nil)
        ; If we deleted into or over 'section-end-line(start-section)',
        ; we need to fix it to point to the last line currently in the
        ; section.  There are separate cases for "into" and "over" to
        ; save having to do something like 'bp-within-interval?'.
        (when (eq (section-end-line start-section) end-line)
          (setf (section-end-line start-section) start-line))
        (when (and end-section (not (eq start-section end-section)))
          (let ((end-section end-section)) (declare (dylan-type end-section <basic-section>)))        (setf (%n-lines ; force tighter type...
          end-section) nil)
          (setf (section-end-line start-section) start-line)        (setf (funcall ; note duplicate line
          section-start-line end-section) following-line)
          (unless following-line
            (setf (section-end-line end-section) nil))))
      ; Clean up nodes and sections that got emptied dy the deletion.
      ; First pull all remaining lines into the first section...
      (when (and (and start-section end-section) (not (eq start-section end-section)))
        (merge-sections start-section end-section))
      ; ...then fix up the first node's start and end BPs
      (multiple-value-bind (first-line last-line) (cond (start-section (values (section-start-line start-section)
                                    (section-end-line start-section)))
          (t (values (and start-node (bp-line (interval-start-bp start-node)))
                      (and end-node (bp-line (interval-end-bp end-node)))))))
      (when start-node
        (move-bp! (interval-start-bp start-node) first-line 0)
        (move-bp! (interval-end-bp start-node) last-line (line-length last-line))
        (when end-node
          ; ...and get rid of the empty sections and nodes at the end
          (when (not (eq start-node end-node))
            (remove-empty-nodes start-node end-node))))
      (when resectionize?
        (resectionize-section start-section))
      (update-buffer-line-count buffer start-node)
      start-bp))))


; Deletion within a single line
(defmethod delete-within-line
    ((line <text-line>) (start-index <integer>) (end-index <integer>)) (declare (dylan-results))
  ; First relocate moving BPs
  (loop for bp :: <basic-bp> in line-bps (line) do
    (let ((i (bp-index bp))))
    (when (> i start-index)
      (cond ((<= i end-index) (setf (bp-index bp) start-index))
      (t (setf (bp-index bp) (- i (- end-index start-index)))))))
  ; Then slide the contents of the line down and adjust its length
  (let ((length (line-length line))))
  (let ((contents (line-contents line))))
  (without-bounds-checks
    (loop for i :: <integer> from start-index ,
         j :: <integer> from end-index below length do
      (setf (aref contents i) (aref contents j))))
  (setf (line-length line) (- length (- end-index start-index))))

; Default method on diagram lines is a no-op
(defmethod delete-within-line
    ((line <diagram-line>) (start-index <integer>) (end-index <integer>)) (declare (dylan-results))
  nil)


; Deletion across multiple lines
(defmethod delete-across-lines
    ((start-line <text-line>) (start-index <integer>)
     (end-line <basic-line>) (end-index <integer>))
 (declare (dylan-results (following-line (false-or <basic-line>))))
  ; Delete the chaff from the end of the start line
  (let ((new-length start-index)))
  (setf (line-length start-line) new-length)
  (funcall ; Copy the remainder of the end line into the start line
  insert-into-line start-line new-length (as <byte-string> end-line)
                   :start end-index)
  ; Unlink the intervening lines, including the original end-line
  (let ((following-line (line-next end-line))))
  (setf (line-next start-line) following-line)
  (when following-line
    (setf (line-previous following-line) start-line))
  following-line)

(defmethod delete-across-lines
    ((start-line <diagram-line>) (start-index <integer>)
     (end-line <text-line>) (end-index <integer>))
 (declare (dylan-results (following-line (false-or <basic-line>))))
  (funcall ; Things are different for diagram lines, in that we can't pull
  ; the "left over" contents of the end line into the start line.
  ; Just delete the initial contents of the last line, but leave the
  ; first line intact, unlinking the intervening lines
  delete-within-line end-line 0 end-index)
  (let ((following-line end-line)))
  (setf (line-next start-line) following-line)
  (setf (line-previous following-line) start-line)
  following-line)

(defmethod delete-across-lines
    ((start-line <diagram-line>) (start-index <integer>)
     (end-line <diagram-line>) (end-index <integer>))
 (declare (dylan-results (following-line (false-or <basic-line>))))
  ; If there's a diagram line at both the start and the end,
  ; just unlink the intervening lines
  (let ((following-line (line-next end-line))))
  (setf (line-next start-line) following-line)
  (when following-line
    (setf (line-previous following-line) start-line))
  following-line)


(defgeneric note-multi-line-deletion
    ((mode <mode>) (interval <interval>)) (declare (dylan-modifiers open))) (=>)

(defmethod note-multi-line-deletion
    ((mode <mode>) (interval <interval>)) (declare (dylan-results))
  nil)


;/ Fixing up sections and nodes

; This simply pulls all the lines from the last section into the first
; section.  Any sections between the first and the last (exclusive) have
; already been emptied, so don't worry about them.
(defmethod merge-sections
    ((start-section <basic-section>) (end-section <basic-section>)) (declare (dylan-results))
  (assert (not (eq start-section end-section))
         "The start and end sections must be different in 'merge-sections'")
  (let ((start2 (section-start-line end-section))))
  (let ((end2 (section-end-line end-section))))
  ; Do nothing if the end section is already empty
  (when (and start2 end2)
    (loop for line = start2 then line-next (line) ,
         :until ~ line do
      (setf (line-section line) start-section))
    (setf (section-end-line start-section) end2)))

; Remove all of the empty sections and nodes.  We take all sections
; from the start-section (exclusive) to the end-section (inclusive)
; to be empty now.
(defmethod remove-empty-nodes
    ((start-node <basic-node>) (end-node <basic-node>)) (declare (dylan-results))
  (assert (not (eq start-node end-node))
         "The start and end nodes must be different in 'cleanup-empty-nodes'")
  (block break
    (let ((next (node-next start-node))))
    (loop while next do
      (let ((node next)) (declare (dylan-type node <basic-node>)))
      (setf next (node-next node))                ; before we call 'remove-node!'...
      (let ((section (node-section node))))
      (when section
        (let ((container (section-container section))))
        (when container
          (remove-section! container section)))
      (when (or section (equal (interval-start-bp node) (interval-end-bp node)))
        (let ((buffer (node-buffer node))))
        (when buffer
          (remove-node! buffer node)))
      (when (eq node end-node)
        (break)))))
