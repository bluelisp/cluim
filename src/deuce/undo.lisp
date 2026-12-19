;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Undo histories

(define-protocol <<undo-history>>
  function (find-change-record
    interval :: <interval> class :: (subclass <change-record>)
     &rest initargs &key &allow-other-keys)
 (=> record :: (false-or <change-record>) history :: (false-or <undo-history>))
  function (close-change-record
    record :: <change-record>) (=>)
  function (extend-insertion-record
    record :: <change-record> &key &allow-other-keys) (=>)
  function (extend-deletion-record
    record :: <change-record> &key &allow-other-keys) (=>)
  function (add-change-record
    history :: <undo-history> record :: <change-record>) (=>)
  function (reset-undo-history
    history :: <undo-history>) (=>)
  function (undo-history-state
    history :: <undo-history>) (=> n-undo :: <integer> n-redo :: <integer>)
  ; These all take a window so they can arrange to do redisplay
  function (undo!
    window :: <window> buffer :: <buffer> history :: <undo-history>) (=>)
  function (undo-all!
    window :: <window> buffer :: <buffer> history :: <undo-history>) (=>)
  function (redo!
    window :: <window> buffer :: <buffer> history :: <undo-history>) (=>)
  function (redo-all!
    window :: <window> buffer :: <buffer> history :: <undo-history>) (=>))

; Undo histories are be kept per source-container (_not_ buffer or window!)
; but the idea is to use the element's undo tick as a timestamp in order to
; sequence undo/redo operations within a buffer.
(defclass <undo-history> (<object>) ((dylan-slot
  ; We maintain a vector of changes and an index into it.  The index gives
  ; the next place where a change record will be added.  The index will be
  ; less than or equal to the size; when it's less than the size, all elements
  ; after the index have been undone (and can now be redone).
  sealed slot %records :: <stretchy-object-vector> = make (<stretchy-vector>)) (dylan-slot
  sealed slot %index :: <integer> = 0)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<undo-history>))
(define-domain initialize sealed <undo-history>)


(define-protocol <<change-record>>
  ; These take a window so they can arrange to do redisplay
  ; Note that they also assume that *buffer* is properly bound!
  function (do-undo
    window :: <window> record :: <change-record>) (=>)
  function (do-redo
    window :: <window> record :: <change-record>) (=>))

; Note that the BPs in change records a temporary BPs (i.e., they don't
; store their buffers), meaning that 'undo!' and 'redo!' need to be careful
; to establish a proper binding for *buffer* for composite buffers.
; 'buffer-undo-history' returns the proper buffer to use for this.
(defclass <change-record> (<object>) ((dylan-slot
  sealed slot change-record-start-bp :: false-or (<basic-bp>) = nil) (dylan-slot
  sealed slot change-record-end-bp :: false-or (<basic-bp>) = nil) (dylan-slot
  ;---*** What do we do about the section modification tick(s)?
  sealed slot %buffer-tick :: <integer> = 0)) (declare (dylan-modifiers open abstract primary)))

(defmethod initialize-modification-ticks
    ((record <change-record>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((start-bp (change-record-start-bp record))) (declare (dylan-type start-bp <basic-bp>)))
  (let ((end-bp (change-record-end-bp record))) (declare (dylan-type end-bp <basic-bp>)))
  (let ((buffer (bp-buffer start-bp))) (declare (dylan-type buffer <basic-buffer>)))
  (setf (%buffer-tick record) (buffer-modification-tick buffer)))

(defmethod restore-modification-ticks
    ((record <change-record>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((start-bp (change-record-start-bp record))) (declare (dylan-type start-bp <basic-bp>)))
  (let ((end-bp (change-record-end-bp record))) (declare (dylan-type end-bp <basic-bp>)))
  (let ((buffer (bp-buffer start-bp))) (declare (dylan-type buffer <basic-buffer>)))
  (let ((old-modified? (buffer-modified? buffer))))
  (setf (buffer-modification-tick buffer) (%buffer-tick record))
  (let ((new-modified? (buffer-modified? buffer))))
  (unless (eq new-modified? old-modified?)
    (note-buffer-changed-everywhere buffer new-modified?)))

(defmethod extend-insertion-record
    ((record <change-record>) &key) (declare (dylan-results))
  nil)

(defmethod extend-deletion-record
    ((record <change-record>) &key) (declare (dylan-results))
  nil)


(defparameter *change-record* nil (declare (dylan-modifiers thread)) (declare (dylan-type *change-record* (false-or <change-record>))))

(define-macro with-change-recording
  (dylan-brace (with-change-recording ? (equal record:name ?) buffer:expression ? class:expression &rest ? initargs:*
      ? : body))
    => (dylan-brace (equal (let ? record _history) (find-change-record ? buffer ? class ? initargs))
         (dynamic-bind (equal *change-record* ?) record
           (block
             ? body
           (dylan-afterwards
             (when _history
               (close-change-record ? record)
               (add-change-record _history ? record))))))
  (dylan-brace (with-change-recording ? buffer:expression ? class:expression &rest ? initargs:*
      ? : body))
    => (dylan-brace (equal (let _record _history) (find-change-record ? buffer ? class ? initargs))
         (dynamic-bind (equal *change-record* _record)
           (block
             ? body
           (dylan-afterwards
             (when _history
               (close-change-record _record)
               (add-change-record _history _record)))))))

(defmethod add-change-record
    ((history <undo-history>) (record <change-record>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (let ((records (%records history))))
  (let ((index (%index history))))
  (cond ((< index (size records))
    (setf (funcall ; The user has done some undos; effectively cancel all of the stuff
    ; following the current index, and insert the new element here
    size records) (+ index 1))
    (setf (aref records index) record)
    (setf (%index history) (+ index 1)))
  (t
    ; 'find-change-record' might have returned the previous change
    ; record, in which case we don't want to add it again
    (when (or (equal index 0) (not (eq (aref records (- index 1)) record)))
      (add! records record)
      (setf (%index history) (+ index 1))))))

(defmethod reset-undo-history
    ((history <undo-history>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (size (%records history)) 0)
  (setf (%index history) 0))

(defmethod undo-history-state
    ((history <undo-history>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (n-undo <integer>) (n-redo <integer>)))
  (let ((records (%records history))))
  (let ((index (%index history))))
  (values index (- (size records) index)))


;/ Undo elements

; The class for simple insertions, which get merged
(defclass <insert-change-record> (<change-record>) ((dylan-slot
  ; This gets filled in when an undo gets done
  sealed slot change-record-new-text :: false-or (<string>) = nil)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<insert-change-record>))
(define-domain initialize sealed <insert-change-record>)

(defmethod initialize
    ((record <insert-change-record>)
     &key :start-bp sbp :end-bp ebp) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (let ((start-bp sbp)) (declare (dylan-type start-bp <basic-bp>)))
  (let ((end-bp (or ebp sbp))) (declare (dylan-type end-bp <basic-bp>)))
  (setf (funcall ; We maintain the BP positions by hand, so they don't need to be moving
  change-record-start-bp record)
    (make <bp> :line (bp-line start-bp) :index (bp-index start-bp)))
  (setf (change-record-end-bp record)
    (make <bp> :line (bp-line end-bp) :index (bp-index end-bp)))
  (initialize-modification-ticks record))

(defmethod find-change-record
    ((buffer <basic-buffer>) (class (eql <insert-change-record>))
     &rest initargs &key start-bp end-bp)
 (declare (dylan-results (record (false-or <insert-change-record>)) (history (false-or <undo-history>))))
  (let ((section (line-section (bp-line (or start-bp end-bp))))))
  (let ((history (buffer-undo-history buffer :section section))))
  (cond (history
    (let ((records (%records history))))
    (let ((index (%index history))))
    (let ((record (and (> index 0) (aref records (- index 1))))))
    ; Try to use the previous change record if it's for an insertion
    (cond ((and record (eq (object-class record) <insert-change-record>))
      (dylan-case
        end-bp =>
          (funcall ; Looks like we're doing a 'yank-next'
          values record history)
        (equal start-bp (change-record-end-bp record)) =>
          (funcall ; If the new insertion is contiguous with the previous one,
          ; and it's not across a newline, merge the two insertions
          values record history)
        otherwise =>
          (funcall ; Otherwise make a new record
          values (apply make class initargs) history)))
    (t
      (values (apply make class initargs) history))))
  (t
    (values nil nil))))

(defmethod close-change-record
    ((record <insert-change-record>)) (declare (dylan-results))
  nil)

(defmethod extend-insertion-record
    ((record <insert-change-record>) &key end-bp) (declare (dylan-results))
  (move-bp! (change-record-end-bp record) (bp-line end-bp) (bp-index end-bp)))

(defmethod do-undo
    ((window <window>) (record <insert-change-record>)) (declare (dylan-results))
  (let ((start-bp (change-record-start-bp record))) (declare (dylan-type start-bp <basic-bp>)))
  (let ((end-bp (change-record-end-bp record))) (declare (dylan-type end-bp <basic-bp>)))
  (let ((interval (make-interval start-bp end-bp :in-order? t))))
  (setf (change-record-new-text record) (as <string> interval))
  (delete! interval)
  (restore-modification-ticks record)
  (move-point! start-bp :window window)
  (queue-region-redisplay window start-bp end-bp :centering 0))

(defmethod do-redo
    ((window <window>) (record <insert-change-record>)) (declare (dylan-results))
  (let ((start-bp (change-record-start-bp record))) (declare (dylan-type start-bp <basic-bp>)))
  (let ((end-bp (insert! start-bp (change-record-new-text record)))) (declare (dylan-type end-bp <basic-bp>)))
  (setf (change-record-new-text record) nil)
  (move-point! end-bp :window window)
  (queue-region-redisplay window start-bp end-bp :centering 0))


; The class for "bulk" or newline insertions, which don't get merged
(defclass <paste-change-record> (<insert-change-record>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<paste-change-record>))
(define-domain initialize sealed <paste-change-record>)

(defmethod find-change-record
    ((buffer <basic-buffer>) (class (eql <paste-change-record>))
     &rest initargs &key start-bp end-bp)
 (declare (dylan-results (record (false-or <paste-change-record>)) (history (false-or <undo-history>))))
  (let ((section (line-section (bp-line (or start-bp end-bp))))))
  (let ((history (buffer-undo-history buffer :section section))))
  (cond (history
    (let ((records (%records history))))
    (let ((index (%index history))))
    (let ((record (and (> index 0) (aref records (- index 1))))))
    ; Try to use the previous change record we're doing 'yank-next'
    (cond ((and record (eq (object-class record) <paste-change-record>))
      (dylan-case
        end-bp =>
          (funcall ; Looks like we're doing a 'yank-next'
          values record history)
        otherwise =>
          (funcall ; Otherwise make a new record
          values (apply make class initargs) history)))
    (t
      (values (apply make class initargs) history))))
  (t
    (values nil nil))))


; The class for simple deletions, which get merged
(defclass <delete-change-record> (<change-record>) ((dylan-slot
  ; This gets filled in as the change record gets built
  sealed slot change-record-old-text :: false-or (<string>) = "")) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<delete-change-record>))
(define-domain initialize sealed <delete-change-record>)

(defmethod initialize
    ((record <delete-change-record>)
     &key :start-bp sbp :end-bp ebp interval) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (multiple-value-bind (start-bp end-bp) (order-bps (or sbp (interval-start-bp interval))
                                     (or (or ebp sbp) (interval-end-bp interval))))
  (setf (funcall ; We maintain the BP positions by hand, so they don't need to be moving
  change-record-start-bp record)
    (make <bp> :line (bp-line start-bp) :index (bp-index start-bp)))
  (setf (change-record-end-bp record)
    (make <bp> :line (bp-line end-bp) :index (bp-index end-bp)))
  (funcall ; 'extend-deletion-record' will initialize the old-text slot
  initialize-modification-ticks record))

(defmethod find-change-record
    ((buffer <basic-buffer>) (class (eql <delete-change-record>))
     &rest initargs &key start-bp end-bp interval)
 (declare (dylan-results (record (false-or <delete-change-record>)) (history (false-or <undo-history>))))
  (let ((start-bp (or start-bp (interval-start-bp interval)))))
  (let ((end-bp (or end-bp (interval-end-bp interval)))))
  (let ((section (line-section (bp-line (or start-bp end-bp))))))
  (let ((history (buffer-undo-history buffer :section section))))
  (cond (history
    (let ((records (%records history))))
    (let ((index (%index history))))
    (let ((record (and (> index 0) (aref records (- index 1))))))
    ; Try to use the previous change record if it's for a deletion
    (cond ((and record (eq (object-class record) <delete-change-record>))
      (dylan-case
        (equal start-bp (change-record-start-bp record)) =>
          (funcall ; If the start BP is not apparently moving,
          ; it's probably repeated uses of 'delete-character'
          values record history)
        (equal end-bp (change-record-start-bp record)) =>
          (funcall ; If the start BP lines up with the saved end BP,
          ; it's probably repeated uses of 'rubout-character'
          values record history)
        otherwise =>
          (funcall ; Otherwise don't merge
          values (apply make class initargs) history)))
    (t
      (values (apply make class initargs) history))))
  (t
    (values nil nil))))

(defmethod close-change-record
    ((record <delete-change-record>)) (declare (dylan-results))
  nil)

(defmethod extend-deletion-record
    ((record <delete-change-record>) &key interval) (declare (dylan-results))
  (let ((start-bp (interval-start-bp interval))) (declare (dylan-type start-bp <basic-bp>)))
  (let ((end-bp (interval-end-bp interval))) (declare (dylan-type end-bp <basic-bp>)))
  (dylan-case
    (equal start-bp (change-record-start-bp record)) =>
      (setf (funcall ; Finish the merged delete
      change-record-old-text record)
        (concatenate-as <string>
                          (change-record-old-text record)
                          (as <string> interval)))
      (move-bp! (change-record-end-bp record) (bp-line end-bp) (bp-index end-bp))
    (equal end-bp (change-record-start-bp record)) =>
      (setf (funcall ; Finish the merged rubout
      change-record-old-text record)
        (concatenate-as <string>
                          (as <string> interval)
                          (change-record-old-text record)))
      (move-bp! (change-record-start-bp record) (bp-line start-bp) (bp-index start-bp))
    otherwise =>
      ; Otherwise nothing to do
      nil))

(defmethod do-undo
    ((window <window>) (record <delete-change-record>)) (declare (dylan-results))
  (let ((start-bp (change-record-start-bp record))) (declare (dylan-type start-bp <basic-bp>)))
  (let ((end-bp (insert! start-bp (change-record-old-text record)))) (declare (dylan-type end-bp <basic-bp>)))
  (setf (change-record-end-bp record) end-bp)
  (restore-modification-ticks record)
  (move-point! end-bp :window window)
  (queue-region-redisplay window start-bp end-bp :centering 0))

(defmethod do-redo
    ((window <window>) (record <delete-change-record>)) (declare (dylan-results))
  (let ((start-bp (change-record-start-bp record))) (declare (dylan-type start-bp <basic-bp>)))
  (let ((end-bp (change-record-end-bp record))) (declare (dylan-type end-bp <basic-bp>)))
  (let ((interval (make-interval start-bp end-bp :in-order? t))))
  (delete! interval)
  (move-point! start-bp :window window)
  (queue-region-redisplay window start-bp end-bp :centering 0))


; The class for "bulk" deletions, which don't get merged
(defclass <kill-change-record> (<delete-change-record>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<kill-change-record>))
(define-domain initialize sealed <kill-change-record>)

(defmethod find-change-record
    ((buffer <basic-buffer>) (class (eql <kill-change-record>))
     &rest initargs &key start-bp end-bp interval)
 (declare (dylan-results (record (false-or <kill-change-record>)) (history (false-or <undo-history>))))
  (let ((start-bp (or start-bp (interval-start-bp interval)))))
  (let ((end-bp (or end-bp (interval-end-bp interval)))))
  (let ((section (line-section (bp-line (or start-bp end-bp))))))
  (let ((history (buffer-undo-history buffer :section section))))
  (cond (history
    ; 'extend-deletion-record' will initialize the old-text slot
    (let ((record (apply make class initargs))))
    (values record history))
  (t
    (values nil nil))))


; The class for any sort of replacement, which don't get merged
(defclass <replace-change-record> (<change-record>) ((dylan-slot
  ; This gets filled in as the change record gets built
  sealed slot change-record-old-text :: false-or (<string>) = "") (dylan-slot
  ; This gets filled in when an undo gets done
  sealed slot change-record-new-text :: false-or (<string>) = nil)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<replace-change-record>))
(define-domain initialize sealed <replace-change-record>)

(defmethod initialize
    ((record <replace-change-record>)
     &key :start-bp sbp :end-bp ebp interval (moving? nil)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (multiple-value-bind (start-bp end-bp) (order-bps (or sbp (interval-start-bp interval))
                                     (or (or ebp sbp) (interval-end-bp interval))))
  (let ((interval (or interval (make-interval start-bp end-bp :in-order? t)))))
  (setf (funcall ; The end BP may need to move in case the replacement changes
  ; the size of the interval
  change-record-start-bp record)
    (make <bp> :line (bp-line start-bp) :index (bp-index start-bp)))
  (setf (change-record-end-bp record)
    (make <bp> :line (bp-line end-bp) :index (bp-index end-bp)
            :moving? moving?))
  (setf (change-record-old-text record) (as <string> interval))
  (initialize-modification-ticks record))

(defmethod find-change-record
    ((buffer <basic-buffer>) (class (eql <replace-change-record>))
     &rest initargs &key start-bp end-bp interval)
 (declare (dylan-results (record (false-or <replace-change-record>)) (history (false-or <undo-history>))))
  (let ((start-bp (or start-bp (interval-start-bp interval)))))
  (let ((end-bp (or end-bp (interval-end-bp interval)))))
  (let ((section (line-section (bp-line (or start-bp end-bp))))))
  (let ((history (buffer-undo-history buffer :section section))))
  (cond (history
    (values (apply make class initargs) history))
  (t
    (values nil nil))))

(defmethod close-change-record
    ((record <replace-change-record>)) (declare (dylan-results))
  nil)

(defmethod do-undo
    ((window <window>) (record <replace-change-record>)) (declare (dylan-results))
  (let ((start-bp (change-record-start-bp record))) (declare (dylan-type start-bp <basic-bp>)))
  (let ((end-bp (change-record-end-bp record))) (declare (dylan-type end-bp <basic-bp>)))
  (let ((interval (make-interval start-bp end-bp :in-order? t))))
  (setf (change-record-new-text record) (as <string> interval))
  (delete! interval)
  (let ((new-bp (insert! start-bp (change-record-old-text record)))))
  (move-bp! (change-record-end-bp record) (bp-line new-bp) (bp-index new-bp))
  (restore-modification-ticks record)
  (move-point! new-bp :window window)
  (queue-region-redisplay window start-bp new-bp :centering 0))

(defmethod do-redo
    ((window <window>) (record <replace-change-record>)) (declare (dylan-results))
  (let ((start-bp (change-record-start-bp record))) (declare (dylan-type start-bp <basic-bp>)))
  (let ((end-bp (change-record-end-bp record))) (declare (dylan-type end-bp <basic-bp>)))
  (let ((interval (make-interval start-bp end-bp :in-order? t))))
  (delete! interval)
  (let ((new-bp (insert! start-bp (change-record-new-text record)))))
  (move-bp! (change-record-end-bp record) (bp-line new-bp) (bp-index new-bp))
  (setf (change-record-new-text record) nil)
  (move-point! new-bp :window window)
  (queue-region-redisplay window start-bp new-bp :centering 0))


; A more efficient class for indenting entire regions
(defclass <indentation-change-record> (<change-record>) ((dylan-slot
  sealed slot %old-indentation :: <simple-object-vector> = #[]) (dylan-slot
  sealed slot %new-indentation :: <simple-object-vector> = #[])) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<indentation-change-record>))
(define-domain initialize sealed <indentation-change-record>)

(defmethod initialize
    ((record <indentation-change-record>)
     &key :start-bp sbp :end-bp ebp interval) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (multiple-value-bind (start-bp end-bp) (order-bps (or sbp (interval-start-bp interval))
                                     (or (or ebp sbp) (interval-end-bp interval))))
  (let ((start-bp (make <bp> :line (bp-line start-bp) :index 0))))
  (let ((end-bp (make <bp> :line (bp-line end-bp) :index 0))))
  (let ((interval (make-interval start-bp end-bp :in-order? t))))
  (setf (change-record-start-bp record) start-bp)
  (setf (change-record-end-bp record) end-bp)
  (let ((n (count-lines interval))) (declare (dylan-type n <integer>)))
  (let ((i 0)) (declare (dylan-type i <integer>)))
  (let ((old (make <vector> :size n))) (declare (dylan-type old <simple-object-vector>)))
  ;--- Very ugly that we need a window in order to do this
  (let ((window (frame-window *editor-frame*))) (declare (dylan-type window <basic-window>)))
  (let ((mode (buffer-major-mode (bp-buffer start-bp)))) (declare (dylan-type mode <major-mode>)))
  (let ((space-width (string-size window " "))))
  (local (local-method measure-indentation ((line <basic-line>) si ei last?)
          (ignore si ei last?)
          (let ((indentation (cond ((text-line? line)
                (let ((bp (forward-over! (line-start line) (vector #\Space #\Tab)))))
                (let ((margin (line-margin line mode window))))
                (let ((indentation (- (index->position (bp-line bp) mode window (bp-index bp)) margin))))
                (floor/ indentation space-width))
              (t
                0)))))
          (setf (aref old i) indentation)
          (inc! i)))
  (do-lines measure-indentation interval)
  (setf (%old-indentation record) old)
  (initialize-modification-ticks record))

(defmethod find-change-record
    ((buffer <basic-buffer>) (class (eql <indentation-change-record>))
     &rest initargs &key start-bp end-bp interval)
 (declare (dylan-results (record (false-or <indentation-change-record>)) (history (false-or <undo-history>))))
  (let ((start-bp (or start-bp (interval-start-bp interval)))))
  (let ((end-bp (or end-bp (interval-end-bp interval)))))
  (let ((section (line-section (bp-line (or start-bp end-bp))))))
  (let ((history (buffer-undo-history buffer :section section))))
  (cond (history
    (values (apply make class initargs) history))
  (t
    (values nil nil))))

(defmethod close-change-record
    ((record <indentation-change-record>)) (declare (dylan-results))
  (let ((n (size (%old-indentation record)))) (declare (dylan-type n <integer>)))
  (let ((i 0)) (declare (dylan-type i <integer>)))
  (let ((new (make <vector> :size n))) (declare (dylan-type new <simple-object-vector>)))
  (let ((start-bp (change-record-start-bp record))) (declare (dylan-type start-bp <basic-bp>)))
  (let ((end-bp (change-record-end-bp record))) (declare (dylan-type end-bp <basic-bp>)))
  (let ((interval (make-interval start-bp end-bp :in-order? t))))
  ;--- Very ugly that we need a window in order to do this
  (let ((window (frame-window *editor-frame*))) (declare (dylan-type window <basic-window>)))
  (let ((mode (buffer-major-mode (bp-buffer start-bp)))) (declare (dylan-type mode <major-mode>)))
  (let ((space-width (string-size window " "))))
  (local (local-method measure-indentation ((line <basic-line>) si ei last?)
          (ignore si ei last?)
          (let ((indentation (cond ((text-line? line)
                (let ((bp (forward-over! (line-start line) (vector #\Space #\Tab)))))
                (let ((margin (line-margin line mode window))))
                (let ((indentation (- (index->position (bp-line bp) mode window (bp-index bp)) margin))))
                (floor/ indentation space-width))
              (t
                0)))))
          (setf (aref new i) indentation)
          (inc! i)))
  (do-lines measure-indentation interval)
  (setf (%new-indentation record) new))

(defmethod do-undo
    ((window <window>) (record <indentation-change-record>)) (declare (dylan-results))
  (let ((old (%old-indentation record))) (declare (dylan-type old <simple-object-vector>)))
  (let ((i 0)) (declare (dylan-type i <integer>)))
  (let ((start-bp (change-record-start-bp record))) (declare (dylan-type start-bp <basic-bp>)))
  (let ((end-bp (change-record-end-bp record))) (declare (dylan-type end-bp <basic-bp>)))
  (let ((interval (make-interval start-bp end-bp :in-order? t))))
  (local (local-method change-indentation ((line <basic-line>) si ei last?)
          (ignore si ei last?)
          (let ((indentation (aref old i))))
          (inc! i)
          (let ((bp1 (line-start line))))
          (let ((bp2 (forward-over bp1 (vector #\Space #\Tab)))))
          (delete! (make-interval bp1 bp2 :in-order? t))
          (let ((spaces (make <byte-string> :size indentation :fill #\Space))))
          (insert! bp1 spaces)))
  (do-lines change-indentation interval)
  (restore-modification-ticks record)
  (move-point! end-bp :window window)
  (queue-region-redisplay window start-bp end-bp :centering 0))

(defmethod do-redo
    ((window <window>) (record <indentation-change-record>)) (declare (dylan-results))
  (let ((new (%new-indentation record))) (declare (dylan-type new <simple-object-vector>)))
  (let ((i 0)) (declare (dylan-type i <integer>)))
  (let ((start-bp (change-record-start-bp record))) (declare (dylan-type start-bp <basic-bp>)))
  (let ((end-bp (change-record-end-bp record))) (declare (dylan-type end-bp <basic-bp>)))
  (let ((interval (make-interval start-bp end-bp :in-order? t))))
  (local (local-method change-indentation ((line <basic-line>) si ei last?)
          (ignore si ei last?)
          (let ((indentation (aref new i))))
          (inc! i)
          (let ((bp1 (line-start line))))
          (let ((bp2 (forward-over bp1 (vector #\Space #\Tab)))))
          (delete! (make-interval bp1 bp2 :in-order? t))
          (let ((spaces (make <byte-string> :size indentation :fill #\Space))))
          (insert! bp1 spaces)))
  (do-lines change-indentation interval)
  (move-point! end-bp :window window)
  (queue-region-redisplay window start-bp end-bp :centering 0))


;/ Undo and redo

(defmethod undo!
    ((window <basic-window>) (buffer <basic-buffer>) (history <undo-history>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  ; Change records probably have temporary BPs in them, so we need to bind
  ; *buffer* so that 'bp-buffer' does the right thing for composite buffers
  (dynamic-bind (equal *buffer* buffer)
    (let ((records (%records history))))
    (let ((index (%index history))))
    (when (> index 0)
      (do-undo window (aref records (- index 1)))
      (setf (%index history) (- index 1)))))

(defmethod undo-all!
    ((window <basic-window>) (buffer <basic-buffer>) (history <undo-history>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (dynamic-bind (equal *buffer* buffer)
    (let ((records (%records history))))
    (let ((index (%index history))))
    (loop while (> index 0) do
      (do-undo window (aref records (- index 1)))
      (setf index (- index 1)))
    (setf (%index history) 0)))


(defmethod redo!
    ((window <basic-window>) (buffer <basic-buffer>) (history <undo-history>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (dynamic-bind (equal *buffer* buffer)
    (let ((records (%records history))))
    (let ((index (%index history))))
    (when (< index (size records))
      (do-redo window (aref records index))
      (setf (%index history) (+ index 1)))))

(defmethod redo-all!
    ((window <basic-window>) (buffer <basic-buffer>) (history <undo-history>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (dynamic-bind (equal *buffer* buffer)
    (let ((records (%records history))))
    (let ((index (%index history))))
    (loop while (< index (size records)) do
      (do-redo window (aref records index))
      (setf index (+ index 1)))
    (setf (%index history) (size records))))
