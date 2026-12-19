;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Insertion primitives

;/ Note that the insertion primitives don't check for read-only-ness.
;/ That is assumed to have been done at a higher level.

;/ Note that only 'insert!' does anything with the change history,
;/ and the more primitive helper functions do not

; Inserts the object after BP, and returns the BP that points after
; the end of the inserted object
(defgeneric insert!
    ((bp <bp>) object &key)) (=> new-bp :: <bp>)

(defmethod insert!
    ((bp <basic-bp>) (char <byte-character>) &key) (declare (dylan-modifiers sealed))
 (declare (dylan-results (new-bp <basic-bp>)))
  (let ((bp (insert-into-line (bp-line bp) (bp-index bp) char))))
  ; Finalize the change record after we do the insertion
  (when *change-record*
    (extend-insertion-record *change-record* :end-bp bp))
  bp)

(defmethod insert!
    ((bp <basic-bp>) (string <byte-string>)
     &key :start (_start <integer> 0) :end (_end <integer> (size string))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (new-bp <basic-bp>)))
  (let ((bp (insert-into-line (bp-line bp) (bp-index bp) string
                            :start _start :end _end))))
  (when *change-record*
    (extend-insertion-record *change-record* :end-bp bp))
  bp)

; Insert a whole interval at the given BP.  This comes up when we
; yank stuff back from the kill ring.
(defmethod insert!
    ((bp <basic-bp>) (interval <basic-interval>) &key) (declare (dylan-modifiers sealed))
 (declare (dylan-results (new-bp <basic-bp>)))
  (let ((first (interval-start-bp interval))) (declare (dylan-type first <basic-bp>)))
  (let ((last (interval-end-bp interval))) (declare (dylan-type last <basic-bp>)))
  (cond ((eq (bp-line first) (bp-line last))
    (funcall ; Single-line interval, just insert it as a string
    insert! bp (as <byte-string> interval)))
  (t
    ; Otherwise split up the line we're inserting into
    (let ((line (bp-line bp))))
    (let ((index (bp-index bp))))
    (let ((new (split-for-insertion line index))))
    ; Copy the text of the first and last lines of the interval...
    (let ((first-line (bp-line first))))
    (let ((last-line (bp-line last))))
    (insert! (line-end line) (as <byte-string> first-line))
    (let ((ebp (insert! (line-start new) (as <byte-string> last-line)))))
    ; Then copy the rest of the interval in as lines
    (unless (eq (line-next first-line) last-line)
      (let ((section (line-section line))))
      (let ((prev line)))
      (loop for line = line-next (first-line) then line-next (line) ,
           :until line == last-line do
        (let ((line (copy-line line))))
        (add-line! section line :after prev)
        (setf prev line)))
    (when *change-record*
      (extend-insertion-record *change-record* :end-bp ebp))
    ebp)))

; Split the line at the given index, and return the new line.
; The old line contains the line contents up to the index, and
; the new line contains the old line contents after the index.
(defmethod split-for-insertion
    ((line <text-line>) (index <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (new-line <text-line>)))
  (let ((length (line-length line))))
  (let ((contents (line-contents line))))
  (let ((section (line-section line))))
  (assert (and (>= index 0) (<= index length))
         "Index %d is out of range for line %=" index line)
  ; Make a new line with the contents of the old line _after_ the index
  (let ((new-length (- length index))))
  (let ((new-line (make (object-class line)
                        :length new-length
                        :contents (copy-sequence contents :start index :end length)))))
  (setf (funcall ; Truncate the new line to contain the contents up to the new '\n'
  line-length line) index)
  (funcall ; Add the new line
  add-line! section new-line :after line)
  ; Relocate moving BPs.  Note that 'move-bp!' can bash the contents
  ; of 'line-bps', so we need to copy it first
  (loop for bp :: <basic-bp> in copy-sequence (line-bps (line)) do
    (let ((i (bp-index bp))))
    (when (>= i index)
      (move-bp! bp new-line (min (- i index) new-length))))
  new-line)


(defmethod insert-into-line
    ((line <text-line>) (index <integer>) (char <byte-character>) &key) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp <basic-bp>)))
  (cond ((equal char #\Newline)
    (let ((new (split-for-insertion line index))))
    (line-start new))
  (t
    (let ((length (line-length line))))
    (assert (and (>= index 0) (<= index length))
           "Index %d is out of range for line %=" index line)
    (setf (funcall ; Grow the line first, since it might clobber the contents
    line-length line) (+ length 1))
    (let ((contents (line-contents line))))
    (insert-at! contents char index)
    ; Relocate moving BPs
    (loop for bp :: <basic-bp> in line-bps (line) do
      (let ((i (bp-index bp))))
      (when (>= i index)
        (setf (bp-index bp) (+ i 1))))
    (make <simple-bp> :line line :index (+ index 1)))))

(defmethod insert-into-line
    ((line <text-line>) (index <integer>) (string <byte-string>)
     &key :start (_start <integer> 0) :end (_end <integer> (size string))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp <basic-bp>)))
  (let ((nl (position string #\Newline :start _start :end _end))))
  (cond ((not nl)
    ; The insertion string has no newline character in it
    (let ((string-length (- _end _start))))
    (cond ((equal string-length 0)
      (funcall ; Nothing to insert, do nothing
      make <simple-bp> :line line :index index))
    (t
      ; Make room for the insertion string within the line
      (let ((length (line-length line))) (declare (dylan-type length <integer>)))
      (let ((new-length (+ length string-length))) (declare (dylan-type new-length <integer>)))
      (assert (and (>= index 0) (<= index length))
             "Index %d is out of range for line %=" index line)
      (setf (line-length line) new-length)
      (let ((contents (line-contents line))))
      (without-bounds-checks
        (loop for i :: <integer> from length - 1 by -1 ,
             j :: <integer> from new-length - 1 by -1 ,
             :until i < index do
          (setf (aref contents j) (aref contents i)))
        ; Copy in the new contents
        (loop for i :: <integer> from _start below _end ,
             j :: <integer> from index do
          (setf (aref contents j) (aref string i))))
      ; Relocate moving BPs
      (loop for bp :: <basic-bp> in line-bps (line) do
        (let ((i (bp-index bp))))
        (when (>= i index)
          (setf (bp-index bp) (+ i string-length))))
      (make <simple-bp> :line line :index (+ index string-length)))))
  (t
    ; The insertion string has at least one newline character in it
    ;--- This could do with a more efficient implementation
    (loop until (not nl) do
      (let ((nbp (insert-into-line line index string
                                 :start _start :end nl))))
      (when (and (< nl (size string)) (equal (aref string nl) #\Newline))
        (insert-moving! nbp #\Newline))
      (setf line (bp-line nbp))
      (setf index (bp-index nbp))
      (setf _start (+ nl 1))
      (setf nl (and (< _start _end)
            (or (position string #\Newline :start _start :end _end) _end))))
    (make <simple-bp> :line line :index index))))


; By default, inserting into a diagram creates a new line and inserts there
(defmethod insert-into-line
    ((line <diagram-line>) (index <integer>) (char <byte-character>) &key)
 (declare (dylan-results (bp <basic-bp>)))
  (assert (equal index 0)
         "Diagram lines can only be inserted into at index 0")
  (let ((section (line-section line))))
  (let ((new (make <text-line> :contents ""))))
  (add-line! section new :after (line-previous line))
  (let ((bp (line-start new))))
  (cond ((equal char #\Newline) bp)
  (t (insert! bp char))))

(defmethod insert-into-line
    ((line <diagram-line>) (index <integer>) (string <byte-string>)
     &key :start (_start <integer> 0) :end (_end <integer> (size string)))
 (declare (dylan-results (bp <basic-bp>)))
  (assert (equal index 0)
         "Diagram lines can only be inserted into at index 0")
  (let ((section (line-section line))))
  (let ((new (make <text-line> :contents ""))))
  (add-line! section new :after (line-previous line))
  (let ((bp (line-start new))))
  (insert! bp string :start _start :end _end))


(defun insert-moving!
    ((bp <basic-bp>) object
     &rest keys &key :start _start :end _end)
 (declare (dylan-results (bp <basic-bp>)))
  (ignore _start _end)
  (let ((new-bp (apply insert! bp object keys))))
  (move-bp! bp (bp-line new-bp) (bp-index new-bp)))
