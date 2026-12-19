;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ BPs, that is, buffer pointers

(define-protocol <<bp>>
  getter (bp-line
    bp :: <bp>) (=> line :: <line>)
  setter (bp-line-setter
    line :: <line> bp :: <bp>) (=> line :: <line>)
  getter (bp-index
    bp :: <bp>) (=> index :: <integer>)
  setter (bp-index-setter
    index :: <integer> bp :: <bp>) (=> index :: <integer>)
  getter (bp-buffer
    bp :: <bp>) (=> buffer :: <buffer>)
  setter (bp-buffer-setter
    buffer :: <buffer> bp :: <bp>) (=> buffer :: <buffer>)
  getter (bp-character
    bp :: <bp>) (=> char :: <character>)
  setter (bp-character-setter
    char :: <character> bp :: <bp>) (=> char :: <character>)
  function (simple-bp?
    bp :: <bp>) (=> simple? :: <boolean>)
  function (moving-bp?
    bp :: <bp>) (=> moving? :: <boolean>)
  function (bp-less?
    bp1 :: <bp> bp2 :: <bp>) (=> less? :: <boolean>)
  function (bp-greater?
    bp1 :: <bp> bp2 :: <bp>) (=> greater? :: <boolean>)
  function (copy-bp
     bp :: <bp>) (=> new-bp :: <bp>)
  function (move-bp!
    bp :: <bp> line :: <line> index :: <integer>) (=> bp :: <bp>)
  function (kill-bp!
    bp :: <bp>) (=>))

; A BP ("buffer pointer") points to a line and an index in the line.
; "Moving" BPs will get this index updated as insertions and deletions
; take place within the same line.
(defclass <basic-bp> (<bp>) ((dylan-slot                ; _not_ open!
  sealed slot bp-line :: <basic-line> ,
    :required-init-keyword :line) (dylan-slot
  sealed slot bp-index :: <integer> ,
    :required-init-keyword :index)) (declare (dylan-modifiers abstract primary)))

(defmethod make
    ((class (eql <bp>)) &rest initargs &key (buffer nil) (moving? nil) &allow-other-keys) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (bp <basic-bp>)))
  (let ((class (cond (buffer
                (cond (moving? <permanent-moving-bp>) (t <permanent-bp>)))
              (t
                (cond (moving? <simple-moving-bp>) (t <simple-bp>)))))))
  (apply make class initargs))

; Simple, error-checking interface to create a <simple-bp>
(defun make-bp
    ((line <basic-line>) (index <integer>)) (declare (dylan-modifiers inline)) (declare (dylan-results (bp <simple-bp>)))
  (assert (and (>= index 0) (<= index (line-length line)))
         "Index %d is out of range for line %= in 'make-bp'" index line)
  (make <simple-bp> :line line :index index))

(defmethod =
    ((bp1 <basic-bp>) (bp2 <basic-bp>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (equal? <boolean>)))
  (and (and (eq (bp-line bp1) (bp-line bp2))
  (equal (bp-index bp1) (bp-index bp2)))
  (eq (bp-buffer bp1) (bp-buffer bp2))))

(defmethod bp-less?
    ((bp1 <basic-bp>) (bp2 <basic-bp>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (less? <boolean>)))
  (assert (eq (bp-buffer bp1) (bp-buffer bp2))
         "'bp-less?' can't compare BPs from two different buffers: %= and %=" bp1 bp2)
  (let ((line1 (bp-line bp1))))
  (let ((line2 (bp-line bp2))))
  (cond ((eq line1 line2)
    (< (bp-index bp1) (bp-index bp2)))
  (t
    (line-less? (bp-buffer bp1) line1 line2))))

(defmethod bp-greater?
    ((bp1 <basic-bp>) (bp2 <basic-bp>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (greater? <boolean>)))
  (assert (eq (bp-buffer bp1) (bp-buffer bp2))
         "'bp-greater?' can't compare BPs from two different buffers: %= and %=" bp1 bp2)
  (let ((line1 (bp-line bp1))))
  (let ((line2 (bp-line bp2))))
  (cond ((eq line1 line2)
    (> (bp-index bp1) (bp-index bp2)))
  (t
    (not (line-less? (bp-buffer bp1) line1 line2)))))

(defun order-bps
    ((bp1 <basic-bp>) (bp2 <basic-bp>)) (declare (dylan-modifiers inline)) (declare (dylan-results (sbp <basic-bp>) (ebp <basic-bp>)))
  (cond ((or (equal bp1 bp2) (bp-less? bp1 bp2)) (values bp1 bp2))
  (t (values bp2 bp1))))


; Moving BPs get their line and index updated as insertions and
; deletions occur
(defclass <moving-bp-mixin> (<bp>) () (declare (dylan-modifiers open abstract)))

(defmethod initialize
    ((bp <moving-bp-mixin>) &key) (declare (dylan-results))
  (next-method)
  (funcall ; This line needs to keep track of the new BP
  push! (line-bps (bp-line bp)) bp))

(defmethod moving-bp?
    ((bp <basic-bp>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (moving? (singleton nil))))
  nil)

(defmethod moving-bp?
    ((bp <moving-bp-mixin>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (moving? (singleton t))))
  t)


; A simple BP is associated with the "current" buffer, that is, when
; you call 'bp-buffer' on a simple BP, you get the value of *buffer*
(defclass <simple-bp> (<basic-bp>) () (declare (dylan-modifiers sealed)))

(defclass <simple-moving-bp> (<moving-bp-mixin> <simple-bp>) () (declare (dylan-modifiers sealed)))

(defmethod bp-buffer
    ((bp <simple-bp>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (buffer <basic-buffer>)))
  *buffer*)

(defmethod copy-bp
    ((bp <simple-bp>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (new-bp <simple-bp>)))
  (make <simple-bp>
       :line (bp-line bp) :index (bp-index bp)
       :moving? (moving-bp? bp)))

(defmethod simple-bp?
    ((bp <simple-bp>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (simple? (singleton t))))
  t)


; A permanent BP is associated with a given buffer
(defclass <permanent-bp> (<basic-bp>) ((dylan-slot
  sealed slot bp-buffer :: <basic-buffer> ,
    :required-init-keyword :buffer)) (declare (dylan-modifiers sealed)))

(defclass <permanent-moving-bp> (<moving-bp-mixin> <permanent-bp>) () (declare (dylan-modifiers sealed)))

(defmethod copy-bp
    ((bp <permanent-bp>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (new-bp <permanent-bp>)))
  (make <permanent-bp>
       :line (bp-line bp) :index (bp-index bp) :buffer (bp-buffer bp)
       :moving? (moving-bp? bp)))

(defmethod simple-bp?
    ((bp <permanent-bp>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (simple? (singleton nil))))
  nil)

(defmethod as
    ((class (subclass <permanent-bp>)) (bp <simple-bp>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp <permanent-bp>)))
  (make <permanent-bp>
       :line (bp-line bp) :index (bp-index bp) :buffer (bp-buffer bp)
       :moving? (moving-bp? bp)))

(defmethod as
    ((class (subclass <permanent-bp>)) (bp <permanent-bp>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp <permanent-bp>)))
  bp)


;/ Seal the domains on BPs

(define-domain make sealed singleton (<simple-bp>))
(define-domain initialize sealed <simple-bp>)

(define-domain make sealed singleton (<simple-moving-bp>))
(define-domain initialize sealed <simple-moving-bp>)

(define-domain make sealed singleton (<permanent-bp>))
(define-domain initialize sealed <permanent-bp>)

(define-domain make sealed singleton (<permanent-moving-bp>))
(define-domain initialize sealed <permanent-moving-bp>)


;/ BP motion

(defmethod move-bp!
    ((bp <basic-bp>) (line <basic-line>) (index <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (bp <basic-bp>)))
  (let ((old-line (bp-line bp))))
  (assert (and (>= index 0) (<= index (line-length line)))
         "Index %d is out of range for line %= in 'move-bp!'" index line)
  (cond ((eq line old-line)
    (setf (bp-index bp) index))
  (t
    (when (moving-bp? bp)
      (setf (funcall ; It's a moving BP, need to update BP relocation list
      line-bps old-line) (remove! (line-bps old-line) bp))
      (push! (line-bps line) bp))
    (setf (bp-line bp) line)
    (setf (bp-index bp) index)))
  bp)

; Ensure no line is hanging onto this BP
(defmethod kill-bp!
    ((bp <basic-bp>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (when (moving-bp? bp)
    (let ((line (bp-line bp))))
    (setf (line-bps line) (remove! (line-bps line) bp))))


; This "works" on diagram lines due to the default method for 'line-contents'
(defmethod bp-character
    ((bp <basic-bp>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (char <byte-character>)))
  (let ((line (bp-line bp))))
  (let ((index (bp-index bp))))
  (cond ((equal index (line-length line))
    #\Newline)
  (t
    (aref (line-contents line) index))))

; NB: You can't insert '\n' this way!
; Also note that the caller is responsible for calling 'note-line-changed'
(defmethod bp-character-setter
    ((char <byte-character>) (bp <basic-bp>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (char <byte-character>)))
  (assert (not (eq char #\Newline))
         "'bp-character-setter' can't insert newline characters")
  (let ((line (bp-line bp))))
  (let ((index (bp-index bp))))
  (setf (aref (line-contents line) index) char))


(defmethod bp-character-before
    ((bp <basic-bp>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (char <byte-character>)))
  (let ((line (bp-line bp))))
  (let ((index (bp-index bp))))
  (cond ((equal index 0)
    #\Newline)
  (t
    (aref (line-contents line) (- index 1)))))

(defmethod bp-character-after
    ((bp <basic-bp>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (char <byte-character>)))
  (let ((line (bp-line bp))))
  (let ((index (bp-index bp))))
  (cond ((equal index (- (line-length line) 1))
    #\Newline)
  (t
    (aref (line-contents line) (+ index 1)))))


; Intended only to compare against strings within a single line.
; So don't bother comparing against strings with '\n' in them...
(defmethod bp-looking-at?
    ((bp <basic-bp>) (string <byte-string>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (match? <boolean>)))
  (let ((line (bp-line bp))))
  (let ((index (bp-index bp))))
  (and (text-line? line)
  (string-equal? (line-contents line) string
                  :start1 index :end1 (min (+ index (size string)) (line-length line)))))

(defmethod bp-looking-at-word?
    ((bp <basic-bp>) (string <byte-string>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (match? <boolean>)))
  (let ((line (bp-line bp))))
  (let ((index (bp-index bp))))
  (when (text-line? line)
    (let ((contents (line-contents line))))
    (let ((_end (min (+ index (size string)) (line-length line)))))
    (and (string-equal? contents string :start1 index :end1 _end)
    (or (>= _end (line-length line))
       (not (equal (word-syntax (aref contents _end)) $word-alphabetic))))))

(defmethod bp-looking-at-atom?
    ((bp <basic-bp>) (string <byte-string>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (match? <boolean>)))
  (let ((line (bp-line bp))))
  (let ((index (bp-index bp))))
  (when (text-line? line)
    (let ((contents (line-contents line))))
    (let ((_end (min (+ index (size string)) (line-length line)))))
    (and (string-equal? contents string :start1 index :end1 _end)
    (or (>= _end (line-length line))
       (not (equal (atom-syntax (aref contents _end)) $atom-alphabetic))))))
