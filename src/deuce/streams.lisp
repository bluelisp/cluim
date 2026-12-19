;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Interval streams

(defclass <interval-stream>
    (<positionable-stream>
     <basic-stream>) ((dylan-slot                ; needed for ensure-readable, etc.
  sealed constant slot %start-bp :: <basic-bp> ,
    :required-init-keyword :start-bp) (dylan-slot
  sealed constant slot %end-bp :: <basic-bp> ,
    :required-init-keyword :end-bp) (dylan-slot
  sealed constant slot %buffer :: <basic-buffer> ,
    :required-init-keyword :buffer) (dylan-slot
  sealed slot %current-position :: <basic-bp>)) (declare (dylan-modifiers sealed)))

(defclass <repainting-interval-stream> (<interval-stream>) ((dylan-slot
  sealed constant slot %window :: <window> , :required-init-keyword :window)) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<interval-stream>))
(define-domain initialize sealed <interval-stream>)

(define-domain make sealed singleton (<repainting-interval-stream>))
(define-domain initialize sealed <repainting-interval-stream>)

(defmethod make
    ((class (eql <interval-stream>)) &rest initargs
     &key buffer interval direction &allow-other-keys) (declare (dylan-modifiers sealed))
 (declare (dylan-results (stream <interval-stream>)))
  (ignore direction)
  (multiple-value-bind (start-bp end-bp) (values (interval-start-bp (or buffer interval)) (interval-end-bp (or buffer interval))))
  (let ((buffer (or buffer
      (dylan-select interval by instance?
          <buffer> => interval
          otherwise => (bp-buffer start-bp))))))
  (with-keywords-removed (equal initargs initargs) (vector :interval)
    (apply next-method class
          :start-bp start-bp :end-bp end-bp
          :buffer buffer initargs)))

(defmethod make
    ((class (eql <repainting-interval-stream>)) &rest initargs
     &key buffer interval direction window &allow-other-keys) (declare (dylan-modifiers sealed))
 (declare (dylan-results (stream <interval-stream>)))
  (ignore direction)
  (multiple-value-bind (start-bp end-bp) (values (interval-start-bp (or buffer interval)) (interval-end-bp (or buffer interval))))
  (let ((buffer (or buffer
      (dylan-select interval by instance?
          <buffer> => interval
          otherwise => (bp-buffer start-bp))))))
  (with-keywords-removed (equal initargs initargs) (vector :interval)
    (apply next-method class
          :start-bp start-bp :end-bp end-bp
          :buffer buffer :window window initargs)))

(defmethod initialize
    ((stream <interval-stream>) &key interval direction) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ignore interval)
  (next-method)
  (dylan-select direction
    :|input| =>
      (setf (%current-position stream) (copy-bp (%start-bp stream)))
    :|output| , :|input-output| =>
      (setf (%current-position stream) (copy-bp (%end-bp stream)))))


;/ Readable stream protocol

(defmethod read-element
    ((stream <interval-stream>)
     &key (on-end-of-stream $unsupplied)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (char <object>)))
  (ensure-readable stream)
  (let ((bp (%current-position stream))) (declare (dylan-type bp <basic-bp>)))
  (cond ((equal bp (%end-bp stream))
    (end-of-stream-value stream on-end-of-stream))
  (t
    (let ((char (bp-character bp))))
    (increment-bp! bp)
    char)))

(defmethod unread-element
    ((stream <interval-stream>) (char <object>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (char <object>)))
  (ensure-readable stream)
  (let ((bp (%current-position stream))) (declare (dylan-type bp <basic-bp>)))
  (unless (equal bp (%start-bp stream))
    (decrement-bp! bp))
  char)

(defmethod peek
    ((stream <interval-stream>)
     &key (on-end-of-stream $unsupplied)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (char <object>)))
  (ensure-readable stream)
  (let ((bp (%current-position stream))) (declare (dylan-type bp <basic-bp>)))
  (cond ((equal bp (%end-bp stream))
    (end-of-stream-value stream on-end-of-stream))
  (t
    (let ((char (bp-character bp))))
    char)))

(defmethod read
    ((stream <interval-stream>) (n <integer>)
     &key (on-end-of-stream $unsupplied)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (string-or-eof <object>)))
  (ensure-readable stream)
  (let ((bp1 (%current-position stream))) (declare (dylan-type bp1 <basic-bp>)))
  (let ((bp2 (move-over-characters bp1 n :fixup? nil))) (declare (dylan-type bp2 <basic-bp>)))
  (let ((interval (and bp2 (make-interval bp1 bp2 :in-order? t)))))
  (let ((n-read (and bp2 (count-characters interval)))))
  (when n-read
    (move-bp! bp1 (bp-line bp2) (bp-index bp2)))
  (cond ((and n-read (>= n-read n))
    (as <byte-string> interval))
  (t
    (cond ((unsupplied? on-end-of-stream)
      (signal (make <incomplete-read-error>
                  :stream stream
                  :sequence (cond (interval (as <byte-string> interval)) (t ""))
                  :count (or n-read 0))))
    (t
      on-end-of-stream)))))

(defmethod read-into!
    ((stream <interval-stream>) (n <integer>) (dst <mutable-sequence>)
     &key (start 0) (on-end-of-stream $unsupplied)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (n-read (false-or <integer>))))
  (ensure-readable stream)
  (let ((bp1 (%current-position stream))) (declare (dylan-type bp1 <basic-bp>)))
  (let ((bp2 (move-over-characters bp1 n :fixup? nil))) (declare (dylan-type bp2 <basic-bp>)))
  (let ((limit (size dst))) (declare (dylan-type limit <integer>)))
  (let ((interval (and bp2 (make-interval bp1 bp2 :in-order? t)))))
  (let ((n-read (and bp2 (count-characters interval)))))
  (when n-read
    (let ((i start)) (declare (dylan-type i <integer>)))
    (block break
      (do-lines (lambda (line si ei last?)
                 (ignore last?)
                 (let ((n (- ei si))) (declare (dylan-type n <integer>)))
                 (copy-bytes dst i (line-contents line) si (min n limit))
                 (inc! i n)
                 (dec! limit n)
                 (when (<= limit 0)
                   (break))) interval))
    (move-bp! bp1 (bp-line bp2) (bp-index bp2)))
  (cond ((or (and n-read (>= n-read limit)) (supplied? on-end-of-stream))
    n-read)
  (t
    (signal (make <incomplete-read-error>
                :stream stream
                :sequence (cond (interval (as <byte-string> interval)) (t ""))
                :count (or n-read 0))))))

(defmethod read-line
    ((stream <interval-stream>)
     &key (on-end-of-stream $unsupplied)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (string-or-eof <object>) (newline? <boolean>)))
  (cond ((stream-at-end? stream)
    (values (end-of-stream-value stream on-end-of-stream) nil))
  (t
    (let ((bp (%current-position stream))) (declare (dylan-type bp <basic-bp>)))
    (let ((line (bp-line bp))))
    (let ((index (bp-index bp))))
    (let ((length (line-length line))))
    (let ((contents (line-contents line))))
    (let ((string (copy-sequence contents :start index :end length))))
    (let ((next (line-next-in-buffer line (%buffer stream)))))
    (cond (next
      (move-bp! bp next 0))
    (t
      (move-bp! bp (bp-line (%end-bp stream)) (bp-index (%end-bp stream)))))
    string)))

(defmethod read-line-into!
    ((stream <interval-stream>) (string <byte-string>)
     &key (start 0) (on-end-of-stream $unsupplied) (grow? nil)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (string-or-eof <object>) (newline? <boolean>)))
  (cond ((stream-at-end? stream)
    (values (end-of-stream-value stream on-end-of-stream) nil))
  (t
    (let ((bp (%current-position stream))) (declare (dylan-type bp <basic-bp>)))
    (let ((line (bp-line bp))))
    (let ((index (bp-index bp))))
    (let ((length (line-length line))))
    (let ((contents (line-contents line))))
    (dylan-case
      (<= (- length index) (- (size string) start)) =>
        (copy-bytes string start contents index (- length index))
      grow? =>
        (setf string (make (type-for-copy string) :size (- length index)))
        (copy-bytes string start contents index (- length index))
      otherwise =>
        (copy-bytes string start contents index (- (size string) start)))
    (let ((next (line-next-in-buffer line (%buffer stream)))))
    (cond (next
      (move-bp! bp next 0))
    (t
      (move-bp! bp (bp-line (%end-bp stream)) (bp-index (%end-bp stream)))))
    string)))

(defmethod stream-input-available?
    ((stream <interval-stream>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (available? <boolean>)))
  (and (not (eq (stream-direction stream) :|output|))
  (not (stream-at-end? stream))))


;/ Writable stream protocol

(defmethod write-element
    ((stream <interval-stream>) (char <object>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ensure-writable stream)
  (let ((bp (%current-position stream))) (declare (dylan-type bp <basic-bp>)))
  (insert-moving! bp char))

(defmethod write-element
    ((stream <repainting-interval-stream>) (char <object>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (funcall ; ---*** The centering argument is a hack, and doesn't belong here
  queue-redisplay (%window stream) $display-text :centering 1)
  (redisplay-window (%window stream)))

(defmethod write
    ((stream <interval-stream>) (string <byte-string>)
     &key :start (_start <integer> 0) :end (_end <integer> (size string))) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (ensure-writable stream)
  (let ((bp (%current-position stream))) (declare (dylan-type bp <basic-bp>)))
  (insert-moving! bp string :start _start :end _end))

(defmethod write
    ((stream <repainting-interval-stream>) (string <byte-string>)
     &key :start (_start <integer> 0) :end (_end <integer> (size string))) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (funcall ; ---*** The centering argument is a hack, and doesn't belong here
  queue-redisplay (%window stream) $display-text :centering 1)
  (redisplay-window (%window stream)))


;/ Positionable stream protocol

(defmethod stream-position
    ((stream <interval-stream>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (position <basic-bp>)))
  (%current-position stream))

(defmethod stream-position-setter
    ((position <basic-bp>) (stream <interval-stream>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (position <basic-bp>)))
  (move-bp! (%current-position stream) (bp-line position) (bp-index position))
  position)

(defmethod stream-position-setter
    ((position (eql :|start|)) (stream <interval-stream>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (position <basic-bp>)))
  (setf (stream-position stream) (%start-bp stream)))

(defmethod stream-position-setter
    ((position (eql :|end|)) (stream <interval-stream>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (position <basic-bp>)))
  (setf (stream-position stream) (%end-bp stream)))

(defmethod adjust-stream-position
    ((stream <interval-stream>) (delta <integer>)
     &key (from :|current|)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (position <basic-bp>)))
  (setf (stream-position stream)
    (dylan-select from
         :|current| => (move-over-characters (%current-position stream) delta)
         :|start| => (move-over-characters (%start-bp stream) delta)
         :|end| => (move-over-characters (%end-bp stream) delta))))


;/ Stream query and contents accessing

(defmethod stream-at-end?
    ((stream <interval-stream>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (at-end? <boolean>)))
  (cond ((eq (stream-direction stream) :|output|)
    nil)
  (t
    (equal (%current-position stream) (%end-bp stream)))))

(defmethod stream-size
    ((stream <interval-stream>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (size <integer>)))
  (let ((bp1 (%start-bp stream))))
  (let ((bp2 (%end-bp stream))))
  (let ((interval (make-interval bp1 bp2 :in-order? t))))
  (count-characters interval))

(defmethod stream-contents
    ((stream <interval-stream>) &key (clear-contents? t)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (contents <byte-string>)))
  (ignore clear-contents?)
  (let ((bp1 (%start-bp stream))))
  (let ((bp2 (%end-bp stream))))
  (let ((interval (make-interval bp1 bp2 :in-order? t))))
  (as <byte-string> interval))
