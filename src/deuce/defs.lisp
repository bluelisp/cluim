;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Various useful definitions

(defun true
    (&rest args) (declare (dylan-modifiers inline)) (declare (dylan-results (true (singleton t))))
  (ignore args)
  t)

(defun false
    (&rest args) (declare (dylan-modifiers inline)) (declare (dylan-results (false (singleton nil))))
  (ignore args)
  nil)


;/ Simpler table accessors

(defun gethash
    ((table <table>) key &key (default nil)) (declare (dylan-results value (found? <boolean>)))
  (let ((value (element table key :default $unfound))))
  (cond ((eq value $unfound)
    (values default nil))
  (t
    (values value t))))

(defun gethash-setter
    (value (table <table>) key) (declare (dylan-modifiers inline)) (declare (dylan-results value))
  (setf (aref table key) value))

(defun remhash ((table <table>) key) (declare (dylan-modifiers inline)) (declare (dylan-results))
  (remove-key! table key))


;/ Sequence hacking

(defun range-check
    ((sequence <sequence>) (_size <integer>) (_start <integer>) (_end <integer>)) (declare (dylan-modifiers inline)) (declare (dylan-results))
  (when (or (< _start 0) (> _start _size))
    (element-range-error sequence _start))
  (when (or (< _end 0) (> _end _size))
    (element-range-error sequence _end)))


(defun primitive-position
    ((sequence <sequence>) item
     &key (test ==)
          :start (_start <integer> 0) :end (_end <integer> (size sequence)) from-end?) (declare (dylan-modifiers inline))
 (declare (dylan-results (index (false-or <integer>))))
  (range-check sequence (size sequence) _start _end)
  (block return
    (multiple-value-bind ((_start <integer>) (_end <integer>) (increment <integer>)) (cond (from-end?
          (values (- _end 1) (- _start 1) -1))
        (t
          (values _start _end 1))))
    (without-bounds-checks
      (loop for i :: <integer> = _start then i + increment ,
           :until i = _end do
        (when (test item (aref sequence i))
          (return i))))
    nil))

(defmethod position
    ((sequence <sequence>) item
     &key (test ==)
          :start (_start <integer> 0) :end (_end <integer> (size sequence)) from-end?)
 (declare (dylan-results (index (false-or <integer>))))
  (primitive-position sequence item
                     :test test :start _start :end _end :from-end? from-end?))

(defmethod position
    ((vector <simple-object-vector>) item
     &key (test ==)
          :start (_start <integer> 0) :end (_end <integer> (size vector)) from-end?) (declare (dylan-modifiers sealed))
 (declare (dylan-results (index (false-or <integer>))))
  (primitive-position vector item
                     :test test :start _start :end _end :from-end? from-end?))

(defmethod position
    ((vector <stretchy-object-vector>) item
     &key (test ==)
          :start (_start <integer> 0) :end (_end <integer> (size vector)) from-end?) (declare (dylan-modifiers sealed))
 (declare (dylan-results (index (false-or <integer>))))
  (primitive-position vector item
                     :test test :start _start :end _end :from-end? from-end?))

(defmethod position
    ((string <byte-string>) item
     &key (test ==)
          :start (_start <integer> 0) :end (_end <integer> (size string)) from-end?) (declare (dylan-modifiers sealed))
 (declare (dylan-results (index (false-or <integer>))))
  (primitive-position string item
                     :test test :start _start :end _end :from-end? from-end?))


(defun primitive-position-if
    ((sequence <sequence>) (predicate <function>)
     &key :start (_start <integer> 0) :end (_end <integer> (size sequence)) from-end?) (declare (dylan-modifiers inline))
 (declare (dylan-results (index (false-or <integer>))))
  (range-check sequence (size sequence) _start _end)
  (block return
    (multiple-value-bind ((_start <integer>) (_end <integer>) (increment <integer>)) (cond (from-end?
          (values (- _end 1) (- _start 1) -1))
        (t
          (values _start _end 1))))
    (without-bounds-checks
      (loop for i :: <integer> = _start then i + increment ,
           :until i = _end do
        (when (predicate (aref sequence i))
          (return i))))
    nil))

(defmethod position-if
    ((sequence <sequence>) (predicate <function>)
     &key :start (_start <integer> 0) :end (_end <integer> (size sequence)) from-end?)
 (declare (dylan-results (index (false-or <integer>))))
  (primitive-position-if sequence predicate
                        :start _start :end _end :from-end? from-end?))

(defmethod position-if
    ((vector <simple-object-vector>) (predicate <function>)
     &key :start (_start <integer> 0) :end (_end <integer> (size vector)) from-end?) (declare (dylan-modifiers sealed))
 (declare (dylan-results (index (false-or <integer>))))
  (primitive-position-if vector predicate
                        :start _start :end _end :from-end? from-end?))

(defmethod position-if
    ((vector <stretchy-object-vector>) (predicate <function>)
     &key :start (_start <integer> 0) :end (_end <integer> (size vector)) from-end?) (declare (dylan-modifiers sealed))
 (declare (dylan-results (index (false-or <integer>))))
  (primitive-position-if vector predicate
                        :start _start :end _end :from-end? from-end?))

(defmethod position-if
    ((string <byte-string>) (predicate <function>)
     &key :start (_start <integer> 0) :end (_end <integer> (size string)) from-end?) (declare (dylan-modifiers sealed))
 (declare (dylan-results (index (false-or <integer>))))
  (primitive-position-if string predicate
                        :start _start :end _end :from-end? from-end?))


(defun primitive-count
    ((sequence <sequence>) item
     &key (test ==)
          :start (_start <integer> 0) :end (_end <integer> (size sequence))) (declare (dylan-modifiers inline))
 (declare (dylan-results (index (false-or <integer>))))
  (range-check sequence (size sequence) _start _end)
  (let ((n 0)) (declare (dylan-type n <integer>)))
  (without-bounds-checks
    (loop for i :: <integer> from _start below _end do
      (when (test item (aref sequence i))
        (inc! n))))
  n)

(defmethod count
    ((sequence <sequence>) item
     &key (test ==)
          :start (_start <integer> 0) :end (_end <integer> (size sequence)))
 (declare (dylan-results (index (false-or <integer>))))
  (primitive-count sequence item
                  :test test :start _start :end _end))

(defmethod count
    ((vector <simple-object-vector>) item
     &key (test ==)
          :start (_start <integer> 0) :end (_end <integer> (size vector))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (index (false-or <integer>))))
  (primitive-count vector item
                  :test test :start _start :end _end))

(defmethod count
    ((vector <stretchy-object-vector>) item
     &key (test ==)
          :start (_start <integer> 0) :end (_end <integer> (size vector))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (index (false-or <integer>))))
  (primitive-count vector item
                  :test test :start _start :end _end))

(defmethod count
    ((string <byte-string>) item
     &key (test ==)
          :start (_start <integer> 0) :end (_end <integer> (size string))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (index (false-or <integer>))))
  (primitive-count string item
                  :test test :start _start :end _end))


; Inserts the new item at the given index, effectively discarding the very
; last item in the vector
(defmethod insert-at!
    ((v (type-union <vector> <string>)) item index)
 (declare (dylan-results (v (type-union <vector> <string>))))
  (local (local-method expand (v (index <integer>)) (declare (dylan-results))
          (without-bounds-checks
            (loop for i :: <integer> from (size (v) - 1) to (index + 1) by -1 do
              (setf (aref v i) (aref v (- i 1)))))))
  (dylan-select index
    :|start| =>
      (expand v 0)
      (setf (aref v 0) item)
    :|end| =>
      (add! v item)
    otherwise =>
      (expand v index)
      (setf (aref v index) item))
  v)

; Like the above, but grows the stretchy vector
(defmethod insert-at!
    ((sv <stretchy-object-vector>) item index)
 (declare (dylan-results (sv <stretchy-object-vector>)))
  (local (local-method expand (sv (index <integer>)) (declare (dylan-results))
          (without-bounds-checks
            (loop for i :: <integer> from (size (sv) - 1) to (index + 1) by -1 do
              (setf (aref sv i) (aref sv (- i 1)))))))
  (dylan-select index
    :|start| =>
      (setf (size sv) (+ (size sv) 1))
      (expand sv 0)
      (setf (aref sv 0) item)
    :|end| =>
      (add! sv item)
    otherwise =>
      (setf (size sv) (+ (size sv) 1))
      (expand sv index)
      (setf (aref sv index) item))
  sv)


(defmethod remove-at!
    ((v (type-union <vector> <string>)) index)
 (declare (dylan-results (v (type-union <vector> <string>))))
  (local (local-method contract (v (index <integer>)) (declare (dylan-results))
          (without-bounds-checks
            (loop for i :: <integer> from index to (size (v) - 2) do
              (setf (aref v i) (aref v (+ i 1)))))))
  (dylan-select index
    :|start| => (contract v 0)
    :|end| => nil
    otherwise => (contract v index))
  v)

(defmethod remove-at!
    ((sv <stretchy-object-vector>) index)
 (declare (dylan-results (sv <stretchy-object-vector>)))
  (local (local-method contract (sv (index <integer>)) (declare (dylan-results))
          (without-bounds-checks
            (loop for i :: <integer> from index to (size (sv) - 2) do
              (setf (aref sv i) (aref sv (+ i 1)))))))
  (dylan-select index
    :|start| => (contract sv 0)
    :|end| => nil
    otherwise => (contract sv index))
  (setf (size sv) (- (size sv) 1))
  sv)


;/ File hacking

(defmethod get-file-property
    ((pathname <pathname>) property &key (default $unsupplied)) (declare (dylan-results value))
  (cond ((unsupplied? default)
    (file-property pathname property))
  (t
    (block
      (let ((value (file-property pathname property))))
      value
    (dylan-exception <condition>
      default)                ; if there's an error, return the default
    ))))


;/ Ticks

; With 29 bits of positive integer, it will take 125 days to wrap this
; around, even if you work 12 hours days making 100 changes per second
(defparameter *tick* 0 (declare (dylan-modifiers locked)) (declare (dylan-type *tick* <integer>)))

(defun tick () (declare (dylan-modifiers inline)) (declare (dylan-results (tick <integer>)))
  (atomic-increment! *tick*))
