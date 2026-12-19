;;; Module:       duim-utilities
;;; Synopsis:     DUIM utilities
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Debug support

(defparameter *debug-duim-function* nil (declare (dylan-type *debug-duim-function* (false-or <function>))))

(defun duim-debug-message
    ((message <string>) &rest args) (declare (dylan-results))
  (let ((message-function *debug-duim-function*)))
  (cond (message-function
    (apply message-function message args))))


;/ Numeric constants

; Various forms of pi, as single floats
(defconstant $pi $single-pi (declare (dylan-type $pi <single-float>)))
(defconstant $2pi (* $single-pi 2) (declare (dylan-type $2pi <single-float>)))
(defconstant $pi/2 (/ $single-pi 2) (declare (dylan-type $pi/2 <single-float>)))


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


;/ New table subclass

; This hashes objects as normal, except for <string>s, which compare and
; hash as for <string-table>.
(defclass <string-or-object-table> (<table>) ())

(defmethod table-protocol
    ((table <string-or-object-table>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (test-function <function>) (hash-function <function>)))
  (values (lambda (obj1 obj2) (declare (dylan-results (equal? <boolean>)))
           (cond ((and (instance? obj1 <string>) (instance? obj1 <string>))
             (equal obj1 obj2))
           (t
             (eq obj1 obj2))))
         (lambda
             (key (initial-state <hash-state>))
          (declare (dylan-results (id <integer>) (result-state <hash-state>)))
           (cond ((instance? key <string>)
             (string-hash key initial-state))
           (t
             (object-hash key initial-state))))))


;/ Sequence hacking

(defun substitute! (sequence old new) (declare (dylan-modifiers inline)) (declare (dylan-results sequence))
  (replace-elements! sequence (curry = old) (lambda (old) (ignore old) new)))

(defun substitute (sequence old new) (declare (dylan-modifiers inline)) (declare (dylan-results sequence))
  (substitute! (copy-sequence sequence) old new))


(defun range-check
    ((sequence <sequence>) (_size <integer>) (_start <integer>) (_end <integer>)) (declare (dylan-modifiers inline)) (declare (dylan-results))
  (when (or (< _start 0) (> _start _size))
    (element-range-error sequence _start))
  (when (or (< _end 0) (> _end _size))
    (element-range-error sequence _end)))


(defmethod insert-at!
    ((sv <stretchy-object-vector>) item index)
 (declare (dylan-results (sv <stretchy-object-vector>)))
  (local (local-method move-up
            ((sv <stretchy-object-vector>) (index <integer>)) (declare (dylan-results))
          (without-bounds-checks
            (loop for i :: <integer> from (size (sv) - 1) to (index + 1) by -1 do
              (setf (aref sv i) (aref sv (- i 1)))))))
  (dylan-select index
    :|start| =>
      (setf (size sv) (+ (size sv) 1))
      (move-up sv 0)
      (setf (aref sv 0) item)
    :|end| =>
      (add! sv item)
    otherwise =>
      (setf (size sv) (+ (size sv) 1))
      (move-up sv index)
      (setf (aref sv index) item))
  sv)

(defmethod remove-at!
    ((sv <stretchy-object-vector>) index)
 (declare (dylan-results (sv <stretchy-object-vector>)))
  (local (local-method move-down
            ((sv <stretchy-object-vector>) (index <integer>)) (declare (dylan-results))
          (without-bounds-checks
            (loop for i :: <integer> from index to (size (sv) - 2) do
              (setf (aref sv i) (aref sv (+ i 1)))))))
  (dylan-select index
    :|start| => (move-down sv 0)
    :|end| => nil
    otherwise => (move-down sv index))
  (setf (size sv) (- (size sv) 1))
  sv)


(defmethod find-pair
    ((sequence <sequence>) item &key (test ==)) (declare (dylan-results result))
  (block return
    (loop for pair in sequence do
      (when (and pair (test (aref pair 0) item))
        (return pair)))
    nil))


(defmethod count
    (predicate (sequence <sequence>)) (declare (dylan-results (count <integer>)))
  (let ((c 0)))
  (loop for item in sequence do
    (when (predicate item)
      (inc! c)))
  c)


(defun primitive-position
    ((sequence <sequence>) item
     &key (test ==)
          :start (_start <integer> 0) :end (_end <integer> (size sequence))) (declare (dylan-modifiers inline))
 (declare (dylan-results (index (false-or <integer>))))
  (range-check sequence (size sequence) _start _end)
  (block return
    (without-bounds-checks
      (loop for i :: <integer> = _start then i + 1 ,
           :until i = _end do
        (when (test item (aref sequence i))
          (return i))))
    nil))

(defmethod position
    ((sequence <sequence>) item
     &key (test ==)
          :start (_start <integer> 0) :end (_end <integer> (size sequence)))
 (declare (dylan-results (index (false-or <integer>))))
  (primitive-position sequence item :test test :start _start :end _end))

(defmethod position
    ((vector <simple-object-vector>) item
     &key (test ==)
          :start (_start <integer> 0) :end (_end <integer> (size vector))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (index (false-or <integer>))))
  (primitive-position vector item :test test :start _start :end _end))

(defmethod position
    ((vector <stretchy-object-vector>) item
     &key (test ==)
          :start (_start <integer> 0) :end (_end <integer> (size vector))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (index (false-or <integer>))))
  (primitive-position vector item :test test :start _start :end _end))

(defmethod position
    ((string <byte-string>) item
     &key (test ==)
          :start (_start <integer> 0) :end (_end <integer> (size string))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (index (false-or <integer>))))
  (primitive-position string item :test test :start _start :end _end))


;/ Array hacking

; Makes and fills a 2d-array from contents, which is a sequence of sequences
(defmethod make-array-from-contents
    ((contents <sequence>)) (declare (dylan-results (array <array>)))
  (let ((nrows (size contents))) (declare (dylan-type nrows <integer>)))
  (let ((ncols (reduce (lambda (v x) (max v (size x))) 0 contents))) (declare (dylan-type ncols <integer>)))
  (let ((array (make <array> :dimensions (list nrows ncols)))) (declare (dylan-type array <array>)))
  (loop for row :: <integer> from 0 below nrows do
    (let ((subcontents (aref contents row))))
    (loop for col :: <integer> from 0 below min (size (subcontents) , ncols) do
      (setf (aref array row col) (aref subcontents col))))
  array)

; Fills a 2d-array from a sequence
(defmethod fill-array!
    ((array <array>) (sequence <sequence>)) (declare (dylan-results (array <array>)))
  (let ((ncols (dimension array 1))) (declare (dylan-type ncols <integer>)))
  (let ((row 0)) (declare (dylan-type row <integer>)))
  (let ((col 0)) (declare (dylan-type col <integer>)))
  (fill! array nil)
  (loop for item in sequence do
    (setf (aref array row col) item)
    (inc! col)
    (when (equal col ncols)
      (setf col 0)
      (inc! row)))
  array)


;/ Conditions

(defun warn ((format-string <string>) &rest format-args) (declare (dylan-results))
  (dynamic-extent format-args)
  (apply duim-debug-message
        (concatenate "Warning: " format-string) format-args))
