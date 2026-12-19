;;; Module:       duim-utilities
;;; Synopsis:     DUIM utilities
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Debug support

(in-package #:cluim)

(export '(*debug-duim-function* duim-debug-message duim-warn
          $pi $2pi $pi/2 table-entry remove-entry string-or-object-table
          substitute! sequence-substitute range-check insert-at remove-at
          find-pair sequence-count sequence-position make-array-from-contents fill-array))

(defvar *debug-duim-function* nil)

(defun duim-debug-message
    (message &rest args)
  (let ((message-function *debug-duim-function*))
    (when message-function
      (apply message-function message args)))
  (values))


;/ Numeric constants

; Various forms of pi, as single floats
(defconstant $pi (float pi 1f0))
(defconstant $2pi (* $pi 2))
(defconstant $pi/2 (/ $pi 2))


;/ Simpler table accessors

(defgeneric entry-storage (table key))

(defmethod entry-storage ((table hash-table) key)
  (declare (ignore key))
  table)

(defun table-entry
    (table key &key (default nil))
  (gethash key (entry-storage table key) default))

(defun (setf table-entry)
    (value table key &key default)
  (declare (ignore default))
  (setf (gethash key (entry-storage table key)) value))

(defun remove-entry (table key)
  (remhash key (entry-storage table key))
  (values))


;/ New table subclass

; This hashes objects as normal, except for <string>s, which compare and
; hash as for <string-table>.
(defclass string-or-object-table ()
  ((strings :initform (make-hash-table :test 'equal) :reader string-entries)
   (objects :initform (make-hash-table :test 'eql) :reader object-entries)))

(defmethod entry-storage
    ((table string-or-object-table) key)
  (if (stringp key)
      (string-entries table)
      (object-entries table)))


;/ Sequence hacking

(defun substitute! (sequence old new)
  (nsubstitute new old sequence :test #'equal))

(defun sequence-substitute (sequence old new)
  (substitute! (copy-seq sequence) old new))


(defun range-check
    (sequence size start end)
  (unless (<= 0 start end size)
    (error "Invalid range [~D, ~D) for ~S of size ~D." start end sequence size))
  (values))


(defun vector-index (index last)
  (let ((offset (case index (:start 0) (:end last) (otherwise index))))
    (unless (and (integerp offset) (<= 0 offset last))
      (error 'type-error :datum index :expected-type `(integer 0 ,last)))
    offset))

(defgeneric insert-at (sv item index))
(defmethod insert-at
    ((sv vector) item index)
  (let* ((size (length sv))
         (offset (vector-index index size)))
    (vector-push-extend item sv)
    (replace sv sv :start1 (1+ offset) :start2 offset :end2 size)
    (setf (aref sv offset) item))
  sv)

(defgeneric remove-at (sv index))
(defmethod remove-at
    ((sv vector) index)
  (let ((offset (vector-index index (1- (length sv)))))
    (replace sv sv :start1 offset :start2 (1+ offset))
    (vector-pop sv))
  sv)


(defgeneric find-pair (sequence item &key test))
(defmethod find-pair
    ((sequence sequence) item &key (test #'eql))
  (find-if (lambda (pair) (and pair (funcall test (elt pair 0) item))) sequence))


(defgeneric sequence-count (predicate sequence))
(defmethod sequence-count
    (predicate (sequence sequence))
  (count-if predicate sequence))


(defun primitive-position
    (sequence item
     &key (test #'eql)
          (start 0) (end (length sequence)))
  (range-check sequence (length sequence) start end)
  (position item sequence :test test :start start :end end))

(defgeneric sequence-position (sequence item &key test start end))
(defmethod sequence-position
    ((sequence sequence) item
     &key (test #'eql)
          (start 0) (end (length sequence)))
  (primitive-position sequence item :test test :start start :end end))


;/ Array hacking

; Makes and fills a 2d-array from contents, which is a sequence of sequences
(defgeneric make-array-from-contents (contents))
(defmethod make-array-from-contents
    ((contents sequence))
  (let* ((nrows (length contents))
         (ncols (reduce #'max contents :key #'length :initial-value 0))
         (array (make-array (list nrows ncols) :initial-element nil))
         (row 0))
    (map nil (lambda (subcontents)
               (let ((col 0))
                 (map nil (lambda (item)
                            (setf (aref array row col) item)
                            (incf col)) subcontents))
               (incf row)) contents)
    array))

; Fills a 2d-array from a sequence
(defgeneric fill-array (array sequence))
(defmethod fill-array
    ((array array) (sequence sequence))
  (let ((offset 0))
    (map nil (lambda (item)
               (setf (row-major-aref array offset) item)
               (incf offset)) sequence)
    (loop for index from offset below (array-total-size array)
          do (setf (row-major-aref array index) nil)))
  array)


;/ Conditions

(defun duim-warn (format-string &rest format-args)
  (declare (dynamic-extent format-args))
  (apply #'duim-debug-message
         (concatenate 'string "Warning: " format-string) format-args))
