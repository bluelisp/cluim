;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce)

;/ Syntax tables

(defgeneric character-syntax (character syntax-table))
(defgeneric (setf character-syntax) (syntax character syntax-table))

; The largest character code in straight ASCII (ISO Latin-1)
(defconstant +largest-byte-character-code+ 255)

; A syntax table maps from a character code to a lexical syntax code
(defclass syntax-table ()
  (; A vector that's just big enough to hold the byte characters
   (bytes :initform (make-array (1+ +largest-byte-character-code+) :initial-element -1)
          :reader syntax-table-bytes)
   (other :initform (make-hash-table :test #'eql) :reader syntax-table-other)
   (fallback :initarg :fallback :initform (constantly -1) :accessor syntax-table-fallback)))


(defun copy-syntax-table (syntax-table)
  (copy-syntax-table-into! syntax-table (make-instance 'syntax-table)))

(defun copy-syntax-table-into! (syntax-table into)
  (unless (eq syntax-table into)
    (replace (syntax-table-bytes into) (syntax-table-bytes syntax-table))
    (setf (syntax-table-fallback into) (syntax-table-fallback syntax-table))
    (clrhash (syntax-table-other into))
    (maphash (lambda (character code)
               (setf (gethash character (syntax-table-other into)) code))
             (syntax-table-other syntax-table)))
  into)


(defmethod character-syntax ((character character) (syntax-table syntax-table))
  (let ((code (char-code character)))
    (if (<= code +largest-byte-character-code+)
        (aref (syntax-table-bytes syntax-table) code)
        (multiple-value-bind (syntax present) (gethash character (syntax-table-other syntax-table))
          (if present syntax (funcall (syntax-table-fallback syntax-table) character))))))

(defmethod (setf character-syntax) (syntax (character character) (syntax-table syntax-table))
  (check-type syntax integer)
  (let ((code (char-code character)))
    (if (<= code +largest-byte-character-code+)
        (setf (aref (syntax-table-bytes syntax-table) code) syntax)
        (setf (gethash character (syntax-table-other syntax-table)) syntax))))


; Word syntax constants
(defconstant +word-alphabetic+ 0)        ; the char is alphanumeric
(defconstant +word-delimiter+ 1)        ; the char is a delimiter

; Word syntax constants
(defconstant +atom-alphabetic+ 0)        ; the char is alphanumeric
(defconstant +atom-delimiter+ 1)        ; the char is a delimiter

(assert (and (= +word-alphabetic+ +atom-alphabetic+) (= +word-delimiter+ +atom-delimiter+))
        () "Atom syntax constants inconsistent")

; List syntax constants
(defconstant +list-alphabetic+ 0)
(defconstant +list-delimiter+ 1)
(defconstant +list-escape+ 2)        ; "quotes" the next character
(defconstant +list-single-quote+ 3)        ; a single quote, might or might not act like a double quote
(defconstant +list-double-quote+ 4)        ; a double quote, starts a grouping terminated by another double quote
(defconstant +list-open+ 5)        ; an open parenthesis or bracket
(defconstant +list-close+ 6)        ; an close parenthesis or bracket

(assert (and (= +word-alphabetic+ +list-alphabetic+) (= +word-delimiter+ +list-delimiter+))
        () "List syntax constants inconsistent")


;/ Default syntax tables

(defparameter *default-word-syntax* (make-instance 'syntax-table))
(defparameter *default-atom-syntax* (make-instance 'syntax-table))
(defparameter *default-list-syntax* (make-instance 'syntax-table))

(defun initialize-syntax-tables ()
  ; Ordinary word syntax table
  ; Most things are delimiters, except '0' to '9', 'A' to 'Z', and 'a' to 'z'
  ;; CL classifies non-ASCII characters using the implementation's character predicates.
  (flet ((word-syntax (character)
           (if (alphanumericp character) +word-alphabetic+ +word-delimiter+)))
    (loop for i from 0 to +largest-byte-character-code+
          for character = (code-char i)
          when character do (setf (character-syntax character *default-word-syntax*)
                                  (word-syntax character)))
    (setf (syntax-table-fallback *default-word-syntax*) #'word-syntax))
  ; Atom word syntax table, prejudiced towards Dylan
  (copy-syntax-table-into! *default-word-syntax* *default-atom-syntax*)
  (loop for character across "!\"#$%&*+-/:<=>?^_|~"
        do (setf (character-syntax character *default-atom-syntax*) +atom-alphabetic+))
  ; List syntax table, prejudiced towards Dylan
  (copy-syntax-table-into! *default-atom-syntax* *default-list-syntax*)
  (setf (character-syntax #\" *default-list-syntax*) +list-double-quote+
        (character-syntax #\' *default-list-syntax*) +list-double-quote+        ; in Dylan, this acts like a double quote
        (character-syntax #\\ *default-list-syntax*) +list-escape+
        (character-syntax #\# *default-list-syntax*) +list-single-quote+)
  (loop for character across "([{" do (setf (character-syntax character *default-list-syntax*) +list-open+))
  (loop for character across ")]}" do (setf (character-syntax character *default-list-syntax*) +list-close+))
  nil)

(initialize-syntax-tables)
