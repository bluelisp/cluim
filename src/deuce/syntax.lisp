;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Syntax tables

(define-protocol <<syntax-table>>
  getter (character-syntax
    character :: <character> syntax-table :: <syntax-table>)
 (=> syntax :: <integer>)
  setter (character-syntax-setter
    syntax :: <integer> character :: <character> syntax-table :: <syntax-table>)
 (=> syntax :: <integer>))

; The largest character code in straight ASCII (ISO Latin-1)
(defconstant $largest-byte-character-code 255 (declare (dylan-type $largest-byte-character-code <integer>)))

; A syntax table maps from a character code to a lexical syntax code
(defclass <syntax-table> (<object>) ((dylan-slot
  ; A vector that's just big enough to hold the byte characters
  sealed slot %syntax-table :: <simple-object-vector>
    = make (<simple-object-vector> ,
           :size $largest-byte-character-code + 1 , :fill -1))) (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<syntax-table>))
(define-domain initialize sealed <syntax-table>)


(defmethod copy-syntax-table
    ((syntax-table <syntax-table>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (new-syntax-table <syntax-table>)))
  (copy-syntax-table-into! syntax-table (make <syntax-table>)))

(defmethod copy-syntax-table-into!
    ((syntax-table <syntax-table>) (into <syntax-table>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (into <syntax-table>)))
  (replace-subsequence! (%syntax-table into) (%syntax-table syntax-table))
  into)


(defmethod character-syntax
    ((character <byte-character>) (syntax-table <syntax-table>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (syntax <integer>)))
  (let ((code (as <integer> character))))
  (cond ((or (< code 0) (> code $largest-byte-character-code))
    -1)
  (t
    (aref (%syntax-table syntax-table) code))))

(defmethod character-syntax-setter
    ((syntax <integer>) (character <byte-character>) (syntax-table <syntax-table>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (syntax <integer>)))
  (let ((code (as <integer> character))))
  (when (and (>= code 0) (<= code $largest-byte-character-code))
    (setf (aref (%syntax-table syntax-table) code) syntax))
  syntax)


; Word syntax constants
(defconstant $word-alphabetic 0)        ; the char is alphanumeric
(defconstant $word-delimiter 1)        ; the char is a delimiter

; Word syntax constants
(defconstant $atom-alphabetic 0)        ; the char is alphanumeric
(defconstant $atom-delimiter 1)        (funcall ; the char is a delimiter

assert (and (eq $word-alphabetic $atom-alphabetic) (eq $word-delimiter $atom-delimiter))
       "Atom syntax constants inconsistent")

; List syntax constants
(defconstant $list-alphabetic 0)
(defconstant $list-delimiter 1)
(defconstant $list-escape 2)        ; "quotes" the next character
(defconstant $list-single-quote 3)        ; a single quote, might or might not act like a double quote
(defconstant $list-double-quote 4)        ; a double quote, starts a grouping terminated by another double quote
(defconstant $list-open 5)        ; an open parenthesis or bracket
(defconstant $list-close 6)        (funcall ; an close parenthesis or bracket

assert (and (eq $word-alphabetic $list-alphabetic) (eq $word-delimiter $list-delimiter))
       "List syntax constants inconsistent")


;/ Default syntax tables

(defconstant $default-word-syntax (make <syntax-table>) (declare (dylan-type $default-word-syntax <syntax-table>)))
(defconstant $default-atom-syntax (make <syntax-table>) (declare (dylan-type $default-atom-syntax <syntax-table>)))
(defconstant $default-list-syntax (make <syntax-table>) (declare (dylan-type $default-list-syntax <syntax-table>)))

(defun initialize-syntax-tables () (declare (dylan-results))
  ; Ordinary word syntax table
  ; Most things are delimiters, except '0' to '9', 'A' to 'Z', and 'a' to 'z'
  (let ((table (%syntax-table $default-word-syntax))))
  (fill! table $word-delimiter :start 32 :end 128)
  (fill! table $word-alphabetic :start 48 :end 58)
  (fill! table $word-alphabetic :start 65 :end 91)
  (fill! table $word-alphabetic :start 97 :end 123)
  (fill! table $word-alphabetic :start 128 :end 256)
  (setf (aref table (as <integer> #\Tab)) $word-delimiter)
  (setf (aref table (as <integer> #\Newline)) $word-delimiter)
  (setf (aref table (as <integer> #\Return)) $word-delimiter)
  (setf (aref table (as <integer> #\Page)) $word-delimiter)
  (funcall ; Atom word syntax table, prejudiced towards Dylan
  copy-syntax-table-into! $default-word-syntax $default-atom-syntax)
  (let ((table (%syntax-table $default-atom-syntax))))
  (setf (aref table (as <integer> #\!)) $atom-alphabetic)
  (setf (aref table (as <integer> #\")) $atom-alphabetic)
  (setf (aref table (as <integer> #\#)) $atom-alphabetic)
  (setf (aref table (as <integer> #\$)) $atom-alphabetic)
  (setf (aref table (as <integer> #\%)) $atom-alphabetic)
  (setf (aref table (as <integer> #\&)) $atom-alphabetic)
  (setf (aref table (as <integer> #\*)) $atom-alphabetic)
  (setf (aref table (as <integer> #\+)) $atom-alphabetic)
  (setf (aref table (as <integer> #\-)) $atom-alphabetic)
  (setf (aref table (as <integer> #\/)) $atom-alphabetic)
  (setf (aref table (as <integer> #\:)) $atom-alphabetic)
  (setf (aref table (as <integer> #\<)) $atom-alphabetic)
  (setf (aref table (as <integer> #\=)) $atom-alphabetic)
  (setf (aref table (as <integer> #\>)) $atom-alphabetic)
  (setf (aref table (as <integer> #\?)) $atom-alphabetic)
  (setf (aref table (as <integer> #\^)) $atom-alphabetic)
  (setf (aref table (as <integer> #\_)) $atom-alphabetic)
  (setf (aref table (as <integer> #\|)) $atom-alphabetic)
  (setf (aref table (as <integer> #\~)) $atom-alphabetic)
  (funcall ; List syntax table, prejudiced towards Dylan
  copy-syntax-table-into! $default-atom-syntax $default-list-syntax)
  (let ((table (%syntax-table $default-list-syntax))))
  (setf (aref table (as <integer> #\")) $list-double-quote)
  (setf (aref table (as <integer> #\')) $list-double-quote)        (setf (aref ; in Dylan, this acts like a double quote
  table (as <integer> #\\)) $list-escape)
  (setf (aref table (as <integer> #\#)) $list-single-quote)
  (setf (aref table (as <integer> #\()) $list-open)
  (setf (aref table (as <integer> #\))) $list-close)
  (setf (aref table (as <integer> #\[)) $list-open)
  (setf (aref table (as <integer> #\])) $list-close)
  (setf (aref table (as <integer> #\{)) $list-open)
  (setf (aref table (as <integer> #\})) $list-close)
  nil)

(initialize-syntax-tables)
