;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ String and character functions
;/ Note that this assumes <byte-string> implements 7-bit ASCII encoding

;/ Utilities

(defun upper-case-code?
    ((code <integer>)) (declare (dylan-modifiers inline)) (declare (dylan-results (true? <boolean>)))
  (and (<= (as <integer> #\A) code) (<= code (as <integer> #\Z))))

(defun lower-case-code?
    ((code <integer>)) (declare (dylan-modifiers inline)) (declare (dylan-results (true? <boolean>)))
  (and (<= (as <integer> #\a) code) (<= code (as <integer> #\z))))


;/ Case-insensitive character comparisons

(defmethod char-equal?
    ((char1 <byte-character>) (char2 <byte-character>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (true? <boolean>)))
  (let ((code1 (as <integer> char1))))
  (let ((code2 (as <integer> char2))))
  (or (eq code1 code2)
  (and (and (zero? (logand #o337 (logxor code1 code2)))
     (or (upper-case-code? code1) (lower-case-code? code1)))
     (or (upper-case-code? code2) (lower-case-code? code2)))))

(defmethod char-less?
    ((char1 <byte-character>) (char2 <byte-character>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (true? <boolean>)))
  (let ((code1 (as <integer> char1))))
  (let ((code2 (as <integer> char2))))
  (when (lower-case-code? code1)
    (setf code1 (logxor code1 #o40)))
  (when (lower-case-code? code2)
    (setf code2 (logxor code2 #o40)))
  (< code1 code2))

(defmethod char-greater?
    ((char1 <byte-character>) (char2 <byte-character>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (true? <boolean>)))
  (let ((code1 (as <integer> char1))))
  (let ((code2 (as <integer> char2))))
  (when (lower-case-code? code1)
    (setf code1 (logxor code1 #o40)))
  (when (lower-case-code? code2)
    (setf code2 (logxor code2 #o40)))
  (> code1 code2))


;/ Case-insensitive string comparisons

(defmethod string-equal?
    ((string1 <byte-string>) (string2 <byte-string>)
     &key (start1 <integer> 0) (end1 <integer> (size string1))
          (start2 <integer> 0) (end2 <integer> (size string2))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (true? <boolean>)))
  (range-check string1 (size string1) start1 end1)
  (range-check string2 (size string2) start2 end2)
  (block return
    (and (equal (- end1 start1) (- end2 start2))
    (without-bounds-checks
        (loop for i :: <integer> from start1 below end1 ,
             j :: <integer> from start2 below end2 do
          (let ((char1 (aref string1 i))) (declare (dylan-type char1 <byte-character>)))
          (let ((char2 (aref string2 j))) (declare (dylan-type char2 <byte-character>)))
          (unless (char-equal? char1 char2)
            (return nil))
        finally
          (return t))))))

(defmethod string-less?
    ((string1 <byte-string>) (string2 <byte-string>)
     &key (start1 <integer> 0) (end1 <integer> (size string1))
          (start2 <integer> 0) (end2 <integer> (size string2))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (true? <boolean>)))
  (range-check string1 (size string1) start1 end1)
  (range-check string2 (size string2) start2 end2)
  (let ((length1 (- end1 start1))))
  (let ((length2 (- end2 start2))))
  (let ((result (string-compare string1 start1
                              string2 start2 (min length1 length2)))))
  (cond ((equal result 0)
    (< length1 length2))
  (t
    (< result 0))))

(defmethod string-greater?
    ((string1 <byte-string>) (string2 <byte-string>)
     &key (start1 <integer> 0) (end1 <integer> (size string1))
          (start2 <integer> 0) (end2 <integer> (size string2))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (true? <boolean>)))
  (range-check string1 (size string1) start1 end1)
  (range-check string2 (size string2) start2 end2)
  (let ((length1 (- end1 start1))))
  (let ((length2 (- end2 start2))))
  (let ((result (string-compare string1 start1
                              string2 start2 (min length1 length2)))))
  (cond ((equal result 0)
    (> length1 length2))
  (t
    (> result 0))))

(defmethod string-compare
    ((string1 <byte-string>) (start1 <integer>)
     (string2 <byte-string>) (start2 <integer>) (count <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (result <integer>)))
  (let ((subrange1 (- (size string1) start1))))
  (let ((subrange2 (- (size string2) start2))))
  (let ((state 0)))
  (dylan-case
    (> count subrange1) =>
      (dylan-case
        (> count subrange2) =>
          (setf count (min subrange1 subrange2))
          (setf state 1)
        otherwise =>
          (setf count subrange1)
          (setf state 2))
    (> count subrange2) =>
      (setf count subrange2)
      (setf state 3))
  (block return
    (without-bounds-checks
      (loop for i1 :: <integer> = start1 then i1 + 1 ,
           i2 :: <integer> = start2 then i2 + 1 ,
           :until count = 0 do
        (let ((char1 (aref string1 i1))) (declare (dylan-type char1 <byte-character>)))
        (let ((char2 (aref string2 i2))) (declare (dylan-type char2 <byte-character>)))
        (unless (char-equal? char1 char2)
          (return (cond ((char-less? char1 char2)
                   (- (- start1 i1) 1))
                 (t
                   (- (+ i1 1) start1)))))
        (setf count (- count 1))
      finally
        (dylan-select state
          0 => 0
          1 => (dylan-case
                 (equal subrange1 subrange2) => 0
                 (< subrange1 subrange2) => (- -1 i1)
                 otherwise => (+ i1 1))
          2 (- (=> (- start1 i1)) 1)
          otherwise (+ (=> (- i1 start1)) 1))))))


;/ Predicates

(defmethod alpha-char?
    ((char <byte-character>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  (let ((code (as <integer> char))))
  (or (upper-case-code? code) (lower-case-code? code)))

(defmethod digit-char?
    ((char <byte-character>) &key (radix <integer> 10)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  (let ((code (as <integer> char))))
  (or (and (<= (as <integer> #\0) code) (<= code (as <integer> #\9)))
  (and (and (> radix 10) (< radix 36))
     (or (and (>= code (as <integer> #\A)) (< (- code (as <integer> #\A)) (- radix 10)))
        (and (>= code (as <integer> #\a)) (< (- code (as <integer> #\a)) (- radix 10)))))))

(defmethod alphanumeric-char?
    ((char <byte-character>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (true? <boolean>)))
  (or (alpha-char? char) (digit-char? char)))


(defmethod upper-case?
    ((char <byte-character>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  (let ((code (as <integer> char))))
  (upper-case-code? code))

(defmethod lower-case?
    ((char <byte-character>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  (let ((code (as <integer> char))))
  (lower-case-code? code))


; Returns #t iff the character is a "graphic" (printing) character
(defmethod graphic-char?
    ((char <byte-character>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  (let ((code (as <integer> char))))
  (and (<= (as <integer> #\Space) code) (<= code (as <integer> #\~))))

; Returns #t iff the character is a "graphic" (printing) character
; or is one of the other "standard" characters
(defmethod standard-char?
    ((char <byte-character>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (true? <boolean>)))
  (let ((code (as <integer> char))))
  (or (or (or (or (or (and (<= (as <integer> #\Space) code) (<= code (as <integer> #\~)))
  (eq code (as <integer> #\Newline)))
  (eq code (as <integer> #\Return)))
  (eq code (as <integer> #\Tab)))
  (eq code (as <integer> #\Backspace)))
  (eq code (as <integer> #\Page))))

(defmethod whitespace-char?
    ((char <byte-character>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (true? <boolean>)))
  (or (eq char #\Space) (eq char #\Tab)))

; Returns #t for horizontal or vertical whitespace
(defmethod any-whitespace-char?
    ((char <byte-character>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (true? <boolean>)))
  (or (or (or (or (eq char #\Space) (eq char #\Tab)) (eq char #\Return)) (eq char #\Newline)) (eq char #\Page)))


;/ Other string utilities

; Trims everything from the end that doesn't match the "keep" predicate
(defmethod string-trim
    ((string <byte-string>) (predicate <function>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (string <byte-string>)))
  (let ((i (position-if string predicate))))
  (cond (i
    (let ((j (position-if string predicate :from-end? t))))
    (copy-sequence string :start i :end (and j (+ j 1))))
  (t
    "")))

(defmethod trim-whitespace
    ((string <byte-string>)) (declare (dylan-modifiers sealed)) (declare (dylan-results (string <byte-string>)))
  (local (local-method non-whitespace? ((ch <byte-character>))
          (not (whitespace-char? ch))))
  (string-trim string non-whitespace?))


(defun string-capitalize
    ((string <string>)
     &key :start (_start <integer> 0) :end (_end <integer> (size string))) (declare (dylan-modifiers inline))
 (declare (dylan-results (string <string>)))
  (string-capitalize! (copy-sequence string) :start _start :end _end))

(defmethod string-capitalize!
    ((string <byte-string>)
     &key :start (_start <integer> 0) :end (_end <integer> (size string))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (string <byte-string>)))
  (range-check string (size string) _start _end)
  (let ((state nil)))
  (without-bounds-checks
    (loop for i :: <integer> from _start below _end do
      (let ((char (aref string i))) (declare (dylan-type char <byte-character>)))
      (dylan-case
        (not state) =>                ; between words
          (dylan-case
            (alpha-char? char) =>
              (setf (aref string i) (as-uppercase char))
              (setf state t)
            (digit-char? char) =>
              (setf state t))
        otherwise =>
          (dylan-case
            (alpha-char? char) =>
              (setf (aref string i) (as-lowercase char))
            (not (digit-char? char)) =>
              (setf state nil)))))
  string)
