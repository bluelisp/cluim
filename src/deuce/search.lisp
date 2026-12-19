;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce)

;/ Searching through intervals

(deftype integer-vector () '(vector integer))

(declaim (ftype function cached-boyer-search compute-boyer-tables fill-skip-table!
                fill-reoccurrence-table! string-search string-reverse-search))

; Find the string in the interval starting at the given BP, returning either
; a new BP or #f.  If 'syntax-table' is supplied, it is a syntax table used
; to compute delimiters for whole-word searching.
;--- Note that we don't presently support '\n' in the pattern string
(defun buffer-search (point pattern &key (test #'char-equal) reverse whole-word
                                      (word-character-p #'alphanumericp)
                                      skip-table reoccurrence-table)
  (check-position (bp-line point) (bp-index point))
  (flet ((match (text start end)
           (cond ((and skip-table reoccurrence-table (not reverse))
      ; The fast case -- searching forward and Boyer-Moore tables supplied
                  (cached-boyer-search pattern text skip-table reoccurrence-table
                                       :test test :start start :end end))
                 (reverse
      ; Going backwards, use the slow string search
                  (string-reverse-search pattern text :test test :start start :end end))
                 (t
      ; Going forward, but no Boyer-Moore tables -- use the slow string search
                  (string-search pattern text :test test :start start :end end)))))
    (loop for line = (bp-line point) then (if reverse (line-previous line) (line-next line))
          while line
          for text = (and (text-line-p line) (line-string line))
          for start = (if (and (not reverse) (eq line (bp-line point))) (bp-index point) 0)
          for end = (if (and reverse (eq line (bp-line point))) (bp-index point) (length text))
          when text do (loop while (<= start end)
                   for i = (match text start end)
                   while i
                   for after = (+ i (length pattern))
                   when (or (not whole-word)
                            (and (or (zerop i) (not (funcall word-character-p (char text (1- i)))))
                                 (or (= after (length text))
                                     (not (funcall word-character-p (char text after))))))
                     do (return-from buffer-search (make-bp line i))
                   do (if reverse (setf end (1- after)) (setf start (1+ i)))))))


;/ Faster Boyer-Moore searching functions

; Note the default test function is _not_ case-sensitive!
(defun boyer-search (pattern source &key (test #'char-equal) (start 0) (end (length source)))
  (unless (or (eq test #'char-equal) (eq test #'char=))
    (return-from boyer-search (string-search pattern source :test test :start start :end end)))
  (multiple-value-bind (skip-table reoccurrence-table) (compute-boyer-tables pattern :test test)
    (cached-boyer-search pattern source skip-table reoccurrence-table
                         :test test :start start :end end)))

(defun compute-boyer-tables (pattern &key skip-table reoccurrence-table (test #'char-equal))
  (let ((skip-table (or skip-table (make-hash-table :test 'eql)))
        (reoccurrence-table (or reoccurrence-table (make-array (length pattern)))))
    (fill-skip-table! pattern skip-table :test test)
    (fill-reoccurrence-table! pattern reoccurrence-table :test test)
    (values skip-table reoccurrence-table)))

(defun cached-boyer-search (pattern source skip-table reoccurrence-table
                            &key (test #'char-equal) (start 0) (end (length source)))
  (unless (<= 0 start end (length source)) (error "Invalid search bounds."))
  (let ((length-1 (1- (length pattern))))
      ; Start searching at the right-hand end of the pattern, offset by the start index
    (loop with i = (+ start length-1)
          for j = length-1 do
        (when (>= i end)
          (return ; Fail if we've gone to far ever to match
           nil))
          ; If the last character of the pattern matches against the
          ; source string, then try to match up the entire pattern
        (loop while (and (>= j 0) (funcall test (char source i) (char pattern j)))
              do (decf i) (decf j))
        (when (< j 0) (return (1+ i)))
        (incf i ; If unsuccessful, slide the pattern over as far as possible
              (max (gethash (char source i) skip-table (length pattern))
                   (aref reoccurrence-table j))))))

; The skip table tells the searcher how far it can slide the pattern over the
; source string when there is a mismatch.  It is as long as our "alphabet",
; and is constructed as follows: for all the characters CH in the alphabet,
; if CH occurs in that pattern, then skip(CH) is set to (pattern-length - J)
; where J is the position of the rightmost occurrence of CH in the pattern,
; otherwise skip(CH) is set to pattern-length.  If the table is passed in
; as an argument, don't allocate it, just side-effect it.
(defun fill-skip-table! (pattern skip-table &key (test #'char-equal))
  ;; Sparse for CL characters outside the original byte alphabet.
  (clrhash skip-table)
  (flet ((rightmost-occurrence (char)
          ; Find the rightmost occurrence of the character in the pattern
           (position char pattern :test test :from-end t)))
  ; We set the initial value above, so only look at characters in the
  ; pattern (and only do them once!)
    (loop for char across pattern unless (gethash char skip-table) do
      (let ((shift (- (length pattern) 1 (rightmost-occurrence char))))
        (setf (gethash char skip-table) shift)
        (when (eq test #'char-equal)
          (setf (gethash ; If the search is not case-sensitive, account for the uppercase
        ; character as well as the lowercase character
                 (char-upcase char) skip-table) shift
                (gethash (char-downcase char) skip-table) shift)))))
  skip-table)

; The reoccurrence table tells the search engine how far it can slide the pattern
; over the source string so as to align a discovered occurrence in the source
; string of some terminal substring of the pattern.  The table is just a
; convenient representation of the rightmost plausible reoccurrence of the
; terminal substring of the pattern.
(defun fill-reoccurrence-table! (pattern reoccurrence-table &key (test #'char-equal))
  (let ((length-1 (1- (length pattern))))
    (labels ((unify (from1 from2)
          ; Like 'string-equal?', except that when the index is negative,
          ; it matches.  NB: I1 will never be out of bounds, by definition
            ; of 'rightmost-plausible-reoccurrence'.  An initial bounds check
          ; for STR2 is used to indicate an immediate failure.
               (and (<= from2 from1)
                    (loop for i1 from from1 to length-1 for i2 from from2
                          always (or (minusp i2) (funcall test (char pattern i1) (char pattern i2))))))
             (rightmost-plausible-reoccurrence (j)
          ; Find rightmost plausible reoccurrence, with the constraint
          ; that the sub-pattern is not preceded by the same character
          ; as the final character in the sub-pattern unless it is the
          ; first character.  NB: this can go negative!
               (loop for k downfrom j
                     when (and (or (<= k 0) (not (funcall test (char pattern (1- k)) (char pattern j))))
                               (unify (1+ j) k))
                       return k)))
      (dotimes (j (length pattern))
        (setf (aref reoccurrence-table j) (- (length pattern) (rightmost-plausible-reoccurrence j))))))
  reoccurrence-table)


;/ Slow searching functions

; Note the default test function is _not_ case-sensitive!
(defun string-search (pattern source &key (start 0) end (test #'char-equal))
  (search pattern source :start2 start :end2 end :test test))

; Note the default test function is _not_ case-sensitive!
(defun string-reverse-search (pattern source &key (start 0) end (test #'char-equal))
  (search pattern source :start2 start :end2 end :test test :from-end t))
