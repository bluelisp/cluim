;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Searching through intervals

(defconstant <integer-vector> (limited <vector> :of <integer>))

; Find the string in the interval starting at the given BP, returning either
; a new BP or #f.  If 'syntax-table' is supplied, it is a syntax table used
; to compute delimiters for whole-word searching.
;--- Note that we don't presently support '\n' in the pattern string
(defmethod search
    ((bp <basic-bp>) (string <byte-string>)
     &key (test char-equal?) (reverse? nil) (syntax-table nil)
          (skip-table (false-or <integer-vector>) nil)
          (reoccurrence-table (false-or <integer-vector>) nil))
 (declare (dylan-results (bp (false-or <basic-bp>))))
  (let ((length (size string))) (declare (dylan-type length <integer>)))
  (dylan-case
    (and (and skip-table reoccurrence-table) (not reverse?)) =>
      ; The fast case -- searching forward and Boyer-Moore tables supplied
      (let ((skip-table skip-table)) (declare (dylan-type skip-table <integer-vector>)))
      (let ((reoccurrence-table reoccurrence-table)) (declare (dylan-type reoccurrence-table <integer-vector>)))
      (block return
        (local (local-method do-search
                  ((line <line>) (si <integer>) (ei <integer>) last?)
                (ignore last?)
                (when (text-line? line)
                  (let ((index (cached-boyer-search string (line-contents line)
                                                  skip-table reoccurrence-table
                                                  :test test :start si :end ei))))
                  (when index
                    (return (make <simple-bp> :line line :index index)))))
              (local-method do-word-search
                  ((line <line>) (si <integer>) (ei <integer>) last?)
                (ignore last?)
                (block break
                  (loop while t do
                    (when (text-line? line)
                      (let ((index (cached-boyer-search string (line-contents line)
                                                      skip-table reoccurrence-table
                                                      :test test :start si :end ei))))
                      (cond (index
                        (let ((ch1 (cond ((equal index 0) #\Newline)
                                  (t (aref (line-contents line) (- index 1)))))))
                        (let ((ch2 (cond ((>= (+ index length) ei) #\Newline)
                                  (t (aref (line-contents line) (+ index length)))))))
                        (cond ((and (not (equal (character-syntax ch1 syntax-table) $word-alphabetic))
                            (not (equal (character-syntax ch2 syntax-table) $word-alphabetic)))
                          (return (make <simple-bp> :line line :index index)))
                        (t
                          (setf si (+ index length)))))
                      (t
                        (break))))))))
        (let ((interval (make-interval bp (interval-end-bp (bp-buffer bp))))))
        (do-lines (cond (syntax-table do-word-search) (t do-search)) interval)
        nil)
    reverse? =>
      ; Going backwards, use the slow string search
      (block return
        (local (local-method do-reverse-search
                  ((line <line>) (si <integer>) (ei <integer>) last?)
                (ignore last?)
                (when (text-line? line)
                  (let ((index (string-reverse-search string (line-contents line)
                                                    :test test :start si :end ei))))
                  (when index
                    (return (make <simple-bp> :line line :index index)))))
              (local-method do-reverse-word-search
                  ((line <line>) (si <integer>) (ei <integer>) last?)
                (ignore last?)
                (block break
                  (loop while t do
                    (when (text-line? line)
                      (let ((index (string-reverse-search string (line-contents line)
                                                        :test test :start si :end ei))))
                      (cond (index
                        (let ((ch1 (cond ((equal index 0) #\Newline)
                                  (t (aref (line-contents line) (- index 1)))))))
                        (let ((ch2 (cond ((>= (+ index length) ei) #\Newline)
                                  (t (aref (line-contents line) (+ index length)))))))
                        (cond ((and (not (equal (character-syntax ch1 syntax-table) $word-alphabetic))
                            (not (equal (character-syntax ch2 syntax-table) $word-alphabetic)))
                          (return (make <simple-bp> :line line :index index)))
                        (t
                          (setf ei index))))
                      (t
                        (break))))))))
        (let ((interval (make-interval (interval-start-bp (bp-buffer bp)) bp))))
        (do-lines (cond (syntax-table do-reverse-word-search) (t do-reverse-search)) interval
                 :from-end? t)
        nil)
    otherwise =>
      ; Going forward, but no Boyer-Moore tables -- use the slow string search
      (block return
        (local (local-method do-search
                  ((line <line>) (si <integer>) (ei <integer>) last?)
                (ignore last?)
                (when (text-line? line)
                  (let ((index (string-search string (line-contents line)
                                            :test test :start si :end ei))))
                  (when index
                    (return (make <simple-bp> :line line :index index)))))
              (local-method do-word-search
                  ((line <line>) (si <integer>) (ei <integer>) last?)
                (ignore last?)
                (block break
                  (loop while t do
                    (when (text-line? line)
                      (let ((index (string-search string (line-contents line)
                                                :test test :start si :end ei))))
                      (cond (index
                        (let ((ch1 (cond ((equal index 0) #\Newline)
                                  (t (aref (line-contents line) (- index 1)))))))
                        (let ((ch2 (cond ((>= (+ index length) ei) #\Newline)
                                  (t (aref (line-contents line) (+ index length)))))))
                        (cond ((and (not (equal (character-syntax ch1 syntax-table) $word-alphabetic))
                            (not (equal (character-syntax ch2 syntax-table) $word-alphabetic)))
                          (return (make <simple-bp> :line line :index index)))
                        (t
                          (setf si (+ index length)))))
                      (t
                        (break))))))))
        (let ((interval (make-interval bp (interval-end-bp (bp-buffer bp))))))
        (do-lines (cond (syntax-table do-word-search) (t do-search)) interval)
        nil)))


;/ Faster Boyer-Moore searching functions

; Note the default test function is _not_ case-sensitive!
(defmethod boyer-search
    ((pattern <byte-string>) (source <byte-string>)
     &key (test char-equal?)
          :start (_start <integer> 0) :end (_end <integer> (size source)))
 (declare (dylan-results (position (false-or <integer>))))
  (multiple-value-bind (skip-table reoccurrence-table) (compute-boyer-tables pattern :test test))
  (cached-boyer-search pattern source skip-table reoccurrence-table
                      :test test :start _start :end _end))

(defmethod compute-boyer-tables
    ((pattern <byte-string>)
     &key skip-table reoccurrence-table (test char-equal?)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (skip-table <integer-vector>) (reoccurrence-table <integer-vector>)))
  (let ((skip-table (or skip-table (make <integer-vector> :size $largest-byte-character-code :fill 0)))) (declare (dylan-type skip-table <integer-vector>)))
  (let ((reoccurrence-table (or reoccurrence-table (make <integer-vector> :size (size pattern) :fill 0)))) (declare (dylan-type reoccurrence-table <integer-vector>)))
  (fill-skip-table! pattern skip-table :test test)
  (fill-reoccurrence-table! pattern reoccurrence-table :test test)
  (values skip-table reoccurrence-table))

(defmethod cached-boyer-search
    ((pattern <byte-string>) (source <byte-string>)
     (skip-table <integer-vector>) (reoccurrence-table <integer-vector>)
     &key (test char-equal?)
          :start (_start <integer> 0) :end (_end <integer> (size source))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (position (false-or <integer>))))
  (range-check source (size source) _start _end)
  (let ((length-1 (- (size pattern) 1))) (declare (dylan-type length-1 <integer>)))
  (without-bounds-checks
    (block return
      ; Start searching at the right-hand end of the pattern, offset by the start index
      (let ((i (+ _start length-1))) (declare (dylan-type i <integer>)))
      (loop while t do
        (let ((j length-1)) (declare (dylan-type j <integer>)))
        (when (>= i _end)
          (funcall ; Fail if we've gone to far ever to match
          return nil))
        (block break
          ; If the last character of the pattern matches against the
          ; source string, then try to match up the entire pattern
          (loop while t do
            (when (< j 0)
              (return (+ i 1)))
            (cond ((test (aref source i) (aref pattern j))
              (dec! i)
              (dec! j))
            (t
              (break)))))
        (funcall ; If unsuccessful, slide the pattern over as far as possible
        inc! i (max (aref skip-table (as <integer> (aref source i)))
                    (aref reoccurrence-table j)))))))

; The skip table tells the searcher how far it can slide the pattern over the
; source string when there is a mismatch.  It is as long as our "alphabet",
; and is constructed as follows: for all the characters CH in the alphabet,
; if CH occurs in that pattern, then skip(CH) is set to (pattern-length - J)
; where J is the position of the rightmost occurrence of CH in the pattern,
; otherwise skip(CH) is set to pattern-length.  If the table is passed in
; as an argument, don't allocate it, just side-effect it.
(defmethod fill-skip-table!
    ((pattern <byte-string>) (skip-table <integer-vector>)
     &key (test char-equal?)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (skip-table <integer-vector>)))
  (let ((length (size pattern))) (declare (dylan-type length <integer>)))
  (let ((length-1 (- length 1))) (declare (dylan-type length-1 <integer>)))
  (fill! skip-table length)
  (local (local-method rightmost-occurrence
            ((char <byte-character>)) (declare (dylan-results (i (false-or <integer>))))
          ; Find the rightmost occurrence of the character in the pattern
          (block return
            (without-bounds-checks
              (loop for j :: <integer> from length-1 to 0 by -1 do
                (when (test char (aref pattern j))
                  (return j))))
            nil)))
  ; We set the initial value above, so only look at characters in the
  ; pattern (and only do them once!)
  (without-bounds-checks
    (loop for char :: <byte-character> in pattern do
      (let ((code (as <integer> char))))
      (when (equal (aref skip-table code) length)
        (setf (aref skip-table code) (- length-1 (rightmost-occurrence char))))
      (when (and (equal test char-equal?) (alpha-char? char))
        (setf (aref ; If the search is not case-sensitive, account for the uppercase
        ; character as well as the lowercase character
        skip-table (logxor code #o40)) (aref skip-table code)))))
  skip-table)

; The reoccurrence table tells the search engine how far it can slide the pattern
; over the source string so as to align a discovered occurrence in the source
; string of some terminal substring of the pattern.  The table is just a
; convenient representation of the rightmost plausible reoccurrence of the
; terminal substring of the pattern.
(defmethod fill-reoccurrence-table!
    ((pattern <byte-string>) (reoccurrence-table <integer-vector>)
     &key (test char-equal?)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (reoccurrence-table <integer-vector>)))
  (let ((length (size pattern))) (declare (dylan-type length <integer>)))
  (let ((length-1 (- length 1))) (declare (dylan-type length-1 <integer>)))
  (fill! reoccurrence-table length)
  (local (local-method unify
            ((str1 <byte-string>) (from1 <integer>) (to1 <integer>)
             (str2 <byte-string>) (from2 <integer>) (to2 <integer>))
         (declare (dylan-results (match? <boolean>)))
          ; Like 'string-equal?', except that when the index is negative,
          ; it matches.  NB: I1 will never be out of bounds, by definition
            ; of 'rightmost-plausible-reoccurrence'.  An initial bounds check
          ; for STR2 is used to indicate an immediate failure.
          (block return
            (when (> to2 length-1)
              (return nil))
            (without-bounds-checks
              (loop for i1 :: <integer> from from1 to to1 ,
                   i2 :: <integer> from from2 to to2 do
                (when (and (>= i2 0) (not (test (aref str1 i1) (aref str2 i2))))
                  (return nil))))
            t))
        (local-method rightmost-plausible-reoccurrence
            ((j <integer>)) (declare (dylan-results (r <integer>)))
          ; Find rightmost plausible reoccurrence, with the constraint
          ; that the sub-pattern is not preceded by the same character
          ; as the final character in the sub-pattern unless it is the
          ; first character.  NB: this can go negative!
          (block return
            (without-bounds-checks
              (loop for k :: <integer> from length-1 by -1 do
                (when (and (or (<= k 0) (not (test (aref pattern (- k 1)) (aref pattern j))))
                      (unify pattern (+ j 1) length-1
                              pattern k (- (- (+ k length-1) j) 1)))
                  (return k)))))))
  (without-bounds-checks
    (loop for j :: <integer> from 0 below length do
      (setf (aref reoccurrence-table j) (- length (rightmost-plausible-reoccurrence j)))))
  reoccurrence-table)


;/ Slow searching functions

; Note the default test function is _not_ case-sensitive!
(defmethod string-search
    ((pattern <byte-string>) (source <byte-string>)
     &key (test char-equal?)
          :start (_start <integer> 0) :end (_end <integer> (size source))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (index (false-or <integer>))))
  (range-check source (size source) _start _end)
  (block return
    (let ((length (size pattern))) (declare (dylan-type length <integer>)))
    (dylan-case
      (equal length 0) =>
        (return _start)
      (> length (- _end _start)) =>
        (return nil))
    (without-bounds-checks
      (let ((ch1 (aref pattern 0))))
      (loop for i :: <integer> from _start below _end do
        (let ((ch2 (aref source i))))
        (when (test ch1 ch2)
          (when (block break
                  (loop for i1 :: <integer> from 1 below length ,
                       i2 :: <integer> from i + 1 ,
                       :until i2 = _end & return (nil) do
                    (let ((ch1 (aref pattern i1))))
                    (let ((ch2 (aref source i2))))
                    (unless (test ch1 ch2)
                      (break nil))
                  finally (break t)))
            (return i)))))))

; Note the default test function is _not_ case-sensitive!
(defmethod string-reverse-search
    ((pattern <byte-string>) (source <byte-string>)
     &key (test char-equal?)
          :start (_start <integer> 0) :end (_end <integer> (size source))) (declare (dylan-modifiers sealed))
 (declare (dylan-results (index (false-or <integer>))))
  (range-check source (size source) _start _end)
  (block return
    (let ((length (size pattern))) (declare (dylan-type length <integer>)))
    (dylan-case
      (equal length 0) =>
        (return _end)
      (> length (- _end _start)) =>
        (return nil))
    (without-bounds-checks
      (let ((ch1 (aref pattern 0))))
      (loop for i :: <integer> from _end - length to _start by -1 do
        (let ((ch2 (aref source i))))
        (when (test ch1 ch2)
          (when (block break
                  (loop for i1 :: <integer> from 1 below length ,
                       i2 :: <integer> from i + 1 do
                    (let ((ch1 (aref pattern i1))))
                    (let ((ch2 (aref source i2))))
                    (unless (test ch1 ch2)
                      (break nil))
                  finally (break t)))
            (return i)))))))
