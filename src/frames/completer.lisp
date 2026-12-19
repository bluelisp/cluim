;;; Module:       duim-frames-internals
;;; Synopsis:     DUIM frames
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Chunkwise completer

; Complete STRING chunk-wise against the completion possibilities in the
; COMPLETIONS, using DELIMITERS to break the strings into chunks.  ACTION
; should be #"complete", #"complete-limited", #"complete-maximal", or
; #"completions" (see below).  LABEL-KEY and VALUE-KEY are used to extract
; the completion string and object from the entries in COMPLETIONS, and
; PREDICATE (if supplied) is applied to filter out unwanted objects.
; Returns five values, the completed string, whether or not the completion
; successfully matched, the object associated with the completion, the
; number of things that matches, and (if ACTION is #"completions") a sequence
; of possible completions.
;
; When ACTION is #"complete", this completes the input as much as possible,
; except that if the user's input exactly matches one of the possibilities,
; the shorter possibility is returned as the result, even if it is a left
; substring of another possibility.
; When ACTION is #"complete-limited", this completes the input up to the next
; partial delimiter.
; When ACTION is #"complete-maximal", this completes the input as much as possible.
; When ACTION is #"completions" or #"apropos-completions", this returns a sequence
; of the possible completions.
;
; For example,
;   complete-from-sequence("s w mc",
;                          #["one fish two fish", "red fish blue fish",
;                            "single white male", "scott wesley mckay",
;                            "on beyond zebra"], #[' ', '-'],
;                          label-key: identity, value-key: identity)
(defmethod complete-from-sequence
    ((string <string>) (possibilities <sequence>) (delimiters <sequence>)
     &key (action :|complete|) (predicate (false-or <function>) nil)
          (label-key <function> first) (value-key <function> second))
 (declare (dylan-results (string (false-or <string>)) (success? <boolean>) object
     (n-matches <integer>) (completions <sequence>)))
  (block return
    (cond ((and (not (member? action (vector :|completions| :|apropos-completions|)))
        (equal (size string) 0))
      (return nil nil nil 0 (vector)))
    (t
      (let ((best-completion nil)))
      (let ((best-length nil)))
      (let ((best-object $unfound)))
      (let ((n-matches 0)))
      (let ((completions (make <stretchy-vector>))) (declare (dylan-type completions <stretchy-object-vector>)))
      (local (local-method complete-1 (possibility) (declare (dylan-results))
              (let ((completion (label-key possibility))))
              (let ((object (value-key possibility))))
              (when (or (not predicate) (predicate object))
                ; If we are doing simple completion and the user-supplied string is
                ; exactly equal to this completion, then claim success (even if there
                ; are other completions that have this one as a left substring!).
                (when (and (eq action :|complete|)
                      (string-equal? string completion))
                  (return completion t object 1 (vector)))
                (multiple-value-bind (bc bl bo nm p) (chunkwise-complete-string string completion object action delimiters
                                              best-completion best-length best-object
                                              n-matches completions))
                (setf best-completion bc)
                (setf best-length bl)
                (setf best-object bo)
                (setf n-matches nm)
                (setf completions p))))
      (funcall ;--- If the completions were guaranteed to be sorted, this could be a bit faster
      do complete-1 possibilities)
      (return (cond (best-completion (copy-sequence best-completion :end best-length)) (t string))
             (not (eq best-object $unfound))
             (and (not (eq best-object $unfound)) best-object)
             n-matches
             completions)))))

; Just like 'complete-from-sequence', except that the possibilities are
; gotten by funcalling a generator rather than from a completion alist.
; GENERATOR is a function of two arguments: the string to be completed and
; a continuation coroutine to call to do the completion.  It should call the
; continuation with two arguments, the completion string and an object.
; For example,
;   complete-from-generator
;     ("th", method (string, completer)
;                for (b in #["one", "two", "three", "four"])
;                  completer(b, b)
;                end
;              end method, #[' ', '-'])
(defmethod complete-from-generator
    ((string <string>) (generator <function>) (delimiters <sequence>)
     &key (action :|complete|) (predicate (false-or <function>) nil))
 (declare (dylan-results (string (false-or <string>)) (success? <boolean>) object
     (n-matches <integer>) (completions <sequence>)))
  (block return
    (cond ((and (not (member? action (vector :|completions| :|apropos-completions|)))
        (equal (size string) 0))
      (return nil nil nil 0 (vector)))
    (t
      (let ((best-completion nil)))
      (let ((best-length nil)))
      (let ((best-object $unfound)))
      (let ((n-matches 0)))
      (let ((completions (make <stretchy-vector>))) (declare (dylan-type completions <stretchy-object-vector>)))
      (local (local-method complete-1 (completion object) (declare (dylan-results))
              (when (or (not predicate) (predicate object))
                (when (and (eq action :|complete|)
                      (string-equal? string completion))
                  (return completion t object 1 (vector)))
                (multiple-value-bind (bc bl bo nm c) (chunkwise-complete-string string completion object action delimiters
                                              best-completion best-length best-object
                                              n-matches completions))
                (setf best-completion bc)
                (setf best-length bl)
                (setf best-object bo)
                (setf n-matches nm)
                (setf completions c))))
      (generator string complete-1)
      (return (cond (best-completion (copy-sequence best-completion :end best-length)) (t string))
             (not (eq best-object $unfound))
             (and (not (eq best-object $unfound)) best-object)
             n-matches
             completions)))))

; The common subroutine used to do chunkwise completion
(defmethod chunkwise-complete-string
    ((string <string>) (completion <string>) object action (delimiters <sequence>)
     (best-completion (false-or <string>)) (best-length (false-or <integer>)) best-object
     (n-matches <integer>) (completions <stretchy-object-vector>))
 (declare (dylan-results (best-completion (false-or <string>)) (best-length (false-or <integer>)) best-object
     (n-matches <integer>) (completions <stretchy-object-vector>)))
  (let ((length (size string))) (declare (dylan-type length <integer>)))
  (let ((matches (cond ((eq action :|apropos-completions|)
        (cond ((subsequence-position string completion :test char-equal?) length) (t 0)))
      (t
        (chunkwise-string-compare string completion delimiters))))) (declare (dylan-type matches <integer>)))
  (when (equal matches length)
    (setf n-matches (+ n-matches 1))
    (dylan-select action
      :|completions| , :|apropos-completions| =>
        (add! completions (list completion object))
      :|complete| , :|complete-maximal| =>
        nil
      :|complete-limited| =>
        ; Match up only as many chunks as the user has typed
        (local (local-method count-delimiters
                  ((string <string>)) (declare (dylan-results (n <integer>)))
                (let ((n 0)) (declare (dylan-type n <integer>)))
                (loop for char in string do
                  (when (member? char delimiters)
                    (setf n (+ n 1))))
                n))
        (local (local-method find-delimiter
                  ((string <string>) (start <integer>)) (declare (dylan-results (i (false-or <integer>))))
                (block return
                  (without-bounds-checks
                    (loop for i from start below size (string) do
                      (when (member? (aref string i) delimiters)
                        (return i))))
                  nil)))
        (let ((nchunks (+ (count-delimiters string) 1))) (declare (dylan-type nchunks <integer>)))
        (let ((cutoff (block return
              (let ((start 0)))
              (let ((cutoff nil)))
              (loop for i from 0 below nchunks do
                (let ((new (find-delimiter completion start))))
                (unless new (return nil))
                (setf cutoff new)
                (setf start (+ new 1)))
              cutoff))) (declare (dylan-type cutoff (false-or <integer>))))
        (when cutoff
          (setf completion (copy-sequence completion :end (+ cutoff 1)))
          (setf ; Increment this once more to make the calling function think
          ; that the completion is ambiguous
          n-matches (+ n-matches 1))))
    (cond (best-completion
      (let ((new-length (chunkwise-string-compare best-completion completion delimiters
                                   :merge? t :end1 best-length))) (declare (dylan-type new-length <integer>)))
      (cond ((or (not best-length) (> new-length best-length))
        (setf best-length new-length)
        (setf best-object object))
      (t
        (setf best-length new-length)
        (setf best-object $unfound))))
    (t
      (setf best-completion (copy-sequence completion))
      (setf best-length (size best-completion))
      (setf best-object object))))
  (values best-completion best-length best-object n-matches completions))

; Compare STRING1 against STRING2 in "chunks", using DELIMITERS to break
; the strings into chunks.  Returns two values, the index of the first place
; where the strings mismatch and the index of the last character that was
; unambiguous.  When MERGE? is #t, STRING1 gets side-effected.
(defmethod chunkwise-string-compare
    ((string1 <string>) (string2 <string>) (delimiters <sequence>)
     &key merge? end1 end2)
 (declare (dylan-results (matched <integer>) (ambiguous (false-or <integer>))))
  (let ((len1 (or end1 (size string1)))) (declare (dylan-type len1 <integer>)))
  (let ((len2 (or end2 (size string2)))) (declare (dylan-type len2 <integer>)))
  (let ((matched 0)) (declare (dylan-type matched <integer>)))
  (let ((ambiguous nil)) (declare (dylan-type ambiguous (false-or <integer>))))
  (let ((i1 0)) (declare (dylan-type i1 <integer>)))
  (let ((i2 0)) (declare (dylan-type i2 <integer>)))
  (block break
    (without-bounds-checks
      (loop while t do
        (when (or (>= i1 len1) (>= i2 len2))
          (break))
        (let ((char1 (aref string1 i1))) (declare (dylan-type char1 <character>)))
        (let ((char2 (aref string2 i2))) (declare (dylan-type char2 <character>)))
        (cond ((or (eq char1 char2) (char-equal? char1 char2))
          (when merge?
            (setf (aref string1 matched) char1))
          (setf matched (+ matched 1))
          (setf i1 (+ i1 1))
          (setf i2 (+ i2 1)))
        (t
          (unless ambiguous
            (setf ambiguous matched))
          (dylan-case
            (member? char1 delimiters) =>
              (when (or (and (not merge?) (> i1 matched))
                    (member? char2 delimiters))
                (break))
            (member? char2 delimiters) =>
              (when (and (not merge?) (> i2 matched))
                (break))
            otherwise =>
              (unless merge?
                (break)))
          (loop until (or (member? (aref string1 i1) delimiters)
                 (>= (setf i1 (+ i1 1)) len1)) do)
          (loop until (or (member? (aref string2 i2) delimiters)
                 (>= (setf i2 (+ i2 1)) len2)) do))))))
  (values matched (or ambiguous matched)))
