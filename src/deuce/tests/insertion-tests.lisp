;;; Module:       deuce-test-suite
;;; Synopsis:     Test suite for the Deuce editor
;;; Author:       Hugh Greene
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
; -=- Auxiliary definitions -=-

(defconstant $insertion-line-indices (vector 0 1 2) (declare (dylan-type $insertion-line-indices <simple-object-vector>)))

(defconstant $insertion-indices (vector
      (pair -1 "before start")
       (pair 0 "at start")
       (pair 3 "in middle")
       (pair 6 "at end")
       (pair 7 "after end")) (declare (dylan-type $insertion-indices <simple-object-vector>)))

(defconstant $insert-results-format (vector
      "%sLine 1
Line 2
Line 3
Line 4
Line 5"
       "Lin%se 1
Line 2
Line 3
Line 4
Line 5"
       "Line 1%s
Line 2
Line 3
Line 4
Line 5"
       "Line 1
%sLine 2
Line 3
Line 4
Line 5"
       "Line 1
Lin%se 2
Line 3
Line 4
Line 5"
       "Line 1
Line 2%s
Line 3
Line 4
Line 5"
       "Line 1
Line 2
%sLine 3
Line 4
Line 5"
       "Line 1
Line 2
Lin%se 3
Line 4
Line 5"
       "Line 1
Line 2
Line 3%s
Line 4
Line 5"))

(defun make-result-vector ((str <string>)) (declare (dylan-results (results <vector>)))
  (map (rcurry format-to-string str) $insert-results-format))

(defconstant $insert-into-line-characters (vector "
" "X"))

(defconstant $insert-into-line-strings (vector
      "" "
" "ABC" "
ABC" "A
BC" "ABC
" "A
B
C
" "A


BC"))


; -=- Tests and Suites -=-

; ---*** This _doesn't_ test that moving BPs get moved correctly :-(
; I'm not sure that we can easily check they get moved to the right
; place, but we _could_ at least check that they're on a line in the
; buffer and at a valid index for that line.  Could also check that
; node-{start,end}-bps are indeed at the start/end of lines which
; have no line-{previous,next}.

(defun test-insert!
    ((thing (type-union <character> <string> <interval>))
     (results <vector>))
 (declare (dylan-results))
  (let ((result-index 0)) (declare (dylan-type result-index <integer>)))
  (let ((thing-without-newlines (dylan-select thing . object-class
        <character> => (cond ((eq thing #\Newline) #\N) (t thing))
        <string> =>
          (map (lambda (c) (cond ((eq c #\Newline) #\N) (t c))) thing)
        otherwise => thing))))
  (let ((check-message (format-to-string "Insert %=" thing))))
  (loop for line-index :: <integer> in $insertion-line-indices do
    (let ((check-message (format-to-string
          "%s at line %=" check-message line-index))))
    (loop for idx :: <pair> in $insertion-indices do
      (multiple-value-bind (index index-description) (values (head idx) (tail idx)))
      (let ((check-message (format-to-string
            "%s, %s" check-message index-description))))
      (reset-testing-buffer-state)
      (dynamic-bind (equal *buffer* *testing-buffer*)
        ; Get the "line-index"th line in the buffer.  We can't just
        ; iterate over a collection of *line1-{1,2,3}*, as these
        ; global variables get rebound every time the buffer state is
        ; reset.
        (let ((buffer-lines (testing-lines))) (declare (dylan-type buffer-lines <vector>)))
        (let ((insertion-lines (vector (aref buffer-lines 0) (aref buffer-lines 1) (aref buffer-lines 2)))) (declare (dylan-type insertion-lines <vector>)))
        (let ((line (aref insertion-lines line-index))) (declare (dylan-type line <text-line>)))
        ; Check contents after insertion (or check for <error>).
        (cond ((or (equal index -1) (equal index 7))
          (check-condition
            check-message
             <error>
             (insert! (make-bp line index) thing)))
        (t
          (insert! (make-bp line index) thing)
          (check-equal
            check-message
             (as <string> *buffer*)
             (aref results result-index))
          (setf result-index (+ result-index 1))))
        (funcall ; Check buffer structure.
        check-true
          "Buffer line link structure okay after insertion"
           (eq (last-line-from
             (first buffer-lines) :in-buffer? t) (last buffer-lines)))
        (funcall ; If the following fails, you can add ", verbose?: #t" after
        ; "*buffer*" below to get some useful(?) diagnostics.
        check-true
          "Buffer BPs okay after insertion"
           (check-buffer-bps *buffer*))))))

(define-test insert-character-into-line-test
    :expected-to-fail-reason "https://github.com/dylan-lang/opendylan/issues/1295"
  (loop for str-index from 0 below size ($insert-into-line-characters) do
    (let ((char-str (aref $insert-into-line-characters str-index))) (declare (dylan-type char-str <string>)))
    (let ((results (make-result-vector char-str))))
    (funcall ; Note the extra "[0]" here, as compared with the next test.
    ; It extracts the first <character> from a <string>.
    test-insert! (aref char-str 0) results)))

(define-test insert-string-into-line-test
    :expected-to-fail-reason "https://github.com/dylan-lang/opendylan/issues/1295"
  (loop for str-index from 0 below size ($insert-into-line-strings) do
    (let ((string (aref $insert-into-line-strings str-index))) (declare (dylan-type string <string>)))
    (let ((results (make-result-vector string))) (declare (dylan-type results <vector>)))
    (test-insert! string results)))


(define-test insert-interval-test
    :expected-to-fail-reason "https://github.com/dylan-lang/opendylan/issues/1295"
  (let ((intervals (vector))) (declare (dylan-type intervals <vector>)))

  (reset-testing-buffer-state)
  (dynamic-bind (equal *buffer* *testing-buffer*)
    (setf intervals (map copy-interval (testing-intervals))))

  (loop for interval in intervals do
    (test-insert! interval (make-result-vector (as <string> interval)))))

(define-suite insertion-suite
  test insert-character-into-line-test
  test insert-string-into-line-test
  test insert-interval-test)

#|

Things to test ...

insert! for <character>
insert! for <string>
  See insert-into-line.

insert! for <basic-interval>
  Check inserting at {start,middle,end}-of-{line,section}.
  Check for empty, single-line and multi-line intervals.
  [At the moment, we seem to be assuming that to-be-inserted intervals
    contain no <section-node>s, just <basic-node>s.  If/when we do,
    check for inserting intervals spanning 2 and 3 sections.]
  [I assume that later we may want to be able to insert "section
    breaks", if the interval spans sections.  I expect we'd have to
    create fresh sections and add the lines to them.]
  [What happens if we insert an interval into the middle of itself?!?
    If it's something bad, maybe we'd better catch that!  A: We don't
    expect to, since we normally only insert from the clipboard or
    kill-ring.  We could check for this but it would be expensive.]

insert-into-line for <text-line>, <character>
  Check inserting at -1, 0, middle-of-line, end-of-line, past-end.
  Check for '\n' and non-'\n' characters.
  Check lines with and without moving-bps.
  [Why doesn't the bp-relocating code need to check that the bps are
    <moving-bp>s?  Are all bps inserted into <text-line>s guaranteed
    to be moving?]

insert-into-line for <text-line>, <string>
  [What is the "insert-moving!(nbp, '\n')" in the ">1-'\n's" clause
    for?]
  Check inserting at -1, 0, middle-of-line, end-of-line, past-end.
  Check for strings containing 0, 1 and n '\n's; the string "\n"; and
    a string with 2/3 consecutive '\n's.
  Check lines with and without moving-bps.
  [Why doesn't the bp-relocating code need to check that the bps are
    <moving-bp>s?  Are all bps inserted into <text-line>s guaranteed
    to be moving?]

insert-into-line for <diagram-line>, XXX
  [Won't bother testing these for now.]
  [What if you insert a <string> which contains (begins/ends with?) a
    '\n'?  Will you get the same effect as if you had inserted each
    character separately, given that the <character> method treats
    '\n' specially?]

split-for-insertion
  [This is tested within the insert-into-line tests.]
  Check inserting at -1, 0, middle-of-line, end-of-line, past-end.
  Check splitting first, middle and last line in a section.

insert-moving!
  [Hardly worth testing.]
  Check that the bp points to the inserted object (and that it's == to
    the original argument)?

|#
