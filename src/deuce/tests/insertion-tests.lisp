;;; Module:       deuce-test-suite
;;; Synopsis:     Test suite for the Deuce editor
;;; Author:       Hugh Greene
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce-tests)

(defun test-insertion ()
  (let ((source (fixture)))
    (dolist (object (append (list #\Newline #\X)
                            (mapcar (lambda (s) (format nil s))
                                    '("" "~%" "ABC" "~%ABC" "A~%BC" "ABC~%" "A~%B~%C~%" "A~%~%~%BC"))
                            (fixture-intervals (make-buffer :text source))))
      (let ((text (if (typep object 'interval) (interval-text object) (string object))))
        (dotimes (row 3)
          (dolist (column '(-1 0 3 6 7))
            (let ((b (make-buffer :text source)) (offset (+ (* row 7) column)))
              (if (<= 0 column 6)
                  (let* ((p (at b row column)) (marker (copy-bp p :moving t))
                         (end (insert! p object)))
                    (assert (bp= marker end))
                    (assert (string= text (interval-text (make-interval p end))))
                    (check-buffer b (concatenate 'string (subseq source 0 offset) text (subseq source offset)))
                    (undo! b) (check-buffer b source))
                  (expect-error (insert! (at b row column) object))))))))))

(defun test-shared-interval-insertion ()
  (let* ((buffer (make-buffer :sections (section-fixture)))
         (range (make-interval (at buffer 2 4) (at buffer 4 3)))
         (cursor (copy-bp (at buffer 3 2) :moving t))
         (offset (bp->char-index cursor))
         (text (interval-text range)))
    (insert! cursor range)
    (check-buffer buffer (concatenate 'string (subseq (fixture) 0 offset) text (subseq (fixture) offset)))
    (assert (bp= cursor (char-index->bp buffer (+ offset (length text)))))
    (undo! buffer)
    (check-buffer buffer (fixture))))

(defun test-diagram-insertion ()
  (let* ((buffer (diagram-fixture))
         (line (buffer-line buffer 1))
         (point (copy-bp (line-start line) :moving t))
         (end (insert! point (format nil "new~%text"))))
    (assert (char= #\t (char (line-contents (bp-line end)) 0)))
    (assert (= 4 (bp-index end)))
    (assert (and (eq line (buffer-line buffer 3)) (eq line (bp-line point))))
    (assert (string= (format nil "first~%new~%text~%~%second~%") (buffer-text buffer)))
    (assert (undo! buffer))
    (assert (and (eq line (buffer-line buffer 1)) (eq line (bp-line point))))
    (assert (redo! buffer))
    (assert (and (eq line (buffer-line buffer 3)) (eq line (bp-line point))))
    (expect-error (delete! (make-interval (line-start line) (at buffer 4 0))))))

;;; Notes from the original test fixtures.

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
; -=- Auxiliary definitions -=-
; -=- Tests and Suites -=-
; ---*** This _doesn't_ test that moving BPs get moved correctly :-(
; I'm not sure that we can easily check they get moved to the right
; place, but we _could_ at least check that they're on a line in the
; buffer and at a valid index for that line.  Could also check that
; node-{start,end}-bps are indeed at the start/end of lines which
; have no line-{previous,next}.
; Get the "line-index"th line in the buffer.  We can't just
; iterate over a collection of *line1-{1,2,3}*, as these
; global variables get rebound every time the buffer state is
; reset.
; Check contents after insertion (or check for <error>).
; Check buffer structure.
; If the following fails, you can add ", verbose?: #t" after
; "*buffer*" below to get some useful(?) diagnostics.
; Note the extra "[0]" here, as compared with the next test.
; It extracts the first <character> from a <string>.
; the string "\n"; and
