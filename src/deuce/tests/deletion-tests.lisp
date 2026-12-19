;;; Module:       deuce-test-suite
;;; Synopsis:     Test suite for the Deuce editor
;;; Author:       Hugh Greene
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce-tests)

(defun test-deletion ()
  (loop for i from 0 for result in (list (fixture) "Line 1Line 2~%Line 3~%Line 4~%Line 5"
                                         "~%Line 2~%Line 3~%Line 4~%Line 5" "Lne 3~%Line 4~%Line 5"
                                         "~%Line 4~%Line 5" "Line 1~%Line 2~%Lie 5" "")
        for b = (make-buffer :text (fixture))
        do (delete! (nth i (fixture-intervals b)))
           (check-buffer b (format nil result))
           (undo! b) (check-buffer b (fixture))
           (redo! b) (check-buffer b (format nil result)))
  (let ((buffer (make-buffer :sections (section-fixture))))
    (dolist (end-row '(0 2))
      (dolist (bounds '((-1 4) (0 20) (-1 20)))
        (destructuring-bind (start end) bounds
          (expect-error (delete! (make-interval (at buffer 0 start) (at buffer end-row end) :in-order t))))))
    (check-buffer buffer (fixture))))

;;; Notes from the original test fixtures.

#|
// For the moment, we'll take the test for "delete!" as a sufficient
// test for "cleanup-empty-nodes", as delete! is the only place which
// calls it.
define test deletion-cleanup-test ()
  // ---*** TO DO
end test;
|#
#|

Things to test ...

kill!
  Check killing empty, within-a-line and cross-line intervals.
  Check killing empty lines, and killing across them.
  Check effects of "merge?:" and "reverse?:" [whatever they're
    supposed to be!]
  Check effect of clipboard-policy.
  Check state of history and clipboard before and after.

delete!
  Check deleting empty and {part,whole,cross}-{line,section} intervals.
  Check no empty lines (and sections/nodes?) are left behind?
  Check deleting intervals bounded bby bps with invalid indices.

[For now, I'll take the following two as being sufficiently tested by
the tests on delete!.]
merge-sections
  Check that content of resulting section is as expected.
remove-empty-nodes
  Check with start, end or both nodes having empty sections.

|#
; -=- Auxiliary definitions -=-
; Check contents.
; Check buffer structure.
; If the following fails, you can add ", verbose?: #t" to get
; some useful(?) diagnostics.
; If the following fails, you can add ", verbose?: #t" to get
; some useful(?) diagnostics.
; -=- Tests and Suites -=-
;
; Check for a representative sample of valid deletions.
; Now check for deleting intervals bounded by bps with invalid indices.
; [(*, #f, #f) are the only combinations not to be used here]
; ---*** TO DO
; I won't add tests for this until I add tests for the history
; mechanism in general.
;  test deletion-cleanup-test;
