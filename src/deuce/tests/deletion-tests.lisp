;;; Module:       deuce-test-suite
;;; Synopsis:     Test suite for the Deuce editor
;;; Author:       Hugh Greene
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
; -=- Auxiliary definitions -=-

(defconstant $interval-descriptions (vector "empty" "end-of-line" "single-line" "part-lines"
           "section" "part-sections" "buffer") (declare (dylan-type $interval-descriptions <simple-object-vector>)))

(defconstant $deletion-results (vector
      "Line 1
Line 2
Line 3
Line 4
Line 5"
       "Line 1Line 2
Line 3
Line 4
Line 5"
       "
Line 2
Line 3
Line 4
Line 5"
       "Lne 3
Line 4
Line 5"
       "
Line 4
Line 5"
       "Line 1
Line 2
Lie 5"
       "") (declare (dylan-type $deletion-results <simple-object-vector>)))

(defun test-delete! ((index <integer>)) (declare (dylan-results))
  (reset-testing-buffer-state)
  (dynamic-bind (equal *buffer* *testing-buffer*)
    (delete! (aref (testing-intervals) index))
    (funcall ; Check contents.
    check-equal
      (format-to-string "Deleted %s interval" (aref $interval-descriptions index))
       (as <string> *buffer*)
       (aref $deletion-results index))
    ; Check buffer structure.
    (let ((start-line (bp-line (interval-start-bp (buffer-start-node *buffer*))))))
    (let ((end-line (bp-line (interval-end-bp (buffer-end-node *buffer*))))))
    (funcall ; If the following fails, you can add ", verbose?: #t" to get
    ; some useful(?) diagnostics.
    check-true
      "Buffer line link structure okay after deletion"
       (eq (last-line-from start-line :in-buffer? t) end-line))
    (funcall ; If the following fails, you can add ", verbose?: #t" to get
    ; some useful(?) diagnostics.
    check-true
      "Buffer BPs okay after deletion"
       (check-buffer-bps *buffer*))))

(defun test-invalid-delete!
    ((single-line? <boolean>)
     (invalid-start? <boolean>) (invalid-end? <boolean>))
 (declare (dylan-results))
  (reset-testing-buffer-state)
  (dynamic-bind (equal *buffer* *testing-buffer*)
    (let ((start-index (cond (invalid-start? -1) (t 0)))))
    (let ((start-bp (make <bp> :line *line1-1* :index start-index))))
    (let ((end-line (cond (single-line? *line1-1*) (t *line1-3*)))))
    (let ((end-index (cond (invalid-end? 20) (t 4)))))
    (let ((end-bp (make <bp> :line end-line :index end-index))))
    (check-condition
      (format-to-string
         "Can't delete %s-line interval with invalid %s"
          (cond (single-line? "single") (t "multi"))
          (cond (invalid-start?
            (cond (invalid-end? "start and end") (t "start")))
          (t "end")))
       <error>
       (delete! (make-interval start-bp end-bp :in-order? t)))))



; -=- Tests and Suites -=-

#|
// For the moment, we'll take the test for "delete!" as a sufficient
// test for "cleanup-empty-nodes", as delete! is the only place which
// calls it.
define test deletion-cleanup-test ()
  // ---*** TO DO
end test;
|#


(define-test deletion-delete!-test
    :expected-to-fail-reason "https://github.com/dylan-lang/opendylan/issues/1295"
  ; Check for a representative sample of valid deletions.
  (loop for interval-index from 0 below size ($interval-descriptions) do
    (test-delete! interval-index))

  (funcall ; Now check for deleting intervals bounded by bps with invalid indices.
  ; [(*, #f, #f) are the only combinations not to be used here]
  test-invalid-delete! t t nil)
  (test-invalid-delete! t nil t)
  (test-invalid-delete! t t t)
  (test-invalid-delete! nil t nil)
  (test-invalid-delete! nil nil t)
  (test-invalid-delete! nil t t))


(define-test deletion-kill!-test
  ; ---*** TO DO
  ; I won't add tests for this until I add tests for the history
  ; mechanism in general.
)


(define-suite deletion-suite
;  test deletion-cleanup-test;
  test deletion-delete!-test
  test deletion-kill!-test)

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
