;;; Module:       deuce-test-suite
;;; Synopsis:     Test suite for the Deuce editor
;;; Author:       Hugh Greene, Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce-tests)

;;; buffer-creation-test, bp-creation-test, bp-contents-test, moving-bp-test.
(defun test-points ()
  (let* ((b (make-empty-buffer)) (a (interval-start-bp b)) (z (interval-end-bp b)))
    (check-buffer b "")
    (assert (and (bp= a z) (not (moving-bp-p a)) (moving-bp-p z)))
    (assert (and (eq b (bp-buffer a)) (eq b (bp-buffer z))))
    (assert (bp= (insert! z #\Newline) z))
    (check-buffer b (string #\Newline)))
  (let* ((b (make-buffer :text (format nil "A line of text~%Another line of text")))
         (line (buffer-line b 0)) (other (buffer-line b 1))
         (p (make-bp line 0)) (q (make-bp line 0 :buffer b :moving t)))
    ; Check range-checking in make-bp
    (expect-error (make-bp line -1))
    (expect-error (make-bp line 100))
    ; Correct classes?
    (assert (and (typep p 'simple-bp) (typep q 'permanent-bp) (bp= p q)))
    ; This tests both 'copy-bp' and \= on BPs
    (assert (and (bp= p (copy-bp p)) (not (bp< p q))))
    (let ((copy (copy-bp q)))
      (assert (and (bp= q copy) (moving-bp-p copy)))
      (kill-bp! copy))
    (assert (equal (list q) (line-bps line)))
    (expect-error (setf (bp-character p) #\Newline))
    (setf (bp-character p) #\O)
    (assert (char= #\O (bp-character p)))
    (assert (char= #\Newline (bp-character-before p)))
    (move-bp! p line (1- (line-length line)))
    (setf (bp-character p) #\!)
    (assert (char= #\x (bp-character-before p)))
    (assert (bp-looking-at-p p "!"))
    (move-bp! p line 3)
    (setf (bp-character p) #\o)
    (assert (bp-looking-at-p p "one of"))
    (move-bp! q other 0)
    (assert (and (null (line-bps line)) (member q (line-bps other))))
    (assert (and (bp< p q) (not (bp< q p)) (bp-looking-at-p q "Another")))
    (kill-bp! q)
    (assert (not (member q (line-bps other))))
    (expect-error (make-interval p (interval-start-bp (make-buffer))))))
