;;; Module:       deuce-test-suite
;;; Synopsis:     Test suite for the Deuce editor
;;; Author:       Hugh Greene, Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce-tests)

; -=- The tests and suites -=-

(defun line-change-test ()
  (let* ((line (cluim.deuce::make-text-line :contents "A line of text" :properties '(:foo)))
         (tick (cluim.deuce::line-modification-tick line)))
    (setf (cluim.deuce::line-contents-properties line) '(:style))
    (cluim.deuce::note-line-changed line)
    (assert (> (cluim.deuce::line-modification-tick line) tick))
    (assert (null (cluim.deuce::line-contents-properties line)))
    (assert (equal (cluim.deuce::line-properties line) '(:foo)))))

(defun line-contents-test-1 ()
  (let ((line (cluim.deuce::make-text-line :contents "A line of text")))
    (assert (not (cluim.deuce::line-read-only-p line)))
    (setf (cluim.deuce::line-read-only-p line) t)
    (assert (cluim.deuce::line-read-only-p line))
    (assert (= 14 (line-length line)))
    (setf (line-length line) 6)
    (assert (= 6 (line-length line)))
    ;; CL exposes the active text, while the allocation retains the suffix.
    (assert (string= "A line" (line-contents line)))
    (setf (line-length line) 8)
    (assert (string= "A line o" (line-contents line)))
    (setf (line-length line) 0)
    (assert (cluim.deuce::line-empty-p line))
    (setf (line-contents line) (format nil "~C   " #\Tab))
    (assert (cluim.deuce::line-empty-p line))))

(defun line-copy-test ()
  (let* ((line (cluim.deuce::make-text-line :contents "A line of text"))
         (copy (cluim.deuce::copy-line line)))
    (assert (not (eq copy line)))
    (assert (string= (line-contents line) (line-contents copy)))
    (assert (= (line-length line) (line-length copy)))
    (assert (not (or (line-next copy) (line-previous copy) (cluim.deuce::line-section copy)
                     (cluim.deuce::line-contents-properties copy))))
    (assert (string= "A li" (line-contents (cluim.deuce::copy-line line :end 4))))
    (assert (string= "ne of text" (line-contents (cluim.deuce::copy-line line :start 4))))
    (assert (string= "ne" (line-contents (cluim.deuce::copy-line line :start 4 :end 6))))))

(defun line-dump-test ()
  (let ((line (cluim.deuce::make-text-line :contents "A line of text")))
    (assert (string= (format nil "A line of text~%")
                     (with-output-to-string (stream) (cluim.deuce::dump-line line stream)))))
  (let ((line (make-instance 'cluim.deuce::diagram-line)))
    (assert (handler-case (progn (cluim.deuce::dump-line line (make-string-output-stream)) nil)
              (error () t))))
  (let ((line (make-instance 'cluim.deuce::structural-diagram-line)))
    (assert (string= "" (with-output-to-string (stream) (cluim.deuce::dump-line line stream))))))

(defun line-do-characters-test ()
  (let ((line (cluim.deuce::make-text-line :contents "A line of text!")) (seen nil))
    (flet ((record-character (character owner index)
             (assert (eq line owner))
             (assert (char= character (char (line-contents line) index)))
             (push index seen)))
      (cluim.deuce::do-characters #'record-character line :start 2 :end 8)
      (assert (equal seen '(7 6 5 4 3 2)))
      (setf seen nil)
      (cluim.deuce::do-characters #'record-character line :start 7 :end 14 :from-end t)
      (assert (equal seen '(7 8 9 10 11 12 13))))))

(defun line-as-string-test ()
  (assert (string= "A line of text"
                   (line-contents (cluim.deuce::make-text-line :contents "A line of text"))))
  (assert (string= "" (line-contents (make-instance 'cluim.deuce::diagram-line)))))

(defun line-suite ()
  (line-change-test)
  (line-contents-test-1)
  (line-copy-test)
  (line-dump-test)
  (line-do-characters-test)
  (line-as-string-test))
