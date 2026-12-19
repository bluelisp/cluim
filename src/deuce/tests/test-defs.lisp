;;; Module:       deuce-test-suite
;;; Synopsis:     Test suite for the Deuce editor
;;; Author:       Hugh Greene, Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce-tests)

(defmacro expect-error (form)
  `(assert (handler-case (progn ,form nil) (error () t))))

(defun fixture () (format nil "Line 1~%Line 2~%Line 3~%Line 4~%Line 5"))
(defun at (buffer row column) (make-bp (buffer-line buffer row) column))

(defun diagram-fixture ()
  (let ((buffer (make-buffer :text (format nil "first~%~%second~%"))))
    (dolist (row '(1 3))
      (change-class (buffer-line buffer row) 'cluim.deuce::structural-diagram-line))
    buffer))

(defun check-buffer (buffer expected)
  (assert (string= expected (buffer-text buffer)))
  (assert (= (count-lines buffer) (1+ (count #\Newline expected))))
  (assert (bp= (interval-start-bp buffer) (at buffer 0 0)))
  (assert (bp= (interval-end-bp buffer) (line-end (buffer-line buffer (1- (count-lines buffer))))))
  (loop for i below (count-lines buffer) for line = (buffer-line buffer i)
        do (assert (= i (line-number line)))
           (assert (eq (line-previous line) (when (plusp i) (buffer-line buffer (1- i)))))
           (assert (eq (line-next line) (when (< (1+ i) (count-lines buffer))
                                           (buffer-line buffer (1+ i)))))
           (dolist (p (line-bps line))
             (assert (and (moving-bp-p p) (<= 0 (bp-index p) (line-length line)))))))

;;; test-defs.dylan: empty, EOL, line, part-lines, section, part-sections, buffer.
(defun fixture-intervals (b)
  (loop for (r1 i1 r2 i2) in '((0 0 0 0) (0 6 1 0) (0 0 0 6) (0 1 2 2)
                               (0 0 2 6) (2 2 4 3) (0 0 4 6))
        collect (make-interval (at b r1 i1) (at b r2 i2))))

(defun section-fixture ()
  (mapcar (lambda (text) (make-section :text (format nil text)))
          '("Line 1~%Line 2~%Line 3~%" "Line 4~%" "Line 5")))

(defun check-buffer-nodes (buffer sections)
  (loop with previous = nil
        for (node . rest) on (buffer-nodes buffer)
        for section in sections
        do (assert (eq buffer (node-buffer node)))
           (assert (eq section (node-section node)))
           (assert (eq node (section-node section buffer)))
           (assert (eq previous (node-previous node)))
           (assert (eq (first rest) (node-next node)))
           (setf previous node))
  (assert (equal sections (mapcar #'node-section (buffer-nodes buffer))))
  (assert (eq (buffer-start-node buffer) (first (buffer-nodes buffer))))
  (assert (eq (buffer-end-node buffer) (car (last (buffer-nodes buffer))))))
