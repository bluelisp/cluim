;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce)

;/ Numeric arguments

(defstruct numeric-argument
  (value 1 :type integer)
  state)

(defun accumulate-numeric-argument (argument input)
  (let ((value (numeric-argument-value argument))
        (state (numeric-argument-state argument)))
    (flet ((negative-p ()
             (or (minusp value) (member state '(:sign :universal-sign :negative-digits)))))
      (setf (values (numeric-argument-value argument) (numeric-argument-state argument))
            (etypecase input
              (keyword
               (ecase input
                 (:universal (values (* value 4) :universal))
                 (:negative
                  (values (- (if (eq state :universal) 1 (abs value)))
                          (if (member state '(:universal :universal-sign))
                              :universal-sign :sign)))))
              ((integer 0 9)
               (let ((magnitude (if (member state '(:digits :negative-digits :universal-digits
                                                     :universal-negative-digits))
                                    (+ (* 10 (abs value)) input)
                                    input))
                     (negative (or (negative-p) (eq state :universal-negative-digits))))
                 (values (if negative (- magnitude) magnitude)
                         (cond ((member state '(:universal :universal-sign :universal-digits
                                                :universal-negative-digits))
                                (if negative :universal-negative-digits :universal-digits))
                               (negative :negative-digits)
                               (t :digits)))))))))
  argument)

(defun numeric-argument-from-typing-p (argument)
  (and argument (member (numeric-argument-state argument)
                        '(:universal :universal-sign :universal-digits :universal-negative-digits))))

(defun numeric-argument-character (argument)
  (when (and argument (member (numeric-argument-state argument)
                              '(:digits :negative-digits :universal-digits :universal-negative-digits)))
    (or (and (<= 0 (numeric-argument-value argument) (1- char-code-limit))
             (code-char (numeric-argument-value argument)))
        (error "There is no character with code ~D." (numeric-argument-value argument)))))

;/ Searching and replacing

(defun replace-all! (buffer query replacement &key (test #'char-equal) (start 0))
  "Replace nonoverlapping occurrences of QUERY as one undoable edit."
  (check-type query string)
  (check-type replacement string)
  (when (zerop (length query)) (error "Enter text to find."))
  (let* ((source (buffer-text buffer))
         (first (search query source :test test :start2 start))
         (count 0))
    (when first
      (let* ((end first)
             (result (with-output-to-string (out)
                       (loop for start = first then end
                             for match = first then (search query source :start2 start :test test)
                             while match
                             do (write-string source out :start start :end match)
                                (write-string replacement out)
                                (incf count)
                                (setf end (+ match (length query)))))))
        (replace-interval! (make-interval (char-index->bp buffer first)
                                          (char-index->bp buffer end))
                           result)))
    count))

;/ Show matching/non-matching lines, sort lines, etc...

(defun matching-lines (interval query &key invert (test #'char-equal))
  "Return the matching slices of the lines in INTERVAL in source order."
  (let ((matches nil))
    (do-lines (lambda (line start end last)
                (declare (ignore last))
                (let* ((text (line-string line))
                       (match (search query text :test test :start2 start :end2 end)))
                  (when (if invert (null match) match)
                    ;--- Provide some way to get back to the original line...
                    (push (subseq text start end) matches))))
              interval)
    (nreverse matches)))

(defun sort-interval-lines! (interval &key (predicate #'string-lessp))
  "Sort the selected lines in a single undoable replacement."
  (let* ((range (selected-lines interval))
         (lines (split-lines (interval-text range))))
    (replace-interval! range (format nil "~{~A~^~%~}" (stable-sort lines predicate)))))

;/ Registers

;---*** This won't interact properly with keyboard macro recording!
;; The pane captures the register name as an argument before recording.
(defun save-point-in-register (registers name point)
  "Store a moving copy of POINT under NAME."
  (let* ((key (cons :point name))
         (previous (gethash key registers))
         (saved (copy-bp point :moving t)))
    (when previous (kill-bp! previous))
    (setf (gethash key registers) saved)))

(defun restore-point-from-register (registers name)
  "Return a borrowed copy of the position stored under NAME."
  (let ((saved (gethash (cons :point name) registers)))
    (unless saved (error "Register ~S does not point to a known location." name))
    (copy-bp saved :moving nil)))

(defun save-string-in-register (registers name text &key append)
  "Save TEXT under NAME, appending to the existing contents when requested."
  (let ((key (cons :string name)))
    (setf (gethash key registers)
          (if append (concatenate 'string (gethash key registers "") text)
              (copy-seq text))))
  name)

(defun string-from-register (registers name)
  "Return a copy of the string stored under NAME."
  (let ((text (gethash (cons :string name) registers)))
    (unless text (error "Register ~S does not contain text." name))
    (copy-seq text)))
