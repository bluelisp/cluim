;;; Module:       interface-builder
;;; Author:       Andy Armstrong
;;; Synopsis:     DUIM interface builder
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.interface-builder)

;/ Name generator

(defclass name-generator ()
  ((table :initform (make-hash-table :test #'equalp) :reader name-table)
   (separator :initarg :name-separator :initform #\- :reader name-separator)))

(defun make-nth-name (generator name number)
  (format nil "~A~C~D" name (name-separator generator) number))

(defgeneric generate-next-name (object name &key remove-number-p))

(defmethod generate-next-name ((generator name-generator) name &key remove-number-p)
  (let* ((root (if remove-number-p (split-name-and-number name (name-separator generator)) name))
         (number (1+ (last-generated-number generator root))))
    (use-nth-name generator root number)
    (make-nth-name generator root number)))

(defun last-generated-number (generator name)
  (gethash name (name-table generator) 0))

(defun use-nth-name (generator name number)
  (when (> number (last-generated-number generator name))
    (setf (gethash name (name-table generator)) number)))

(defun free-nth-name (generator name number)
  (when (= number (last-generated-number generator name))
    (setf (gethash name (name-table generator)) (1- number))))

(defun use-name (generator name)
  (multiple-value-bind (key number) (split-name-and-number name (name-separator generator))
    (when number (use-nth-name generator key number))))

(defun free-name (generator name)
  (multiple-value-bind (key number) (split-name-and-number name (name-separator generator))
    (when number (free-nth-name generator key number))))

(defun split-name-and-number (name separator)
  (let* ((split (position separator name :from-end t))
         (number (when split (parse-integer name :start (1+ split) :junk-allowed t))))
    (if (and number (every #'digit-char-p (subseq name (1+ split))))
        (values (subseq name 0 split) number)
        (values name nil))))
