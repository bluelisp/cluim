;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce)

;/ History of killed text

(defparameter *default-history-length* 40)

(defclass basic-history ()
  ((items :initform nil :accessor history-items)
   (maximum-length :initarg :length :initform *default-history-length* :reader history-maximum-length)
   (temporary-element :initform nil :accessor history-temporary-element)))

(defclass kill-history (basic-history) ())

; Number of elements in the history, including the temporary element
(defun history-length (history)
  (+ (length (history-items history)) (if (history-temporary-element history) 1 0)))

; Get the element from HISTORY indexed by INDEX
(defun history-element (history index &key fixup)
  (let ((length (history-length history)) (temporary (history-temporary-element history)))
    (unless (zerop length)
      (when fixup (setf index (max 0 (min index (1- length)))))
      (when (<= 0 index (1- length))
        (values (cond ((null temporary) (nth index (history-items history)))
                      ((zerop index) temporary)
                      (t (nth (1- index) (history-items history))))
                index)))))

(defun do-history-elements (function history &key (index 0) cutoff-length test)
  (let* ((length (history-length history)) (count (min length (or cutoff-length length))))
    (dotimes (offset count)
      (let* ((position (mod (+ index offset) length)) (element (history-element history position)))
        (when (or (null test) (funcall test element))
          (funcall function element position))))))

(defun history-top (history)
  (first (history-items history)))

(defun (setf history-top) (value history)
  (setf (first (history-items history)) value))

; Push an element onto the front of the history and extend its length
(defun history-push (history element)
  (unless (and (history-items history) (equal (history-top history) element))
    (push element (history-items history))
    (let ((maximum (history-maximum-length history)))
      (when maximum
        (let ((tail (nthcdr (1- maximum) (history-items history))))
          (when tail (setf (rest tail) nil))))))
  (setf (history-temporary-element history) nil)
  element)

; Pop the top element from the history, and reduce its length.
(defun history-pop (history)
  (pop (history-items history)))

(defun reset-history (history)
  (setf (history-items history) nil (history-temporary-element history) nil))

(defun make-kill-history (&key (length *default-history-length*))
  (check-type length (integer 1))
  (make-instance 'kill-history :length length))

(defun add-to-kill-ring (history text &key merge reverse)
  (when (plusp (length text))
    (let ((top (history-top history)))
      (if (and merge top)
          (setf (history-top history) (if reverse (concatenate 'string text top)
                                         (concatenate 'string top text)))
          (history-push history (copy-seq text)))))
  text)

(defun yank-from-kill-ring (history &optional (index 0))
  (let ((length (history-length history)))
    (unless (zerop length) (copy-seq (history-element history (mod index length))))))

(defun next-kill-ring-element (history position)
  (let ((previous (yank-from-kill-ring history position)))
    (do-history-elements (lambda (text index)
                           (unless (equal text previous)
                             (return-from next-kill-ring-element (values (copy-seq text) index))))
                         history :index (1+ position))))
