;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce)

;/ Intervals

(defmethod make-interval ((a bp) (b bp) &key in-order)
  "Borrow two points in the same buffer, ordering them unless IN-ORDER is true."
  (unless (eq (bp-buffer a) (bp-buffer b))
    (error "Points belong to different buffers."))
  (multiple-value-bind (start end) (if in-order (values a b) (order-bps a b))
    (make-instance 'interval :start start :end end)))

(defun bounds (interval)
  (let ((a (interval-start-bp interval)) (b (interval-end-bp interval)))
    (when (bp< b a) (error "Reversed interval."))
    (values a b)))

(defun interval-buffer (interval)
  (bp-buffer (interval-start-bp interval)))

(defun copy-interval (interval)
  ;; This presently flattens the interval as it copies it.
  (make-buffer :text (interval-text interval)))

; Calls the function with four arguments: the line, the initial index
; and final index in the line, and a boolean value that is true iff it's
; the last line in the interval.
(defgeneric do-lines (function object &key from-end skip-test))

(defmethod do-lines (function (interval interval) &key from-end
                    (skip-test #'line-for-display-only-p))
  (multiple-value-bind (start end) (bounds interval)
    (let ((first (bp-line start)) (last (bp-line end)))
      (loop with step = (if from-end #'line-previous #'line-next)
            with stop = (if from-end first last)
            for line = (if from-end last first) then (funcall step line)
            unless (and skip-test (funcall skip-test line))
              do (funcall function line
                          (if (eq line first) (bp-index start) 0)
                          (if (eq line last) (bp-index end) (line-length line))
                          (eq line stop))
            until (eq line stop)))))

(defmethod count-lines ((interval interval) &key skip-test)
  (if skip-test
      (let ((count 0))
        (do-lines (lambda (line start end last)
                    (declare (ignore line start end last))
                    (incf count))
                  interval :skip-test skip-test)
        count)
      (multiple-value-bind (start end) (bounds interval)
        (1+ (- (line-number (bp-line end)) (line-number (bp-line start)))))))

(defmethod do-characters (function (interval interval)
                          &key start end from-end (skip-test #'line-for-display-only-p))
  (let ((range (if (or start end)
                   (make-interval (or start (interval-start-bp interval))
                                  (or end (interval-end-bp interval)))
                   interval))
        (previous nil))
    (do-lines (lambda (line start end last)
                (declare (ignore last))
                (when previous
                  (let ((terminator (if from-end line previous)))
                    (funcall function #\Newline terminator (line-length terminator))))
                (do-characters function line :start start :end end :from-end from-end)
                (setf previous line))
              range :from-end from-end :skip-test skip-test)))

(defun count-characters (interval &key (skip-test #'line-for-display-only-p))
  (let ((count 0))
    (do-characters (lambda (character line index)
                     (declare (ignore character line index))
                     (incf count))
                   interval :skip-test skip-test)
    count))

(defun interval-text (interval)
  (with-deuce-edit-lock
    (with-output-to-string (out)
      (do-lines (lambda (line start end last)
                  (write-string (if (text-line-p line) (line-string line) (line-contents line))
                                out :start start :end end)
                  (unless last (terpri out)))
                interval :skip-test nil))))

(defgeneric interval-read-only-p (interval))
(defgeneric (setf interval-read-only-p) (read-only interval))

(defmethod interval-read-only-p ((interval interval))
  (or (buffer-read-only-p (interval-buffer interval))
      (block check
        (do-lines (lambda (line start end last)
                    (declare (ignore start end last))
                    (when (line-read-only-p line) (return-from check t)))
                  interval)
        nil)))

(defmethod (setf interval-read-only-p) (read-only (interval interval))
  (with-deuce-edit-lock
    (do-lines (lambda (line start end last)
                (declare (ignore start end last))
                (setf (line-read-only-p line) read-only))
              interval))
  read-only)

(defun bp-within-interval-p (point interval)
  (and (eq (bp-buffer point) (interval-buffer interval))
       (not (bp< point (interval-start-bp interval)))
       (not (bp< (interval-end-bp interval) point))))

;/ Nodes

(defclass basic-node (node)
  ((buffer :initarg :buffer :initform nil :accessor node-buffer)
   (previous :initform nil :accessor node-previous)
   (next :initform nil :accessor node-next)))

; A section node contains one section. Its bounds are in its own buffer.
(defclass section-node (basic-node)
  ((section :initarg :section :reader node-section)))

(defmethod interval-start-bp ((node section-node))
  (char-index->bp (node-buffer node) (node-start-index node)))

(defmethod interval-end-bp ((node section-node))
  (char-index->bp (node-buffer node)
                  (+ (node-start-index node) (length (section-string (node-section node))))))

(defun node-start-index (node)
  (loop for preceding = (node-previous node) then (node-previous preceding)
        while preceding sum (length (section-string (node-section preceding)))))

;/ Definition nodes

; A definition node is a special kind of section node that has some
; language-specific information associated with it.  Language-specific
; major modes are intended to provide a concrete class for this.
(defclass definition-node (section-node) ())
(defclass header-node (section-node) ())

(defgeneric make-section-node (section))

(defgeneric node-definition-signature (node))
(defgeneric node-definition-name (node))
(defgeneric node-definition-type (node))

(defmethod node-definition-signature ((node node)) nil)
(defmethod node-definition-name ((node node)) nil)
(defmethod node-definition-type ((node node)) nil)

; The default method asks the section what its signature is
(defmethod node-definition-signature ((node definition-node))
  (section-definition-signature (node-section node)))

; The default method asks the section what its name is
(defmethod node-definition-name ((node definition-node))
  (section-definition-name (node-section node)))

(defmethod node-definition-type ((node definition-node))
  (section-definition-type (node-section node)))
