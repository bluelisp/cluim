;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce)

;/ Interval streams

; needed for ensure-readable, etc.
;;; CL string streams provide the character stream protocol on both supported
;;; Lisps. Input reads from a snapshot. Output commits as one edit at normal exit.

;/ Readable stream protocol

(defun make-interval-input-stream (interval)
  (make-string-input-stream (interval-text interval)))

(defmacro with-interval-input-stream ((stream interval) &body body)
  `(with-open-stream (,stream (make-interval-input-stream ,interval))
     ,@body))

;/ Writable stream protocol

(defun call-with-interval-output-stream (interval function)
  (let ((end (copy-bp (interval-end-bp interval) :moving t)))
    (unwind-protect
         (with-open-stream (stream (make-string-output-stream))
           (multiple-value-prog1 (funcall function stream)
             (insert! end (get-output-stream-string stream))))
      (kill-bp! end))))

(defmacro with-interval-output-stream ((stream interval) &body body)
  `(call-with-interval-output-stream ,interval (lambda (,stream) ,@body)))

;; Repainting now belongs to interval stream clients.
; ---*** The centering argument is a hack, and doesn't belong here
; ---*** The centering argument is a hack, and doesn't belong here

;/ Positionable stream protocol

;; The live adapter keeps moving positions in the original buffer. The scoped
;; input and output adapters above retain their snapshot and transaction behavior.
(defclass interval-stream ()
  ((origin :initarg :origin :reader interval-stream-origin)
   (limit :initarg :limit :reader interval-stream-limit)
   (cursor :initarg :cursor :reader interval-stream-cursor)
   (on-write :initarg :on-write :reader interval-stream-on-write)))

(defclass interval-character-input-stream
    (interval-stream
     #+sbcl sb-gray:fundamental-character-input-stream
     #+ccl ccl:fundamental-character-input-stream)
  ())

(defclass interval-character-output-stream
    (interval-stream
     #+sbcl sb-gray:fundamental-character-output-stream
     #+ccl ccl:fundamental-character-output-stream)
  ())

(defclass interval-character-io-stream
    (interval-character-input-stream interval-character-output-stream)
  ())

(defun make-interval-stream (interval &key (direction :input) on-write)
  "Open a live stream over INTERVAL. Call ON-WRITE after each nonempty output edit."
  (multiple-value-bind (start end) (bounds interval)
    (let ((class (ecase direction
                   (:input 'interval-character-input-stream)
                   (:output 'interval-character-output-stream)
                   (:io 'interval-character-io-stream)
                   (:input-output 'interval-character-io-stream))))
      (make-instance class :origin (copy-bp start :moving t) :limit (copy-bp end :moving t)
                           :cursor (copy-bp (if (eq direction :input) start end) :moving t)
                           :on-write on-write))))

(defmethod close ((stream interval-stream) &key abort)
  (declare (ignore abort))
  (when (open-stream-p stream)
    (mapc #'kill-bp! (list (interval-stream-origin stream) (interval-stream-limit stream)
                          (interval-stream-cursor stream))))
  (call-next-method))

(defun interval-stream-position (stream)
  "Return a copy of the position in the live buffer."
  (copy-bp (interval-stream-cursor stream) :moving nil))

(defun (setf interval-stream-position) (position stream)
  (let* ((cursor (interval-stream-cursor stream))
         (origin (interval-stream-origin stream))
         (limit (interval-stream-limit stream))
         (point (etypecase position
                  (bp position)
                  ((eql :start) origin)
                  ((eql :end) limit)
                  ((integer 0) (char-index->bp (bp-buffer cursor) (+ (bp->char-index origin) position))))))
    (unless (bp-within-interval-p point (make-interval origin limit))
      (error "The stream position must be within its interval."))
    (move-bp! cursor (bp-line point) (bp-index point))
    position))

(defun adjust-interval-stream-position (stream delta &key (from :current))
  "Move DELTA characters from FROM within the live stream."
  (let* ((origin (interval-stream-origin stream))
         (offset (ecase from
                   (:start 0)
                   (:current (- (bp->char-index (interval-stream-cursor stream)) (bp->char-index origin)))
                   (:end (interval-stream-size stream))))
         (index (max 0 (min (+ offset delta) (interval-stream-size stream)))))
    (setf (interval-stream-position stream) index)
    (interval-stream-position stream)))

(defun live-interval-file-position (stream new)
  (let* ((cursor (interval-stream-cursor stream))
         (origin (bp->char-index (interval-stream-origin stream)))
         (size (interval-stream-size stream)))
    (case new
      ((nil) (- (bp->char-index cursor) origin))
      (otherwise
       (let ((index (case new (:start 0) (:end size) (otherwise new))))
         (when (typep index `(integer 0 ,size))
           (setf (interval-stream-position stream) (char-index->bp (bp-buffer cursor) (+ origin index)))
           t))))))

#+sbcl
(defmethod sb-gray:stream-file-position ((stream interval-stream) &optional position)
  (live-interval-file-position stream position))

#+ccl
(defmethod ccl::stream-position ((stream interval-stream) &optional position)
  (live-interval-file-position stream position))

;/ Stream query and contents accessing

(defun interval-stream-size (stream)
  (- (bp->char-index (interval-stream-limit stream))
     (bp->char-index (interval-stream-origin stream))))

(defun interval-stream-at-end-p (stream)
  (and (input-stream-p stream) (bp= (interval-stream-cursor stream) (interval-stream-limit stream))))

(defun interval-stream-contents (stream)
  (interval-text (make-interval (interval-stream-origin stream) (interval-stream-limit stream))))

(defmethod #+sbcl sb-gray:stream-read-char #+ccl ccl:stream-read-char
    ((stream interval-character-input-stream))
  (let ((cursor (interval-stream-cursor stream)))
    (if (interval-stream-at-end-p stream)
        :eof
        (prog1 (bp-character cursor) (increment-bp! cursor)))))

(defmethod #+sbcl sb-gray:stream-unread-char #+ccl ccl:stream-unread-char
    ((stream interval-character-input-stream) character)
  (let ((cursor (interval-stream-cursor stream)))
    (unless (and (bp< (interval-stream-origin stream) cursor)
                 (char= (bp-character-before cursor) character))
      (error "The character ~S is not before the stream position." character))
    (decrement-bp! cursor)
    nil))

(defmethod #+sbcl sb-gray:stream-listen #+ccl ccl:stream-listen
    ((stream interval-character-input-stream))
  (not (interval-stream-at-end-p stream)))

(defun write-interval-stream-text (stream text)
  (when (plusp (length text))
    (with-deuce-edit-lock
      (let* ((cursor (interval-stream-cursor stream))
             (origin (interval-stream-origin stream))
             (at-origin (bp= cursor origin))
             (index (when at-origin (bp->char-index origin))))
        (insert! cursor text)
        ;; A moving BP has right gravity. Hold the origin at the original start
        ;; when a write occurs exactly there, including in an empty interval.
        (when at-origin
          (let ((start (char-index->bp (bp-buffer cursor) index)))
            (move-bp! origin (bp-line start) (bp-index start))))))
    (when (interval-stream-on-write stream) (funcall (interval-stream-on-write stream)))))

(defmethod #+sbcl sb-gray:stream-write-char #+ccl ccl:stream-write-char
    ((stream interval-character-output-stream) character)
  (write-interval-stream-text stream (string character))
  character)

(defmethod #+sbcl sb-gray:stream-write-string #+ccl ccl:stream-write-string
    ((stream interval-character-output-stream) string &optional (start 0) end)
  (write-interval-stream-text stream (subseq string (or start 0) end))
  string)

(defmethod #+sbcl sb-gray:stream-line-column #+ccl ccl:stream-line-column
    ((stream interval-character-output-stream))
  (bp-index (interval-stream-cursor stream)))
