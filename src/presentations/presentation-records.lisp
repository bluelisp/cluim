;;; Module:       DUIM-Presentations-Internals
;;; Synopsis:     DUIM presentation system
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim)

;/ Presentation records

(export '(presentation-record presentation-object presentation-type
          presentation-view presentation-context-type
          presentation-position-test do-with-output-as-presentation))

(defclass presentation-record (sequence-record abstract-presentation-record)
  ((object :initarg :object :accessor presentation-object)
   (type :initarg :type :accessor presentation-type)
   (view :initarg :view :initform nil :reader presentation-view)
   (context-type :initarg :for-context-type :initform nil
                 :reader presentation-context-type))
  (:documentation "The standard instantiable presentation record. Independent
histories may instead implement ABSTRACT-PRESENTATION-RECORD directly."))

(defgeneric do-with-output-as-presentation
    (medium object type function &key view for-context-type)
  (:documentation "Record FUNCTION's drawing as one presentation and return the
record. CALL-WITH-RECORD-GROUP supplies abort-safe isolated recording for both
recording media and recording sheets."))

;;; Record a group in isolation. Keep the parent's drawing options and publish
;;; it only on successful completion, so an aborted printer leaves no stale hits.
;;; CALL-WITH-RECORD-GROUP is owned by the recording subsystem.
(defmethod do-with-output-as-presentation
    ((medium recording-medium) object type function &key view for-context-type)
  (unless (presentation-typep object type)
    (error 'type-error :datum object :expected-type type))
  (call-with-record-group
   medium
   (make-instance 'presentation-record :object object :type type :view view
                  :for-context-type for-context-type)
   function))

(defmethod do-with-output-as-presentation
    ((sheet presentation-sheet) object type function &key view for-context-type)
  (unless (presentation-typep object type)
    (error 'type-error :datum object :expected-type type))
  ;; Recording sheets publish after the continuation and unwind their current
  ;; record on a nonlocal exit.  Use that public protocol so native drawing is
  ;; retained as well as recorded; media use CALL-WITH-RECORD-GROUP above.
  (do-with-new-output-record
   sheet (lambda (record) (declare (ignore record)) (funcall function sheet))
   :record-class 'presentation-record :object object :type type :view view
   :for-context-type for-context-type))

(defgeneric presentation-position-test (record x y &key medium transform clip)
  (:documentation "Test device coordinates against the recorded drawing, not cell whitespace."))
(defmethod presentation-position-test ((record abstract-presentation-record) x y
                                       &key medium (transform +identity-transform+) clip)
  (do-position-test (presentation-type record) record x y
                    :medium medium :transform transform :clip clip))
