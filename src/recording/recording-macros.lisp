;;; Module:       DUIM-Recording-Internals
;;; Synopsis:     DUIM output recording
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim)

(export '(with-end-of-line-action with-end-of-page-action
          with-output-recording-options with-new-output-record
          with-output-to-output-record with-local-coordinates
          with-first-quadrant-coordinates with-room-for-graphics
          do-with-end-of-line-action do-with-end-of-page-action
          do-with-output-recording-options do-with-new-output-record
          do-with-new-output-record-1 do-with-output-to-output-record
          do-with-local-coordinates do-with-first-quadrant-coordinates
          do-with-room-for-graphics))

(defmacro with-end-of-line-action ((sheet action) &body body)
  `(do-with-end-of-line-action ,sheet (lambda () ,@body) ,action))

(defmacro with-end-of-page-action ((sheet action) &body body)
  `(do-with-end-of-page-action ,sheet (lambda () ,@body) ,action))

; Options can be DRAW: and RECORD:.  The historical DRAW?: and RECORD?:
; spellings remain accepted by DO-WITH-OUTPUT-RECORDING-OPTIONS.
; Options can be DRAW?: and RECORD?:
(defmacro with-output-recording-options ((sheet &rest options) &body body)
  `(do-with-output-recording-options ,sheet (lambda () ,@body) ,@options))

; Options are output record initargs, plus RECORD-CLASS:
(defmacro with-new-output-record ((record-or-sheet &optional sheet-or-option
                                                   &rest options)
                                  &body body)
  (if (or (null sheet-or-option) (keywordp sheet-or-option))
      (let ((sheet record-or-sheet)
            (options (if sheet-or-option (cons sheet-or-option options) options))
            (record (gensym "RECORD")))
        `(do-with-new-output-record
          ,sheet (lambda (,record) (declare (ignore ,record)) ,@body) ,@options))
      `(do-with-new-output-record
        ,sheet-or-option (lambda (,record-or-sheet) ,@body)
        ,@(when options options))))

; Options are output record initargs, plus RECORD-CLASS:
;
; The original Dylan form binds a record and records into an existing sheet.
; Early CL clients instead used (WITH-OUTPUT-TO-OUTPUT-RECORD (OUT ...) ...)
; to construct a fresh recording medium and return its history.  Preserve that
; form when there is no source medium, or when only :METRICS/:HISTORY options
; are supplied; the two-argument record/source form is unambiguous.
(defmacro with-output-to-output-record
    ((record-or-medium &optional source-or-option &rest options) &body body)
  (if (or (null source-or-option)
          (member source-or-option '(:metrics :history)))
      (let ((medium record-or-medium)
            (options (if source-or-option (cons source-or-option options) options)))
        `(let ((,medium (make-recording-medium ,@options)))
           ,@body
           (medium-output-history ,medium)))
      (let ((options (if (and source-or-option (keywordp source-or-option))
                         (cons source-or-option options)
                         options)))
        `(do-with-output-to-output-record
          ,source-or-option
          (lambda (,record-or-medium)
            (with-caret-position-saved (,source-or-option) ,@body))
          ,@options))))

;/ Graphics

(defmacro with-local-coordinates ((sheet &rest options) &body body)
  `(do-with-local-coordinates ,sheet (lambda () ,@body) ,@options))

(defmacro with-first-quadrant-coordinates ((sheet &rest options) &body body)
  `(do-with-first-quadrant-coordinates ,sheet (lambda () ,@body) ,@options))

; Options are output record initargs, plus RECORD-CLASS:, X:, Y:
(defmacro with-room-for-graphics ((sheet &rest options) &body body)
  `(do-with-room-for-graphics ,sheet (lambda () ,@body) ,@options))
