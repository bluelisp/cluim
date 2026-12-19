;;; Module:       DUIM-Recording-Internals
;;; Synopsis:     DUIM output recording
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(define-macro with-end-of-line-action
  (dylan-brace (with-end-of-line-action ? sheet:variable ? action:expression
      ? : body))
    => (dylan-brace (progn
           (let ((with-end-of-line-action-body (lambda () ? body))))
           (do-with-end-of-line-action ? sheet with-end-of-line-action-body ? action))))

(define-macro with-end-of-page-action
  (dylan-brace (with-end-of-page-action ? sheet:variable ? action:expression
      ? : body))
    => (dylan-brace (progn
           (let ((with-end-of-page-action-body (lambda () ? body))))
           (do-with-end-of-page-action ? sheet with-end-of-page-action-body ? action))))


; Options can be DRAW?: and RECORD?:
(define-macro with-output-recording-options
  (dylan-brace (with-output-recording-options ? sheet:variable &rest ? options:expression
      ? : body))
    => (dylan-brace (progn
           (let ((with-output-recording-options-body (lambda () ? body))))
           (do-with-output-recording-options
             ? sheet with-output-recording-options-body ? options))))

; Options are output record initargs, plus RECORD-CLASS:
(define-macro with-new-output-record
  (dylan-brace (with-new-output-record ? (equal record:variable ?) sheet:variable &rest ? options:expression
      ? : body))
    => (dylan-brace (progn
           (let ((with-new-output-record-body (lambda (? record) ? body))))
           (do-with-new-output-record
             ? sheet with-new-output-record-body ? options)))
  (dylan-brace (with-new-output-record ? sheet:variable &rest ? options:expression
      ? : body))
    => (dylan-brace (progn
           (let ((with-new-output-record-body (lambda (_record) (ignore _record) ? body))))
           (do-with-new-output-record
             ? sheet with-new-output-record-body ? options))))

; Options are output record initargs, plus RECORD-CLASS:
(define-macro with-output-to-output-record
  (dylan-brace (with-output-to-output-record ? (equal record:variable ?) sheet:variable &rest ? options:expression
      ? : body))
    => (dylan-brace (progn
           (let ((with-output-to-output-record-body (lambda (? record)
                 (with-caret-position-saved ? sheet ? body)))))
           (do-with-output-to-output-record
             ? sheet with-output-to-output-record-body ? options)))
  (dylan-brace (with-output-to-output-record ? sheet:variable &rest ? options:expression
      ? : body))
    => (dylan-brace (progn
           (let ((with-output-to-output-record-body (lambda (_record)
                 (ignore _record)
                 (with-caret-position-saved ? sheet ? body)))))
           (do-with-output-to-output-record
             ? sheet with-output-to-output-record-body ? options))))


;/ Graphics

(define-macro with-local-coordinates
  (dylan-brace (with-local-coordinates ? sheet:variable &rest ? options:expression
      ? : body))
    => (dylan-brace (progn
           (let ((with-local-coordinates-body (lambda () ? body))))
           (do-with-local-coordinates
             ? sheet with-local-coordinates-body ? options))))

(define-macro with-first-quadrant-coordinates
  (dylan-brace (with-first-quadrant-coordinates ? sheet:variable &rest ? options:expression
      ? : body))
    => (dylan-brace (progn
           (let ((with-first-quadrant-coordinates-body (lambda () ? body))))
           (do-with-first-quadrant-coordinates
             ? sheet with-first-quadrant-coordinates-body ? options))))

; Options are output record initargs, plus RECORD-CLASS:, X:, Y:
(define-macro with-room-for-graphics
  (dylan-brace (with-room-for-graphics ? sheet:variable &rest ? options:expression
      ? : body))
    => (dylan-brace (progn
           (let ((with-room-for-graphics-body (lambda () ? body))))
           (do-with-room-for-graphics
             ? sheet with-room-for-graphics-body ? options))))
