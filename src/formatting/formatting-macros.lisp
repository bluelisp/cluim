;;; Module:       DUIM-formatting-internals
;;; Synopsis:     DUIM formatted output
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(define-macro formatting-table
  (dylan-brace (formatting-table ? (equal record:variable ?) sheet:variable &rest ? options:expression
      ? : body))
    => (dylan-brace (progn
           (let ((formatting-table-body (lambda (? record) ? body))))
           (do-formatting-table ? sheet formatting-table-body ? options)))
  (dylan-brace (formatting-table ? sheet:variable &rest ? options:expression
      ? : body))
    => (dylan-brace (progn
           (let ((formatting-table-body (lambda (_record) (ignore _record) ? body))))
           (do-formatting-table ? sheet formatting-table-body ? options))))

(define-macro formatting-row
  (dylan-brace (formatting-row ? (equal record:variable ?) sheet:variable &rest ? options:expression
      ? : body))
    => (dylan-brace (progn
           (let ((formatting-row-body (lambda (? record) ? body))))
           (do-formatting-row ? sheet formatting-row-body ? options)))
  (dylan-brace (formatting-row ? sheet:variable &rest ? options:expression
      ? : body))
    => (dylan-brace (progn
           (let ((formatting-row-body (lambda (_record) (ignore _record) ? body))))
           (do-formatting-row ? sheet formatting-row-body ? options))))

(define-macro formatting-column
  (dylan-brace (formatting-column ? (equal record:variable ?) sheet:variable &rest ? options:expression
      ? : body))
    => (dylan-brace (progn
           (let ((formatting-column-body (lambda (? record) ? body))))
           (do-formatting-column ? sheet formatting-column-body ? options)))
  (dylan-brace (formatting-column ? sheet:variable &rest ? options:expression
      ? : body))
    => (dylan-brace (progn
           (let ((formatting-column-body (lambda (_record) (ignore _record) ? body))))
           (do-formatting-column ? sheet formatting-column-body ? options))))

(define-macro formatting-cell
  (dylan-brace (formatting-cell ? (equal record:variable ?) sheet:variable &rest ? options:expression
      ? : body))
    => (dylan-brace (progn
           (let ((formatting-cell-body (lambda (? record) ? body))))
           (do-formatting-cell ? sheet formatting-cell-body ? options)))
  (dylan-brace (formatting-cell ? sheet:variable &rest ? options:expression
      ? : body))
    => (dylan-brace (progn
           (let ((formatting-cell-body (lambda (_record) (ignore _record) ? body))))
           (do-formatting-cell ? sheet formatting-cell-body ? options))))


(define-macro formatting-items
  (dylan-brace (formatting-items ? (equal record:variable ?) sheet:variable &rest ? options:expression
      ? : body))
    => (dylan-brace (progn
           (let ((formatting-items-body (lambda (? record) ? body))))
           (do-formatting-items ? sheet formatting-items-body ? options)))
  (dylan-brace (formatting-items ? sheet:variable &rest ? options:expression
      ? : body))
    => (dylan-brace (progn
           (let ((formatting-items-body (lambda (_record) (ignore _record) ? body))))
           (do-formatting-items ? sheet formatting-items-body ? options))))

