;;; Module:       DUIM-formatting-internals
;;; Synopsis:     DUIM formatted output
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim)

(export '(with-formatting-table formatting-row formatting-column formatting-cell formatting-items))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun expand-formatting-body (operator do-operator specification body)
    (let* ((record-or-sheet (first specification))
           (sheet-or-option (second specification))
           (options (cddr specification))
           (no-record (or (null sheet-or-option) (keywordp sheet-or-option)))
           (sheet (if no-record record-or-sheet sheet-or-option))
           (options (if (and no-record sheet-or-option)
                        (cons sheet-or-option options)
                        options))
           (record (if no-record (gensym (symbol-name operator)) record-or-sheet)))
      `(,do-operator ,sheet
                     (lambda (,record)
                       ,@(when no-record `((declare (ignore ,record))))
                       ,@body)
                     ,@options :body-record t))))

(defmacro formatting-row (specification &body body)
  (expand-formatting-body 'formatting-row 'do-formatting-row specification body))

(defmacro formatting-column (specification &body body)
  (expand-formatting-body 'formatting-column 'do-formatting-column specification body))

(defmacro formatting-cell (specification &body body)
  (expand-formatting-body 'formatting-cell 'do-formatting-cell specification body))

(defmacro formatting-items (specification &body body)
  (expand-formatting-body 'formatting-items 'do-formatting-items specification body))

(defmacro with-formatting-table (specification &body body)
  (expand-formatting-body 'with-formatting-table 'do-formatting-table specification body))
