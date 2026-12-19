;;; Module:       duim-frames-internals
;;; Synopsis:     DUIM frames
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(export '(print-sheet-layout))

;/ Sheet debugging

(defgeneric print-sheet-layout (sheet &key &allow-other-keys))

(defmethod print-sheet-layout ((sheet sheet) &key (indentation ""))
  (multiple-value-bind (left top right bottom) (sheet-edges sheet)
    (format t "~%~A~S: ~Dx~D at ~D,~D ~A"
            indentation sheet (- right left) (- bottom top) left top
            (cond ((sheet-withdrawn-p sheet) "[withdrawn]")
                  ((sheet-mapped-p sheet) "[mapped]")
                  (t "[unmapped]"))))
  (map nil (lambda (child)
             (print-sheet-layout child :indentation (concatenate 'string indentation "  ")))
       (sheet-children sheet))
  (values))

(defmethod print-sheet-layout ((frame frame) &rest args &key &allow-other-keys)
  (let ((sheet (top-level-sheet frame)))
    (when sheet (apply #'print-sheet-layout sheet args)))
  (values))
