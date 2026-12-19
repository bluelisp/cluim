;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Fundamental mode

(defclass <fundamental-mode> (<major-mode>) () (declare (dylan-modifiers open)))

(progn
  (setf (gethash *keyword->major-mode* :|fundamental|) <fundamental-mode>))

(defmethod mode-name
    ((mode <fundamental-mode>)) (declare (dylan-results (name <byte-string>)))
  "Fundamental")


;/ Text mode

(defclass <text-mode> (<fundamental-mode>) () (declare (dylan-modifiers open)))

(progn
  (setf (gethash *keyword->major-mode* :|text|) <text-mode>)
  (setf (gethash *file-type->major-mode* :|text|) <text-mode>))

(defmethod mode-name
    ((mode <text-mode>)) (declare (dylan-results (name <byte-string>)))
  "Text")

(defmethod source-file-type
    ((mode <text-mode>)) (declare (dylan-results file-type))
  :|text|)
