;;; Module:       duim-utilities
;;; Synopsis:     DUIM utilities
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;---*** Need a way to cheaply get the current time in microseconds
(in-package #:cluim)

(defun internal-real-time-microseconds ()
  "Return elapsed real time in microseconds, at the resolution of the Lisp clock."
  (values (floor (* (get-internal-real-time) 1000000) internal-time-units-per-second)))
