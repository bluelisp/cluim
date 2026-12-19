;;; Module:       duim-examples
;;; Author:       Andy Armstrong, Scott McKay
;;; Synopsis:     DUIM example code
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.examples)

(defun main (arguments &key smoke)
  (check-type arguments sequence)
  (duim-debug-message "Starting DUIM examples with arguments ~S" arguments)
  (let ((status-code (start-examples :smoke smoke)))
    (duim-debug-message "Exiting DUIM examples with status code ~D" status-code)
    status-code))

;---*** Should we use the operating system library to get the
;---*** real arguments?
;;; CL: loading the examples must not open a display. RUN-EXAMPLE.LISP calls
;;; MAIN explicitly instead of retaining the original top-level invocation.
