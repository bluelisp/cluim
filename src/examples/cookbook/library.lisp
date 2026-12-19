;;; Module:       dylan-user
;;; Author:       Andy Armstrong, Scott McKay
;;; Synopsis:     DUIM example code
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

;;; CL: the ASDF CLUIM/EXAMPLES system supplies the Common Lisp, I/O, system,
;;; and DUIM dependencies of the original DUIM-EXAMPLES library.
(defpackage #:cluim.examples
  (:use #:cl #:cluim)
  (:import-from #:cluim #:frame-manager)
  (:export #:start-examples #:main #:run-simple-window))
