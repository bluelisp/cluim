;;; Module:       Dylan-User
;;; Synopsis:     DUIM sheets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(defpackage #:cluim.sheets
  (:use #:cl #:cluim)
  (:nicknames #:duim-sheets))

(defpackage #:cluim.sheets-internals
  (:use #:cl #:cluim.sheets #:cluim.utilities
        #:cluim.geometry-internals #:cluim.dcs-internals)
  (:nicknames #:duim-sheets-internals))
