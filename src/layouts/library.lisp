;;; Module:       Dylan-User
;;; Synopsis:     DUIM layouts
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(defpackage #:cluim.layouts
  (:use #:cl #:cluim)
  (:nicknames #:duim-layouts))

(defpackage #:cluim.layouts-internals
  (:use #:cl #:cluim.layouts #:cluim.utilities
        #:cluim.geometry-internals #:cluim.dcs-internals #:cluim.sheets-internals)
  (:nicknames #:duim-layouts-internals))
