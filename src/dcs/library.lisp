;;; Module:       Dylan-User
;;; Synopsis:     DUIM display device contexts
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(defpackage #:cluim.dcs
  (:use #:cl #:cluim)
  (:nicknames #:duim-dcs))

(defpackage #:cluim.dcs-internals
  (:use #:cl #:cluim.dcs #:cluim.utilities #:cluim.geometry-internals)
  (:nicknames #:duim-dcs-internals))
