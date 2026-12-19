;;; Module:       Dylan-User
;;; Synopsis:     DUIM geometry
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(defpackage #:cluim.geometry
  (:use #:cl #:cluim)
  (:nicknames #:duim-geometry))

(defpackage #:cluim.geometry-internals
  (:use #:cl #:cluim.geometry #:cluim.utilities)
  (:nicknames #:duim-geometry-internals))
