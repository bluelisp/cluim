;;; Module:       Dylan-User
;;; Synopsis:     DUIM extended geometry
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(defpackage #:cluim.extended-geometry
  (:use #:cl #:cluim)
  (:nicknames #:duim-extended-geometry))

(defpackage #:cluim.extended-geometry-internals
  (:use #:cl #:cluim.utilities #:cluim.geometry-internals #:cluim.extended-geometry)
  (:nicknames #:duim-extended-geometry-internals))
