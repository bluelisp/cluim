;;; Module:       dylan-user
;;; Author:       Scott McKay
;;; Synopsis:     Simple bar charts for DUIM
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(defpackage #:cluim.graphing
  (:use #:cl #:cluim)
  (:export #:bar-chart #:bar-chart-pane #:bar #:bar-pane #:bar-scaling #:bar-minor-size #:bar-spacing #:run-bar-chart))
