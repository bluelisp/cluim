;;; Module:       Dylan-User
;;; Synopsis:     DUIM utilities
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(defpackage #:cluim.utilities
  (:use #:cl #:cluim)
  (:nicknames #:duim-utilities))

(defpackage #:cluim.imports
  (:use #:cl)
  (:nicknames #:duim-imports))

(in-package #:cluim)

(defun publish-interface (symbols &rest packages)
  "Expose the same CLOS and accessor symbols through each public interface."
  (dolist (package packages)
    (import symbols package)
    (export symbols package)))
