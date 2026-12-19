;;; Module:       duim-frames-internals
;;; Synopsis:     DUIM frames
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Command table protocol class

(in-package #:cluim)

(export '(command-table command-table-p))

;; The instantiable COMMAND-TABLE in command-tables.lisp is also the CLOS
;; protocol class. Declare the readers here without redefining that class.
(defgeneric command-table-name (table))
(defgeneric command-table-inherit-from (table))
(defgeneric command-table-commands (table))
(defgeneric command-table-menu (table))
