;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim.deuce)

;/ Fundamental mode

(defclass fundamental-mode (major-mode) ())

(register-major-mode :fundamental 'fundamental-mode)

(defmethod mode-name ((mode fundamental-mode))
  "Fundamental")


;/ Text mode

(defclass text-mode (fundamental-mode) ())

(register-major-mode :text 'text-mode "text" "txt")

(defmethod mode-name ((mode text-mode))
  "Text")

(defmethod source-file-type ((mode text-mode))
  :text)
