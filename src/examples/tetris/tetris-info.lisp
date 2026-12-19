;;; Module:    tetris
;;; Synopsis:  DUIM implementation of the game Tetris
;;; Author:    Richard Tucker
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.tetris)

(defparameter *application-name* "Tetris")
(defparameter *application-major-version* "1")
(defparameter *application-minor-version* "0")

(defun application-full-name ()
  (format nil "~A Version ~A.~A" *application-name*
          *application-major-version* *application-minor-version*))
