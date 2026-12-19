;;; Module:       dylan-user
;;; Synopsis:     DUIM implementation of the game Tetris
;;; Author:       Richard Tucker
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(defpackage #:cluim.tetris
  (:use #:cl #:cluim)
  (:shadow #:position)
  (:export #:game-frame #:main))
