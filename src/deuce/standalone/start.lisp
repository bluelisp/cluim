;;; Module:       standalone-deuce-internals
;;; Synopsis:     Standalone wrapper for DUIM-Deuce
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.standalone-deuce)

;/ Initialization for Standalone Deuce

(defun start-deuce (&key pathname (port *port*) (command-set :standard) mail-transport mail-signature
                         (scroll-bars t) save-backups tool-bar (width 720) (height 440))
  "Start a Deuce session, optionally visiting PATHNAME."
  (let ((frame (make-deuce-frame :pathname pathname :command-set command-set
                                 :mail-transport mail-transport :mail-signature mail-signature
                                 :scroll-bars scroll-bars :save-backups save-backups :tool-bar tool-bar
                                 :width width :height height)))
    (if port (start-frame frame :port port) (start-frame frame))
    frame))
