;;; Module:       scribble
;;; Author:       Scott McKay
;;; Synopsis:     Simple scribble application
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.scribble)

;/ Run the Scribble application as a top-level application

(defun scribble (&key container container-region port)
  (let ((frame (make-instance 'scribble-frame :title "Scribble"
                              :container container :container-region container-region)))
    ;--- Do we need any other initializations?
    (if port (start-frame frame :port port) (start-frame frame))
    frame))

;; ASDF loads the definitions. The launcher calls SCRIBBLE explicitly.
