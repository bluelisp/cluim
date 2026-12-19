;;; Module:       life
;;; Author:       Carl Gay
;;; Synopsis:     The game of Life
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.life)

;
; Startup code.
;

; This is the Life application's start function, specified in the
; Project > Settings dialog.  The initial breakpoint is set here
; (i.e., this is where the debugger stops your application when you
; choose Application > Debug or Application > Interact).

(defun life (&key port)
  (let ((frame (make-instance 'life-frame)))
    (if port (start-frame frame :port port) (start-frame frame))
    frame))

;; Invoke LIFE explicitly from the launcher or REPL.
