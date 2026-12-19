;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Source version control protocol

(defconstant <source-control-operation> (one-of :|claim| :|check-in| :|check-out| :|abandon|
             :|merge| :|diff| :|report|
             :|add| :|remove|))

; This takes a 'window' argument in case the back-end needs to query
(defgeneric do-source-control-operation
    ((window <window>) (operation <source-control-operation>)
     &key (pathname (false-or <pathname>))
          (reason? <boolean>)) (declare (dylan-modifiers open)))
 (=> success? :: <boolean> pathname :: (false-or <pathname>) message :: (false-or <string>))

(defmethod do-source-control-operation
    ((window <window>) (operation <source-control-operation>)
     &key (pathname (false-or <pathname>))
          (reason? <boolean>))
 (declare (dylan-results (success? <boolean>) (pathname (false-or <pathname>)) (message (false-or <string>))))
  (values nil nil "Don't know how to do any source control operations!"))


;/ Source version control commands

(define-command vc-claim frame
    "Claim a compound or unit from the source control system."
  (do-vc-command frame :|claim|
                :reason? t :revert? t))

(define-command vc-check-out frame
    "Check out a compound or unit from the source control system, without claiming it."
  (do-vc-command frame :|check-out|
                :reason? nil :revert? t))

(define-command vc-check-in frame
    "Check in a compound or unit into the source control system."
  (do-vc-command frame :|check-in|
                :reason? t :revert? t))

(define-command vc-abandon frame
    "Abandon a previously claimed compound or unit from the source control system."
  (do-vc-command frame :|abandon|
                :reason? nil :revert? t))

(define-command vc-merge frame
    "Merge a claimed compound or unit against the source control system."
  (do-vc-command frame :|merge|
                :reason? nil :revert? t))

(define-command vc-diff frame
    "Compare a checked-out compound or unit against the source control system."
  (do-vc-command frame :|diff|
                :reason? nil :revert? nil))

(define-command vc-report frame
    "Report the changes in a compound or a unit."
  (do-vc-command frame :|report|
                :reason? nil :revert? nil))

(define-command vc-add frame
    "Add a new unit to the source control system."
  (do-vc-command frame :|add|
                :reason? t :revert? t))

(define-command vc-remove frame
    "Remove a unit from the source control system."
  (do-vc-command frame :|remove|
                :reason? t :revert? nil))

(defun do-vc-command
    ((frame <editor-state-mixin>) (operation <source-control-operation>)
     &key (reason? nil) (revert? nil)) (declare (dylan-results))
  (let ((window (frame-window frame))) (declare (dylan-type window <basic-window>)))
  (let ((buffer (frame-buffer frame))) (declare (dylan-type buffer <basic-buffer>)))
  (multiple-value-bind (success? pathname message) (do-source-control-operation window operation
                                  :pathname (buffer-default-pathname buffer) :reason? reason?))
  (when message
    (display-message window "%s" message))
  (when (and success? revert?)
    (let ((editor (frame-editor frame))))
    (let ((buffer (and pathname (find-buffer-from-pathname editor pathname)))))
    (when buffer
      (let ((reverted? (revert-buffer-if-necessary buffer :window window))))
      (when (and reverted? (equal buffer (frame-buffer frame)))
        (queue-redisplay window $display-all))))
  (setf (frame-last-command-type frame) :|version-control|))
