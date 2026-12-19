;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce)

;/ Node locking

;; Replacing text can touch several containers through shared sections.
;; Serialize the whole edit so readers of another buffer see one revision.
(defvar *deuce-edit-lock*
  #+sb-thread (sb-thread:make-mutex :name "Deuce edits")
  #+ccl (ccl:make-lock "Deuce edits")
  #-(or sb-thread ccl) nil)
(defvar *deuce-edit-locked-p* nil)

(defmacro with-deuce-edit-lock (&body body)
  (let ((update (gensym "UPDATE-")))
    `(flet ((,update ()
              (let ((*deuce-edit-locked-p* t)) ,@body)))
       (if *deuce-edit-locked-p*
           (,update)
           #+sb-thread (sb-thread:with-mutex (*deuce-edit-lock*) (,update))
           #+ccl (ccl:with-lock-grabbed (*deuce-edit-lock*) (,update))
           #-(or sb-thread ccl) (,update)))))
