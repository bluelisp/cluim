;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce)

(defclass basic-editor (editor)
  ((buffers :initform nil :reader editor-buffers)
   (registers :initform (make-hash-table :test #'equal) :reader editor-registers)))

(defun make-editor ()
  (make-instance 'basic-editor))

(defun add-buffer (editor buffer)
  (check-type buffer buffer)
  (with-deuce-edit-lock (pushnew buffer (slot-value editor 'buffers)))
  buffer)

(defun remove-buffer (editor buffer &key discard)
  (when (and (buffer-modified-p buffer) (not discard))
    (error "Save ~A before closing it." (buffer-name buffer)))
  (maphash (lambda (key value)
             (when (and (eq (car key) :point) (eq (bp-buffer value) buffer))
               (kill-bp! value)
               (remhash key (editor-registers editor))))
           (editor-registers editor))
  (setf (slot-value editor 'buffers) (remove buffer (editor-buffers editor)))
  buffer)

(defun find-buffer (editor name)
  (find name (editor-buffers editor) :key #'buffer-name :test #'string=))

(defun find-buffer-from-pathname (editor pathname)
  (let ((path (buffer-file-pathname pathname)))
    (or (find path (editor-buffers editor) :key #'buffer-pathname :test #'equal)
        (loop for view in (editor-buffers editor)
              for home = (find path (shared-buffer-source-homes view) :key #'buffer-pathname :test #'equal)
              when home return home))))

(defun visit-file (editor pathname &key read-only)
  (with-deuce-edit-lock
    (add-buffer editor (or (find-buffer-from-pathname editor pathname)
                           (open-file-buffer pathname :read-only read-only)))))
