;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce)

;/ Source containers

; A source container is an object that models the primary place
; from which a set of sections came from.
(defclass basic-source-container (source-container)
  ((pathname :initarg :pathname :initform nil :accessor container-pathname)
   (sections :initarg :sections :reader container-sections)
   (home-buffer :initform nil :accessor container-home-buffer)
   (file-contents :initarg :file-contents :initform nil :accessor container-file-contents)
   (newline-style :initarg :newline-style :initform :lf :accessor container-newline-style)))

(defclass flat-file-source-container (basic-source-container) ())

(defun make-source-container (sections &key pathname file-contents (newline-style :lf))
  (with-deuce-edit-lock
    (check-section-list sections)
    (when (some #'section-container sections)
      (error "A section already belongs to a source container."))
    (let ((container (make-instance 'flat-file-source-container
                                    :sections (copy-list sections) :pathname pathname
                                    :file-contents file-contents :newline-style newline-style)))
      (dolist (section sections)
        (setf (section-container section) container))
      container)))

(defun check-section-list (sections)
  (unless (and (consp sections) (every (lambda (section) (typep section 'basic-section)) sections)
               (= (length sections) (length (remove-duplicates sections))))
    (error "Supply one or more distinct Deuce sections.")))

; Backpointer to all buffers that use any sections in this container.
(defun container-buffers (container)
  (remove-duplicates
   (loop for section in (container-sections container)
         append (mapcar #'node-buffer (section-nodes section)))))

(defun container-modified-p (container)
  (let ((home (container-home-buffer container)))
    (and home (buffer-modified-p home))))

(defun container-read-only-p (container)
  (or (let ((home (container-home-buffer container)))
        (and home (buffer-read-only-p home)))
      (every #'section-read-only-p (container-sections container))))

(defun resection-container (container)
  (let ((home (container-home-buffer container)))
    (when home (resection-buffer home))))

(defun container-text (container)
  (with-deuce-edit-lock
    (with-output-to-string (stream)
      (dolist (section (container-sections container))
        (write-string (section-string section) stream)))))


;/ Flat file source containers

(defun source-text-sections (mode text)
  (let ((boundaries (source-section-boundaries mode text)))
    (loop for (start . tail) on (cons 0 boundaries)
          for end = (or (first tail) (length text))
          collect (make-source-section mode (subseq text start end)))))
