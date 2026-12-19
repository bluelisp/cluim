;;; Module:       deuce-internals
;;; Synopsis:     The Deuce editor
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND

(in-package #:cluim.deuce)

;/ Major modes

(defclass major-mode (mode)
  ((command-sets :initarg :command-sets :initform nil :reader mode-command-sets)
   (initial-minor-modes :initarg :minor-modes :initform nil :reader mode-initial-minor-modes)
   (word-syntax :initarg :word-syntax :initform *default-word-syntax* :reader word-syntax-table)
   (atom-syntax :initarg :atom-syntax :initform *default-atom-syntax* :reader atom-syntax-table)
   (list-syntax :initarg :list-syntax :initform *default-list-syntax* :reader list-syntax-table)))
(defgeneric mode-name (mode))
(defgeneric source-file-type (mode))
(defmethod source-file-type ((mode major-mode)) nil)

; Any side effects done by 'enter-mode' must get undone by 'exit-mode'!
(defgeneric enter-mode (buffer mode))
(defgeneric exit-mode (buffer mode))
(defmethod enter-mode ((buffer buffer) (mode major-mode)) mode)
(defmethod exit-mode ((buffer buffer) (mode major-mode)) mode)

(defvar *mode-instances* (make-hash-table))
(defvar *keyword->major-mode* (make-hash-table))
(defvar *file-type->major-mode* (make-hash-table :test #'equalp))

; Major modes are interned
(defun find-mode (designator)
  (etypecase designator
    (mode designator)
    (keyword (find-mode-from-keyword designator))
    ((or symbol class)
     (let ((class (if (symbolp designator) (find-class designator) designator)))
       (unless (subtypep class 'mode)
         (error "~S is not a Deuce mode." designator))
       (or (gethash class *mode-instances*)
           (setf (gethash class *mode-instances*) (make-instance class)))))))

(defun register-major-mode (name mode &rest extensions)
  (check-type name keyword)
  (let ((mode (find-mode mode)))
    (check-type mode major-mode)
    (dolist (extension extensions) (check-type extension string))
    (setf (gethash name *keyword->major-mode*) mode)
    (dolist (extension extensions)
      (setf (gethash extension *file-type->major-mode*) mode))
    mode))

(defun find-mode-from-keyword (keyword)
  (or (gethash keyword *keyword->major-mode*) (find-mode 'fundamental-mode)))

(defun find-mode-from-file-type (file-type)
  (or (and file-type (gethash (string file-type) *file-type->major-mode*))
      (find-mode 'fundamental-mode)))

(defun find-mode-from-pathname (pathname)
  (find-mode-from-file-type (pathname-type pathname)))

(defun change-buffer-mode (buffer designator)
  (let ((new (find-mode designator)) (old (buffer-major-mode buffer)))
    (check-type new major-mode)
    (unless (eq old new)
      (let ((previous-minor-modes (copy-list (buffer-minor-modes buffer)))
            (initial-minor-modes (mapcar #'find-mode (mode-initial-minor-modes new))))
        (dolist (mode initial-minor-modes) (check-type mode minor-mode))
        (handler-case
            (progn
              (when old (exit-mode buffer old))
              (dolist (mode previous-minor-modes) (exit-mode buffer mode))
              (setf (slot-value buffer 'major-mode) new)
              (enter-mode buffer new)
              (dolist (mode initial-minor-modes) (enter-mode buffer mode)))
          (error (condition)
            (when (eq new (buffer-major-mode buffer)) (ignore-errors (exit-mode buffer new)))
            (dolist (mode (buffer-minor-modes buffer)) (ignore-errors (exit-mode buffer mode)))
            (setf (slot-value buffer 'major-mode) old (slot-value buffer 'minor-modes) nil)
            (when old (enter-mode buffer old))
            (dolist (mode previous-minor-modes) (enter-mode buffer mode))
            (error condition)))))
    new))

(defmethod (setf buffer-major-mode) (mode (buffer buffer))
  (change-buffer-mode buffer mode))

;/ Mode syntax tables

(defmethod word-syntax-table ((buffer buffer))
  (word-syntax-table (buffer-major-mode buffer)))

(defmethod atom-syntax-table ((buffer buffer))
  (atom-syntax-table (buffer-major-mode buffer)))

(defmethod list-syntax-table ((buffer buffer))
  (list-syntax-table (buffer-major-mode buffer)))

(defun word-syntax (character object)
  (character-syntax character (word-syntax-table object)))

(defun atom-syntax (character object)
  (character-syntax character (atom-syntax-table object)))

(defun list-syntax (character object)
  (character-syntax character (list-syntax-table object)))

; Command execution is a property of the mode so that major and minor
; modes can put a "wrapper" around command execution
(defgeneric mode-command-binding (mode command-set gesture prefix)
  (:documentation "Return a mode-specific editor command for GESTURE and PREFIX, or NIL."))

(defmethod mode-command-binding ((mode major-mode) command-set gesture prefix)
  (let ((overlay (cdr (assoc (command-set-name command-set) (mode-command-sets mode)))))
    (when overlay (command-set-binding overlay gesture prefix))))

(defgeneric execute-mode-command (mode buffer command &rest arguments))

(defmethod execute-mode-command ((mode major-mode) (buffer buffer) command &rest arguments)
  (labels ((invoke (modes)
             (if modes
                 (execute-mode-command (first modes) buffer (lambda () (invoke (rest modes))))
                 (apply command arguments))))
    (invoke (buffer-minor-modes buffer))))

;/ Minor modes

(defclass minor-mode (mode) ())

(defmethod enter-mode ((buffer buffer) (mode minor-mode))
  (unless (member mode (buffer-minor-modes buffer))
    (setf (slot-value buffer 'minor-modes)
          (append (buffer-minor-modes buffer) (list mode))))
  mode)

(defmethod exit-mode ((buffer buffer) (mode minor-mode))
  (setf (slot-value buffer 'minor-modes) (remove mode (buffer-minor-modes buffer)))
  mode)

(defmethod execute-mode-command ((mode minor-mode) (buffer buffer) command &rest arguments)
  (apply command arguments))

;/ Overwrite mode

(defclass overwrite-mode (minor-mode) ())

(defmethod mode-name ((mode overwrite-mode)) "Overwrite")
