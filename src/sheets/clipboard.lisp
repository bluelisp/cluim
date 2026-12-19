;;; Module:       duim-sheets-internals
;;; Synopsis:     DUIM sheets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Clipboard

(in-package #:cluim)

(export '(clipboard-p clipboard-type open-clipboard close-clipboard clipboard-sheet
          clipboard-owner add-clipboard-data add-clipboard-data-as clear-clipboard
          maybe-clear-clipboard clipboard-data-available-p get-clipboard-data-as with-clipboard))

(deftype clipboard-type () '(or symbol class))
(defun clipboard-p (object) (typep object 'clipboard))

(defgeneric open-clipboard (port sheet))
(defgeneric close-clipboard (port clipboard))
(defgeneric clipboard-sheet (clipboard))
(defgeneric clipboard-owner (clipboard))
(defgeneric add-clipboard-data (clipboard data))
(defgeneric add-clipboard-data-as (type clipboard data))
(defgeneric clear-clipboard (clipboard))
(defgeneric maybe-clear-clipboard (clipboard))
(defgeneric clipboard-data-available-p (type clipboard))
(defgeneric get-clipboard-data-as (type clipboard))

(defun clipboard-sheet-port (sheet)
  (or (port sheet)
      (let ((frame (sheet-frame sheet)))
        (and frame (frame-port frame)))))

; Note that the variable clipboard will be #f if we fail to get the clipboard
(defmacro with-clipboard ((clipboard sheet) &body body)
  (let ((source (gensym "SHEET")) (owner (gensym "PORT")) (handle (gensym "CLIPBOARD")))
    `(let* ((,source ,sheet)
            (,owner (clipboard-sheet-port ,source))
            (,handle (and ,owner (open-clipboard ,owner ,source))))
       (unwind-protect (let ((,clipboard ,handle)) ,@body)
         (when ,handle (close-clipboard ,owner ,handle))))))


;/ Default clipboard support

(defstruct clipboard-store
  owner active text object object-present-p)

(defclass portable-clipboard (clipboard)
  ((sheet :initarg :sheet :reader clipboard-sheet)
   (store :initarg :store :reader clipboard-storage)
   (writing :initform nil :accessor clipboard-writing-p)))

(defun open-portable-clipboard (port sheet class &rest initargs)
  (with-slots (clipboard-state) port
    (unless clipboard-state (setf clipboard-state (make-clipboard-store)))
    (unless (clipboard-store-active clipboard-state)
      (setf (clipboard-store-active clipboard-state)
            (apply #'make-instance class :sheet sheet :store clipboard-state initargs)))))

(defmethod open-clipboard ((port port) (sheet sheet))
  (open-portable-clipboard port sheet 'portable-clipboard))

(defmethod close-clipboard ((port port) (clipboard portable-clipboard))
  (let ((store (clipboard-storage clipboard)))
    (unless (eq store (slot-value port 'clipboard-state))
      (error "Clipboard belongs to another port."))
    (when (eq clipboard (clipboard-store-active store))
      (setf (clipboard-store-active store) nil)))
  (values))

(defun active-store (clipboard)
  (let ((store (clipboard-storage clipboard)))
    (unless (eq clipboard (clipboard-store-active store))
      (error "Clipboard is closed."))
    store))

(defmethod clipboard-owner ((clipboard portable-clipboard))
  (clipboard-store-owner (active-store clipboard)))

(defmethod maybe-clear-clipboard ((clipboard portable-clipboard))
  (let ((store (active-store clipboard)))
    (unless (clipboard-writing-p clipboard)
      (clear-clipboard clipboard))
    (setf (clipboard-store-owner store) (clipboard-sheet clipboard)))
  (values))

(defun clipboard-format-error (type)
  (error "Unrecognized clipboard format ~S" type))

(defmethod add-clipboard-data-as (type (clipboard clipboard) object)
  (declare (ignore object))
  (clipboard-format-error type))

(defmethod clipboard-data-available-p (type (clipboard clipboard))
  (clipboard-format-error type))

(defmethod get-clipboard-data-as (type (clipboard clipboard))
  (clipboard-format-error type))

(defmethod add-clipboard-data-as ((type class) (clipboard clipboard) object)
  (add-clipboard-data-as (class-name type) clipboard object))

(defmethod clipboard-data-available-p ((type class) (clipboard clipboard))
  (clipboard-data-available-p (class-name type) clipboard))

(defmethod get-clipboard-data-as ((type class) (clipboard clipboard))
  (get-clipboard-data-as (class-name type) clipboard))


;/ Clipboard support for strings

; Note: backends do most of the work here
(defmethod add-clipboard-data ((clipboard clipboard) (string string))
  (add-clipboard-data-as 'string clipboard string))

(defmethod add-clipboard-data-as ((type (eql 'string)) (clipboard portable-clipboard) (data string))
  (maybe-clear-clipboard clipboard)
  (setf (clipboard-store-text (active-store clipboard)) (copy-seq data))
  t)

(defmethod clipboard-data-available-p ((type (eql 'string)) (clipboard portable-clipboard))
  (not (null (clipboard-store-text (active-store clipboard)))))

(defmethod get-clipboard-data-as ((type (eql 'string)) (clipboard portable-clipboard))
  (copy-seq (clipboard-store-text (active-store clipboard))))


;/ Clipboard support for Dylan objects

(defmethod add-clipboard-data ((clipboard clipboard) object)
  (add-clipboard-data-as t clipboard object))

(defmethod add-clipboard-data-as ((type (eql t)) (clipboard portable-clipboard) object)
  (maybe-clear-clipboard clipboard)
  (let ((store (active-store clipboard)))
    (setf (clipboard-store-object store) object
          (clipboard-store-object-present-p store) t)))

(defmethod clipboard-data-available-p ((type (eql t)) (clipboard portable-clipboard))
  (clipboard-store-object-present-p (active-store clipboard)))

(defmethod get-clipboard-data-as ((type (eql t)) (clipboard portable-clipboard))
  (and (clipboard-data-available-p type clipboard)
       (clipboard-store-object (active-store clipboard))))

(defun reset-clipboard-store (store)
  (setf (clipboard-store-owner store) nil
        (clipboard-store-text store) nil
        (clipboard-store-object store) nil
        (clipboard-store-object-present-p store) nil))

(defmethod clear-clipboard ((clipboard portable-clipboard))
  (reset-clipboard-store (active-store clipboard))
  (setf (clipboard-writing-p clipboard) t)
  (values))

(export '(request-clipboard-text))

(defgeneric request-clipboard-text (sheet callback)
  (:documentation "Accept a clipboard request and return T. Call CALLBACK with success and text when the request completes."))

(defmethod request-clipboard-text ((sheet sheet) callback)
  (let ((text (with-clipboard (clipboard sheet)
                (when clipboard (get-clipboard-data-as 'string clipboard)))))
    (funcall callback (not (null text)) text)
    t))
