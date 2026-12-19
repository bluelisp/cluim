;;; Module:       duim-sheets-internals
;;; Synopsis:     DUIM sheets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Clipboard

(defconstant <clipboard-type> (type-union <symbol> <type>))

(define-protocol <<clipboard-protocol>>
  function (open-clipboard
    port :: <abstract-port> sheet :: <abstract-sheet>)
 (=> clipboard :: (false-or <clipboard>))
  function (close-clipboard
    port :: <abstract-port> clipboard :: <clipboard>) (=>)
  getter (clipboard-sheet
    clipboard :: <clipboard>) (=> sheet :: <abstract-sheet>)
  getter (clipboard-owner
    clipboard :: <clipboard>) (=> owner :: (false-or <abstract-sheet>))
  function (add-clipboard-data
    clipboard :: <clipboard> data) (=> success? :: <boolean>)
  function (add-clipboard-data-as
    type :: <clipboard-type> clipboard :: <clipboard> data)
 (=> success? :: <boolean>)
  function (clear-clipboard
    clipboard :: <clipboard>) (=>)
  function (maybe-clear-clipboard
    clipboard :: <clipboard>) (=>)
  function (clipboard-data-available?
    type :: <clipboard-type> clipboard :: <clipboard>) (=> available? :: <boolean>)
  function (get-clipboard-data-as
    type :: <clipboard-type> clipboard :: <clipboard>) (=> data))

; Note that the variable clipboard will be #f if we fail to get the clipboard
(define-macro with-clipboard
  (dylan-brace (with-clipboard ? (equal clipboard:name ?) sheet:expression
      ? : body))
    => (dylan-brace (progn
           (let ((? nil))) (equal clipboard (open-clipboard (port ? sheet) ? sheet))
           (block
             ? body
           (dylan-cleanup
             (when (values ? clipboard)
               (close-clipboard (port ? sheet) ? clipboard)))))))


;/ Default clipboard support

(defun clipboard-format-error
    ((type <clipboard-type>))
  (error "Unrecognized clipboard format %=" type))

(defmethod add-clipboard-data-as
    ((type <clipboard-type>) (clipboard <clipboard>) object)
 (declare (dylan-results (success? <boolean>)))
  (clipboard-format-error type))

(defmethod clipboard-data-available?
    ((type <clipboard-type>) (clipboard <clipboard>))
 (declare (dylan-results (available? <boolean>)))
  (clipboard-format-error type))

(defmethod get-clipboard-data-as
    ((type <clipboard-type>) (clipboard <clipboard>))
 (declare (dylan-results data))
  (clipboard-format-error type))


;/ Clipboard support for strings

; Note: backends do most of the work here
(defmethod add-clipboard-data
    ((clipboard <clipboard>) (string <string>))
 (declare (dylan-results (success? <boolean>)))
  (add-clipboard-data-as <string> clipboard string))


;/ Clipboard support for Dylan objects

(defparameter *dylan-clipboard-owner* nil (declare (dylan-type *dylan-clipboard-owner* (false-or <sheet>))))
(defparameter *dylan-clipboard-value* nil (declare (dylan-type *dylan-clipboard-value* <object>)))

(defmethod add-clipboard-data
    ((clipboard <clipboard>) (object <object>))
 (declare (dylan-results (success? <boolean>)))
  (add-clipboard-data-as <object> clipboard object))

(defmethod add-clipboard-data-as
    ((type (eql <object>)) (clipboard <clipboard>) (object <object>))
 (declare (dylan-results (success? <boolean>)))
  (maybe-clear-clipboard clipboard)
  (setf *dylan-clipboard-owner* (clipboard-sheet clipboard))
  (setf *dylan-clipboard-value* object)
  t)

(defmethod clipboard-data-available?
    ((type (eql <object>)) (clipboard <clipboard>))
 (declare (dylan-results (available? <boolean>)))
  (eq (clipboard-owner clipboard) *dylan-clipboard-owner*))

(defmethod get-clipboard-data-as
    ((type (eql <object>)) (clipboard <clipboard>))
 (declare (dylan-results (object <object>)))
  (and (clipboard-data-available? type clipboard)
  *dylan-clipboard-value*))

(defmethod clear-clipboard
    ((clipboard <clipboard>)) (declare (dylan-results))
  (setf *dylan-clipboard-owner* nil)
  (setf *dylan-clipboard-value* nil))
