;;; Module:    win32-duim
;;; Synopsis:  Win32 basic clipboard implementation
;;; Author:    Andy Armstrong, Scott McKay, David Gray
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Win32 clipboard handling

(defclass <win32-clipboard> (<clipboard>) ((dylan-slot
  sealed slot clipboard-sheet :: <sheet> ,
    :required-init-keyword :sheet) (dylan-slot
  sealed slot clipboard-cleared? :: <boolean> = nil)))

(defparameter *clipboard* nil (declare (dylan-type *clipboard* (false-or <win32-clipboard>))))

(defmethod open-clipboard
    ((port <win32-port>) (sheet <sheet>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (clipboard (false-or <win32-clipboard>))))
  (let ((top-sheet (top-level-sheet sheet))))
  (when top-sheet
    (let ((handle (window-handle (sheet-mirror top-sheet)))))
    (cond (handle
      (check-result "OpenClipboard" (openclipboard handle))))
    (let ((clipboard *clipboard*)))
    (cond (clipboard
      (setf (clipboard-sheet clipboard) top-sheet)
      clipboard)
    (t
      (setf *clipboard* (make <win32-clipboard> :sheet top-sheet))))))

(defmethod close-clipboard
    ((port <win32-port>) (clipboard <win32-clipboard>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (check-result "CloseClipboard" (closeclipboard))
  (setf (clipboard-cleared? clipboard) nil))

(defmethod clipboard-owner
    ((clipboard <win32-clipboard>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (owner (false-or <sheet>))))
  (let ((handle (getclipboardowner))))
  (unless (null-pointer? handle)
    (handle-sheet handle)))

(defmethod add-clipboard-data-as
    ((type (subclass <string>)) (clipboard <win32-clipboard>) (data <string>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (success? <boolean>)))
  (let ((buffer-handle (string-to-clipboard-buffer data))))
  (when buffer-handle
    (maybe-clear-clipboard clipboard)
    (setclipboarddata $cf-text buffer-handle)
    (duim-debug-message "Set clipboard to '%s'" data)
    t))

(defmethod maybe-clear-clipboard
    ((clipboard <win32-clipboard>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (unless (clipboard-cleared? clipboard)
    (clear-clipboard clipboard)))

(defmethod clear-clipboard
    ((clipboard <win32-clipboard>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (check-result "EmptyClipboard" (emptyclipboard))
  (setf (clipboard-cleared? clipboard) t))

(defmethod clipboard-data-available?
    ((class (subclass <string>)) (clipboard <win32-clipboard>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (available? <boolean>)))
  (ignore class)
  (clipboard-format-available? clipboard $cf-text))

(defmethod get-clipboard-data-as
    ((class (subclass <string>)) (clipboard <win32-clipboard>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (string (false-or <string>))))
  (ignore class)
  (when (clipboard-format-available? clipboard $cf-text)
    (let ((buffer-handle (getclipboarddata $cf-text))))
    (check-result "GetClipboardData" buffer-handle)
    (clipboard-buffer-to-string buffer-handle)))


;/ Raw clipboard handling

(defmethod clipboard-format-available?
    ((clipboard <win32-clipboard>) (format <integer>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (available? <boolean>)))
  (let ((next-format 0)))
  (block return
    (loop while t do
      (setlasterror $no_error)
      (setf next-format (enumclipboardformats next-format))
      (duim-debug-message "Clipboard format %d found -- looking for %d"
                         next-format format)
      (dylan-select next-format by =
        format =>
          (return t)
        0 =>
          (funcall ;---*** The error code is not setup in Windows 95/98.
          ; ensure-no-error("EnumClipboardFormats");
          return nil)
        otherwise =>
          nil))))

(defconstant $clipboard-alloc-options (%logior $gmem-moveable $gmem-ddeshare))

(define-macro with-clipboard-lock
  (dylan-brace (with-clipboard-lock ? (equal buffer:name ?) buffer-handle:expression
      ? body:body
    failure
      ? failure-body:body))
    => (dylan-brace (progn
           (let ((_handle ?))) buffer-handle
           (let ((_pointer (globallock _handle))))
           (cond ((null-pointer? _pointer)
             ? failure-body)
           (t
             (block
               (let ((? nil))) buffer :: (equal <c-string> (pointer-cast <c-string> _pointer))
               ? body
             (dylan-cleanup
               (when (eq (globalunlock _handle) nil)
                 ;--- This was 'ensure-no-error("GlobalUnlock")',
                 ;--- but that blew out on Win-95 from time to time,
                 ;--- and there's nothing the user can do anyway...
                 nil)))))))
  (dylan-brace (with-clipboard-lock ? (equal buffer:name ?) buffer-handle:expression
      ? body:body))
    => (dylan-brace (with-clipboard-lock ? (equal buffer ?) buffer-handle
           ? body
         failure
           (ensure-no-error "GlobalLock")
           nil)))

(defun string-to-clipboard-buffer
    ((string <string>)) (declare (dylan-results (buffer-handle (false-or <hglobal>))))
  (let ((string (convert-to-windows-newlines string))))
  (let ((buffer-size (+ (size string) 1))))
  (let ((buffer-handle (globalalloc $clipboard-alloc-options buffer-size))))
  (check-result "GlobalAlloc" buffer-handle)
  (with-clipboard-lock (equal buffer buffer-handle)
    (without-bounds-checks
      (loop for i from 0 below buffer-size - 1 do
        (setf (aref buffer i) (aref string i)))
      (setf (aref buffer (- buffer-size 1)) #\Null))
    buffer-handle
  failure
    nil))

(defun clipboard-buffer-to-string
    ((buffer-handle <hglobal>)) (declare (dylan-results (string (false-or <byte-string>))))
  (with-clipboard-lock (equal buffer buffer-handle)
    (let ((string-size (size buffer))))
    (let ((string (make <byte-string> :size string-size))))
    (without-bounds-checks
      (loop for i from 0 below string-size do
        (setf (aref string i) (aref buffer i))))
    (convert-from-windows-newlines string)
  failure
    nil))
