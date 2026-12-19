;;; Module:    windows-hook
;;; Author:    Andy Armstrong
;;; Synopsis:  Windows viewer
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(defconstant $message-data (make <lpcwpstruct>))
(defparameter *hook-window* $null-hwnd (declare (dylan-type *hook-window* <hwnd>)))

(defmethod find-hook-window
    () (declare (dylan-results (handle (false-or <hwnd>))))
  (let ((last-handle *hook-window*)))
  (dylan-case
    (and (not (null-handle? last-handle)) (iswindow last-handle)) =>
      last-handle
    otherwise =>
      (let ((window (findwindow $hook-class $hook-window))))
      (unless (null-handle? window)
        (setf *hook-window* window)
        window)))

(defmethod callwndproc-hook
    (hc wparam lparam) (declare (dylan-modifiers sealed))
 (declare (dylan-results (value <signed-long>)))
  (let ((cwp (make <lpcwpstruct> :address lparam))) (declare (dylan-type cwp <lpcwpstruct>)))
  (cond ((and (>= hc 0) (not (null-pointer? cwp)))
    (let ((window (find-hook-window))))
    (cond (window
      (let ((handle (hwnd-value cwp))))
      (let ((message (message-value cwp))))
      (let ((description (message-description $message-data message))))
      (setf (hwnd-value $message-data) handle)
      (setf (message-value $message-data) message)
      (setf (wparam-value $message-data) (wparam-value cwp))
      (setf (lparam-value $message-data) (lparam-value cwp))
      ; debug-message("Hook: %= %= %=",
      ;            hc, wParam, lParam);
      ; debug-message("  hwnd:%= id:%= w:%= l:%=",
      ;            $message-data.hWnd-value.pointer-address,
      ;            $message-data.message-value,
      ;            $message-data.wParam-value,
      ;            $message-data.lParam-value);
      (with-stack-structure data :: <lpcopydatastruct>
        (setf (dwdata-value data) $message-id)
        (setf (cbdata-value data) (size-of <cwpstruct>))
        (setf (lpdata-value data) $message-data)
        (funcall ; debug-message("Sending message for %=: id:%= w:%= l:%=",
        ;              $message-data.hWnd-value.pointer-address,
        ;              $message-data.message-value,
        ;              $message-data.wParam-value,
        ;              $message-data.lParam-value);
        sendmessage window $wm-copydata
                    (pointer-address handle) (pointer-address data)))
      (with-stack-structure data :: <lpcopydatastruct>
        (with-c-string (equal c-string description)
          (setf (dwdata-value data) $description-id)
          (setf (cbdata-value data) (+ (size description) 1))
          (setf (lpdata-value data) c-string)
          (sendmessage window $wm-copydata
                      (pointer-address handle) (pointer-address c-string))))))))
  (callnexthookex (null-pointer <hhook>) hc wparam lparam))

(define-macro <hookproc>-callback-wrapper
  (dylan-brace (<hookproc>-callback-wrapper ? new:name ? old:name)) =>
    (dylan-brace define c-callable-wrapper ? new of ? old
        parameter hc :: <int>
        parameter wparam :: <wparam>
        parameter lparam :: <lparam>
        result value :: <lresult>
        :c-modifiers "__stdcall"
      end c-callable-wrapper))

(define-callback hook-proc :: <hookproc> = callwndproc-hook)


;/ Give a brief textual description of a message

(defmethod message-description
    ((cwp <lpcwpstruct>) message)
 (declare (dylan-results (description <string>)))
  "")

(defmethod message-description
    ((cwp <lpcwpstruct>) (message (eql $wm-windowposchanged)))
 (declare (dylan-results (description <string>)))
  (let ((pos (c-type-cast <lpwindowpos> (lparam-value cwp)))))
  ""
#|
  let flags = pos.flags-value;
  concatenate
    (if (%logbit?($SWP-NOMOVE, flags))
       ""
     else
       format-to-string("new pos:%=,%=", pos.x-value, pos.y-value)
     end,
     if (%logbit?($SWP-NOSIZE, flags))
       ""
     else
       format-to-string("new size:%=,%=", pos.cx-value, pos.cy-value)
     end)
|#
)
