;;; Module:       windows-viewer
;;; Author:       Andy Armstrong
;;; Synopsis:     Windows viewer
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(defparameter *hook* nil (declare (dylan-type *hook* (false-or <hhook>))))
(defparameter *hook-callback* nil (declare (dylan-type *hook-callback* (false-or <function>))))
(defparameter *last-message* nil (declare (dylan-type *last-message* (false-or <window-message>))))

(defmethod create-hook-thread
    () (declare (dylan-results))
  (make <thread>
       :name "Hook thread"
       :function run-hook-loop))

(defmethod run-hook-loop
    () (declare (dylan-results))
  (register-hook-class)
  ; Make a hidden window to receive hook messages
  (let ((hook-window (createwindowex
        0
         $hook-class
         $hook-window
         $ws-overlappedwindow
         0 0 0 0
         $null-hwnd
         $null-hmenu
         (application-instance-handle)
         $null-void))))
  (check-win32-result "CreateWindow" hook-window)
  (with-stack-structure message :: <lpmsg>
    (loop while (and (iswindow hook-window)
             (getmessage message hook-window 0 0)) do
      (translatemessage message)
      (dispatchmessage message))))

(defun register-hook-class
    () (declare (dylan-results))
  (with-stack-structure wc :: <pwndclass>
    (setf (lpszclassname-value ; Fill in window class structure with parameters that describe the
    ; main window.
    wc) $hook-class)
    (setf (style-value wc) 0)
    (setf (lpfnwndproc-value wc) wndproc)
    (setf (cbclsextra-value wc) 0)
    (setf (cbwndextra-value wc) 0)
    (setf (hinstance-value wc) (application-instance-handle)) (setf (hicon-value ; owner
    wc) (null-pointer <hicon>))
    (setf (hcursor-value wc) (null-pointer <hcursor>))
    (setf (hbrbackground-value wc) (as <hbrush> (+ 1 $color-3dface)))
    (setf (lpszmenuname-value wc) $null-string)        ; no menu yet
    (let ((class-id (registerclass wc))))
    (when (zero? class-id)                        (funcall ; register the window class
      report-win32-error "RegisterClass"))
    class-id))

(defmethod hook-window-callback
    ((handle <hwnd>) message wparam lparam) (declare (dylan-modifiers sealed))
 (declare (dylan-results result))
  (let ((return-code (dylan-select message
        $wm-copydata =>
          (let ((data (make <lpcopydatastruct> :address lparam))) (declare (dylan-type data <lpcopydatastruct>)))
          (dylan-select data . dwdata-value
            $message-id =>
              (let ((cwp (pointer-cast <lpcwpstruct> (lpdata-value data)))) (declare (dylan-type cwp <lpcwpstruct>)))
              (let ((message (make <window-message>
                       :handle (hwnd-value cwp)
                       :id (message-value cwp)
                       :wparam (wparam-value cwp)
                       :lparam (lparam-value cwp)))))
              (funcall ; format-out("Message received: %=:\n  id:%= w:%= l:%=\n",
              ;              message.message-handle.pointer-address,
              ;             message.message-id,
              ;             message.message-wParam,
              ;             message.message-lParam);
              *hook-callback* message)
              (setf *last-message* message)
              $true
            $description-id =>
              (let ((message *last-message*)))
              (cond (message
                (let ((text (pointer-cast <c-string> (lpdata-value data)))))
                (setf (message-description message) (as <byte-string> text))))
            otherwise =>
              (format-out "Unexpected data: %=
" (dwdata-value data)))
        $wm-destroy =>
          (postquitmessage 0)
          0
        otherwise =>
          nil))) (declare (dylan-type return-code (false-or <integer>))))
  (or return-code
    (defwindowproc handle message wparam lparam)))

(define-callback wndproc :: <wndproc> = hook-window-callback)


(defun install-windows-hooks
    ((module <hmodule>) thread (callback <function>)) (declare (dylan-results))
  (uninstall-windows-hooks)
  (setf *hook* (setwindowshookex $wh-callwndproc hook-proc module thread))
  (cond ((null-handle? *hook*)
    (let ((error (getlasterror))))
    (unless (eq error $no-error)
      (cerror "Try to continue anyway"
             "SetWindowsHookEx error %d: %s"
             error (win32-error-message error)))))
  (setf *hook-callback* callback))

(defun uninstall-windows-hooks
    () (declare (dylan-results (okay? <boolean>)))
  (cond (*hook*
    (unhookwindowshookex *hook*)
    (setf *hook* nil))
  (t
    t)))
