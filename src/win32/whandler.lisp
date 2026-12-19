;;; Module:    Win32-duim
;;; Synopsis:  Display unhandled error conditions in a pop-up message window.
;;; Author:    David N. Gray, Jason Trenouth
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ WIN32-LAST-HANDLER.  Really should have some more duimish thing...

(defmethod win32-duim-last-handler ((condition <serious-condition>) (next-handler <function>))
 (declare (dylan-results))
  (let ((condition-string (safe-condition-to-string condition))) (declare (dylan-type condition-string <string>)))
  (outputdebugstring condition-string)
  (outputdebugstring "
")
  (let ((message
    (format-to-string (concatenate 'string "Unhandled Dylan error:

"
                     "%s

"
                     "Do you want to quit?

"
                     "Press YES to quit, NO to ignore or CANCEL to debug.")
                     condition-string))) (declare (dylan-type message <string>)))

  ; Use the executable file name as the window title.  Unfortunately
  ; for OLE controls, this is a bit misleading, but have instituted
  ; no way to get at the OLE control's module-handle.
  (let ((buf-size $max-path)))
  (let ((szfullpath (make <lptstr> :size buf-size))) (declare (dylan-type szfullpath <lptstr>)))
  (let ((module-handle (application-instance-handle))) (declare (dylan-type module-handle <hmodule>)))
  (let ((path-length
    (getmodulefilename module-handle szfullpath buf-size))) (declare (dylan-type path-length <integer>)))
  (let ((button
    (messagebox $null-hwnd
               message #| message text |#
               (cond ((> path-length 0) szfullpath) (t "Dylan")) (funcall #| title |#
               logior $mb-yesnocancel   ; buttons
                      $mb-iconstop      ; icon
                      $mb-setforeground ; appear at front
                      $mb-taskmodal)     ; freeze all windows of application
                 ))) (declare (dylan-type button <integer>)))
  (destroy szfullpath)
  (dylan-select button
    $idyes => (exitprocess 0)
    $idno => (abort)
    $idcancel => (default-handler condition) ; Cut out the other handlers now and invoke the debugger immediately.
  ))

(defmethod safe-condition-to-string
    ((condition <condition>)) (declare (dylan-results (string <string>)))
  (block
    (block
      (format-to-string "%s" condition)
    (dylan-exception print-error :: <error>
      (format-to-string "%=
signalled while trying to print an instance of %="
                       print-error (object-class condition))))
  (dylan-exception error :: <error>
    "*** Crashed trying to print condition ***")))


;/ LAST-HANDLER

(define-last-handler <serious-condition> = win32-duim-last-handler)
