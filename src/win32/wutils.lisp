;;; Module:    win32-duim
;;; Synopsis:  Win32 back-end utilities
;;; Author:    David Gray, Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Some useful constants

;---*** Can we get these from somewhere?
(defconstant $false 0 (declare (dylan-type $false <integer>)))
(defconstant $true 1 (declare (dylan-type $true <integer>)))
(defconstant $no_error 0 (declare (dylan-type $no_error <integer>)))

;--- We can't use <WPARAM> because it is a C type, and we use <object>
;--- rather than something more specific to speed up dispatch.
(defconstant <wparam-type> <object>)
(defconstant <lparam-type> <object>)
(defconstant <lresult-type> <object>)
(defconstant <message-type> <signed-long>)
(defconstant <options-type> <object>)

(defconstant $null-haccel (null-pointer <haccel>))

(defconstant $empty-c-string (make <c-string> :size 0))

;--- Kludge to prevent recursion during various operations
(defparameter *port-did-it?* nil (declare (dylan-modifiers thread)) (declare (dylan-type *port-did-it?* <boolean>)))


;/---*** Hacked version of size-of to avoid inlining

(defun safe-size-of (value) (declare (dylan-results (size <integer>)))
  (size-of value))


;/ Error handling

; Many Windows functions return #f, 0 or a NULL pointer in case of failure;
; the following function can be used to check the returned value and
; signal an error in case of failure.
(defmethod check-result
    ((name <string>) (handle <c-pointer>)) (declare (dylan-results (value <c-pointer>)))
  (when (null-pointer? handle)
    (report-error name))
  handle)

(defmethod check-result
    ((name <string>) (integer (type-union <integer> <machine-word>)))
 (declare (dylan-results (value (type-union <integer> <machine-word>))))
  (when (zero? integer)
    (report-error name))
  integer)

(defmethod check-result
    ((name <string>) (ok? <boolean>)) (declare (dylan-results (value <boolean>)))
  (unless ok?
    (report-error name))
  ok?)

(defun report-error
    ((name <string>) &key error) (declare (dylan-results))
  (let ((error (or error (getlasterror)))))
  (unless (equal error $no_error)
    (cerror "Try to continue anyway"
           "%s error %d: %s"
           name error (win32-error-message error))))

(defun ensure-no-error ((name <string>)) (declare (dylan-results))
  (let ((error (getlasterror))))
  (unless (equal error $no_error)
    (report-error name :error error)))

(defun ensure-no-dialog-error ((name <string>)) (declare (dylan-results))
  (let ((error (commdlgextendederror))))
  (unless (equal error $no_error)
    (report-error name :error error)))

(defun not-yet-implemented
    ((format-message <string>) &rest format-args)
  (apply error
        (concatenate format-message " not yet implemented!")
        format-args))

; A simpler debug message since the console debugger is too slow!
(defun windows-debug-message
    ((format-string <string>) &rest format-arguments) (declare (dylan-results))
  (let ((message (block
        (apply format-to-string format-string format-arguments)
      (dylan-exception error :: <error>
        (block
          (format-to-string "*** debug-message crashed: %s" error)
        (dylan-exception error :: <error>
          "*** debug-message crashed")))))))
  (outputdebugstring (concatenate message "
")))


;/ Win32 metrics

(defclass <win32-metrics> (<object>) ((dylan-slot
  sealed slot win32-pixels-per-inch :: <integer> = 100 ,
    :init-keyword :pixels-per-inch) (dylan-slot
  sealed constant slot win32-dialog-x-units :: <integer> ,
    :required-init-keyword :x-units) (dylan-slot
  sealed constant slot win32-dialog-y-units :: <integer> ,
    :required-init-keyword :y-units) (dylan-slot
  sealed constant slot win32-mouse-buttons :: <integer> ,
    :required-init-keyword :mouse-buttons)))

(defmethod make-win32-metrics () (declare (dylan-results (metrics <win32-metrics>)))
  (let ((base-units (getdialogbaseunits))))
  (make <win32-metrics>
       :x-units (loword base-units)
       :y-units (hiword base-units)
       :mouse-buttons (getsystemmetrics $sm-cmousebuttons)))


;/ Window size functions (should be in win32-user?)

; Note that the return values are in _screen_ coordinates
(defmethod get-window-edges
    ((handle <hwnd>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (left <integer>) (top <integer>)
     (right <integer>) (bottom <integer>)))
  (with-stack-structure rect :: <lprect>
    (getwindowrect handle rect)
    (let ((left (left-value rect))))
    (let ((top (top-value rect))))
    (let ((right (right-value rect))))
    (let ((bottom (bottom-value rect))))
    (values left top right bottom)))

(defmethod get-window-size
    ((handle <hwnd>))
 (declare (dylan-results (width <integer>) (height <integer>)))
  (multiple-value-bind (left top right bottom) (get-window-edges handle))
  (values (- right left) (- bottom top)))

(defmethod get-client-edges
    ((handle <hwnd>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (left <integer>) (top <integer>)
     (right <integer>) (bottom <integer>)))
  (with-stack-structure rect :: <lprect>
    (getclientrect handle rect)
    (let ((left (left-value rect))))
    (let ((top (top-value rect))))
    (let ((right (right-value rect))))
    (let ((bottom (bottom-value rect))))
    (values left top right bottom)))

(defmethod get-client-size
    ((handle <hwnd>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (width <integer>) (height <integer>)))
  (multiple-value-bind (left top right bottom) (get-client-edges handle))
  (values (- right left) (- bottom top)))


#|
define sealed method map-dialog-rectangle
    (handle :: <HWND>,
     x :: <integer>, y :: <integer>, width :: <integer>, height :: <integer>)
 => (x :: <integer>, y :: <integer>, width :: <integer>, height :: <integer>)
  with-stack-structure (rect :: <LPRECT>)
    rect.left-value   := x;
    rect.top-value    := y;
    rect.right-value  := x + width;
    rect.bottom-value := y + height;
    MapDialogRect(handle, rect);
    let x      = rect.left-value;
    let y      = rect.top-value;
    let width  = rect.right-value  - rect.left-value;
    let height = rect.bottom-value - rect.top-value;
    values(x, y, width, height)
  end
end method map-dialog-rectangle;
|#


/// "Atomic" redisplay

//---*** Maybe move this to win32-user?
(define-macro with-delayed-drawing
  (dylan-brace (with-delayed-drawing ? handle:name
      ? body:body))
 => (dylan-brace (block
        (sendmessage ? handle $wm-setredraw $false 0)
        ? body
      (dylan-cleanup
        (sendmessage ? handle $wm-setredraw $true 0)
        (invalidaterect ? handle $null-rect nil)))))


;/ String conversion utilities

; The rules for handling newlines:
;      \r\n => \r\n
;      \n   => \r\n
;      \r   => \r
(defmethod convert-to-windows-newlines
    ((string <byte-string>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (new-string <byte-string>)))
  (let ((n-newlines (count (curry == #\Newline) string))))
  (cond ((equal n-newlines 0)
    string)
  (t
    (let ((length (size string))) (declare (dylan-type length <integer>)))
    (let ((result (make <byte-string> :size (+ length n-newlines)))) (declare (dylan-type result <byte-string>)))
    (without-bounds-checks
      (let ((j 0)) (declare (dylan-type j <integer>)))           ; index into 'result'
      (loop for i :: <integer> from 0 below length do
        (let ((ch (aref string i))))
        (dylan-case
          (eq ch #\Newline) =>
            (setf (aref result (+ j 0)) #\Return)
            (setf (aref result (+ j 1)) #\Newline)
            (inc! j 2)
          (eq ch #\Return) =>
            (let ((next (and (< i (- length 1)) (aref string (+ i 1))))))
            (cond ((eq next #\Newline)
              (setf (aref result (+ j 0)) #\Return)
              (setf (aref result (+ j 1)) #\Newline)
              (inc! i 1)               (funcall ; skip both '\r' and '\n'
              inc! j 2))
            (t
              (setf (aref result (+ j 0)) #\Return)
              (inc! j 1)))
          otherwise =>
            (setf (aref result j) ch)
            (inc! j 1))))
    result)))

; The rules for handling newlines:
;      \r\n => \n
;      \n   => \n
;      \r   => [gone]
; This is equivalent to just dropping \r when we see it.
(defmethod convert-from-windows-newlines
    ((string <byte-string>))
 (declare (dylan-results (new-string <byte-string>)))
  (let ((n-returns (count (curry == #\Return) string))))
  (cond ((equal n-returns 0)
    string)
  (t
    (let ((length (size string))) (declare (dylan-type length <integer>)))
    (let ((result (make <byte-string> :size (- length n-returns)))) (declare (dylan-type result <byte-string>)))
    (without-bounds-checks
      (let ((j 0)) (declare (dylan-type j <integer>)))           ; index into 'result'
      (loop for i :: <integer> from 0 below length do
        (let ((ch (aref string i))))
        (unless (eq ch #\Return)
          (setf (aref result j) ch)
          (inc! j 1))))
    result)))
