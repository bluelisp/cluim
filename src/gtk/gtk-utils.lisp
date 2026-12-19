;;; Module:       gtk-duim
;;; Synopsis:     GTK back-end utilities
;;; Author:       Andy Armstrong, Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Sealing

(defclass <sealed-constructor-mixin> (<object>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed subclass (<sealed-constructor-mixin>))
(define-domain initialize sealed <sealed-constructor-mixin>)


;/ Error handling

(defun not-yet-implemented
    ((format-message <string>) &rest format-args)
  (apply error
        (concatenate format-message " not yet implemented!")
        format-args))

(defun ignoring
    ((format-message <string>) &rest format-args)
  (apply duim-debug-message
        (concatenate "Ignoring " format-message)
        format-args))

; define constant *gtk-debug* = #f;
(defparameter *gtk-debug* t)

(defun gtk-debug (&rest args) (declare (dylan-modifiers inline-only))
  (and *gtk-debug* (apply duim-debug-message args)))


;/ String conversion utilities

; We're running on Unix where the newline convention is '\n'
(defmethod convert-to-native-newlines
    ((string <byte-string>)) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (new-string <byte-string>)))
  string)

(defmethod convert-from-native-newlines
    ((string <byte-string>))
 (declare (dylan-results (new-string <byte-string>)))
  string)
