;;; Module:       gtk-duim
;;; Synopsis:     GTK basic clipboard implementation
;;; Author:       Andy Armstrong, Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ GTK clipboard handling

(defclass <gtk-clipboard> (<clipboard>) ((dylan-slot
  sealed slot clipboard-sheet :: <sheet> ,
    :required-init-keyword :sheet) (dylan-slot
  sealed slot clipboard-cleared? :: <boolean> = nil) (dylan-slot
  sealed slot clipboard-gtk-clipboard :: <gtkclipboard> ,
    :required-init-keyword :clipboard)))

(defparameter *clipboard* nil (declare (dylan-type *clipboard* (false-or <gtk-clipboard>))))

(defmethod open-clipboard
    ((port <gtk-port>) (sheet <sheet>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (clipboard (false-or <gtk-clipboard>))))
  (let ((top-sheet (top-level-sheet sheet))))
  (when top-sheet
    (let ((clipboard *clipboard*)))
    (cond (clipboard
      (setf (clipboard-sheet clipboard) top-sheet)
      clipboard)
    (t
      (setf *clipboard* (make <gtk-clipboard>
                          :sheet top-sheet
                          :clipboard (gtk-clipboard-get (gdk-atom-intern "CLIPBOARD" nil))))))))

; Not needed in Gtk+
(defmethod close-clipboard
    ((port <gtk-port>) (clipboard <gtk-clipboard>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (setf (clipboard-cleared? clipboard) nil))

(defmethod clipboard-owner
    ((clipboard <gtk-clipboard>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (owner (false-or <sheet>))))
  ;---*** GET THE OWNER, e.g. GetClipboardOwner
  #|
  let mirror = window-mirror(owner);
  mirror & mirror-sheet(mirror)
  |#
)

(defmethod add-clipboard-data-as
    ((type (subclass <string>)) (clipboard <gtk-clipboard>) (data <string>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (success? <boolean>)))
  (let ((buffer (string-to-clipboard-buffer data))))
  (when buffer
    (maybe-clear-clipboard clipboard)
    (gtk-clipboard-set-text (clipboard-gtk-clipboard *clipboard*) data (size data))
    (duim-debug-message "Set clipboard to '%s'" data)
    t))

(defmethod maybe-clear-clipboard
    ((clipboard <gtk-clipboard>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (unless (clipboard-cleared? clipboard)
    (clear-clipboard clipboard)))

(defmethod clear-clipboard
    ((clipboard <gtk-clipboard>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (gtk-clipboard-clear (clipboard-gtk-clipboard *clipboard*))
  (setf (clipboard-cleared? clipboard) t))

(defmethod clipboard-data-available?
    ((class (subclass <string>)) (clipboard <gtk-clipboard>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (available? <boolean>)))
  (ignore class)
  (clipboard-format-available? clipboard :|text|))

(defmethod get-clipboard-data-as
    ((class (subclass <string>)) (clipboard <gtk-clipboard>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (string (false-or <string>))))
  (ignore class)
  (when (clipboard-format-available? clipboard :|text|)
    (let ((buffer (gtk-clipboard-wait-for-text (clipboard-gtk-clipboard *clipboard*)))))
    (clipboard-buffer-to-string buffer)))


;/ Raw clipboard handling

; _Not_ sealed, so that users can extend it
(defmethod clipboard-format-available?
    ((clipboard <gtk-clipboard>) format)
 (declare (dylan-results (available? <boolean>)))
  (gtk-clipboard-wait-is-text-available (clipboard-gtk-clipboard *clipboard*)))

(define-macro with-clipboard-lock
  (dylan-brace (with-clipboard-lock ? (equal buffer:name ?) buffer-handle:expression ? body:body))
    => (dylan-brace (progn
           (with-gdk-lock
             (let ((? nil))) buffer :: (equal <string> ?) buffer-handle
             ? body))))

(defun string-to-clipboard-buffer
    ((string <string>)) (declare (dylan-results (handle <string>)))
  (convert-to-native-newlines string))

(defun clipboard-buffer-to-string
    ((handle <string>)) (declare (dylan-results (string <byte-string>)))
  (with-clipboard-lock (equal buffer handle)
    (let ((string-size (size buffer))))
    (let ((string (make <byte-string> :size string-size))))
    (without-bounds-checks
      (loop for i from 0 below string-size do
        (setf (aref string i) (aref buffer i))))
    (convert-from-native-newlines string)))
