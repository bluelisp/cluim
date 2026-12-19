;;; Module:       gtk-duim
;;; Synopsis:     GTK frame manager implementation
;;; Author:       Andy Armstrong, Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ GTK frame management

(defclass <gtk-frame-manager> (<basic-frame-manager>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<gtk-frame-manager>))
(define-domain initialize sealed <gtk-frame-manager>)

(defmethod make-frame-manager
    ((_port <gtk-port>)
     &key palette (class <gtk-frame-manager>) &allow-other-keys) (declare (dylan-modifiers sealed))
 (declare (dylan-results (framem <frame-manager>)))
  (make class :port _port :palette palette))


(defmethod note-frame-title-changed
    ((framem <gtk-frame-manager>) (frame <frame>)) (declare (dylan-results))
  ; Update the title in the top-level window
  (let ((sheet (top-level-sheet frame))))
  (let ((mirror (and sheet (sheet-direct-mirror sheet)))))
  (when mirror
    (let ((widget (mirror-widget mirror))))
    (let ((title (or (frame-title frame) ""))))
    (with-c-string (equal c-string title)
      (with-gdk-lock
        (gtk-window-set-title widget c-string)))))


(defmethod note-frame-icon-changed
    ((framem <gtk-frame-manager>) (frame <frame>)) (declare (dylan-results))
  ; Update the icon in the top-level window
  (let ((sheet (top-level-sheet frame))))
  (let ((mirror (and sheet (sheet-direct-mirror sheet)))))
  (when mirror
    (update-mirror-icon mirror (frame-icon frame))))

(defmethod update-mirror-icon
    ((mirror <top-level-mirror>) (icon (false-or <image>))) (declare (dylan-results))
  (ignoring "update-mirror-icon"))


(defmethod do-frame-occluded?
    ((framem <gtk-frame-manager>) (frame <basic-frame>))
 (declare (dylan-results (occluded? <boolean>)))
  (ignoring "do-frame-occluded?")
  nil)


(defmethod note-frame-enabled
    ((framem <gtk-frame-manager>) (frame <basic-frame>)) (declare (dylan-results))
  (ignoring "note-frame-enabled"))

(defmethod note-frame-disabled
    ((framem <gtk-frame-manager>) (frame <basic-frame>)) (declare (dylan-results))
  (ignoring "note-frame-disabled"))


(defmethod note-frame-iconified
    ((framem <gtk-frame-manager>) (frame <simple-frame>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)                                ; update the frame's state
  (let ((sheet (top-level-sheet frame))))
  (let ((mirror (and sheet (sheet-direct-mirror sheet)))))
  (when mirror
    (ignoring "note-frame-iconified")))

(defmethod note-frame-deiconified
    ((framem <gtk-frame-manager>) (frame <simple-frame>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)                                ; update the frame's state
  (let ((sheet (top-level-sheet frame))))
  (let ((mirror (and sheet (sheet-direct-mirror sheet)))))
  (when mirror
    (ignoring "note-frame-deiconified")))
