;;; Module:    win32-duim
;;; Synopsis:  Win32 frame manager implementation
;;; Author:    David Gray, Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Win32 frame management

(defclass <win32-frame-manager> (<basic-frame-manager>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<win32-frame-manager>))
(define-domain initialize sealed <win32-frame-manager>)

(defmethod make-frame-manager
    ((_port <win32-port>)
     &key palette (class <win32-frame-manager>) &allow-other-keys) (declare (dylan-modifiers sealed))
 (declare (dylan-results (framem <frame-manager>)))
  (make class :port _port :palette palette))


(defmethod frame-manager-do-frames
    ((function <function>) (framem <win32-frame-manager>)
     &key (z-order <z-order> nil)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (cond (z-order
    ; First, collect the windows that are associated with DUIM frames.
    ; We collect them before calling the function, since it may alter the
    ; Z ordering or the set of windows.
    (let ((frames (make <stretchy-vector>))) (declare (dylan-type frames <stretchy-object-vector>)))
    (loop for handle :: <hwnd> = gettopwindow ($null-hwnd)
           then getnextwindow (handle , $gw-hwndnext) ,
         :until null-handle? (handle) do
      (let ((sheet (handle-sheet handle))))
      (let ((frame (and sheet (sheet-frame sheet)))))
      (when (and frame (not (eq (frame-state frame) :|destroyed|)))
        (add! frames frame)))
    ; Now put the frames into the desired order
    (when (eq z-order :|bottom-up|)
      (setf frames (reverse! frames)))
    (do function frames))
  (t
    (let ((frames (copy-sequence (frame-manager-frames framem)))))
    (do function frames))))


(defmethod note-frame-title-changed
    ((framem <win32-frame-manager>) (frame <frame>)) (declare (dylan-results))
  ; Update the title in the top-level window
  (let ((top-sheet (top-level-sheet frame))))
  (when top-sheet
    (let ((mirror (sheet-direct-mirror top-sheet))))
    (when mirror
      (setwindowtext (window-handle mirror) (or (frame-title frame) "")))))


(defmethod note-frame-icon-changed
    ((framem <win32-frame-manager>) (frame <frame>)) (declare (dylan-results))
  ; Update the icon in the top-level window
  (let ((top-sheet (top-level-sheet frame))))
  (when top-sheet
    (let ((mirror (sheet-direct-mirror top-sheet))))
    (when mirror
      (update-mirror-icon mirror (frame-icon frame)))))

(defmethod update-mirror-icon
    ((mirror <top-level-mirror>) (icon (false-or <image>))) (declare (dylan-results))
  (let ((hicon (dylan-select icon by instance?
                <win32-icon> => (image-handle icon)
                (singleton nil) => (null-pointer <hicon>)
                otherwise => nil))))
  (when hicon
    (let ((handle (window-handle mirror))))
    (sendmessage handle $wm-seticon $icon-small (pointer-address hicon))
    (sendmessage handle $wm-seticon $icon-big (pointer-address hicon))))


;--- We try hard to obey Windows guidelines so that DUIM frames don't
;--- piggishly pop up in front of everything else, but Windows rewards
;--- us by putting them behind everything.  So we have to resort to this.
(defmethod note-frame-mapped
    ((framem <win32-frame-manager>) (frame <basic-frame>)) (declare (dylan-results))
  (next-method)
  (raise-frame frame))


(defmethod do-frame-occluded?
    ((framem <win32-frame-manager>) (frame <basic-frame>))
 (declare (dylan-results (occluded? <boolean>)))
  (let ((sheet (top-level-sheet frame))))
  (let ((handle (and sheet (window-handle sheet)))))
  (not (equal ; If it's not attached, just pretend it's occluded
  ; If we're not the foreground window, assume we're occluded
  ;--- It would be better to use GetNextWindow to loop over all of
  ;--- the windows higher in the Z-order, and return #t only if
  ;--- there is a window whose GetWindowRect overlaps our own...
  handle (getforegroundwindow))))


(defmethod note-frame-enabled
    ((framem <win32-frame-manager>) (frame <basic-frame>)) (declare (dylan-results))
  (let ((sheet (top-level-sheet frame))))
  (let ((handle (and sheet (window-handle sheet)))))
  (and (and ; Check IsWindowEnabled first to avoid circularity that arises
  ; from handling the ensuing $WM-ENABLE message
  handle (not (iswindowenabled handle))) (enablewindow handle t)))

(defmethod note-frame-disabled
    ((framem <win32-frame-manager>) (frame <basic-frame>)) (declare (dylan-results))
  (let ((sheet (top-level-sheet frame))))
  (let ((handle (and sheet (window-handle sheet)))))
  (and (and ; Check IsWindowEnabled first to avoid circularity that arises
  ; from handling the ensuing $WM-ENABLE message
  handle (iswindowenabled handle)) (enablewindow handle nil)))


(defmethod note-frame-iconified
    ((framem <win32-frame-manager>) (frame <simple-frame>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)                                ; update the frame's state
  (let ((sheet (top-level-sheet frame))))
  (let ((mirror (and sheet (sheet-direct-mirror sheet)))))
  (when mirror
    (let ((handle (window-handle mirror))) (declare (dylan-type handle <hwnd>)))
    (showwindow handle $sw-minimize)            ; no status code for this
  ))

(defmethod note-frame-deiconified
    ((framem <win32-frame-manager>) (frame <simple-frame>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)                                ; update the frame's state
  (let ((sheet (top-level-sheet frame))))
  (let ((mirror (and sheet (sheet-direct-mirror sheet)))))
  (when mirror
    (let ((handle (window-handle mirror))) (declare (dylan-type handle <hwnd>)))
    (showwindow handle $sw-restore)             ; no status code for this
  ))


(defmethod note-frame-maximized
    ((framem <win32-frame-manager>) (frame <simple-frame>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)                                ; update the frame's state
  (let ((sheet (top-level-sheet frame))))
  (let ((mirror (and sheet (sheet-direct-mirror sheet)))))
  (when mirror
    (let ((handle (window-handle mirror))) (declare (dylan-type handle <hwnd>)))
    (showwindow handle $sw-maximize)            ; no status code for this
  ))

(defmethod note-frame-unmaximized
    ((framem <win32-frame-manager>) (frame <simple-frame>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)                                ; update the frame's state
  (let ((sheet (top-level-sheet frame))))
  (let ((mirror (and sheet (sheet-direct-mirror sheet)))))
  (when mirror
    (let ((handle (window-handle mirror))) (declare (dylan-type handle <hwnd>)))
    (showwindow handle $sw-restore)             ; no status code for this
  ))
