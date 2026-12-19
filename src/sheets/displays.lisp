;;; Module:       duim-sheets-internals
;;; Synopsis:     DUIM sheets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Display

(defconstant <display-units> (one-of :|device| :|pixels| :|mm|))

(define-protocol <<display-protocol>>
  ; Making displays
  function (port-display-class _port :: <port>) (=> class)
  function (display-matches-characteristics?
    display :: <abstract-display> &key &allow-other-keys)
 (=> true? :: <boolean>)
  function (initialize-display
    port :: <abstract-port> display :: <abstract-display>) (=>)
  ; Display characteristics
  function (display-width
    display :: <abstract-display> &key units) (=> width)
  function (display-height
    display :: <abstract-display> &key units) (=> height)
  function (display-depth
    display :: <abstract-display>) (=> depth)
  getter (display-units
    display :: <abstract-display>) (=> units :: <display-units>)
  getter (display-orientation
    display :: <abstract-display>) (=> orientation)
  getter (display-mm-height
    display :: <abstract-display>) (=> number)
  setter (display-mm-height-setter
    height display :: <abstract-display>) (=> number)
  getter (display-mm-width
    display :: <abstract-display>) (=> number)
  setter (display-mm-width-setter
    width display :: <abstract-display>) (=> number)
  getter (display-pixel-width
    display :: <abstract-display>) (=> integer)
  setter (display-pixel-width-setter
    width display :: <abstract-display>) (=> integer)
  getter (display-pixel-height
    display :: <abstract-display>) (=> integer)
  setter (display-pixel-height-setter
    height display :: <abstract-display>) (=> integer)
  getter (display-pixels-per-point
    display :: <abstract-display>) (=> number)
  setter (display-pixels-per-point-setter
    pixels display :: <abstract-display>) (=> number)
  ; Attach top-level sheets to the display
  function (sheet-attached?
    sheet :: <abstract-sheet>) (=> attached? :: <boolean>)
  function (attach-sheet
    display :: <abstract-display> sheet :: <abstract-sheet>
     &rest pane-options &key frame-manager sheet-class &allow-other-keys)
    (=> top-sheet :: <abstract-sheet>)
  function (note-sheet-attached sheet :: <abstract-sheet>) (=>)
  function (do-note-sheet-attached sheet :: <abstract-sheet>) (=>)
  function (detach-sheet
    display :: <abstract-display> sheet :: <abstract-sheet>)
 (=> top-sheet :: (false-or <abstract-sheet>))
  function (note-sheet-detached sheet :: <abstract-sheet>) (=>)
  function (do-note-sheet-detached sheet :: <abstract-sheet>) (=>))


(defclass <basic-display>
    (<mirrored-sheet-mixin>
     <multiple-child-mixin>
     <basic-sheet>
     <display>) ((dylan-slot
  ;--- If we fix sheets to have a %display slot, we'll need this slot here
  ; slot %port :: false-or(<port>) = #f, ...
  sealed constant slot display-lock :: <simple-lock> = make (<simple-lock>)) (dylan-slot
  sealed slot display-orientation = :|default| ,
    :init-keyword :orientation) (dylan-slot
  sealed slot display-depth = 8) (dylan-slot
  sealed slot display-units :: <display-units> = :|device| ,
    :init-keyword :units) (dylan-slot
  sealed slot display-pixel-width = 1024) (dylan-slot
  sealed slot display-pixel-height = 768) (dylan-slot
  sealed slot display-mm-width = nil = 1024) (dylan-slot
  sealed slot display-mm-height = nil = 768) (dylan-slot
  sealed slot display-pixels-per-point = 1)) (declare (dylan-modifiers open abstract primary)))

(defclass <standard-display> (<basic-display>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<standard-display>))
(define-domain initialize sealed <standard-display>)

(defmethod make
    ((class (eql <display>)) &rest initargs &key) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (display <standard-display>)))
  (apply make <standard-display> initargs))

(defmethod initialize ((_display <display>) &key :port _port)
  (next-method)
  (add! (port-displays _port) _display)
  (initialize-display _port _display))

(defmethod display ((_display <basic-display>)) (declare (dylan-results (display <display>)))
  _display)


; Some ports might not have a mirror for the display, so provide a
; reasonable base device transform for the display
(defmethod sheet-device-transform
    ((_display <basic-display>)) (declare (dylan-results (transform <transform>)))
  $identity-transform)

(defmethod display-width
    ((_display <basic-display>) &key (units :|device|)) (declare (dylan-results width))
  (dylan-select units
    :|device| => (box-width (sheet-region _display))
    :|pixels| => (display-pixel-width _display)
    :|mm| => (display-mm-width _display)))

(defmethod display-height
    ((_display <basic-display>) &key (units :|device|)) (declare (dylan-results height))
  (dylan-select units
    :|device| => (box-height (sheet-region _display))
    :|pixels| => (display-pixel-height _display)
    :|mm| => (display-mm-height _display)))


;--- Maybe this should override 'sheet-state' instead?
(defmethod sheet-mapped?
    ((_display <basic-display>)) (declare (dylan-results (mapped? <boolean>)))
  t)

(defmethod sheet-mapped?-setter
    ((mapped? <boolean>) (_display <basic-display>) &key do-repaint? clear?)
 (declare (dylan-results (mapped? <boolean>)))
  (ignore do-repaint? clear?)
  (unless mapped?
    (error "Attempting to unmap the display %=!" _display))
  mapped?)


(defmethod sheet-layed-out?
    ((display <basic-display>)) (declare (dylan-results (layed-out? <boolean>)))
  t)

(defmethod sheet-layed-out?-setter
    ((layed-out? <boolean>) (display <basic-display>))
 (declare (dylan-results (layed-out? <boolean>)))
  layed-out?)


;/ Making displays

(define-macro with-display-locked
  (dylan-brace (with-display-locked ? object:expression ? : body))
    => (dylan-brace (progn
           (let ((_display (display ? object))))
           (with-lock (display-lock _display)
             ? body
           failure
             (error "Couldn't get display lock for %=" _display)))))

(defun do-displays ((function <function>) (_port <port>)) (declare (dylan-modifiers inline)) (declare (dylan-results))
  (dynamic-extent function)
  (do function (port-displays _port)))

(defmethod find-display
    (&key server-path :port _port
     (orientation :|default|) (units :|device|)) (declare (dylan-results (display <display>)))
  (block return
    (unless _port
      (setf _port (default-port :server-path server-path)))
    (local (local-method match-display (_display) (declare (dylan-results))
            (when (display-matches-characteristics?
                    _display :orientation orientation :units units)
              (return _display))))
    (dynamic-extent match-display)
    (do-displays match-display _port)
    (make (port-display-class _port)
         :port _port
         :orientation orientation :units units)))

(defmethod display-matches-characteristics?
    ((_display <display>) &key orientation units) (declare (dylan-results (true? <boolean>)))
  (ignore orientation units)
  t)


; Displays are always mirrored, so we don't need to propagate the
; region and transformation invalidations down the sheet hierarchy
(defmethod invalidate-cached-regions ((display <display>)) (declare (dylan-results))
  (invalidate-cached-region display))

(defmethod invalidate-cached-transforms ((display <display>)) (declare (dylan-results))
  (invalidate-cached-transform display))


(defmethod update-mirror-region
    ((_port <port>) (sheet <basic-display>) mirror) (declare (dylan-results))
  ; We don't currently ever ever change the region of a display...
  nil)

(defmethod update-mirror-transform
    ((_port <port>) (sheet <basic-display>) mirror) (declare (dylan-results))
  ; We don't currently ever ever change the transformation of a display...
  nil)


(defmethod port-display-class ((_port <port>)) (declare (dylan-results class))
  <standard-display>)


;/ Attaching sheets to displays

; Attach a sheet to a display, interposing a top-level sheet
(defmethod attach-sheet
    ((_display <display>) (sheet <sheet>)
     &rest pane-options
     &key :frame-manager framem sheet-class)
 (declare (dylan-results (top-sheet <sheet>)))
  (dynamic-extent pane-options)
  (assert framem
         "You need to supply a frame manager for the time being")
  (let ((top-sheet (with-frame-manager framem
        (with-keywords-removed (equal pane-options pane-options) (vector :sheet-class)
          (apply make-pane
                sheet-class
                :region (progn
                          (multiple-value-bind (width height) (box-size sheet))
                          (make-bounding-box 0 0 width height))
                :parent _display
                pane-options))))))
  (funcall ; Attaching the top-level pane given by the layout to the top-level
  ; sheet has the effect of attaching the whole tree to the display,
  ; which in turn mirrors the whole tree.
  add-child top-sheet sheet)
  top-sheet)

; Note that the sheet as been attached to the display
(defmethod note-sheet-attached ((sheet <sheet>)) (declare (dylan-results))
  (do-note-sheet-attached sheet))

(defmethod do-note-sheet-attached ((sheet <sheet>)) (declare (dylan-results))
  nil)


; Detach a sheet from its display
(defmethod detach-sheet
    ((_display <display>) (sheet <sheet>))
 (declare (dylan-results (top-sheet (false-or <sheet>))))
  (let ((top-sheet (top-level-sheet sheet))))
  (when top-sheet
    (assert (eq (sheet-parent top-sheet) _display)
           "The parent of the top-level sheet should be the display")
    (remove-child (sheet-parent top-sheet) top-sheet))
  top-sheet)

; Note that the sheet as been detached from the display
(defmethod note-sheet-detached ((sheet <sheet>)) (declare (dylan-results))
  (do-note-sheet-detached sheet))

(defmethod do-note-sheet-detached ((sheet <sheet>)) (declare (dylan-results))
  nil)


; Is the sheet attached to the display?
(defmethod sheet-attached?
    ((sheet <basic-sheet>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (mapped? <boolean>)))
  (and (funcall ; We can tell if it's attached by seeing if its port is set
  ; A slower way to do this is 'display?(parent) | sheet-attached?(parent)'
  port sheet) t))
