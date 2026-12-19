;;; Module:       duim-sheets-internals
;;; Synopsis:     DUIM sheets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Carets

(define-protocol <<caret-protocol>>
  function (make-caret
    port :: <abstract-port> sheet :: <abstract-sheet> &key x y width height)
 (=> caret :: <caret>)
  getter (caret-sheet
    caret :: <caret>) (=> sheet :: (false-or <abstract-sheet>))
  function (caret-position
    caret :: <caret>) (=> x :: <integer> y :: <integer>)
  function (set-caret-position
    caret :: <caret> x :: <integer> y :: <integer> &key fast?) (=>)
  function (do-set-caret-position
    caret :: <caret> x :: <integer> y :: <integer>) (=>)
  function (caret-size
    caret :: <caret>) (=> width :: <integer> height :: <integer>)
  function (set-caret-size
    caret :: <caret> width :: <integer> height :: <integer>) (=>)
  function (do-set-caret-size
    caret :: <caret> width :: <integer> height :: <integer>) (=>)
  getter (caret-visible?
    caret :: <caret>) (=> visible? :: <boolean>)
  setter (caret-visible?-setter
    visible? caret :: <caret> &key tooltip?) (=> visible?)
  function (do-show-caret
    caret :: <caret> &key tooltip?) (=>)
  function (do-hide-caret
    caret :: <caret> &key tooltip?) (=>))


(defclass <basic-caret> (<caret>) ((dylan-slot
  sealed slot port :: false-or (<port>) = nil ,
    :init-keyword :port ,
    :setter %port-setter) (dylan-slot
  sealed slot caret-sheet :: false-or (<sheet>) = nil ,
    :init-keyword :sheet) (dylan-slot
  sealed slot %x-position :: <integer> = 0 ,
    :init-keyword :x) (dylan-slot
  sealed slot %y-position :: <integer> = 0 ,
    :init-keyword :y) (dylan-slot
  sealed slot %width :: <integer> = 0 ,
    :init-keyword :width) (dylan-slot
  sealed slot %height :: <integer> = 0 ,
    :init-keyword :height) (dylan-slot
  ; Incremented when we hide the caret, 0 => visible
  sealed slot %hide-count :: <integer> = 0)) (declare (dylan-modifiers open abstract primary)))

(defmethod display
    ((caret <basic-caret>)) (declare (dylan-results (display (false-or <display>))))
  (let ((sheet (caret-sheet caret))))
  (and sheet (display sheet)))


; Returns X and Y in the coordinate system of the caret's sheet
(defmethod caret-position
    ((caret <basic-caret>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (x <integer>) (y <integer>)))
  (values (%x-position caret) (%y-position caret)))

(defmethod set-caret-position
    ((caret <basic-caret>) (x <integer>) (y <integer>)
     &key (fast? nil)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (unless (and (equal (%x-position caret) x)
          (equal (%y-position caret) y))
    (unless fast?                (funcall ; do no work if we're trying to be fast
      do-set-caret-position caret x y))
    (setf (%x-position caret) x)
    (setf (%y-position caret) y)))


; Returns X and Y in the coordinate system of the caret's sheet
(defmethod caret-size
    ((caret <basic-caret>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (width <integer>) (height <integer>)))
  (values (%width caret) (%height caret)))

(defmethod set-caret-size
    ((caret <basic-caret>) (width <integer>) (height <integer>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (unless (and (equal (%width caret) width)
          (equal (%height caret) height))
    (do-set-caret-size caret width height)
    (setf (%width caret) width)
    (setf (%height caret) height)))


(defmethod caret-visible?
    ((caret <basic-caret>)) (declare (dylan-modifiers sealed inline)) (declare (dylan-results (visible? <boolean>)))
  (equal (%hide-count caret) 0))

(defmethod caret-visible?-setter
    ((visible? <boolean>) (caret <basic-caret>) &key tooltip?) (declare (dylan-modifiers sealed))
 (declare (dylan-results (visible? <boolean>)))
  (cond (visible?
    (unless (equal (%hide-count caret) 0)        (funcall ; don't let it go negative
      dec! (%hide-count caret)))
    (do-show-caret caret :tooltip? tooltip?))
  (t
    (inc! (%hide-count caret))
    (do-hide-caret caret :tooltip? tooltip?)))
  visible?)


;/ Carets and sheets

(define-macro with-caret-position-saved
  (dylan-brace (with-caret-position-saved ? sheet:expression
      ? : body))
    => (dylan-brace (progn
           (let ((_caret (sheet-caret ? sheet))))
           (multiple-value-bind (_x _y) (and (caret? _caret) (caret-position _caret)))
           (block
             ? body
           (dylan-cleanup
             (when (caret? _caret)
               (set-caret-position _caret _x _y)))))))

(define-macro with-caret-hidden
  (dylan-brace (with-caret-hidden ? sheet:expression
      ? : body))
    => (dylan-brace (progn
           (let ((_caret (sheet-caret ? sheet))))
           (block
             (when (caret? _caret)
               (setf (caret-visible? _caret :tooltip? t) nil))
             ? body
           (dylan-cleanup
             (when (caret? _caret)
               (setf (caret-visible? _caret :tooltip? t) t)))))))
