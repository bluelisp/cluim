;;; Module:       duim-gadgets-internals
;;; Synopsis:     DUIM gadgets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Abstract scroller pane

; Scroller panes just serve to lay out all of the things that make up
; a scrollable pane -- the viewport, the pane being scrolled, and the
; viewport into the pane being scrolled.
(defclass <scroller>
    (<scrolling-gadget-mixin> <basic-gadget>) ((dylan-slot
  sealed slot scroller-sheet :: false-or (<scrolling-sheet-mixin>) = nil ,
    :setter %sheet-setter) (dylan-slot
  sealed slot scroller-gadget-supplies-scroll-bars? = nil)) (declare (dylan-modifiers open abstract)))

(defgeneric make-scrolling-layout
    ((framem <frame-manager>) (sheet (false-or <sheet>))
     &key scroller horizontal? vertical?
          border-type foreground background) (declare (dylan-modifiers open)))
 (=> layout :: <sheet>)

; Options can be any of the pane sizing options
(define-macro scrolling
  (dylan-brace (scrolling &rest ? options:expression
      ? contents:body))
    => (dylan-brace (progn
           (let ((_scrolled-sheet nil)))
           (let ((?= nil))) (equal scrolled-sheet (lambda (p) (setf _scrolled-sheet p)))
           (let ((_contents ?))) contents        (funcall ; contents is a single expression
           ignore ?= scrolled-sheet)
           (funcall ; Separate the "contents" from the "scrolled pane" so that folks
           ; can do things like wrap margins around the scrolled pane.
           ; "Contents" is the child of the scroller and serves to control
           ; layout, whereas "scrolled-sheet" is the sheet being controlled
           ; by the scroll bars.
           make <scroller>
                :contents _contents
                :scrolled-sheet _scrolled-sheet
                ? options))))


;/ Concrete scroller panes

(defclass <scroller-pane>
    (<scroller> <single-child-wrapping-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <frame-manager>) (class (eql <scroller>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <scroller-pane> nil))

(define-domain make sealed singleton (<scroller-pane>))
(define-domain initialize sealed <scroller-pane>)

(defconstant $vertical-scroll-bar-values (vector t :|both| :|vertical| :|dynamic|))
(defconstant $horizontal-scroll-bar-values (vector t :|both| :|horizontal| :|dynamic|))

; We could use a toolkit scrolling window, but that's actually a lot harder
; and we give up flexibility, too.  This mimics the look and feel properly
; anyway, so it's no big deal.
(defmethod initialize
    ((scroller <scroller-pane>)
     &key contents scrolled-sheet :frame-manager framem
          child-width child-height :border-type (borders :|sunken|)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (next-method)
  (let ((scroll-bars (gadget-scroll-bars scroller))))
  (let ((scrolled-sheet (or scrolled-sheet contents))))
  (let ((gadget-scroller? (and (instance? scrolled-sheet <gadget>)
      (gadget-supplies-scroll-bars?
          framem scrolled-sheet :scroll-bars scroll-bars)))))
  (cond (gadget-scroller?
    (add-child scroller contents)
    (setf (scroller-gadget-supplies-scroll-bars? scroller) t))
  (t
    (check-type scroll-bars <scroll-bar-type>)
    (let ((foreground (default-foreground scroller))))
    (let ((background (default-background scroller))))
    (let ((horizontal? (member? scroll-bars $horizontal-scroll-bar-values))))
    (let ((vertical? (member? scroll-bars $vertical-scroll-bar-values))))
    ; 'contents' will be the sheet that gets put into the layout with
    ; scroll bars etc, and 'scrolled-sheet' is the sheet that the scroll
    ; bars are attached to.
    (multiple-value-bind (contents scrolled-sheet) (cond ((instance? scrolled-sheet <scrolling-sheet-mixin>)
          (values contents scrolled-sheet))
        (t
          (let ((viewport (make-sheet-viewport scrolled-sheet
                                  :width child-width
                                  :height child-height))))
          (funcall ; The children of the scroller pane are the contents, which may
          ; be a "superset" of the pane we are actually scrolling.
          values (cond ((eq contents scrolled-sheet) viewport) (t contents))
                 viewport))))
    (let ((layout (make-scrolling-layout
          framem contents
           :scroller scroller
           :horizontal? horizontal? :vertical? vertical?
           :border-type borders
           :foreground foreground :background background))))
    (setf (%sheet scroller) scrolled-sheet)
    (add-child scroller layout)))
  (initialize-scrolling scroller scrolled-sheet))

(defgeneric initialize-scrolling
    ((scroller <scroller>) (scrolled-sheet (false-or <abstract-sheet>))) (declare (dylan-modifiers open))) (=>)

(defmethod initialize-scrolling
    ((scroller <scroller>) (scrolled-sheet (false-or <sheet>))) (declare (dylan-results))
  nil)

(defun make-sheet-viewport
    ((sheet (false-or <sheet>)) &key width height)
 (declare (dylan-results (viewport <viewport>)))
  (let ((viewport (make <viewport> :width width :height height))))
  ; Splice the viewport between the pane we are scrolling and its parent
  (when sheet
    (let ((parent (sheet-parent sheet))))
    (when parent
      (replace-child parent sheet viewport))
    (add-child viewport sheet))
  viewport)

(defmethod make-scrolling-layout
    ((framem <frame-manager>) (sheet (false-or <sheet>))
     &key scroller
          (horizontal? t) (vertical? t)
          :border-type (borders :|sunken|) foreground background)
 (declare (dylan-results (layout <sheet>)))
  (with-frame-manager framem
    (let ((vertical-bar (and vertical? (make <scroll-bar>
                         :orientation :|vertical|
                         :id :|vertical|
                         :client scroller
                         :background background
                         :foreground foreground)))))
    (let ((horizontal-bar (and horizontal? (make <scroll-bar>
                           :orientation :|horizontal|
                           :id :|horizontal|
                           :client scroller
                           :background background
                           :foreground foreground)))))
    (setf (sheet-horizontal-scroll-bar sheet) horizontal-bar)
    (setf (sheet-vertical-scroll-bar sheet) vertical-bar)
    (let ((layout (dylan-case
          (and horizontal? vertical?) =>
            (make <table-layout>
                 :contents (vector (vector sheet vertical-bar)
                                  (vector horizontal-bar nil)))
          vertical? =>
            (make <row-layout>
                 :children (vector sheet vertical-bar))
          horizontal? =>
            (make <column-layout>
                 :children (vector sheet horizontal-bar))
          otherwise =>
            sheet))))
    (cond (borders
      (with-border :type borders layout))
    (t
      layout))))
