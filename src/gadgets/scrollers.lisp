;;; Module:       duim-gadgets-internals
;;; Synopsis:     DUIM gadgets
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(export '(scroller scroller-pane scroller-sheet scrolling gadget-scroll-bars
          scroller-gadget-supplies-scroll-bars-p gadget-supplies-scroll-bars-p
          make-scrolling-layout initialize-scrolling make-sheet-viewport sheet-scroller))

;/ Abstract scroller pane

; Scroller panes just serve to lay out all of the things that make up
; a scrollable pane -- the viewport, the pane being scrolled, and the
; viewport into the pane being scrolled.
; The layout contents and the sheet controlled by the bars need not be the
; same: a margin or other layout may wrap the sheet being scrolled.
(defclass scroller (gadget)
  ((scrolled-sheet :initform nil :reader scroller-sheet)
   (supplies-scroll-bars-p :initform nil :reader scroller-gadget-supplies-scroll-bars-p)
   (scroll-bars :initarg :scroll-bars :initform :both :reader gadget-scroll-bars))
  (:default-initargs :width nil :height nil :accepts-focus-p nil))

(defgeneric make-scrolling-layout
    (manager sheet &key scroller horizontal-p vertical-p border-type foreground background))

; Options can be any of the pane sizing options
(defmacro scrolling ((&rest options) &body contents)
  (let ((scrolled (gensym "SCROLLED-SHEET"))
        (layout (gensym "CONTENTS"))
        (marker (intern "SCROLLED-SHEET" *package*)))
    `(let ((,scrolled nil))
       (flet ((,marker (sheet) (setf ,scrolled sheet)))
         (declare (ignorable (function ,marker)))
         (let ((,layout (progn ,@contents))) ; contents is a single expression
           ; Separate the "contents" from the "scrolled pane" so that folks
           ; can do things like wrap margins around the scrolled pane.
           ; "Contents" is the child of the scroller and serves to control
           ; layout, whereas "scrolled-sheet" is the sheet being controlled
           ; by the scroll bars.
           (make-scroller-component 'scroller (current-frame-manager)
                                    :contents ,layout :scrolled-sheet ,scrolled ,@options))))))

;/ Concrete scroller panes

(defclass scroller-pane (scroller single-child-wrapping-pane) ())

(defmethod class-for-make-pane ((manager frame-manager) (class (eql 'scroller)) &key)
  (values 'scroller-pane nil))

(defun make-scroller-component (class manager &rest options)
  (if manager
      (apply #'make-pane class :frame-manager manager options)
      (apply #'make-instance (if (eq class 'scroller) 'scroller-pane class) options)))

(defgeneric gadget-supplies-scroll-bars-p (manager gadget &key scroll-bars))
(defmethod gadget-supplies-scroll-bars-p (manager (gadget gadget) &key scroll-bars)
  (declare (ignore manager scroll-bars))
  nil)

; We could use a toolkit scrolling window, but that's actually a lot harder
; and we give up flexibility, too.  This mimics the look and feel properly
; anyway, so it's no big deal.
(defmethod initialize-instance :after
    ((scroller scroller-pane) &key contents scrolled-sheet
     (frame-manager (current-frame-manager)) child-width child-height (border-type :sunken))
  (let* ((bars (gadget-scroll-bars scroller))
         (target (or scrolled-sheet contents)))
    (check-type bars (member nil t :none :horizontal :vertical :both :dynamic))
    (cond ((and (typep target 'gadget)
                (gadget-supplies-scroll-bars-p frame-manager target :scroll-bars bars))
           (when contents (add-child scroller contents))
           (setf (slot-value scroller 'supplies-scroll-bars-p) t))
          (t
           (unless (typep target 'scrolling-sheet-mixin)
             (let ((viewport (with-frame-manager (frame-manager)
                               (make-sheet-viewport target :width child-width :height child-height))))
               (when (eq contents target) (setf contents viewport))
               (setf target viewport)))
           ; Put the bars in the layout around CONTENTS, but attach them to
           ; TARGET, which can be nested inside that layout's contents.
           ; 'contents' will be the sheet that gets put into the layout with
           ; scroll bars etc, and 'scrolled-sheet' is the sheet that the scroll
           ; bars are attached to.
           ; The children of the scroller pane are the contents, which may
           ; be a "superset" of the pane we are actually scrolling.
           (setf (slot-value scroller 'scrolled-sheet) target)
           (add-child scroller
                      (make-scrolling-layout
                       frame-manager contents :scroller scroller
                       :horizontal-p (member bars '(t :both :horizontal :dynamic))
                       :vertical-p (member bars '(t :both :vertical :dynamic))
                       :border-type border-type
                       :foreground (default-foreground scroller)
                       :background (default-background scroller)))))
    (initialize-scrolling scroller target)))

(defgeneric initialize-scrolling (scroller scrolled-sheet))
(defmethod initialize-scrolling ((scroller scroller) scrolled-sheet)
  (declare (ignore scrolled-sheet))
  nil)

(defun make-sheet-viewport (sheet &key width height)
  (let ((viewport (apply #'make-scroller-component 'viewport (current-frame-manager)
                         :child nil (append (when width (list :width width))
                                            (when height (list :height height))))))
    ; Splice the viewport between the pane we are scrolling and its parent
    (when sheet
      (let ((parent (sheet-parent sheet)))
        (when parent (replace-child parent sheet viewport)))
      (add-child viewport sheet))
    viewport))

(defconstant +scroller-bar-thickness+ 18)

(defmethod make-scrolling-layout
    (manager (sheet sheet) &key scroller (horizontal-p t) (vertical-p t)
                           (border-type :sunken) foreground background)
  (with-frame-manager (manager)
    (let ((thickness +scroller-bar-thickness+))
      (flet ((make-bar (orientation)
               (apply #'make-scroller-component 'scroll-bar manager :orientation orientation
                      :id orientation :client scroller
                      :foreground foreground :background background
                      (if (eq orientation :vertical)
                          (list :width thickness :min-width thickness :max-width thickness
                                :height 120 :max-height +fill+)
                          (list :height thickness :min-height thickness :max-height thickness
                                :width 120 :max-width +fill+)))))
        (let* ((vertical-bar (and vertical-p (make-bar :vertical)))
               (horizontal-bar (and horizontal-p (make-bar :horizontal)))
               (target (if scroller (scroller-sheet scroller) sheet)))
          (when (typep target 'scrolling-sheet-mixin)
            (setf (sheet-horizontal-scroll-bar target) horizontal-bar
                  (sheet-vertical-scroll-bar target) vertical-bar))
          (let* ((body (if horizontal-bar
                           (make-instance 'column-layout :children (vector sheet horizontal-bar))
                           sheet))
                 (right (if (and vertical-bar horizontal-bar)
                            (let ((corner (make-instance 'null-pane :width thickness :height thickness
                                                         :min-height thickness :max-height thickness)))
                              (make-instance 'column-layout :children (vector vertical-bar corner)))
                            vertical-bar))
                 (layout (if right
                             (make-instance 'row-layout :children (vector body right))
                             body)))
            (if border-type
                (with-border (:type border-type) layout)
                layout)))))))

(defgeneric sheet-scroller (sheet))
(defmethod sheet-scroller ((sheet scrolling-sheet-mixin))
  (loop for parent = (sheet-parent sheet) then (sheet-parent parent)
        while parent
        when (and (typep parent 'scroller) (eq (scroller-sheet parent) sheet))
          return parent))

(defmethod update-dynamic-scroll-bars ((sheet scrolling-sheet-mixin))
  ; DUIM leaves the bars in the layout; dynamic only controls enablement.
  (let ((scroller (sheet-scroller sheet)))
    (when (and scroller (eq (gadget-scroll-bars scroller) :dynamic))
      (multiple-value-bind (left top right bottom) (sheet-scroll-range sheet)
        (multiple-value-bind (vleft vtop vright vbottom) (sheet-visible-range sheet)
          (flet ((update-bar (bar enabled)
                   (when (and bar (not (eql (gadget-enabled-p bar) enabled)))
                     (setf (gadget-enabled-p bar) enabled))))
            (update-bar (sheet-horizontal-scroll-bar sheet) (> (- right left) (- vright vleft)))
            (update-bar (sheet-vertical-scroll-bar sheet) (> (- bottom top) (- vbottom vtop)))))))))
