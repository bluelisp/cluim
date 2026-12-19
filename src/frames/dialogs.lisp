;;; Module:       duim-frames-internals
;;; Synopsis:     DUIM frames
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(export '(dialog-frame concrete-dialog-frame property-frame property-page property-page-pane
          wizard-frame wizard-page wizard-page-pane multi-page-dialog-frame
          simple-chooser-dialog cancel-dialog exit-dialog start-dialog do-exit-dialog
          do-cancel-dialog dialog-image dialog-exit-button dialog-cancel-button
          dialog-apply-callback dialog-apply-button dialog-back-callback dialog-back-button
          dialog-next-callback dialog-next-button dialog-help-callback dialog-help-button
          dialog-exit-callback dialog-cancel-callback dialog-exit-buttons-position
          dialog-current-page dialog-next-page dialog-previous-page dialog-pages
          dialog-page-complete-p dialog-page-changed-callback dialog-exit-enabled-p
          dialog-next-enabled-p compute-next-page compute-previous-page
          move-to-next-page move-to-previous-page update-dialog-buttons
          note-dialog-page-changed dialog-current-page-number
          dialog-next-button-visible-p dialog-exit-button-visible-p
          page-changed-dialog-event execute-page-changed-callback
          distribute-page-changed-callback note-property-frame-current-page-changed))

;// Dialog protocols

(defgeneric dialog-image (dialog))
(defgeneric (setf dialog-image) (image dialog))
(defgeneric dialog-exit-button (dialog))
(defgeneric (setf dialog-exit-button) (button dialog))
(defgeneric dialog-cancel-button (dialog))
(defgeneric (setf dialog-cancel-button) (button dialog))
(defgeneric dialog-apply-callback (dialog))
(defgeneric dialog-apply-button (dialog))
(defgeneric (setf dialog-apply-button) (button dialog))
(defgeneric dialog-back-callback (dialog))
(defgeneric dialog-back-button (dialog))
(defgeneric (setf dialog-back-button) (button dialog))
(defgeneric dialog-next-callback (dialog))
(defgeneric dialog-next-button (dialog))
(defgeneric (setf dialog-next-button) (button dialog))
(defgeneric dialog-help-callback (dialog))
(defgeneric dialog-help-button (dialog))
(defgeneric (setf dialog-help-button) (button dialog))
(defgeneric dialog-current-page (frame))
(defgeneric (setf dialog-current-page) (page frame))
(defgeneric dialog-next-page (frame))
(defgeneric (setf dialog-next-page) (page frame))
(defgeneric dialog-previous-page (frame))
(defgeneric (setf dialog-previous-page) (page frame))
(defgeneric dialog-pages (frame))
(defgeneric (setf dialog-pages) (pages frame))
(defgeneric dialog-page-complete-p (frame))
(defgeneric (setf dialog-page-complete-p) (complete-p frame))
(defgeneric compute-next-page (dialog))
(defgeneric compute-previous-page (dialog))


;/ Dialogs

(defclass dialog-frame (simple-frame)
  (; Exit button
   (exit-callback :initarg :exit-callback :initform #'exit-dialog
                  :accessor dialog-exit-callback)
   (exit-button :initarg :exit-button :initform nil :accessor dialog-exit-button)
   (exit-enabled-p :initarg :exit-enabled-p :initform t :reader dialog-exit-enabled-p)
   ; Cancel button
   (cancel-callback :initarg :cancel-callback :initform #'cancel-dialog
                    :accessor dialog-cancel-callback)
   (cancel-button :initarg :cancel-button :initform nil :accessor dialog-cancel-button)
   ; Help button
   (help-callback :initarg :help-callback :initform nil :accessor dialog-help-callback)
   (help-button :initarg :help-button :initform nil :accessor dialog-help-button)
   ; Position, or #f meaning "don't lay out any exit buttons"
   (exit-buttons-position :initarg :exit-buttons-position :initform :bottom
                          :accessor dialog-exit-buttons-position)
   (pending-exit-event :initform 'dialog-exit-event :accessor %pending-exit-event)
   (pending-destroy-p :initform t :accessor %pending-destroy-p))
  ; By default, dialogs are modal
  (:default-initargs :mode :modal))

(defclass concrete-dialog-frame (dialog-frame) ())

(defmethod make-instance ((class (eql (find-class 'dialog-frame))) &rest initargs)
  (apply #'make-instance 'concrete-dialog-frame initargs))

(defmethod initialize-instance :after
    ((dialog dialog-frame) &key (exit-buttons-p t) (save-under-p nil)
                                (minimize-box-p nil) (maximize-box-p nil))
  (declare (ignore save-under-p))
  (setf (frame-flags dialog)
        (logior (logandc2 (frame-flags dialog)
                          (logior %frame_minimize_box %frame_maximize_box))
                (if minimize-box-p %frame_minimize_box 0)
                (if maximize-box-p %frame_maximize_box 0)))
  (unless exit-buttons-p
    ; If the user asked for no exit buttons, just claim their position is #f.
    ; We do this because the user might want to lay out this own exit buttons,
    ; but still need 'dialog-exit-button' and 'dialog-cancel-button' to be set up.
    (setf (dialog-exit-buttons-position dialog) nil)))


;/ Starting dialogs

(defgeneric start-dialog (dialog &key port))
(defmethod start-dialog ((dialog dialog-frame) &key (port nil port-p))
  (if port-p (start-frame dialog :port port) (start-frame dialog)))

(defmethod start-frame ((dialog dialog-frame) &key port)
  (declare (ignore port))
  (let ((owner (frame-owner dialog))
        (modal-p (member (frame-mode dialog) '(:modal :system-modal))))
    (if (and owner modal-p)
        ; If this is a modal dialog, the owning frame needs to be disabled
        ; for the duration of the dialog
        (let ((old-state (frame-enabled-p owner)))
          (unwind-protect
               (progn
                 (setf (frame-enabled-p owner) nil)
                 (call-next-method))
            (setf (frame-enabled-p owner) old-state)))
        (call-next-method))))


;/ Exiting dialogs

(defgeneric exit-dialog (object &key destroy-p exit-values))
(defmethod exit-dialog ((dialog dialog-frame) &key (destroy-p t) (exit-values nil exit-values-p))
  (setf (frame-exit-status dialog) 0
        (frame-exit-success-p dialog) t
        (%pending-exit-event dialog) 'dialog-exit-event
        (%pending-destroy-p dialog) destroy-p)
  (when exit-values-p (setf (frame-exit-values dialog) exit-values))
  (let ((port (port dialog)))
    (when port
      (close-frame port dialog)
      (let ((top-sheet (top-level-sheet dialog)))
        (when top-sheet (generate-trigger-event port top-sheet)))))
  (values))

(defmethod exit-dialog ((sheet sheet) &key (destroy-p t) (exit-values nil exit-values-p))
  (declare (ignore exit-values-p))
  (let ((dialog (sheet-frame sheet)))
    (when dialog
      (exit-dialog dialog :destroy-p destroy-p :exit-values exit-values))))

(defgeneric do-exit-dialog (framem dialog &key destroy-p))

(defmethod close-frame ((port port) (dialog dialog-frame))
  (distribute-event port
                    (make-instance (%pending-exit-event dialog)
                                   :frame dialog
                                   :destroy-frame-p (%pending-destroy-p dialog)))
  (let ((top-sheet (top-level-sheet dialog)))
    (when top-sheet (generate-trigger-event port top-sheet)))
  (values))

(defmethod handle-event ((dialog dialog-frame) (event frame-exit-event))
  (when (dialog-exit-enabled-p dialog)
    (do-exit-dialog (frame-manager dialog) dialog
                    :destroy-p (event-destroy-frame-p event)))
  t)

(defmethod handle-event ((dialog dialog-frame) (event dialog-exit-event))
  (do-exit-frame (frame-manager dialog) dialog
                 :destroy-p (event-destroy-frame-p event)
                 :status-code 0 :exit-values (frame-exit-values dialog) :success-p t)
  t)

(defgeneric (setf dialog-exit-enabled-p) (enabled-p dialog))
(defmethod (setf dialog-exit-enabled-p) (enabled-p (dialog dialog-frame))
  (let ((exit-button (dialog-exit-button dialog)))
    (when exit-button
      (let ((default-button (frame-default-button dialog)))
        (cond ((and enabled-p (not default-button))
               (setf (frame-default-button dialog) exit-button))
              ((and (not enabled-p) (eq default-button exit-button))
               (setf (frame-default-button dialog) nil))))
      (setf (gadget-enabled-p exit-button) enabled-p))
    (setf (slot-value dialog 'exit-enabled-p) enabled-p))
  enabled-p)


;/ Canceling dialogs

(defgeneric cancel-dialog (object &key destroy-p))
(defmethod cancel-dialog ((dialog dialog-frame) &key (destroy-p t))
  (setf (frame-exit-status dialog) nil
        (frame-exit-values dialog) nil
        (frame-exit-success-p dialog) nil
        (%pending-exit-event dialog) 'dialog-cancel-event
        (%pending-destroy-p dialog) destroy-p)
  (do-cancel-dialog (frame-manager dialog) dialog :destroy-p destroy-p))

(defmethod cancel-dialog ((sheet sheet) &key (destroy-p t))
  (let ((dialog (sheet-frame sheet)))
    (when dialog (cancel-dialog dialog :destroy-p destroy-p))))

(defgeneric do-cancel-dialog (framem dialog &key destroy-p))
(defmethod do-cancel-dialog (framem (dialog dialog-frame) &key (destroy-p t))
  (declare (ignore framem destroy-p))
  (let ((port (port dialog)))
    (when port (close-frame port dialog))))

(defmethod handle-event ((dialog dialog-frame) (event dialog-cancel-event))
  (do-exit-frame (frame-manager dialog) dialog
                 :destroy-p (event-destroy-frame-p event)
                 :status-code nil :exit-values nil :success-p nil)
  t)

(defmethod do-exit-dialog (framem (dialog dialog-frame) &key (destroy-p t))
  (do-exit-frame framem dialog :destroy-p destroy-p
                 :status-code 0 :exit-values (frame-exit-values dialog) :success-p t))


;/ Simple chooser

(defclass simple-chooser-dialog (dialog-frame) ())

; Default implementation of dialog chooser when handed a sequence of items.
; This is "sideways" because it is a forward reference from DUIM-Sheets.
(defmethod do-choose-from-dialog
    ((framem frame-manager) (owner sheet) (items sequence)
     &key title value (selection-mode :single) (gadget-class 'list-box)
          (gadget-options #()) (label-key #'collection-gadget-default-label-key)
          (value-key #'collection-gadget-default-value-key)
          width height foreground background text-style
     &allow-other-keys)
  (let ((value (if (eq selection-mode :single)
                   (or value (and (plusp (length items)) (elt items 0)))
                   value)))
    (with-frame-manager (framem)
      (let* ((gadget (apply #'make-pane gadget-class
                            :items items :selection-mode selection-mode :title title
                            :value value :label-key label-key :value-key value-key
                            :activate-callback #'exit-dialog
                            :foreground foreground :background background
                            :text-style text-style (coerce gadget-options 'list)))
             (dialog (make-instance 'simple-chooser-dialog
                                    :mode :modal :owner (sheet-frame owner) :title title
                                    :layout gadget                ; the gadget is the layout
                                    :input-focus gadget        ; ensure the gadget has the focus
                                    :width (if (eq width +fill+) nil (or width 300))
                                    :height (if (eq height +fill+) nil (or height 200))))
             (status-code (start-dialog dialog)))
        (declare (ignore status-code))
        (multiple-value-bind (width height) (frame-size dialog)
          (let ((success-p (frame-exit-success-p dialog)))
            (values (and success-p (gadget-value gadget)) success-p width height)))))))


;/ Multi-page dialog

(defclass multi-page-dialog-frame (dialog-frame)
  (; #f means the pages have yet to be initialized, so that
   ; the 'pages' section of 'define frame' knows when it is done
   (pages :initarg :pages :initform +uncomputed+ :accessor %pages)
   (page-changed-callback :initarg :page-changed-callback :initform nil
                          :accessor dialog-page-changed-callback)))

(defgeneric update-dialog-buttons (dialog))
(defgeneric note-dialog-page-changed (dialog))

(defmethod initialize-instance :after ((dialog multi-page-dialog-frame) &key page)
  (let ((pages (dialog-pages dialog)))
    (when (and (not (dialog-current-page dialog)) (plusp (length pages)))
      (let ((new-page (or page (elt pages 0))))
        (setf (dialog-current-page dialog) new-page)))
    (note-dialog-page-changed dialog)))

(defmethod dialog-pages ((dialog multi-page-dialog-frame))
  (let ((pages (if (slot-boundp dialog 'pages) (%pages dialog) +uncomputed+)))
    (if (eq pages +uncomputed+) #() pages)))
(defmethod (setf dialog-pages) (pages (dialog multi-page-dialog-frame))
  (check-type pages sequence)
  (unless (equal pages (dialog-pages dialog)) (setf (%pages dialog) pages))
  pages)

(defmethod note-dialog-page-changed ((dialog multi-page-dialog-frame))
  (declare (ignore dialog))
  (values))

(defgeneric dialog-next-button-visible-p (dialog))
(defmethod dialog-next-button-visible-p ((dialog multi-page-dialog-frame))
  (let ((next-button (dialog-next-button dialog)))
    (and next-button (not (sheet-withdrawn-p next-button)))))
(defgeneric dialog-exit-button-visible-p (dialog))
(defmethod dialog-exit-button-visible-p ((dialog multi-page-dialog-frame))
  (let ((exit-button (dialog-exit-button dialog)))
    (and exit-button (not (sheet-withdrawn-p exit-button)))))

(defmethod dialog-page-complete-p ((dialog multi-page-dialog-frame))
  (cond ((dialog-next-button-visible-p dialog) (dialog-next-enabled-p dialog))
        ((dialog-exit-button-visible-p dialog) (dialog-exit-enabled-p dialog))
        (t nil)))
(defmethod (setf dialog-page-complete-p) (complete-p (dialog multi-page-dialog-frame))
  (when (dialog-next-button-visible-p dialog)
    (setf (dialog-next-enabled-p dialog) complete-p))
  (when (dialog-exit-button-visible-p dialog)
    (setf (dialog-exit-enabled-p dialog) complete-p))
  complete-p)


;/ Page changed callback

(defclass page-changed-dialog-event (frame-event) ())

(defmethod handle-event ((dialog multi-page-dialog-frame) (event page-changed-dialog-event))
  (execute-page-changed-callback dialog)
  t)

(defun execute-page-changed-callback (dialog)
  (let ((callback (dialog-page-changed-callback dialog)))
    (and callback (execute-callback dialog callback dialog))))

(defun distribute-page-changed-callback (dialog)
  (let ((port (port dialog)))
    (when port
      (distribute-event port (make-instance 'page-changed-dialog-event :frame dialog)))))


;/ Property frames

(defclass property-frame (multi-page-dialog-frame)
  ((apply-callback :initarg :apply-callback :initform nil :accessor dialog-apply-callback)
   (apply-button :initarg :apply-button :initform nil :accessor dialog-apply-button))
  ; By default, property sheets are modeless
  (:default-initargs :mode :modeless))

(defmethod initialize-instance :before
    ((frame property-frame) &key frame-manager (pages nil pages-p))
  (unless (and (slot-boundp frame 'layout) (slot-value frame 'layout))
    (let ((pages (cond (pages-p pages)
                       ((and (slot-boundp frame 'pages)
                             (not (eq (slot-value frame 'pages) +uncomputed+)))
                        (slot-value frame 'pages))
                       (t #()))))
      (let ((tab-control
              (if frame-manager
                  (make-pane 'tab-control :pages pages
                             :value-changed-callback #'note-property-frame-current-page-changed
                             :frame-manager frame-manager)
                  (make-instance 'tab-control :pages pages
                                 :value-changed-callback
                                 #'note-property-frame-current-page-changed))))
        (setf (slot-value frame 'layout) tab-control)))))

(defun note-property-frame-current-page-changed (gadget)
  (let ((dialog (sheet-frame gadget)))
    (when dialog (execute-page-changed-callback dialog))))


;/ Property pages

(defclass property-page (basic-page) ())
(defclass property-page-pane (property-page single-child-wrapping-pane) ())

(defmethod class-for-make-pane
    ((framem frame-manager) (class (eql 'property-page)) &key &allow-other-keys)
  (declare (ignore framem))
  (values 'property-page-pane nil))


;/ Wizard frames

(defclass wizard-frame (multi-page-dialog-frame)
  ((image :initarg :image :initform nil :accessor dialog-image)
   (back-button :initarg :back-button :initform nil :accessor dialog-back-button)
   (next-button :initarg :next-button :initform nil :accessor dialog-next-button)
   (next-enabled-p :initarg :next-enabled-p :initform nil :reader dialog-next-enabled-p)
   (next-callback :initarg :next-callback :initform #'move-to-next-page
                  :reader dialog-next-callback)
   (back-callback :initarg :back-callback :initform #'move-to-previous-page
                  :reader dialog-back-callback)
   (next-page :initform nil :accessor dialog-next-page)
   (previous-page :initform nil :accessor dialog-previous-page))
  ; By default, wizards are modal
  (:default-initargs :mode :modal :exit-enabled-p nil))

(defgeneric (setf dialog-next-enabled-p) (enabled-p dialog))
(defmethod (setf dialog-next-enabled-p) (enabled-p (dialog wizard-frame))
  (let ((next-button (dialog-next-button dialog)))
    (when next-button
      (let ((default-button (frame-default-button dialog))
            (back-button (dialog-back-button dialog)))
        (cond ((and enabled-p (not default-button))
               (setf (frame-default-button dialog) next-button))
              ((and (not enabled-p) (eq default-button next-button))
               (setf (frame-default-button dialog) back-button))))
      (setf (gadget-enabled-p next-button) enabled-p))
    (setf (slot-value dialog 'next-enabled-p) enabled-p))
  enabled-p)

(defgeneric dialog-current-page-number (dialog))
(defmethod dialog-current-page-number ((dialog wizard-frame))
  (let ((page (dialog-current-page dialog)))
    (when page
      (or (position page (dialog-pages dialog))
          (error "Wizard page ~S not found within pages of ~S" page dialog)))))

(defmethod update-dialog-buttons ((dialog wizard-frame))
  (let* ((back-button (dialog-back-button dialog))
         (next-button (dialog-next-button dialog))
         (exit-button (dialog-exit-button dialog))
         (back-available-p (not (null (dialog-previous-page dialog))))
         (next-available-p (not (null (dialog-next-page dialog))))
         (exit-enabled-p (or (not next-available-p) (dialog-exit-enabled-p dialog)))
         (exit-box (let ((button (or back-button next-button exit-button)))
                     (and button (sheet-parent button)))))
    (when back-button (setf (gadget-enabled-p back-button) back-available-p))
    ; We go through this rigamarole for the Next and Exit buttons
    ; because they are stacked on top of each other, that is, you
    ; never see them both at the same time
    (when next-button
      (if next-available-p
          (progn (setf (sheet-withdrawn-p next-button) nil)
                 (setf (sheet-mapped-p next-button) t))
          (setf (sheet-withdrawn-p next-button) t)))
    (when exit-button
      (if exit-enabled-p
          (progn (setf (sheet-withdrawn-p exit-button) nil)
                 (setf (sheet-mapped-p exit-button) t))
          (setf (sheet-withdrawn-p exit-button) t)))
    (setf (frame-default-button dialog)
          (or (and next-available-p next-button) (and exit-enabled-p exit-button)))
    ; Re-layout the exit buttons, because if some were withdrawn before
    ; we did any layout, they will be in the wrong place
    (when exit-box
      (invalidate-space-requirements exit-box)
      (relayout-children exit-box)))
  (values))

(defmethod note-dialog-page-changed ((dialog wizard-frame))
  (let ((next-page (compute-next-page dialog)))
    (setf (dialog-next-page dialog) next-page)
    (setf (dialog-previous-page dialog) (compute-previous-page dialog))
    (setf (dialog-exit-enabled-p dialog) (null next-page)))
  (values))

(defmethod compute-next-page ((dialog wizard-frame))
  (let ((current-page-number (dialog-current-page-number dialog)))
    (when current-page-number
      (let ((next-page-number (1+ current-page-number))
            (pages (dialog-pages dialog)))
        (when (< next-page-number (length pages)) (elt pages next-page-number))))))

(defmethod compute-previous-page ((dialog wizard-frame))
  (let ((current-page-number (dialog-current-page-number dialog)))
    (when current-page-number
      (let ((previous-page-number (1- current-page-number))
            (pages (dialog-pages dialog)))
        (when (>= previous-page-number 0) (elt pages previous-page-number))))))

(defmethod move-to-next-page ((dialog wizard-frame))
  (let ((new-page (dialog-next-page dialog)))
    (setf (dialog-current-page dialog) new-page)
    (note-dialog-page-changed dialog)
    (update-dialog-buttons dialog)
    (distribute-page-changed-callback dialog))
  (values))

(defmethod move-to-previous-page ((dialog wizard-frame))
  (let ((new-page (dialog-previous-page dialog)))
    (setf (dialog-current-page dialog) new-page)
    (note-dialog-page-changed dialog)
    (update-dialog-buttons dialog)
    (distribute-page-changed-callback dialog))
  (values))


;/ Wizard pages

(defclass wizard-page (basic-page) ())
(defclass wizard-page-pane (wizard-page single-child-wrapping-pane) ())

(defmethod class-for-make-pane
    ((framem frame-manager) (class (eql 'wizard-page)) &key &allow-other-keys)
  (declare (ignore framem))
  (values 'wizard-page-pane nil))

; The concrete page and wizard layout methods are supplied in panes/dialogs.lisp.
