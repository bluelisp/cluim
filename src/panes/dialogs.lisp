;;; Module:       duim-gadget-panes-internals
;;; Synopsis:     DUIM concrete gadget panes
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
(in-package #:cluim)

(export '(dialog-top-level-layout dialog-user-layout default-dialog-frame-wrapper
          default-dialog-border default-dialog-extra-size default-dialog-spacing
          default-dialog-button-spacing default-dialog-button-x-alignment
          default-dialog-button-y-alignment dialog-needs-title-pane-p
          dialog-needs-separator-p make-top-level-drawing-pane make-exit-box
          make-exit-buttons make-exit-button update-default-dialog-layout
          property-frame-tab-control))

;/ Generic implementation of dialogs

(defparameter $ok-label "OK")
(defparameter $cancel-label "Cancel")
(defparameter $help-label "Help")
(defparameter $apply-label "Apply")
(defparameter $back-label "< Back")
(defparameter $next-label "Next >")
(defparameter $finish-label "Finish")

(defgeneric default-dialog-border (framem dialog))
(defgeneric default-dialog-extra-size (framem dialog))
(defgeneric default-dialog-spacing (framem dialog))
(defgeneric default-dialog-button-spacing (framem dialog))
(defgeneric default-dialog-button-x-alignment (framem dialog))
(defgeneric default-dialog-button-y-alignment (framem dialog))
(defgeneric dialog-needs-title-pane-p (framem dialog))
(defgeneric dialog-needs-separator-p (framem dialog))
(defgeneric make-top-level-drawing-pane (framem children))
(defgeneric make-exit-box (framem dialog))
(defgeneric make-exit-buttons (framem dialog))
(defgeneric make-exit-button (framem dialog callback label &rest initargs))

(define-pane dialog-top-level-layout ()
  (dialog-user-layout :initarg :user-layout :initform nil :accessor dialog-user-layout))

(defmethod default-dialog-extra-size (framem (dialog dialog-frame))
  (declare (ignore framem dialog))
  (values 0 0))

(defmethod do-compose-space
    ((layout dialog-top-level-layout) &key width height)
  (let ((frame (sheet-frame layout)))
    (multiple-value-bind (extra-width extra-height)
        (default-dialog-extra-size (frame-manager frame) frame)
      (let ((child-width (and width (- width extra-width)))
            (child-height (and height (- height extra-height))))
        (let ((space-req (call-next-method layout :width child-width :height child-height)))
          (if (and (eql extra-width 0) (eql extra-height 0))
              space-req
              (space-requirement+ layout space-req
                                  :width extra-width :height extra-height)))))))

(defmethod do-allocate-space ((layout dialog-top-level-layout) width height)
  (let ((frame (sheet-frame layout)))
    (multiple-value-bind (extra-width extra-height)
        (default-dialog-extra-size (frame-manager frame) frame)
      (call-next-method layout (- width extra-width) (- height extra-height)))))

(defparameter $dialog-text-style (make-text-style :weight :bold :size 14))

(defmethod default-dialog-frame-wrapper
    (framem (dialog dialog-frame) layout)
  (with-frame-manager (framem)
    (let ((children nil) (drawing-children nil)
          (title (frame-title dialog))
          (exit-box (make-exit-box framem dialog))
          (spacing (default-dialog-spacing framem dialog)))
      (when (and title (dialog-needs-title-pane-p framem dialog))
        (push (make-instance 'label :label title :text-style $dialog-text-style)
              drawing-children))
      (when (or layout exit-box)
        (let* ((position (dialog-exit-buttons-position dialog))
               (button-orientation (case position
                                     ((:top :bottom) :vertical)
                                     ((:left :right) :horizontal)
                                     (otherwise :vertical)))
               (layout-children nil))
          (when layout (push layout layout-children))
          (when (and exit-box (dialog-needs-separator-p framem dialog))
            (let ((separator-orientation
                    (if (eq button-orientation :horizontal) :vertical :horizontal)))
              (push (make-instance 'separator :orientation separator-orientation)
                    layout-children)))
          (when exit-box (push exit-box layout-children))
          (setf layout-children (nreverse layout-children))
          (when (member position '(:left :top)) (setf layout-children (reverse layout-children)))
          (push (ecase button-orientation
                  (:horizontal
                   (make-instance 'row-layout :spacing spacing :y-alignment :center
                                  :max-height +fill+ :children layout-children))
                  (:vertical
                   (make-instance 'column-layout :spacing spacing :x-alignment :center
                                  :max-width +fill+ :children layout-children)))
                drawing-children)))
      (when drawing-children
        (push (make-instance 'spacing
                             :child (make-top-level-drawing-pane framem (nreverse drawing-children))
                             :spacing (default-dialog-border framem dialog))
              children))
      (make-instance 'dialog-top-level-layout
                     :user-layout layout
                     :child (when children (make-instance 'column-layout
                                                          :spacing spacing :children children))))))

;; Portable dialogs use the same wrapper as backend dialogs. Native ports may
;; override FRAME-WRAPPER on a more specific frame manager or dialog class.
(defmethod frame-wrapper (framem (dialog dialog-frame) layout)
  (default-dialog-frame-wrapper framem dialog layout))

(defmethod default-dialog-border (framem (dialog dialog-frame))
  (declare (ignore framem dialog))
  8)
(defmethod default-dialog-spacing (framem (dialog dialog-frame))
  (declare (ignore framem dialog))
  4)
(defmethod default-dialog-button-spacing (framem (dialog dialog-frame))
  (declare (ignore framem dialog))
  4)
(defmethod default-dialog-button-x-alignment (framem (dialog dialog-frame))
  (declare (ignore framem dialog))
  :right)
(defmethod default-dialog-button-y-alignment (framem (dialog dialog-frame))
  (declare (ignore framem dialog))
  :top)
(defmethod dialog-needs-title-pane-p (framem (dialog dialog-frame))
  (declare (ignore framem dialog))
  nil)
(defmethod dialog-needs-separator-p (framem (dialog dialog-frame))
  (declare (ignore framem dialog))
  nil)
(defmethod make-top-level-drawing-pane (framem children)
  (declare (ignore framem))
  (make-instance 'column-layout :y-spacing 6 :x-alignment :center :children children))

(defgeneric update-default-dialog-layout (framem frame))
(defmethod update-default-dialog-layout (framem (frame dialog-frame))
  (let ((top-sheet (%top-level-sheet frame)))
    (when top-sheet
      (let* ((top-layout (sheet-child top-sheet))
             (old-layout (and (typep top-layout 'dialog-top-level-layout)
                              (dialog-user-layout top-layout))))
        (declare (ignore old-layout))
        ;---*** What do you do if there wasn't a layout before?
        ; Replace the whole generated wrapper when there was no user layout too.
        (let ((new-wrapper (default-dialog-frame-wrapper framem frame (frame-layout frame))))
          (setf (sheet-child top-sheet) new-wrapper)
          (relayout-parent new-wrapper)
          (setf (sheet-mapped-p new-wrapper) (frame-mapped-p frame))))))
  (values))

(defmethod update-frame-layout (framem (frame dialog-frame))
  (update-default-dialog-layout framem frame))

; Makes a layout containing all of the exit buttons
(defmethod make-exit-box (framem (dialog dialog-frame))
  (when (dialog-exit-buttons-position dialog)        ; if no position, no exit box...
    (with-frame-manager (framem)
      (let* ((children (coerce (make-exit-buttons framem dialog) 'list))
             (help-callback (dialog-help-callback dialog))
             (help-button (or (dialog-help-button dialog)
                              (when help-callback
                                (make-exit-button framem dialog help-callback $help-label)))))
        (when help-button
          (setf children (append children (list help-button))
                (dialog-help-button dialog) help-button))
        (let ((spacing (default-dialog-button-spacing framem dialog)))
          (when children
            (ecase (dialog-exit-buttons-position dialog)
              ((:top :bottom)
               (let ((button-layout (make-instance 'row-layout
                                                   :spacing spacing :equalize-widths-p t
                                                   :equalize-heights-p t :children children)))
                 (make-instance 'column-layout :children (list button-layout)
                                :x-alignment (default-dialog-button-x-alignment framem dialog)
                                :max-width +fill+)))
              ((:left :right)
               (let ((button-layout (make-instance 'column-layout
                                                   :spacing spacing :equalize-widths-p t
                                                   :equalize-heights-p t :children children)))
                 (make-instance 'row-layout :children (list button-layout)
                                :y-alignment (default-dialog-button-y-alignment framem dialog)
                                :max-height +fill+))))))))))

; Returns a sequence of all the exit buttons
(defmethod make-exit-buttons (framem (dialog dialog-frame))
  (let* ((children nil)
         (exit-enabled-p (dialog-exit-enabled-p dialog))
         (exit-button (or (dialog-exit-button dialog)
                          (and (dialog-exit-callback dialog)
                               (make-exit-button framem dialog (dialog-exit-callback dialog)
                                                 $ok-label :enabled-p exit-enabled-p)))))
    (when exit-button
      (push exit-button children)
      (setf (dialog-exit-button dialog) exit-button)
      (when (and (not (frame-default-button dialog)) exit-enabled-p)
        (setf (frame-default-button dialog) exit-button)))
    (let ((cancel-button (or (dialog-cancel-button dialog)
                             (and (dialog-cancel-callback dialog)
                                  (make-exit-button framem dialog (dialog-cancel-callback dialog)
                                                    $cancel-label)))))
      (when cancel-button
        (setf children (append children (list cancel-button))
              (dialog-cancel-button dialog) cancel-button)))
    children))

; Returns a single exit button
(defmethod make-exit-button
    (framem (dialog dialog-frame) callback label
     &rest initargs &key (enabled-p (not (null callback))) &allow-other-keys)
  (when callback
    (with-frame-manager (framem)
      (apply #'make-button
             :selection-mode :none
             :activate-callback (lambda (button)
                                  (let ((dialog (sheet-frame button)))
                                    (execute-callback dialog callback dialog)))
             :label label :enabled-p enabled-p initargs))))


;/ Property frames

(defmethod make-exit-buttons (framem (dialog property-frame))
  (let ((children (coerce (call-next-method) 'list))
        (apply-callback (dialog-apply-callback dialog)))
    (let ((apply-button (make-exit-button framem dialog apply-callback $apply-label)))
      (when apply-button
        (setf children (append children (list apply-button))
              (dialog-apply-button dialog) apply-button)))
    children))

(defgeneric property-frame-tab-control (dialog))
(defmethod property-frame-tab-control ((dialog property-frame))
  (frame-layout dialog))

(defmethod dialog-current-page ((dialog property-frame))
  (tab-control-current-page (property-frame-tab-control dialog)))
(defmethod (setf dialog-current-page) (page (dialog property-frame))
  (setf (tab-control-current-page (property-frame-tab-control dialog)) page))


;/ Wizards

(defmethod dialog-needs-separator-p (framem (dialog wizard-frame))
  (declare (ignore framem dialog))
  t)

(defmethod make-exit-buttons (framem (dialog wizard-frame))
  (let* ((next-callback (dialog-next-callback dialog))
         (back-callback (dialog-back-callback dialog))
         (pages (dialog-pages dialog))
         (multiple-pages-p (> (length pages) 1))
         (cancel-callback (or (dialog-cancel-callback dialog) #'cancel-dialog))
         (exit-callback (or (dialog-exit-callback dialog) #'exit-dialog))
         (cancel-button (make-exit-button framem dialog cancel-callback $cancel-label))
         (back-button (when multiple-pages-p
                        (make-exit-button framem dialog back-callback $back-label :enabled-p nil)))
         (next-button (when multiple-pages-p
                        (make-exit-button framem dialog next-callback $next-label)))
         (exit-button (make-exit-button framem dialog exit-callback $finish-label
                                        ;---*** How do we handle enabling of this button?
                                        ; enabled?: exit-enabled?,
                                        :withdrawn-p multiple-pages-p))
         (buttons (if multiple-pages-p
                      (list back-button next-button exit-button cancel-button)
                      (list exit-button cancel-button))))
    (setf (dialog-cancel-button dialog) cancel-button
          (dialog-exit-button dialog) exit-button
          (dialog-back-button dialog) back-button
          (dialog-next-button dialog) next-button)
    (update-dialog-buttons dialog)
    buttons))

(defmethod dialog-current-page ((dialog wizard-frame))
  (find-if-not #'sheet-withdrawn-p (dialog-pages dialog)))

(defmethod (setf dialog-current-page) (new-page (dialog wizard-frame))
  (unless (or (null new-page) (find new-page (dialog-pages dialog)))
    (error "~S is not a page of ~S" new-page dialog))
  (map nil (lambda (page)
             (unless (eq page new-page) (setf (sheet-withdrawn-p page) t)))
       (dialog-pages dialog))
  (when new-page
    (let ((parent (sheet-parent new-page)))
      (setf (sheet-withdrawn-p new-page) nil)
      (let ((mapped-p (and parent (sheet-mapped-p parent))))
        (when mapped-p
          (relayout-parent new-page)
          (setf (sheet-mapped-p new-page) t)))
      (let ((frame (sheet-frame new-page)))
        (when (and frame (page-initial-focus new-page))
          (setf (frame-input-focus frame) (page-initial-focus new-page))))))
  (assert (eq (dialog-current-page dialog) new-page) ()
          "Internal error: failed to set the current page for ~S" dialog)
  new-page)

;---*** This is disgusting, there must be a way to avoid using sideways
(defmethod initialize-instance :before
    ((dialog wizard-frame) &key frame-manager (pages nil pages-p))
  (unless (and (slot-boundp dialog 'layout) (frame-layout dialog))
    ;---*** There must be an easier way than this...
    (let ((framem (or frame-manager
                        (and (slot-boundp dialog 'manager) (frame-manager dialog))))
            (pages (cond (pages-p pages)
                         ((and (slot-boundp dialog 'pages)
                               (not (eq (slot-value dialog 'pages) +uncomputed+)))
                          (slot-value dialog 'pages))
                         (t #()))))
      (flet ((build ()
               (let* ((image (and (slot-boundp dialog 'image) (dialog-image dialog)))
                      (stack-layout (make-instance 'stack-layout :children pages))
                      (layout
                        (if image
                            ;--- This spacing is just a guess!
                            (let* ((spacing (* 2 (default-dialog-button-spacing framem dialog)))
                                   (label (make-instance 'label :label image))
                                   (border (make-instance 'border :type :sunken :child label)))
                              (make-instance 'row-layout :children (list border stack-layout)
                                             :y-alignment :center :spacing spacing))
                            stack-layout)))
                 (setf (slot-value dialog 'layout) layout)
                 (map nil (lambda (page) (setf (sheet-withdrawn-p page) t)) pages))))
        (if framem (with-frame-manager (framem) (build)) (build)))))
  (values))
