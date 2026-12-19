;;; Module:       duim-gadget-panes-internals
;;; Synopsis:     DUIM concrete gadget panes
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Generic implementation of dialogs

(defconstant $ok-label "OK")
(defconstant $cancel-label "Cancel")
(defconstant $help-label "Help")
(defconstant $apply-label "Apply")
(defconstant $back-label "< Back")
(defconstant $next-label "Next >")
(defconstant $finish-label "Finish")

(define-protocol <<default-dialog-protocol>>
  function (default-dialog-border
    framem :: <frame-manager> dialog :: <dialog-frame>)
 (=> border :: <integer>)
  function (default-dialog-extra-size
    framem :: <frame-manager> dialog :: <dialog-frame>)
 (=> width :: <integer> height :: <integer>)
  function (default-dialog-spacing
    framem :: <frame-manager> dialog :: <dialog-frame>)
 (=> spacing :: <integer>)
  function (default-dialog-button-spacing
    framem :: <frame-manager> dialog :: <dialog-frame>)
 (=> spacing :: <integer>)
  function (default-dialog-button-x-alignment
    framem :: <frame-manager> dialog :: <dialog-frame>)
 (=> alignment :: <x-alignment>)
  function (default-dialog-button-y-alignment
    framem :: <frame-manager> dialog :: <dialog-frame>)
 (=> alignment :: <y-alignment>)
  function (dialog-needs-title-pane?
    framem :: <frame-manager> dialog :: <dialog-frame>)
 (=> needs-title-pane? :: <boolean>)
  function (dialog-needs-separator?
    framem :: <frame-manager> dialog :: <dialog-frame>)
 (=> needs-separator? :: <boolean>)
  function (make-top-level-drawing-pane
    framem :: <frame-manager> children :: <sequence>)
 (=> sheet :: <sheet>)
  function (make-exit-box
    framem :: <frame-manager> dialog :: <dialog-frame>)
 (=> layout :: (false-or <layout-pane>))
  function (make-exit-buttons
    framem :: <frame-manager> dialog :: <dialog-frame>)
 (=> buttons :: <sequence>)
  function (make-exit-button
    framem :: <frame-manager> dialog :: <dialog-frame>
     callback :: (false-or <callback-type>) label :: <string>
     &rest initargs &key &allow-other-keys)
 (=> button :: (false-or <push-button>)))

(define-pane <dialog-top-level-layout>
  slot dialog-user-layout :: (false-or <sheet>) ,
    :init-keyword :user-layout)

(defmethod default-dialog-extra-size
    ((framem <frame-manager>) (dialog <dialog-frame>))
 (declare (dylan-results (width <integer>) (height <integer>)))
  (values 0 0))

(defmethod do-compose-space
    ((layout <dialog-top-level-layout>) &key width height)
 (declare (dylan-results (space-req <space-requirement>)))
  (let ((frame (sheet-frame layout))))
  (multiple-value-bind (extra-width extra-height) (default-dialog-extra-size (frame-manager frame) frame))
  (let ((child-width (and width (- width extra-width)))))
  (let ((child-height (and height (- height extra-height)))))
  (let ((space-req (next-method layout :width child-width :height child-height))))
  (cond ((and (equal extra-width 0) (equal extra-height 0))
    space-req)
  (t
    (space-requirement+ layout space-req
                       :width extra-width :height extra-height))))

(defmethod do-allocate-space
    ((layout <dialog-top-level-layout>) (width <integer>) (height <integer>)) (declare (dylan-results))
  (let ((frame (sheet-frame layout))))
  (multiple-value-bind (extra-width extra-height) (default-dialog-extra-size (frame-manager frame) frame))
  (next-method layout (- width extra-width) (- height extra-height)))

(defconstant $dialog-text-style (make <text-style> :weight :|bold| :size 14))

(defmethod default-dialog-frame-wrapper
    ((framem <frame-manager>) (dialog <dialog-frame>) (layout (false-or <sheet>)))
 (declare (dylan-results (sheet (false-or <sheet>))))
  (with-frame-manager framem
    (let ((children (make <stretchy-vector>))) (declare (dylan-type children <stretchy-object-vector>)))
    (let ((drawing-children (make <stretchy-vector>))) (declare (dylan-type drawing-children <stretchy-object-vector>)))
    (let ((title (frame-title dialog))))
    (let ((exit-box (make-exit-box framem dialog))))
    (let ((spacing (default-dialog-spacing framem dialog))))
    (when (and title (dialog-needs-title-pane? framem dialog))
      (add! drawing-children
           (make <label-pane>
                :label title
                :text-style $dialog-text-style)))
    (when (or layout exit-box)
      (let ((position (dialog-exit-buttons-position dialog))))
      (let ((button-orientation (dylan-select position
            :|top| , :|bottom| => :|vertical|
            :|left| , :|right| => :|horizontal|
            otherwise => :|vertical|))))
      (let ((layout-children (make <stretchy-vector>))) (declare (dylan-type layout-children <stretchy-object-vector>)))
      (when layout (add! layout-children layout))
      (when (and exit-box (dialog-needs-separator? framem dialog))
        (let ((separator-orientation (dylan-select button-orientation
              :|horizontal| => :|vertical|
              :|vertical| => :|horizontal|))))
        (add! layout-children
             (make <separator> :orientation separator-orientation)))
      (when exit-box (add! layout-children exit-box))
      (when (or (equal position :|left|) (equal position :|top|)) (reverse! layout-children))
      (add! drawing-children
           (dylan-select button-orientation
             :|horizontal| =>
               (make <row-layout>
                    :spacing spacing
                    :y-alignment :|center|
                    :max-height $fill
                    :children layout-children)
             :|vertical| =>
               (make <column-layout>
                    :spacing spacing
                    :x-alignment :|center|
                    :max-width $fill
                    :children layout-children))))
    (unless (empty? drawing-children)
      (add! children
           (make <spacing>
                :child (make-top-level-drawing-pane framem drawing-children)
                :spacing (default-dialog-border framem dialog))))
    (make <dialog-top-level-layout>
         :user-layout layout
         :child (unless (empty? children)
                  (make <column-layout>
                       :spacing spacing
                       :children children)))))

(defmethod default-dialog-border
    ((framem <frame-manager>) (dialog <dialog-frame>))
 (declare (dylan-results (border <integer>)))
  8)

(defmethod default-dialog-spacing
    ((framem <frame-manager>) (dialog <dialog-frame>))
 (declare (dylan-results (border <integer>)))
  4)

(defmethod default-dialog-button-spacing
    ((framem <frame-manager>) (dialog <dialog-frame>))
 (declare (dylan-results (border <integer>)))
  4)

(defmethod default-dialog-button-x-alignment
    ((framem <frame-manager>) (dialog <dialog-frame>))
 (declare (dylan-results (x-alignment <x-alignment>)))
  :|right|)

(defmethod default-dialog-button-y-alignment
    ((framem <frame-manager>) (dialog <dialog-frame>))
 (declare (dylan-results (y-alignment <y-alignment>)))
  :|top|)

(defmethod dialog-needs-title-pane?
    ((framem <frame-manager>) (dialog <dialog-frame>))
 (declare (dylan-results (needs-title-pane? <boolean>)))
  nil)

(defmethod dialog-needs-separator?
    ((framem <frame-manager>) (dialog <dialog-frame>))
 (declare (dylan-results (needs-separator? <boolean>)))
  nil)

(defmethod make-top-level-drawing-pane
    ((framem <frame-manager>) (children <sequence>))
 (declare (dylan-results (sheet <sheet>)))
  (make <column-layout>
       :y-spacing 6
       :x-alignment :|center|
       :children children))

(defmethod update-default-dialog-layout
    ((framem <frame-manager>) (frame <dialog-frame>)) (declare (dylan-results))
  (let ((top-sheet (top-level-sheet frame))))
  (when top-sheet
    (let ((top-layout (sheet-child top-sheet))))
    (let ((old-layout (dialog-user-layout top-layout))))
    (cond (old-layout
      (let ((parent (sheet-parent old-layout))))
      (let ((new-layout (frame-layout frame))))
      (replace-child parent old-layout new-layout)
      (setf (dialog-user-layout top-layout) new-layout)
      (relayout-parent new-layout)
      (setf (sheet-mapped? new-layout) (frame-mapped? frame)))
    (t
      ;---*** What do you do if there wasn't a layout before?
      nil))))

; Makes a layout containing all of the exit buttons
(defmethod make-exit-box
    ((framem <frame-manager>) (dialog <dialog-frame>))
 (declare (dylan-results (layout (false-or <layout-pane>))))
  (when (dialog-exit-buttons-position dialog)        ; if no position, no exit box...
    (with-frame-manager framem
      (let ((children (make-exit-buttons framem dialog))))
      (let ((help-callback (dialog-help-callback dialog))))
      (let ((help-button (or (dialog-help-button dialog)
          (when help-callback
              (make-exit-button framem dialog help-callback $help-label))))))
      (when help-button
        (add! children help-button)
        (setf (dialog-help-button dialog) help-button))
      (let ((spacing (default-dialog-button-spacing framem dialog))))
      (unless (empty? children)
        (dylan-select dialog-exit-buttons-position (dialog)
          :|top| , :|bottom| =>
            (let ((button-layout (make <row-layout>
                     :spacing spacing
                     :equalize-widths? t :equalize-heights? t
                     :children children))))
            (make <column-layout>
                 :children (vector button-layout)
                 :x-alignment (default-dialog-button-x-alignment framem dialog)
                 :max-width $fill)
          :|left| , :|right| =>
            (let ((button-layout (make <column-layout>
                     :spacing spacing
                     :equalize-widths? t :equalize-heights? t
                     :children children))))
            (make <row-layout>
                 :children (vector button-layout)
                 :y-alignment (default-dialog-button-y-alignment framem dialog)
                 :max-height $fill))))))

; Returns a sequence of all the exit buttons
(defmethod make-exit-buttons
    ((framem <frame-manager>) (dialog <dialog-frame>))
 (declare (dylan-results (buttons <sequence>)))
  (let ((children (make <stretchy-vector>))) (declare (dylan-type children <stretchy-object-vector>)))
  (let ((exit-enabled? (dialog-exit-enabled? dialog))))
  (let ((exit-button (or (dialog-exit-button dialog)
      (and (dialog-exit-callback dialog)
         (make-exit-button framem dialog (dialog-exit-callback dialog) $ok-label
                            :enabled? exit-enabled?))))))
  (when exit-button
    (add! children exit-button)
    (setf (dialog-exit-button dialog) exit-button)
    (when (and (not (frame-default-button dialog)) exit-enabled?)
      (setf (frame-default-button dialog) exit-button)))
  (let ((cancel-button (or (dialog-cancel-button dialog)
      (and (dialog-cancel-callback dialog)
         (make-exit-button framem dialog (dialog-cancel-callback dialog) $cancel-label))))))
  (when cancel-button
    (add! children cancel-button)
    (setf (dialog-cancel-button dialog) cancel-button))
  children)

; Returns a single exit button
(defmethod make-exit-button
    ((framem <frame-manager>) (dialog <dialog-frame>)
     (callback (false-or <callback-type>)) (label <string>)
     &rest initargs
     &key (enabled? (not (equal callback nil))) &allow-other-keys)
 (declare (dylan-results (button (false-or <push-button>))))
  (when callback
    (with-frame-manager framem
      (apply make <push-button>
            :activate-callback (lambda (button)
                                 (let ((dialog (sheet-frame button))))
                                 (execute-callback dialog callback dialog))
            :label label
            :enabled? enabled?
            initargs))))


;/ Property frames

(defmethod make-exit-buttons
    ((framem <frame-manager>) (dialog <property-frame>))
 (declare (dylan-results (buttons <sequence>)))
  (let ((children (next-method))))
  (let ((apply-callback (dialog-apply-callback dialog))))
  (let ((apply-button (make-exit-button framem dialog apply-callback $apply-label))))
  (when apply-button
    (add! children apply-button)
    (setf (dialog-apply-button dialog) apply-button))
  children)

(defmethod property-frame-tab-control
    ((dialog <property-frame>))
 (declare (dylan-results (tab-control (false-or <tab-control>))))
  (frame-layout dialog))

(defmethod dialog-current-page
    ((dialog <property-frame>)) (declare (dylan-modifiers sideways)) (declare (dylan-results (page (false-or <sheet>))))
  (tab-control-current-page (property-frame-tab-control dialog)))

(defmethod dialog-current-page-setter
    ((page (false-or <sheet>)) (dialog <property-frame>)) (declare (dylan-modifiers sideways))
 (declare (dylan-results (page (false-or <sheet>))))
  (setf (tab-control-current-page (property-frame-tab-control dialog)) page))


;/ Wizards

(defmethod dialog-needs-separator?
    ((framem <frame-manager>) (dialog <wizard-frame>))
 (declare (dylan-results (needs-separator? <boolean>)))
  t)

(defmethod make-exit-buttons
    ((framem <frame-manager>) (dialog <wizard-frame>))
 (declare (dylan-results (buttons <sequence>)))
  (let ((next-callback (dialog-next-callback dialog))))
  (let ((back-callback (dialog-back-callback dialog))))
  (let ((pages (dialog-pages dialog))))
  (let ((multiple-pages? (> (size pages) 1))))
  (let ((exit-enabled? (dialog-exit-enabled? dialog))))
  (let ((cancel-callback (or (dialog-cancel-callback dialog) cancel-dialog))))
  (let ((exit-callback (or (dialog-exit-callback dialog) exit-dialog))))
  (let ((cancel-button (make-exit-button framem dialog cancel-callback $cancel-label))))
  (let ((back-button (when multiple-pages?
        (make-exit-button framem dialog back-callback $back-label
                         :enabled? nil)))))
  (let ((next-button (when multiple-pages?
        (make-exit-button framem dialog next-callback $next-label)))))
  (let ((exit-button (make-exit-button framem dialog exit-callback $finish-label
                       ;---*** How do we handle enabling of this button?
                       ; enabled?: exit-enabled?,
                       :withdrawn? multiple-pages?))))
  (let ((buttons (cond (multiple-pages?
        (vector back-button next-button exit-button cancel-button))
      (t
        (vector exit-button cancel-button))))))
  (setf (dialog-cancel-button dialog) cancel-button)
  (setf (dialog-exit-button dialog) exit-button)
  (setf (dialog-back-button dialog) back-button)
  (setf (dialog-next-button dialog) next-button)
  buttons)

(defmethod dialog-current-page
    ((dialog <wizard-frame>)) (declare (dylan-modifiers sideways)) (declare (dylan-results (page (false-or <sheet>))))
  (let ((pages (dialog-pages dialog))))
  (block return
    (loop for page in pages do
      (unless (sheet-withdrawn? page)
        (return page)))))

(defmethod dialog-current-page-setter
    ((new-page (false-or <sheet>)) (dialog <wizard-frame>)) (declare (dylan-modifiers sideways))
 (declare (dylan-results (new-page (false-or <sheet>))))
  (loop for page in dialog-pages (dialog) do
    (unless (eq page new-page)
      (setf (sheet-withdrawn? page) t)))
  (when new-page
    (let ((parent (sheet-parent new-page))))
    (setf (sheet-withdrawn? new-page) nil)
    (let ((mapped? (and parent (sheet-mapped? parent)))))
    (when mapped?
      (relayout-parent new-page)
      (setf (sheet-mapped? new-page) t))
    (let ((frame (sheet-frame new-page))))
    (when (and frame (page-initial-focus new-page))
      (setf (frame-input-focus frame) (page-initial-focus new-page))))
  (debug-assert (eq (dialog-current-page dialog) new-page)
               "Internal error: failed to set the current page for %="
               dialog)
  new-page)

;---*** This is disgusting, there must be a way to avoid using sideways
(defmethod initialize
    ((dialog <wizard-frame>) &key page :frame-manager framem) (declare (dylan-modifiers sideways)) (declare (dylan-results))
  (unless (frame-layout dialog)
    ;---*** There must be an easier way than this...
    (let ((framem (or (or framem
          (frame-manager dialog))
          (port-default-frame-manager (default-port))))))
    (with-frame-manager framem
      (let ((pages (dialog-pages dialog))))
      (let ((image (dialog-image dialog))))
      (let ((stack-layout (make <stack-layout> :children pages))))
      (let ((layout (cond (image
            ;--- This spacing is just a guess!
            (let ((spacing (* 2 (default-dialog-button-spacing framem dialog)))))
            (let ((label (make <label> :label image))))
            (let ((border (with-border :type :|sunken|
                  label))))
            (make <row-layout>
                 :children (vector border stack-layout)
                 :y-alignment :|center|
                 :spacing spacing))
          (t
            stack-layout)))))
      (setf (frame-layout dialog) layout)
      (loop for page in pages do
        (setf (sheet-withdrawn? page) t))))
  (next-method))
