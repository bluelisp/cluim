;;; Module:       duim-frames-internals
;;; Synopsis:     DUIM frames
;;; Author:       Scott McKay, Andy Armstrong
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;// Dialog protocols

(define-protocol <<dialog-protocol>>
  getter (dialog-image
    dialog :: <frame>) (=> image :: (false-or <image>))
  getter (dialog-image-setter
    image :: (false-or <image>) dialog :: <frame>)
 (=> image :: (false-or <image>))
  getter (dialog-exit-button
    dialog :: <frame>) (=> button :: (false-or <button>))
  setter (dialog-exit-button-setter
    button :: (false-or <button>) dialog :: <frame>)
 (=> button :: (false-or <button>))
  getter (dialog-cancel-button
    dialog :: <frame>) (=> button :: (false-or <button>))
  setter (dialog-cancel-button-setter
    button :: (false-or <button>) dialog :: <frame>)
 (=> button :: (false-or <button>))
  getter (dialog-apply-callback
    dialog :: <frame>) (=> callback :: (false-or <callback-type>))
  getter (dialog-apply-button
    dialog :: <frame>) (=> button :: (false-or <button>))
  setter (dialog-apply-button-setter
    button :: (false-or <button>) dialog :: <frame>)
 (=> button :: (false-or <button>))
  getter (dialog-back-callback
    dialog :: <frame>) (=> callback :: (false-or <callback-type>))
  getter (dialog-back-button
    dialog :: <frame>) (=> button :: (false-or <button>))
  setter (dialog-back-button-setter
    button :: (false-or <button>) dialog :: <frame>)
 (=> button :: (false-or <button>))
  getter (dialog-next-callback
    dialog :: <frame>) (=> callback :: (false-or <callback-type>))
  getter (dialog-next-button
    dialog :: <frame>) (=> button :: (false-or <button>))
  setter (dialog-next-button-setter
    button :: (false-or <button>) dialog :: <frame>)
 (=> button :: (false-or <button>))
  getter (dialog-help-callback
    dialog :: <frame>) (=> callback :: (false-or <callback-type>))
  getter (dialog-help-button
    dialog :: <frame>) (=> button :: (false-or <button>))
  setter (dialog-help-button-setter
    button :: (false-or <button>) dialog :: <frame>)
 (=> button :: (false-or <button>))
  getter (dialog-current-page
    frame :: <frame>) (=> page :: (false-or <abstract-sheet>))
  setter (dialog-current-page-setter
    page :: (false-or <abstract-sheet>) frame :: <frame>) (=> page :: (false-or <abstract-sheet>))
  getter (dialog-next-page
    frame :: <frame>) (=> page :: (false-or <abstract-sheet>))
  setter (dialog-next-page-setter
    page :: (false-or <abstract-sheet>) frame :: <frame>) (=> page :: (false-or <abstract-sheet>))
  getter (dialog-previous-page
    frame :: <frame>) (=> page :: (false-or <abstract-sheet>))
  setter (dialog-previous-page-setter
    page :: (false-or <abstract-sheet>) frame :: <frame>) (=> page :: (false-or <abstract-sheet>))
  getter (dialog-pages
    frame :: <frame>) (=> pages :: <sequence>)
  setter (dialog-pages-setter
    pages :: <sequence> frame :: <frame>) (=> pages :: <sequence>)
  getter (dialog-page-complete?
    frame :: <frame>) (=> complete? :: <boolean>)
  setter (dialog-page-complete?-setter
    complete? :: <boolean> frame :: <frame>) (=> complete? :: <boolean>))

(define-protocol <<wizard-protocol>> <<dialog-protocol>>
  function (compute-next-page
    dialog :: <wizard-frame>) (=> next-page :: (false-or <sheet>))
  function (compute-previous-page
    dialog :: <wizard-frame>) (=> prev-page :: (false-or <sheet>)))


;/ Dialogs

(defclass <dialog-frame> (<simple-frame>) ((dylan-slot
  ; Exit button
  sealed slot dialog-exit-callback :: false-or (<function>) = exit-dialog ,
    :init-keyword :exit-callback) (dylan-slot
  sealed slot dialog-exit-button :: false-or (<button>) = nil ,
    :init-keyword :exit-button) (dylan-slot
  sealed slot dialog-exit-enabled? :: <boolean> = t ,
    :init-keyword :exit-enabled? ,
    :setter %exit-enabled?-setter) (dylan-slot
  ; Cancel button
  sealed slot dialog-cancel-callback :: false-or (<function>) = cancel-dialog ,
    :init-keyword :cancel-callback) (dylan-slot
  sealed slot dialog-cancel-button :: false-or (<button>) = nil ,
    :init-keyword :cancel-button) (dylan-slot
  ; Help button
  sealed slot dialog-help-callback :: false-or (<function>) = nil ,
    :init-keyword :help-callback) (dylan-slot
  sealed slot dialog-help-button :: false-or (<button>) = nil ,
    :init-keyword :help-button) (dylan-slot
  ; Position, or #f meaning "don't lay out any exit buttons"
  sealed slot dialog-exit-buttons-position :: false-or (<symbol>) = :|bottom| ,
    :init-keyword :exit-buttons-position) (dylan-slot
  ; By default, dialogs are modal
  keyword :mode = :|modal|)) (declare (dylan-modifiers open abstract primary)))

(defclass <concrete-dialog-frame> (<dialog-frame>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<concrete-dialog-frame>))
(define-domain initialize sealed <concrete-dialog-frame>)

(defmethod make
    ((class (eql <dialog-frame>)) &rest initargs &key &allow-other-keys) (declare (dylan-modifiers sealed inline))
 (declare (dylan-results (pane <concrete-dialog-frame>)))
  (apply make <concrete-dialog-frame> initargs))

(defmethod initialize
    ((dialog <dialog-frame>)
     &key (exit-buttons? t) (save-under? nil)
          (minimize-box? nil) (maximize-box? nil)) (declare (dylan-results))
  (next-method)
  (setf (frame-flags dialog)
    (logior (logand (frame-flags dialog)
                     (lognot (logior %frame_minimize_box %frame_maximize_box)))
              (cond (minimize-box? %frame_minimize_box) (t 0))
              (cond (maximize-box? %frame_maximize_box) (t 0))))
  (unless exit-buttons?
    (setf (funcall ; If the user asked for no exit buttons, just claim their position is #f.
    ; We do this because the user might want to lay out this own exit buttons,
    ; but still need 'dialog-exit-button' and 'dialog-cancel-button' to be set up.
    dialog-exit-buttons-position dialog) nil)))


;/ Starting dialogs

(defmethod start-dialog
    ((dialog <dialog-frame>))
 (declare (dylan-results &rest (values <object>)))
  (start-frame dialog))

(defmethod start-frame
    ((dialog <dialog-frame>))
 (declare (dylan-results (status-code (false-or <integer>))))
  (let ((owner (frame-owner dialog))))
  (let ((modal? (eq (frame-mode dialog) :|modal|))))
  (cond ((and owner modal?)
    ; If this is a modal dialog, the owning frame needs to be disabled
    ; for the duration of the dialog
    (let ((old-state (frame-enabled? owner))))
    (block
      (setf (frame-enabled? owner) nil)
      (next-method)
    (dylan-cleanup
      (setf (frame-enabled? owner) old-state))))
  (t
    (next-method))))


;/ Exiting dialogs

(defmethod exit-dialog
    ((dialog <dialog-frame>) &key (destroy? t)) (declare (dylan-results))
  (let ((_port (port dialog))))
  (when _port
    (distribute-event _port (make <frame-exit-event>
                                 :frame dialog
                                 :destroy-frame? destroy?))
    (let ((top-sheet (top-level-sheet dialog))))
    (when top-sheet
      (generate-trigger-event _port top-sheet))))

(defmethod exit-dialog
    ((sheet <sheet>) &key (destroy? t)) (declare (dylan-results))
  (let ((dialog (sheet-frame sheet))))
  (exit-dialog dialog :destroy? destroy?))

(defgeneric do-exit-dialog
    ((framem <abstract-frame-manager>) (dialog <dialog-frame>) &key destroy?) (declare (dylan-modifiers open))) (=>)

(defmethod handle-event
    ((dialog <dialog-frame>) (event <frame-exit-event>)) (declare (dylan-results))
  (when (dialog-exit-enabled? dialog)
    (do-exit-dialog (frame-manager dialog) dialog :destroy? (event-destroy-frame? event))))

(defmethod handle-event
    ((dialog <dialog-frame>) (event <dialog-exit-event>)) (declare (dylan-results))
  (do-exit-frame (frame-manager dialog) dialog
                :destroy? (event-destroy-frame? event) :status-code 0))

(defmethod dialog-exit-enabled?-setter
    ((enabled? <boolean>) (dialog <dialog-frame>)) (declare (dylan-results (true? <boolean>)))
  (let ((exit-button (dialog-exit-button dialog))))
  (when exit-button
    (let ((default-button (frame-default-button dialog))))
    (dylan-case
      (and enabled? (not default-button)) =>
        (setf (frame-default-button dialog) exit-button)
      (and (not enabled?) (equal default-button exit-button)) =>
        (setf (frame-default-button dialog) nil)
      otherwise =>
        nil)
    (setf (gadget-enabled? exit-button) enabled?))
  (setf (%exit-enabled? dialog) enabled?))


;/ Canceling dialogs

(defmethod cancel-dialog
    ((dialog <dialog-frame>) &key (destroy? t)) (declare (dylan-results))
  (do-cancel-dialog (frame-manager dialog) dialog :destroy? destroy?))

(defmethod cancel-dialog
    ((sheet <sheet>) &key (destroy? t)) (declare (dylan-results))
  (let ((dialog (sheet-frame sheet))))
  (cancel-dialog dialog :destroy? destroy?))

(defgeneric do-cancel-dialog
    ((framem <abstract-frame-manager>) (dialog <dialog-frame>) &key destroy?) (declare (dylan-modifiers open))) (=>)

(defmethod handle-event
    ((dialog <dialog-frame>) (event <dialog-cancel-event>)) (declare (dylan-results))
  (do-exit-frame (frame-manager dialog) dialog
                :destroy? (event-destroy-frame? event)))


;/ Simple chooser

(defclass <simple-chooser-dialog> (<dialog-frame>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<simple-chooser-dialog>))
(define-domain initialize sealed <simple-chooser-dialog>)

; Default implementation of dialog chooser when handed a sequence of items.
; This is "sideways" because it is a forward reference from DUIM-Sheets.
(defmethod do-choose-from-dialog
    ((framem <frame-manager>) (owner <sheet>) (items <sequence>)
     &key title value
          (selection-mode :|single|)
          (gadget-class <list-box>) (gadget-options (vector))
          (label-key collection-gadget-default-label-key)
          (value-key collection-gadget-default-value-key)
          width height foreground background text-style
     &allow-other-keys) (declare (dylan-modifiers sideways))
 (declare (dylan-results value (success? <boolean>)
     (width (false-or <integer>)) (height (false-or <integer>))))
  (let ((value (cond ((eq selection-mode :|single|) (or value (and (not (empty? items)) (aref items 0)))) (t value)))))
  (with-frame-manager framem
    (let ((gadget (apply make-pane gadget-class
              :items items
              :selection-mode selection-mode
              :title title
              :value value
              :label-key label-key
              :value-key value-key
              :activate-callback exit-dialog
              :foreground foreground
              :background background
              :text-style text-style
              gadget-options))))
    (let ((dialog (make <simple-chooser-dialog>
             :mode :|modal|
             :owner (sheet-frame owner)
             :title title
             :layout gadget                ; the gadget is the layout
             :input-focus gadget        ; ensure the gadget has the focus
             :width (cond ((equal width $fill) nil) (t (or width 300)))
             :height (cond ((equal height $fill) nil) (t (or height 200)))))))
    (let ((status-code (start-dialog dialog))))
    (multiple-value-bind (width height) (frame-size dialog))
    (values (and status-code (gadget-value gadget))
           (and status-code t)
           width height)))


;/ Multi-page dialog

(defclass <multi-page-dialog-frame> (<dialog-frame>) ((dylan-slot
  ; #f means the pages have yet to be initialized, so that
  ; the 'pages' section of 'define frame' knows when it is done
  slot %pages :: false-or (<sequence>) = nil ,
    :init-keyword :pages) (dylan-slot
  slot dialog-page-changed-callback :: false-or (<callback-type>) = nil ,
    :init-keyword :page-changed-callback)) (declare (dylan-modifiers open abstract primary)))

(defgeneric update-dialog-buttons
    ((dialog <multi-page-dialog-frame>)) (declare (dylan-modifiers open))) (=>)

(defgeneric note-dialog-page-changed
    ((dialog <multi-page-dialog-frame>)) (declare (dylan-modifiers open))) (=>)

(defmethod initialize
    ((dialog <multi-page-dialog-frame>) &key page) (declare (dylan-results))
  (next-method)
  (let ((pages (dialog-pages dialog))))
  (when (and (not (dialog-current-page dialog)) (not (empty? pages)))
    (let ((new-page (or page (aref pages 0)))))
    (setf (dialog-current-page dialog) new-page))
  (note-dialog-page-changed dialog))

(defmethod dialog-pages
    ((dialog <multi-page-dialog-frame>)) (declare (dylan-results (pages <sequence>)))
  (or (%pages dialog) (vector)))

(defmethod dialog-pages-setter
    ((pages <sequence>) (dialog <multi-page-dialog-frame>))
 (declare (dylan-results (pages <sequence>)))
  (unless (equal pages (dialog-pages dialog))
    (setf (%pages dialog) pages))
  pages)

(defmethod note-dialog-page-changed
    ((dialog <multi-page-dialog-frame>)) (declare (dylan-results))
  nil)

(defmethod dialog-next-button-visible?
    ((dialog <multi-page-dialog-frame>)) (declare (dylan-results (visible? <boolean>)))
  (let ((next-button (dialog-next-button dialog))))
  (and next-button (not (sheet-withdrawn? next-button))))

(defmethod dialog-exit-button-visible?
    ((dialog <multi-page-dialog-frame>)) (declare (dylan-results (visible? <boolean>)))
  (let ((exit-button (dialog-exit-button dialog))))
  (and exit-button (not (sheet-withdrawn? exit-button))))

(defmethod dialog-page-complete?
    ((dialog <multi-page-dialog-frame>)) (declare (dylan-results (complete? <boolean>)))
  (dylan-case
    (dialog-next-button-visible? dialog) => (dialog-next-enabled? dialog)
    (dialog-exit-button-visible? dialog) => (dialog-exit-enabled? dialog)
    otherwise => nil))

(defmethod dialog-page-complete?-setter
    ((complete? <boolean>) (dialog <multi-page-dialog-frame>))
 (declare (dylan-results (complete? <boolean>)))
  (let ((next-button-visible? (sheet-mapped? (dialog-next-button dialog)))))
  (let ((exit-button-visible? (sheet-mapped? (dialog-exit-button dialog)))))
  (when (dialog-next-button-visible? dialog)
    (setf (dialog-next-enabled? dialog) complete?))
  (when (dialog-exit-button-visible? dialog)
    (setf (dialog-exit-enabled? dialog) complete?))
  complete?)


;/ Page changed callback

(defclass <page-changed-dialog-event> (<frame-event>) () (declare (dylan-modifiers sealed)))

(define-domain make sealed singleton (<page-changed-dialog-event>))
(define-domain initialize sealed <page-changed-dialog-event>)

(defmethod handle-event
    ((dialog <multi-page-dialog-frame>) (event <page-changed-dialog-event>)) (declare (dylan-modifiers sealed)) (declare (dylan-results))
  (execute-page-changed-callback dialog))

(defun execute-page-changed-callback
    ((dialog <dialog-frame>)) (declare (dylan-results))
  (let ((callback (dialog-page-changed-callback dialog))))
  (and callback (execute-callback dialog callback dialog)))

(defun distribute-page-changed-callback
    ((dialog <multi-page-dialog-frame>)) (declare (dylan-results))
  (distribute-event (port dialog)
                   (make <page-changed-dialog-event> :frame dialog)))


;/ Property frames

(defclass <property-frame>
    (<multi-page-dialog-frame>) ((dylan-slot
  sealed slot dialog-apply-callback :: false-or (<callback-type>) = nil ,
    :init-keyword :apply-callback) (dylan-slot
  sealed slot dialog-apply-button :: false-or (<button>) = nil ,
    :init-keyword :apply-button) (dylan-slot
  ; By default, property sheets are modeless
  keyword :mode = :|modeless|)) (declare (dylan-modifiers open primary)))

(defmethod initialize
    ((frame <property-frame>) &key :frame-manager framem) (declare (dylan-results))
  (let ((tab-control (make <tab-control>
           :pages (dialog-pages frame)
           :value-changed-callback note-property-frame-current-page-changed
           :frame-manager framem))))
  (setf (frame-layout frame) tab-control)
  (next-method))

(defmethod note-property-frame-current-page-changed
    ((gadget <tab-control>)) (declare (dylan-results))
  (let ((dialog (sheet-frame gadget))))
  (execute-page-changed-callback dialog))


;/ Property pages

(defclass <property-page> (<basic-page>) () (declare (dylan-modifiers open abstract)))

(defclass <property-page-pane>
    (<property-page> <single-child-wrapping-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <frame-manager>) (class (eql <property-page>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <property-page-pane> nil))

(define-domain make sealed singleton (<property-page-pane>))
(define-domain initialize sealed <property-page-pane>)


;/ Wizard frames

(defclass <wizard-frame>
    (<multi-page-dialog-frame>) ((dylan-slot
  slot dialog-image :: false-or (<image>) = nil ,
    :init-keyword :image) (dylan-slot
  slot dialog-back-button :: false-or (<button>) = nil ,
    :init-keyword :back-button) (dylan-slot
  slot dialog-next-button :: false-or (<button>) = nil ,
    :init-keyword :next-button) (dylan-slot
  slot dialog-next-enabled? :: <boolean> = nil ,
    :init-keyword :next-enabled? ,
    :setter %next-enabled?-setter) (dylan-slot
  constant slot dialog-next-callback :: false-or (<callback-type>) = move-to-next-page ,
    :init-keyword :next-callback) (dylan-slot
  constant slot dialog-back-callback :: false-or (<callback-type>) = move-to-previous-page ,
    :init-keyword :back-callback) (dylan-slot
  slot dialog-next-page :: false-or (<sheet>) = nil) (dylan-slot
  slot dialog-previous-page :: false-or (<sheet>) = nil) (dylan-slot
  ; By default, wizards are modal
  keyword :mode = :|modal|) (dylan-slot
  keyword :exit-enabled? = nil)) (declare (dylan-modifiers open primary)))

(defmethod dialog-next-enabled?-setter
    ((enabled? <boolean>) (dialog <wizard-frame>)) (declare (dylan-results (true? <boolean>)))
  (let ((next-button (dialog-next-button dialog))))
  (when next-button
    (let ((default-button (frame-default-button dialog))))
    (let ((back-button (dialog-back-button dialog))))
    (dylan-case
      (and enabled? (not default-button)) =>
        (setf (frame-default-button dialog) next-button)
      (and (not enabled?) (equal default-button next-button)) =>
        (setf (frame-default-button dialog) back-button)
      otherwise =>
        nil)
    (setf (gadget-enabled? next-button) enabled?))
  (setf (%next-enabled? dialog) enabled?))

(defmethod dialog-current-page-number
    ((dialog <wizard-frame>))
 (declare (dylan-results (page-number (false-or <integer>))))
  (let ((page (dialog-current-page dialog))))
  (when page
    (let ((pages (dialog-pages dialog))))
    (or (position pages page)
    (error "Wizard page %= not found within pages of %=" page dialog))))

(defmethod update-dialog-buttons
    ((dialog <wizard-frame>)) (declare (dylan-results))
  (let ((back-button (dialog-back-button dialog))))
  (let ((next-button (dialog-next-button dialog))))
  (let ((exit-button (dialog-exit-button dialog))))
  (let ((back-available? (not (equal (dialog-previous-page dialog) nil)))))
  (let ((next-available? (not (equal (dialog-next-page dialog) nil)))))
  (let ((exit-enabled? (or (not next-available?) (dialog-exit-enabled? dialog)))))
  (let ((exit-box (sheet-parent (or (or back-button next-button) exit-button)))))
  (when back-button
    (setf (gadget-enabled? back-button) back-available?))
  ; We go through this rigamarole for the Next and Exit buttons
  ; because they are stacked on top of each other, that is, you
  ; never see them both at the same time
  (when next-button
    (cond (next-available?
      (setf (sheet-withdrawn? next-button) nil)
      (setf (sheet-mapped? next-button) t))
    (t
      (setf (sheet-withdrawn? next-button) t))))
  (when exit-button
    (cond (exit-enabled?
      (setf (sheet-withdrawn? exit-button) nil)
      (setf (sheet-mapped? exit-button) t))
    (t
      (setf (sheet-withdrawn? exit-button) t))))
  (setf (frame-default-button dialog)
    (or (and next-available? next-button) (and exit-enabled? exit-button)))
  (funcall ; Re-layout the exit buttons, because if some were withdrawn before
  ; we did any layout, they will be in the wrong place
  invalidate-space-requirements exit-box)
  (relayout-children exit-box))

(defmethod note-dialog-page-changed
    ((dialog <wizard-frame>)) (declare (dylan-results))
  (let ((next-page (compute-next-page dialog))))
  (setf (dialog-next-page dialog) next-page)
  (setf (dialog-previous-page dialog) (compute-previous-page dialog))
  (setf (dialog-exit-enabled? dialog) (eq next-page nil)))

(defmethod compute-next-page
    ((dialog <wizard-frame>)) (declare (dylan-results (next-page (false-or <sheet>))))
  (let ((current-page-number (dialog-current-page-number dialog))))
  (when current-page-number
    (let ((next-page-number (+ current-page-number 1))))
    (let ((pages (dialog-pages dialog))))
    (when (< next-page-number (size pages))
      (aref pages next-page-number))))

(defmethod compute-previous-page
    ((dialog <wizard-frame>)) (declare (dylan-results (previous-page (false-or <sheet>))))
  (let ((current-page-number (dialog-current-page-number dialog))))
  (when current-page-number
    (let ((previous-page-number (- current-page-number 1))))
    (let ((pages (dialog-pages dialog))))
    (when (>= previous-page-number 0)
      (aref pages previous-page-number))))

(defmethod move-to-next-page
    ((dialog <wizard-frame>)) (declare (dylan-results))
  (let ((new-page (dialog-next-page dialog))))
  (setf (dialog-current-page dialog) new-page)
  (note-dialog-page-changed dialog)
  (update-dialog-buttons dialog)
  (distribute-page-changed-callback dialog))

(defmethod move-to-previous-page
    ((dialog <wizard-frame>)) (declare (dylan-results))
  (let ((new-page (dialog-previous-page dialog))))
  (setf (dialog-current-page dialog) new-page)
  (note-dialog-page-changed dialog)
  (update-dialog-buttons dialog)
  (distribute-page-changed-callback dialog))


;/ Wizard pages

(defclass <wizard-page> (<basic-page>) () (declare (dylan-modifiers open abstract)))

(defclass <wizard-page-pane>
    (<wizard-page> <single-child-wrapping-pane>) () (declare (dylan-modifiers sealed)))

(defmethod class-for-make-pane
    ((framem <frame-manager>) (class (eql <wizard-page>)) &key)
 (declare (dylan-results (class <class>) (options (false-or <sequence>))))
  (values <wizard-page-pane> nil))

(define-domain make sealed singleton (<wizard-page-pane>))
(define-domain initialize sealed <wizard-page-pane>)
