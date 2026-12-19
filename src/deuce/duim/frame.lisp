;;; Module:       duim-deuce-internals
;;; Synopsis:     DUIM back-end for Deuce
;;; Author:       Scott McKay
;;; Copyright:    Original Code is Copyright (c) 1995-2004 Functional Objects, Inc.
;;;               All rights reserved.
;;; License:      See License.txt in this distribution for details.
;;; Warranty:     Distributed WITHOUT WARRANTY OF ANY KIND
;/ Command enabling and disabling

(defmethod deuce/command-enabled?
    ((window <deuce-pane>) (command <function>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (enabled? <boolean>)))
  (let ((frame (sheet-frame window))))
  (when frame
    (command-enabled? command frame)))

(defmethod deuce/command-enabled?-setter
    ((enabled? <boolean>) (window <deuce-pane>) (command <function>)) (declare (dylan-modifiers sealed))
 (declare (dylan-results (enabled? <boolean>)))
  (let ((frame (sheet-frame window))))
  (when frame
    (setf (command-enabled? command frame) enabled?)))


;/ Status bar

; Indices into the status bar
; define constant $message-label-index :: <integer> = 0;
(defconstant $mode-label-index 1 (declare (dylan-type $mode-label-index <integer>)))
(defconstant $modified?-label-index 2 (declare (dylan-type $modified?-label-index <integer>)))
(defconstant $read-only?-label-index 3 (declare (dylan-type $read-only?-label-index <integer>)))

; Documentation/ToolTips for status bar fields
(defconstant $doc-message-label "Message area" (declare (dylan-type $doc-message-label <byte-string>)))
(defconstant $doc-mode-label "Major mode" (declare (dylan-type $doc-mode-label <byte-string>)))
(defconstant $doc-modified?-label "Buffer modified?" (declare (dylan-type $doc-modified?-label <byte-string>)))
(defconstant $doc-read-only?-label "Buffer read-only?" (declare (dylan-type $doc-read-only?-label <byte-string>)))

; Content strings for status bar fields
(defconstant $modified?-label-mod "Mod" (declare (dylan-type $modified?-label-mod <byte-string>)))
(defconstant $modified?-label-unmod "   " (declare (dylan-type $modified?-label-unmod <byte-string>)))
(defconstant $read-only?-label-rw "R/W" (declare (dylan-type $read-only?-label-rw <byte-string>)))
(defconstant $read-only?-label-ro "R-O" (declare (dylan-type $read-only?-label-ro <byte-string>)))

(defmethod make-deuce-status-bar
    ((frame <basic-editor-frame>)) (declare (dylan-results (status-bar <status-bar>)))
  (let ((framem (frame-manager frame))))
  (with-frame-manager framem
    (let ((message-area (make <label>
             :label ""
             :width 100 :min-width 100 :max-width $fill
             :documentation $doc-message-label))))
    (make <status-bar>
         :label-pane message-area
         :children
           (vector message-area
                  (make <label>                ; major mode field
                       :label ""
                       :space-requirement (make <space-requirement>
                                               :label "Fundamental" :min-width 100)
                       :documentation $doc-mode-label)
                  (make <label>                ; modified field
                       :label $modified?-label-unmod
                       :space-requirement (make <space-requirement>
                                               :label $modified?-label-mod :min-width 30)
                       :documentation $doc-modified?-label)
                  (make <label>                ; read-only field
                       :label $read-only?-label-rw
                       :space-requirement (make <space-requirement>
                                               :label $read-only?-label-rw :min-width 30)
                       :documentation $doc-read-only?-label)))))

(defmethod deuce-frame-show-mode
    ((frame <editor-state-mixin>) (mode <major-mode>)) (declare (dylan-results))
  (let ((string (mode-name mode))))
  (deuce-frame-status-bar-change-label frame $mode-label-index string))

(defmethod deuce-frame-show-modified?
  ((frame <editor-state-mixin>) (modified? <boolean>)) (declare (dylan-results))
  (let ((string (cond (modified? $modified?-label-mod) (t $modified?-label-unmod)))))
  (deuce-frame-status-bar-change-label frame $modified?-label-index string))

(defmethod deuce-frame-show-read-only?
    ((frame <editor-state-mixin>) (read-only? <boolean>)) (declare (dylan-results))
  (let ((string (cond (read-only? $read-only?-label-ro) (t $read-only?-label-rw)))))
  (deuce-frame-status-bar-change-label frame $read-only?-label-index string))

; This is here for Deuce gadgets, which have no status bars
(defmethod deuce-frame-status-bar-change-label
    ((frame <editor-state-mixin>) (position <integer>) (string <string>)) (declare (dylan-results))
  nil)

(defmethod deuce-frame-status-bar-change-label
    ((frame <basic-editor-frame>) (position <integer>) (string <string>)) (declare (dylan-results))
  (let ((status-bar (frame-status-bar frame))))
  (when status-bar
    (let ((label (element (sheet-children status-bar) position :default nil))))
    (when label
      (setf (gadget-label label) string)))
  string)


;/ Notifications

(defmethod window-note-mode-entered
    ((window <deuce-pane>) (mode <major-mode>)) (declare (dylan-results))
  (next-method)
  (deuce-frame-show-mode (window-frame window) mode))

(defmethod window-note-mode-entered
    ((window <deuce-pane>) (mode <fundamental-mode>)) (declare (dylan-results))
  (next-method)
  ; Squeeze out a little more speed by not using 'deuce/command-enabled?'
  (let ((frame (sheet-frame window))))
  (when frame
    (setf (command-enabled? evaluate-definition frame) nil)
    (setf (command-enabled? evaluate-region frame) nil)
    (setf (command-enabled? evaluate-buffer frame) nil)
    (setf (command-enabled? macroexpand-region frame) nil)
    (setf (command-enabled? parse-project frame) nil)
    (setf (command-enabled? compile-project frame) nil)
    (setf (command-enabled? clean-compile-project frame) nil)
    (setf (command-enabled? build-project frame) nil)
    (setf (command-enabled? clean-build-project frame) nil)
    (setf (command-enabled? link-project frame) nil)
    (setf (command-enabled? compile-file frame) nil)
    (setf (command-enabled? load-file frame) nil)
    (setf (command-enabled? describe-object frame) nil)
    (setf (command-enabled? browse-object frame) nil)
    (setf (command-enabled? browse-class frame) nil)
    (setf (command-enabled? browse-function frame) nil)
    (setf (command-enabled? show-arglist frame) nil)
    (setf (command-enabled? show-documentation frame) nil)))

(defmethod window-note-mode-entered
    ((window <deuce-pane>) (mode <dylan-mode>)) (declare (dylan-results))
  (next-method)
  ; Squeeze out a little more speed by not using 'deuce/command-enabled?'
  (let ((frame (sheet-frame window))))
  (when frame
    (setf (command-enabled? evaluate-definition frame) t)
    (setf (command-enabled? evaluate-region frame) t)
    (setf (command-enabled? evaluate-buffer frame) t)
    (setf (command-enabled? macroexpand-region frame) t)
    (setf (command-enabled? parse-project frame) t)
    (setf (command-enabled? compile-project frame) t)
    (setf (command-enabled? clean-compile-project frame) t)
    (setf (command-enabled? build-project frame) t)
    (setf (command-enabled? clean-build-project frame) t)
    (setf (command-enabled? link-project frame) t)
    (setf (command-enabled? compile-file frame) t)
    (setf (command-enabled? load-file frame) t)
    (setf (command-enabled? describe-object frame) t)
    (setf (command-enabled? browse-object frame) t)
    (setf (command-enabled? browse-class frame) t)
    (setf (command-enabled? browse-function frame) t)
    (setf (command-enabled? show-arglist frame) t)
    (setf (command-enabled? show-documentation frame) t)))


(defmethod window-note-buffer-changed
    ((window <deuce-pane>) (buffer <basic-buffer>) (modified? <boolean>)) (declare (dylan-results))
  (next-method)
  (deuce-frame-show-modified? (window-frame window) modified?)
  (let ((frame (sheet-frame window))))        ; ~= window-frame for <deuce-gadget>
  (when frame
    (setf (command-enabled? save-file frame) t)
    (setf (command-enabled? save-file-as frame) t)))


(defmethod window-note-buffer-read-only
    ((window <deuce-pane>) (buffer <basic-buffer>) (read-only? <boolean>)) (declare (dylan-results))
  (next-method)
  (deuce-frame-show-read-only? (window-frame window) read-only?)
  (let ((frame (sheet-frame window))))        ; ~= window-frame for <deuce-gadget>
  (when frame
    (setf (command-enabled? save-file frame) (not read-only?))
    (setf (command-enabled? cut-region frame) (not read-only?))
    (setf (command-enabled? paste frame) (not read-only?))))


(defmethod window-note-buffer-selected
    ((window <deuce-pane>) (buffer <basic-buffer>)) (declare (dylan-results))
  (next-method)
  ; A place-holder in case we need to do anything else...
  ; The default method already calls 'window-note-buffer-changed',
  ; then 'window-note-buffer-read-only'
)

(defmethod window-note-buffer-selected
    ((window <deuce-pane>) (buffer (eql nil))) (declare (dylan-results))
  (next-method)
  (deuce-frame-show-modified? (window-frame window) nil)
  (deuce-frame-show-read-only? (window-frame window) t)
  (let ((frame (sheet-frame window))))        ; ~= window-frame for <deuce-gadget>
  (when frame
    (setf (command-enabled? save-file frame) nil)
    (setf (command-enabled? save-file-as frame) nil)
    (setf (command-enabled? cut-region frame) nil)
    (setf (command-enabled? paste frame) nil)))


(defmethod window-note-selection-changed
    ((window <deuce-pane>) (mark (false-or <basic-bp>))) (declare (dylan-results))
  (next-method)
  ; Note that sheet-frame ~= window-frame for <deuce-gadget>
  (let ((frame (sheet-frame window))))
  (when frame
    (let ((editor (frame-editor (window-frame window)))))
    (let ((policy (editor-policy editor))))
    (let ((mark? (and mark t))))
    (let ((copy-line? (eq (unselected-copy-policy policy) :|copy-line|))))
    (setf (command-enabled? cut-region frame) mark?)
    (setf (command-enabled? copy-region frame) (or mark? copy-line?))))


(defmethod window-note-search-string
    ((window <deuce-pane>) (string (false-or <string>))) (declare (dylan-results))
  (next-method)
  (let ((frame (sheet-frame window))))
  (when frame
    (let ((editor (frame-editor (window-frame window)))))
    (let ((policy (editor-policy editor))))
    (let ((emacs? (eq (command-set-policy policy) :|emacs|))))
    (setf (command-enabled? find-next-string frame) (or emacs? (and string t)))
    (setf (command-enabled? find-previous-string frame) (or emacs? (and string t)))))


(defmethod window-note-undo/redo
    ((window <deuce-pane>) (undo? <boolean>) (redo? <boolean>)) (declare (dylan-results))
  (next-method)
  (let ((frame (sheet-frame window))))
  (when frame
    (setf (command-enabled? deuce/undo-command frame) undo?)
    (setf (command-enabled? deuce/redo-command frame) redo?)))

(defmethod window-note-policy-changed
    ((window <deuce-pane>)
     (new-policy <editor-policy>) (old-policy (false-or <editor-policy>))) (declare (dylan-results))
  (next-method)
  ; Note that sheet-frame ~= window-frame for <deuce-gadget>
  (let ((frame (sheet-frame window))))
  (when frame
    (setf (funcall ; Update how we handle the Alt key on Windows
    frame-alt-key-is-meta? frame) (alt-key-is-meta? new-policy))
    ; If we are using the Emacs command set, we want to turn off all
    ; accelerators, otherwise just decache them
    (let ((command-set (command-set-policy new-policy))))
    (when (or (not old-policy) (not (eq command-set (command-set-policy old-policy))))
      (let ((accelerators (cond ((eq command-set :|emacs|) (vector)) (t nil)))))
      (setf (frame-accelerators frame) accelerators))))
